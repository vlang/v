// Copyright (c) 2020-2024 Joe Conigliaro. All rights reserved.
// Use of this source code is governed by an MIT license
// that can be found in the LICENSE file.
//
// V source formatter (vfmt) for the v3 flat AST.
//
// This is a port of the original v2 `gen/v` tree-AST formatter to v3's flat,
// node-array AST (see vlib/v/flat/flat.v). It walks the nodes produced by
// vlib/v/parser and reconstructs V source. Formatting is purely syntactic:
// every type is stored on a node as a `typ` string, so no type checker is
// required.
//
// Formatter-mode parsing retains source-only data that compiler backends do not
// need: comments, unfurled compile-time branches, opaque asm/SQL bodies, and
// literal prefixes. This keeps formatting syntax-preserving without type checking.
module v

import os
import strings
import v.flat
import v.pref
import v.scanner
import v.token

const formatter_array_first_break = 85
const formatter_array_wrap_break = 93
const formatter_max_line_len = 100

struct FormatterTypeSource {
	text  string
	start int
	end   int
}

// AlignInfo is one alignment group: the widest entry seen so far and the line the
// group currently ends on.
struct AlignInfo {
mut:
	line_nr int
	max_len int
}

// FieldAlign computes column widths for a run of declarations, the way the legacy
// formatter did. `use_break_line` groups end where the source had a blank line;
// the other groups end when two entries are more than one line apart, or when an
// entry differs from the group by `threshold` characters or more (so that one very
// long field does not push a whole block of short ones far to the right).
struct FieldAlign {
	use_break_line bool
	use_threshold  bool
	threshold      int = 25
mut:
	infos   []AlignInfo
	cur_idx int
}

fn (mut fa FieldAlign) add_new_info(len int, line int) {
	fa.infos << AlignInfo{
		line_nr: line
		max_len: len
	}
}

fn (mut fa FieldAlign) add_info(len int, line int, has_break_line bool) {
	if fa.infos.len == 0 {
		fa.add_new_info(len, line)
		return
	}
	last_idx := fa.infos.len - 1
	if (fa.use_break_line && has_break_line)
		|| (!fa.use_break_line && line - fa.infos[last_idx].line_nr > 1) {
		fa.add_new_info(len, line)
		return
	}
	if fa.use_threshold {
		len_diff := if fa.infos[last_idx].max_len >= len {
			fa.infos[last_idx].max_len - len
		} else {
			len - fa.infos[last_idx].max_len
		}
		if len_diff >= fa.threshold {
			fa.add_new_info(len, line)
			return
		}
	}
	fa.infos[last_idx].line_nr = line
	if len > fa.infos[last_idx].max_len {
		fa.infos[last_idx].max_len = len
	}
}

// max_len returns the width of the group that `line_nr` belongs to. Calls have to
// follow the same order as the `add_info` calls that built the groups.
fn (mut fa FieldAlign) max_len(line_nr int) int {
	if fa.cur_idx < fa.infos.len && fa.infos[fa.cur_idx].line_nr < line_nr {
		fa.cur_idx++
	}
	if fa.cur_idx < fa.infos.len {
		return fa.infos[fa.cur_idx].max_len
	}
	return 0
}

// Gen holds the formatter state for one output buffer.
pub struct Gen {
mut:
	a                &flat.FlatAst = unsafe { nil }
	out              strings.Builder
	indent           int
	on_newline       bool
	in_init          bool
	file_id          int
	source           string
	comments         []flat.Comment
	comment_i        int
	source_end       int = -1
	migrate_json2    bool
	json_qualifier   string
	json_import_id   int = -1
	skip_decls       map[int]bool
	selective_json   bool
	implied_imports  []string
	in_array_init    bool
	is_debug         bool
	is_new_int       bool
	is_translated    bool
	in_c_function    bool
	backend          string = 'c'
	formatter_types  map[string]FormatterTypeSource
	array_breaks     []bool
	array_depth      int
	in_index         bool
	in_string_interp bool
	// suppress_mut skips the `mut ` prefix on an assignment (used for C-style
	// `for` loop init clauses, whose variable the parser always marks mutable).
	suppress_mut bool
	// suppress_trailing_comments defers comments that belong after a surrounding
	// delimiter, such as the opening brace of a loop.
	suppress_trailing_comments int
	// trailing_comment_limit holds comments after a field's root default until its
	// suffix is written, while allowing comments inside that default to be emitted.
	trailing_comment_limit int = -1
	// attrs maps a declaration node id to its `@[...]` attribute strings. The parser stores
	// attributes on a separate floating `.directive` node rather than as a child, so they are
	// collected up-front in collect_attrs. attr_sources retains formatter-only source groups.
	attrs        map[int][]string
	attr_sources map[int]string
}

// FormatOptions controls optional formatter output.
pub struct FormatOptions {
pub:
	is_debug   bool
	is_new_int bool
	backend    string = 'c'
}

// Gen.new returns a fresh formatter.
pub fn Gen.new() &Gen {
	return &Gen{
		out:    strings.new_builder(1000)
		indent: -1
	}
}

// reset clears the buffer so a Gen instance can be reused.
pub fn (mut g Gen) reset() {
	g.out.go_back_to(0)
	g.indent = -1
	g.on_newline = false
	g.in_init = false
	g.file_id = 0
	g.source = ''
	g.comments.clear()
	g.comment_i = 0
	g.source_end = -1
	g.migrate_json2 = false
	g.json_qualifier = ''
	g.json_import_id = -1
	g.skip_decls = map[int]bool{}
	g.selective_json = false
	g.implied_imports.clear()
	g.in_array_init = false
	g.is_translated = false
	g.in_c_function = false
	g.formatter_types = map[string]FormatterTypeSource{}
	g.array_breaks.clear()
	g.array_depth = 0
	g.in_index = false
	g.in_string_interp = false
	g.suppress_trailing_comments = 0
	g.trailing_comment_limit = -1
}

// format_file parses-independent convenience: format the file whose trailing
// `.file` node id is `file_id` within `a`.
pub fn format_file(a &flat.FlatAst, file_id flat.NodeId) string {
	mut g := Gen.new()
	return g.gen_file(a, file_id)
}

// format finds every trailing `.file` node in `a` and formats them in order,
// separated by a blank line. Useful when a single file was parsed on its own.
pub fn format(a &flat.FlatAst) string {
	return format_with_options(a, FormatOptions{})
}

// format_with_options formats every trailing file node in `a` with `options`.
pub fn format_with_options(a &flat.FlatAst, options FormatOptions) string {
	mut g := Gen.new()
	g.is_debug = options.is_debug
	g.is_new_int = options.is_new_int
	g.backend = options.backend
	mut out := strings.new_builder(1000)
	mut first := true
	for i, id in a.file_node_ids {
		// file_node_ids contains (marker, trailing) pairs. A trailing node can
		// legitimately have no children when its file contains only comments.
		if i % 2 == 0 {
			continue
		}
		n := a.node(flat.NodeId(id))
		if n.kind != .file {
			continue
		}
		formatted := g.gen_file(a, flat.NodeId(id))
		if formatted.len == 0 {
			continue
		}
		if !first {
			out.writeln('')
		}
		out.write_string(formatted)
		first = false
	}
	return out.str()
}

// gen_file formats the top-level declarations of the given trailing file node.
pub fn (mut g Gen) gen_file(a &flat.FlatAst, file_id flat.NodeId) string {
	g.reset()
	g.a = a
	g.collect_attrs()
	fnode := a.node(file_id)
	g.is_translated = g.file_has_attr(fnode, 'translated')
	g.file_id = fnode.pos.id
	g.source = a.formatter_file_sources[g.file_id] or { '' }
	g.collect_formatter_types()
	for comment in a.comments {
		if comment.pos.id == g.file_id {
			g.comments << comment
		}
	}
	g.setup_json_migration(fnode)
	g.collect_implied_imports(fnode)
	g.top_level(a.children_of(fnode))
	g.emit_comments_before(fnode.pos.end + 1)
	formatted := g.out.str()
	if g.comments.any(it.text.trim_space().starts_with('// vfmt off')) {
		return restore_vfmt_disabled_regions(formatted, g.source.replace('\r\n', '\n'))
	}
	return formatted
}

fn (mut g Gen) collect_formatter_types() {
	for id, n in g.a.nodes {
		if n.kind != .struct_decl || n.pos.id != g.file_id {
			continue
		}
		source := g.a.formatter_sources[id] or { continue }
		if !n.value.starts_with('AnonStruct_') && !n.value.starts_with('AnonUnion_') {
			continue
		}
		g.formatter_types[n.value] = FormatterTypeSource{
			text:  source.trim_space()
			start: n.pos.offset
			end:   n.pos.end
		}
	}
}

// output_string returns the generated V source code.
pub fn (mut g Gen) output_string() string {
	return g.out.str()
}

// collect_attrs indexes every floating attribute directive by the declaration
// node id it annotates.
fn (mut g Gen) collect_attrs() {
	g.attrs = map[int][]string{}
	g.attr_sources = map[int]string{}
	for i, n in g.a.nodes {
		if n.kind == .directive && n.value.starts_with('@attributes:') {
			decl_id := n.value.all_after('@attributes:').int()
			g.attrs[decl_id] = n.generic_params()
			if source := g.a.formatter_sources[i] {
				g.attr_sources[decl_id] = source
			}
		}
	}
}

fn (g &Gen) file_has_attr(fnode &flat.Node, name string) bool {
	for id in g.a.children_of(fnode) {
		if g.a.node(id).kind != .module_decl {
			continue
		}
		attrs := g.attrs[int(id)] or { return false }
		return attrs.any(it.all_before(':').trim_space() == name)
	}
	return false
}

fn (g &Gen) collect_json_migration_declarations(ids []flat.NodeId, mut declared_names map[string]bool) {
	for id in ids {
		n := g.a.node(id)
		if n.kind in [.const_decl, .global_decl] {
			for field_id in g.a.children_of(n) {
				declared_names[g.a.node(field_id).value] = true
			}
		} else if n.kind == .fn_decl && !n.value.contains('.') && !n.is_static_type_method() {
			declared_names[n.value] = true
		} else if n.kind == .c_fn_decl && n.value.starts_with('V:') && !n.value[2..].contains('.') {
			declared_names[n.value[2..]] = true
		} else if n.kind in [.block, .comptime_if] {
			g.collect_json_migration_declarations(g.a.children_of(n), mut declared_names)
		}
	}
}

// setup_json_migration enables the formatter's conservative json-to-json2 rewrite.
// Migration is all-or-nothing for a file: if a qualifier can be shadowed, an import
// lives in a conditional branch, a call is used as a value, or a comment would move,
// the legacy source is retained unchanged.
fn (mut g Gen) setup_json_migration(fnode &flat.Node) {
	if !g.a.formatter_migrate_json2
		|| g.source.split_into_lines().any(it.trim_space().starts_with('import json //'))
		|| g.source.contains('json.decode( //') {
		return
	}
	directives := vfmt_directives(g.source)
	direct_ids := g.a.children_of(fnode)
	mut direct := map[int]bool{}
	mut declared_names := map[string]bool{}
	for id in direct_ids {
		direct[int(id)] = true
		n := g.a.node(id)
		if n.kind == .module_decl && n.value == 'json2' {
			return
		}
	}
	g.collect_json_migration_declarations(direct_ids, mut declared_names)
	mut legacy_imports := []flat.NodeId{}
	mut json2_imports := []flat.NodeId{}
	mut called := map[int]bool{}
	mut selector_receivers := map[int]bool{}
	// Expressions that an `is` check or a `match` narrows to one sum type variant.
	mut narrowed := map[string]bool{}
	for i, n in g.a.nodes {
		if n.pos.id != g.file_id {
			continue
		}
		if n.kind == .call && n.children_count > 0 {
			called[int(g.a.child(n, 0))] = true
		}
		if (n.kind == .is_expr || n.kind == .match_stmt) && n.children_count > 0 {
			subject := g.a.child_node(n, 0)
			if text := g.source_span(subject.pos.offset, subject.pos.end) {
				narrowed[text.trim_space()] = true
			}
		}
		if n.kind == .selector && n.children_count > 0 {
			receiver := g.a.child(n, 0)
			if g.a.node(receiver).kind == .ident {
				selector_receivers[int(receiver)] = true
			}
		}
		if n.kind == .import_decl {
			if n.value in ['json', 'json2'] && vfmt_is_disabled_at(directives, n.pos.offset) {
				return
			}
			if n.value == 'json' {
				legacy_imports << flat.NodeId(i)
			} else if n.value == 'json2' {
				json2_imports << flat.NodeId(i)
			} else if n.typ_text() == 'json2' {
				return
			}
		}
	}
	if legacy_imports.len != 1 {
		return
	}
	legacy_id := legacy_imports[0]
	legacy := g.a.node(legacy_id)
	if !direct[int(legacy_id)] || (legacy.typ_text().len > 0 && legacy.typ_text() != 'json') {
		return
	}
	for id in json2_imports {
		if !direct[int(id)] {
			return
		}
	}
	if json2_imports.len > 1 {
		return
	}
	mut qualifier := 'json2'
	if json2_imports.len == 1 {
		existing := g.a.node(json2_imports[0])
		if existing.typ_text() == '_' || g.comment_on_same_line_after(legacy.pos.offset, legacy.pos.end) {
			return
		}
		if existing.typ_text().len > 0 && existing.typ_text() != 'json2' {
			qualifier = existing.typ_text()
		}
	}
	if declared_names[qualifier] {
		return
	}
	mut import_symbols := map[int]bool{}
	for id in g.a.children_of(legacy) {
		import_symbols[int(id)] = true
	}
	for i, n in g.a.nodes {
		if n.pos.id != g.file_id {
			continue
		}
		// With `import json { decode }`, a parameter, variable or loop variable of the
		// same name shadows the import, and a use that is not a call cannot be rewritten.
		if legacy.children_count > 0 && n.value in ['encode', 'decode', 'encode_pretty']
			&& (n.kind == .param || (n.kind == .ident && !called[i] && !import_symbols[i])) {
			return
		}
		// The removed `json.encode` encoded a value narrowed by `x is T` or `match x` as
		// its declared sum type, with `_type`; `json2.encode` infers the narrowed
		// variant, and only the author can spell the sum type back (`Animal(x)`).
		if n.kind == .call && n.children_count > 1
			&& g.is_json_encode_callee(g.a.child_node(n, 0), legacy.children_count > 0) {
			arg := g.a.child_node(n, 1)
			if text := g.source_span(arg.pos.offset, arg.pos.end) {
				if narrowed[text.trim_space()] {
					return
				}
			}
		}
		// A legacy `decode` needs both the type and the source argument to be rewritten,
		// and an option or result type (`json.decode(?T, s)`) cannot be a type argument.
		if n.kind == .call && n.children_count > 0
			&& g.is_json_decode_callee(g.a.child_node(n, 0), legacy.children_count > 0)
			&& (n.children_count < 3 || g.json_decode_type_arg_is_option(n)
				|| json_decode_target_has_initializer(g.json_decode_type_arg_text(n))) {
			return
		}
		// Existing module selector receivers are safe; any other identifier with the
		// qualifier can be a lexical collision, so keep the legacy import conservatively.
		if n.kind == .ident && n.value == qualifier && !selector_receivers[i] {
			return
		}
		if n.kind == .param && n.value == qualifier {
			return
		}
		if n.kind == .comptime_for && n.value.all_before('|') == qualifier {
			return
		}
		if n.kind == .fn_decl && n.value in ['encode', 'decode', 'encode_pretty']
			&& legacy.children_count > 0 {
			return
		}
		if n.kind == .field_decl && n.source_value_id() == n.typ && n.children_count == 0 {
			return
		}
		if n.kind == .selector && n.children_count > 0 {
			receiver := g.a.child_node(n, 0)
			if receiver.kind == .ident && receiver.value == 'json' {
				// A local `json` binding shadows the import, and its method calls are
				// not module calls to rewrite.
				if vfmt_is_disabled_at(directives, n.pos.offset) || g.a.formatter_local_sels[i] {
					return
				}
				if n.value !in ['encode', 'decode', 'encode_pretty'] || !called[i] {
					return
				}
				if n.value == 'decode' && g.comments_inside(n.pos.offset, n.pos.end) {
					return
				}
			}
		}
		if legacy.children_count > 0 && n.kind == .call && n.children_count > 0 {
			callee := g.a.child_node(n, 0)
			if callee.kind == .ident && callee.value in ['encode', 'decode', 'encode_pretty']
				&& vfmt_is_disabled_at(directives, callee.pos.offset) {
				return
			}
		}
	}
	g.migrate_json2 = true
	g.json_qualifier = qualifier
	g.json_import_id = int(legacy_id)
	g.selective_json = legacy.children_count > 0
	if json2_imports.len == 1 {
		g.skip_decls[int(legacy_id)] = true
	}
}

fn (g &Gen) comments_inside(start int, end int) bool {
	for comment in g.comments {
		if comment.pos.offset > start && comment.pos.offset < end {
			return true
		}
	}
	return false
}

// has_trailing_comment reports whether a comment follows the source offset `end` on the
// same line, with only blank space in between - that is, whether emit_trailing_comments will
// print something there. Used to decide up front which lines take part in comment alignment.
fn (g &Gen) has_trailing_comment(end int) bool {
	if end < 0 || end > g.source.len {
		return false
	}
	for comment in g.comments {
		if comment.pos.offset < end {
			continue
		}
		if comment.pos.offset > g.source.len
			|| g.source_line(comment.pos.offset) != g.source_line(end) {
			return false
		}
		return g.source[end..comment.pos.offset].trim_space().len == 0
	}
	return false
}

fn (g &Gen) comment_on_same_line_after(start int, end int) bool {
	line := g.source_line(start)
	for comment in g.comments {
		if comment.pos.offset >= end && g.source_line(comment.pos.offset) == line {
			return true
		}
	}
	return false
}

// top_level renders the file's top-level declarations, inserting a blank line
// between them (but keeping consecutive imports grouped).
fn (mut g Gen) top_level(ids []flat.NodeId) {
	mut decls := []flat.NodeId{}
	g.collect_top_level(ids, mut decls)
	mut prev := flat.NodeKind.empty
	mut previous := flat.empty_node
	mut wrote_any := false
	mut last_import := -1
	for i, id in decls {
		if g.a.node(id).kind == .import_decl && !g.skip_decls[int(id)] {
			last_import = i
		}
	}
	mut injected_imports := false
	mut label_continues := false
	for i, id in decls {
		if g.skip_decls[int(id)] {
			continue
		}
		kind := g.a.node(id).kind
		mut injected_now := false
		if !injected_imports && last_import < 0 && g.implied_imports.len > 0
			&& kind !in [.module_decl, .directive] {
			if wrote_any {
				g.writeln('')
			}
			g.emit_implied_imports()
			g.writeln('')
			injected_imports = true
			injected_now = true
			wrote_any = true
			prev = .import_decl
			previous = flat.empty_node
		}
		if wrote_any && !label_continues {
			adjacent_consts := prev == .const_decl && kind == .const_decl && int(previous) >= 0
				&& !g.source_has_blank_line_between(
					g.a.node(previous).pos.end, g.a.node(id).pos.offset,
				)
			both_statements := top_level_kind_is_statement(prev)
				&& top_level_kind_is_statement(kind)
			same_unseparated_group := prev == kind
				&& kind in [.import_decl, .global_decl, .directive, .c_fn_decl, .type_decl]
				&& int(previous) !in g.attrs && int(id) !in g.attrs
			source_c_group := int(previous) >= 0
				&& !g.source_has_blank_line_between(
					g.a.node(previous).pos.end, g.a.node(id).pos.offset,
				)
				&& ((prev == .directive && g.a.node(id).value.starts_with('C.'))
					|| (prev == .global_decl && kind == .struct_decl
						&& g.a.node(id).value.starts_with('C.'))
					|| (prev == .type_decl && kind == .type_decl
						&& g.a.node(previous).value.starts_with('C.')
						&& g.a.node(id).value.starts_with('C.')))
			mut preserved_group_break := false
			if (both_statements || (same_unseparated_group && kind != .import_decl))
				&& int(previous) >= 0 {
				preserved_group_break = g.has_preserved_blank_line_between(previous, id)
			}
			if prev == .directive && int(previous) >= 0 && is_line_directive(g.a.node(previous)) {
				// A blank line after `#line` would move the code that the directive locates.
				if g.source_has_blank_line_between(g.a.node(previous).pos.end, g.a.node(id).pos.offset) {
					g.writeln('')
				}
			} else if preserved_group_break
				|| (!injected_now && !both_statements && !same_unseparated_group
					&& !source_c_group && !adjacent_consts) {
				g.writeln('')
			}
		}
		g.indent++
		mut next_is_loop := false
		if kind == .label_stmt && i + 1 < decls.len {
			next_is_loop = g.is_loop_statement(decls[i + 1])
		}
		if next_is_loop {
			label := g.a.node(id)
			g.emit_comments_before(label.pos.offset)
			g.write('${label.value}: ')
		} else {
			g.stmt(id)
		}
		g.indent--
		if i == last_import && g.implied_imports.len > 0 {
			g.emit_implied_imports()
			injected_imports = true
		}
		prev = kind
		previous = id
		wrote_any = true
		label_continues = next_is_loop
	}
	if !injected_imports && g.implied_imports.len > 0 {
		if wrote_any {
			g.writeln('')
		}
		g.emit_implied_imports()
	}
}

fn top_level_kind_is_statement(kind flat.NodeKind) bool {
	return int(kind) > int(flat.NodeKind.empty) && int(kind) < int(flat.NodeKind.fn_decl)
}

fn (mut g Gen) emit_implied_imports() {
	for name in g.implied_imports {
		g.writeln('import ${name}')
	}
}

fn (mut g Gen) collect_implied_imports(fnode &flat.Node) {
	// Translated selectors can name C globals declared in another generated
	// file. Inferring a vlib import here would shadow that global.
	if g.is_translated {
		return
	}
	mut imported := map[string]bool{}
	mut declared := map[string]bool{}
	for n in g.a.nodes {
		if n.pos.id != g.file_id {
			continue
		}
		if n.kind == .import_decl {
			local_name := if n.typ_text().len > 0 {
				n.typ_text()
			} else {
				n.value.all_after_last('.')
			}
			imported[local_name] = true
		} else if n.kind == .decl_assign && n.children_count > 0 {
			// A formatter parse has no checker scope information. Record declarations at
			// every nesting level so a later selector on a local variable is not mistaken
			// for a missing module import.
			lhs_count := int_max(1, n.value.int())
			for i := 0; i < lhs_count && i * 2 < n.children_count; i++ {
				lhs := g.a.child(&n, i * 2)
				if g.a.node(lhs).kind == .ident {
					declared[g.a.node(lhs).value] = true
				}
			}
		}
	}
	for id in g.a.children_of(fnode) {
		n := g.a.node(id)
		if n.kind == .module_decl {
			declared[n.value.all_after_last('.')] = true
		} else if n.kind == .fn_decl {
			declared[n.value.all_after_last('.')] = true
		} else if n.kind in [.const_decl, .global_decl] {
			for field_id in g.a.children_of(n) {
				declared[g.a.node(field_id).value] = true
			}
		}
	}
	mut implied := map[string]bool{}
	mut vlib_dirs := map[string]bool{}
	mut vlib := ''
	for id, n in g.a.nodes {
		if n.pos.id != g.file_id || n.kind != .selector || n.children_count == 0 {
			continue
		}
		receiver := g.a.child_node(n, 0)
		name := receiver.value
		if receiver.kind == .ident && name.len > 0 && name !in ['C', 'JS'] && !imported[name]
			&& !declared[name] && !g.a.formatter_local_sels[id] {
			// Match the module directory case-sensitively. `os.is_dir` answers the filesystem,
			// and on a case-insensitive one (macOS, Windows) `vlib/Time` is the `time` module —
			// so a static call on a type named `Time` implied a bogus `import Time`, which the
			// formatter then wrote into the file and broke the build.
			if vlib == '' {
				// The launcher sets VEXE to the installed compiler, even for cached tools.
				vexe := os.getenv('VEXE')
				vlib = os.join_path(if vexe != '' { os.dir(vexe) } else { @VEXEROOT }, 'vlib')
				for entry in os.ls(vlib) or { []string{} } {
					vlib_dirs[entry] = true
				}
			}
			if vlib_dirs[name] && os.is_dir(os.join_path(vlib, name)) {
				implied[name] = true
			}
		}
	}
	g.implied_imports = implied.keys()
	g.implied_imports.sort()
}

// collect_top_level flattens the file's declaration list. A folded top-level
// `$if` is represented by the parser as a bare `.block` wrapping declarations;
// its condition is lost, so the members are emitted directly at file scope.
fn (mut g Gen) collect_top_level(ids []flat.NodeId, mut out []flat.NodeId) {
	for id in ids {
		if int(id) < 0 {
			continue
		}
		n := g.a.node(id)
		if n.kind == .empty {
			continue
		}
		if n.kind == .block && n.value == '' {
			g.collect_top_level(g.a.children_of(n), mut out)
		} else {
			out << id
		}
	}
}

// stmt_list_ids renders a list of statements, one indentation level deeper.
fn (mut g Gen) stmt_list_ids(ids []flat.NodeId) {
	// A statement list is always emitted as a multi-line braced body, so it opens
	// a fresh statement scope where every statement must terminate with a newline.
	// Compact/inline renderings never reach this function; they emit statements
	// directly with `in_init` set. Reset `in_init` here so that a body nested
	// inside an initializer (e.g. an anonymous fn used as a struct field value)
	// does not have its statements collapsed onto a single line.
	saved_in_init := g.in_init
	g.in_init = false
	defer {
		g.in_init = saved_in_init
	}
	mut previous := flat.empty_node
	mut i := 0
	for i < ids.len {
		id := ids[i]
		i++
		if int(id) < 0 {
			continue
		}
		if g.a.node(id).kind == .empty {
			continue
		}
		if int(previous) >= 0 {
			g.emit_blank_line_between(previous, id)
		}
		g.indent++
		mut next_i := i
		for next_i < ids.len && (int(ids[next_i]) < 0 || g.a.node(ids[next_i]).kind == .empty) {
			next_i++
		}
		if g.a.node(id).kind == .label_stmt && next_i < ids.len && g.is_loop_statement(ids[next_i]) {
			label := g.a.node(id)
			loop := g.a.node(ids[next_i])
			_, label_end := g.stmt_source_span(label)
			loop_start, _ := g.stmt_source_span(loop)
			if !g.has_comment_between(label_end, loop_start) {
				g.emit_comments_before(label.pos.offset)
				g.source_end = int_max(g.source_end, label.pos.offset)
				g.write('${label.value}: ')
				g.source_end = int_max(g.source_end, label_end)
				g.stmt(ids[next_i])
				g.indent--
				previous = ids[next_i]
				i = next_i + 1
				continue
			}
		}
		g.stmt(id)
		g.indent--
		previous = id
	}
}

fn (g &Gen) is_loop_statement(id flat.NodeId) bool {
	n := g.a.node(id)
	return n.kind in [.for_stmt, .for_in_stmt]
		|| (n.kind == .block && n.value == 'for_c_style_multi')
}

fn (g &Gen) source_has_blank_line_between(start int, end int) bool {
	if gap := g.source_span(start, end) {
		lines := gap.replace('\r\n', '\n').split('\n')
		for i in 1 .. lines.len - 1 {
			if lines[i].trim_space().len == 0 {
				return true
			}
		}
	}
	return false
}

fn (mut g Gen) emit_blank_line_between(previous flat.NodeId, current flat.NodeId) {
	if !g.has_preserved_blank_line_between(previous, current) {
		return
	}
	g.write_blank_line()
}

fn (g &Gen) has_preserved_blank_line_between(previous flat.NodeId, current flat.NodeId) bool {
	if int(previous) < 0 || int(current) < 0 {
		return false
	}
	prev := g.a.node(previous)
	cur := g.a.node(current)
	if !prev.pos.is_valid() || !cur.pos.is_valid() {
		return false
	}
	_, previous_end := g.stmt_source_span(prev)
	current_start, _ := g.stmt_source_span(cur)
	mut limit := current_start
	if g.comment_i < g.comments.len {
		// a comment in the gap keeps the blank lines that follow it, so only the
		// part of the gap before that comment decides the separator here
		comment_start := g.comments[g.comment_i].pos.offset
		if comment_start >= previous_end && comment_start < limit {
			limit = comment_start
		}
	}
	return g.source_has_blank_line_between(previous_end, limit)
}

// emit_blank_line_after_comment writes a blank line when the source kept one
// between the comment that was just emitted and the code starting at `limit`.
fn (mut g Gen) emit_blank_line_after_comment(limit int) {
	gap := g.source_span(g.source_end, limit) or { return }
	// Only the blank run directly after the comment counts: `limit` is a node
	// position, which for some statements starts past their first token.
	mut newlines := 0
	for c in gap {
		if c == `\n` {
			newlines++
		} else if c !in [` `, `\t`, `\r`] {
			break
		}
	}
	if newlines < 2 {
		return
	}
	g.write_blank_line()
}

// write_blank_line ends the current line and adds an empty one, unless the
// output already ends with a blank line.
fn (mut g Gen) write_blank_line() {
	if !g.on_newline {
		g.writeln('')
	}
	if g.out.len < 2 || g.out.last_n(2) != '\n\n' {
		g.out.writeln('')
		g.on_newline = true
	}
}

fn (g &Gen) source_has_line_break_between(start int, end int) bool {
	if gap := g.source_span(start, end) {
		return gap.contains('\n') || gap.contains('\r')
	}
	return false
}

fn (mut g Gen) stmt(id flat.NodeId) {
	if int(id) < 0 {
		return
	}
	n := g.a.node(id)
	if g.is_debug {
		eprintln('stmt ${n.kind} | pos: ${n.pos.offset}')
	}
	stmt_start, stmt_end := g.stmt_source_span(n)
	comment_i := g.comment_i
	g.emit_comments_before(stmt_start)
	if g.comment_i > comment_i {
		// keep a blank line the source had between the last comment and this
		// statement (e.g. a file header comment above `module`)
		g.emit_blank_line_after_comment(stmt_start)
	}
	g.source_end = int_max(g.source_end, stmt_start)
	match n.kind {
		.module_decl {
			g.emit_attrs(id)
			g.writeln('module ${n.value}')
		}
		.import_decl {
			g.import_decl(id)
		}
		.fn_decl, .c_fn_decl, .spec_fn_decl {
			g.fn_decl(id)
		}
		.struct_decl {
			g.struct_decl(id)
		}
		.enum_decl {
			g.enum_decl(id)
		}
		.type_decl {
			g.type_decl(id)
		}
		.interface_decl {
			g.interface_decl(id)
		}
		.const_decl {
			g.const_decl(id)
		}
		.global_decl {
			g.global_decl(id)
		}
		.directive {
			g.directive_stmt(id)
		}
		.expr_stmt {
			// some parser artifacts (e.g. around dropped comments) leave an
			// expr_stmt with no renderable expression; emit nothing for those.
			before := g.out.len
			g.expr(g.a.child(n, 0))
			if g.out.len != before && !g.in_init && !g.on_newline {
				g.writeln('')
			}
		}
		.assign, .selector_assign, .index_assign, .decl_assign {
			g.assign_stmt(id)
		}
		.return_stmt {
			exprs := g.a.children_of(n)
			if exprs.len == 0 {
				g.writeln('return')
			} else {
				g.write('return ')
				for i, expr in exprs {
					g.expr(g.statement_expr_without_outer_parens(expr))
					if i < exprs.len - 1 {
						g.write(', ')
					}
				}
				if !g.on_newline {
					g.writeln('')
				}
			}
		}
		.block {
			g.block_stmt(id)
		}
		.for_stmt {
			g.for_stmt(id)
		}
		.for_in_stmt {
			g.for_in_stmt(id)
		}
		.break_stmt {
			g.flow_control('break', n.value)
		}
		.continue_stmt {
			g.flow_control('continue', n.value)
		}
		.goto_stmt {
			g.writeln('goto ${n.value}')
		}
		.label_stmt {
			g.writeln('${n.value}:')
		}
		.match_stmt {
			g.match_node(id)
			if !g.in_init {
				g.writeln('')
			}
		}
		.defer_stmt {
			g.defer_stmt(id)
		}
		.assert_stmt {
			g.assert_stmt(id)
		}
		.comptime_if {
			g.comptime_if(id)
			if !g.in_init {
				g.writeln('')
			}
		}
		.comptime_for {
			g.comptime_for(id)
			if !g.in_init {
				g.writeln('')
			}
		}
		.select_stmt {
			g.select_stmt(id)
			if !g.in_init {
				g.writeln('')
			}
		}
		.asm_stmt {
			if source := g.a.formatter_sources[int(id)] {
				g.writeln(source.trim_space())
			} else {
				g.writeln('asm {')
				g.writeln('}')
			}
		}
		.debugger_stmt {
			g.writeln('\$dbg;')
		}
		.if_expr {
			g.if_expr(id)
			if !g.in_init {
				g.writeln('')
			}
		}
		.empty {}
		else {
			g.expr(id)
			if !g.in_init {
				g.writeln('')
			}
		}
	}
	if n.kind == .asm_stmt && int(id) in g.a.formatter_sources {
		g.skip_comments_before(stmt_end + 1)
	} else if g.suppress_trailing_comments == 0 {
		g.emit_trailing_comments(stmt_end)
	}
	g.source_end = int_max(g.source_end, stmt_end)
}

fn (mut g Gen) expr(id flat.NodeId) {
	if int(id) < 0 {
		return
	}
	n := g.a.node(id)
	if g.is_debug {
		eprintln('expr ${n.kind} | pos: ${n.pos.offset}')
	}
	g.emit_comments_before(n.pos.offset)
	g.source_end = int_max(g.source_end, n.pos.offset)
	match n.kind {
		.empty {}
		.int_literal, .float_literal, .bool_literal {
			g.write(n.value)
		}
		.char_literal {
			if n.value.starts_with('c:') {
				g.write(g.string_literal_text(n))
			} else {
				g.write(g.rune_literal(n))
			}
		}
		.string_literal {
			if n.value == '__v_comptime_zero' && n.children_count == 1 {
				g.expr(g.a.child(n, 0))
				g.write('{}')
			} else {
				g.write(g.string_literal_text(n))
			}
		}
		.string_interp {
			g.string_interp(id)
		}
		.ident {
			ident_value := n.value_text()
			if n.typ_text() == '__v_formatter_raw' {
				source := g.a.formatter_sources[int(id)] or { ident_value }
				g.write(source.trim_space())
			} else {
				g.write(if g.in_array_init && ident_value == 'it' { 'index' } else { ident_value })
			}
		}
		.nil_literal {
			g.write('nil')
		}
		.none_expr {
			g.write('none')
		}
		.enum_val {
			g.write('.${n.value}')
		}
		.infix {
			g.infix_expr(id)
		}
		.prefix {
			g.prefix_expr(id)
		}
		.postfix {
			child := g.a.child(n, 0)
			cn := g.a.node(child)
			if n.op == .not && cn.kind == .array_literal
				&& ((n.typ != 0 && cn.typ == n.typ) || int(child) in g.a.formatter_sources) {
				g.expr(child)
			} else if n.op == .not {
				g.expr(child)
				g.write('!')
			} else {
				g.expr(child)
				g.write(op_str(n.op))
			}
		}
		.paren {
			g.paren_expr(id)
		}
		.call {
			g.call_expr(id)
		}
		.selector {
			receiver := g.a.child(n, 0)
			if g.should_rewrite_c_string_selector(n, receiver) {
				g.write('c')
				g.expr(receiver)
			} else {
				g.expr(receiver)
				receiver_end := g.rightmost_source_end(receiver)
				mut continuation_indent := false
				if receiver_end >= 0 && g.source_has_line_break_between(receiver_end, n.pos.end) {
					if !g.on_newline {
						g.writeln('')
					}
					g.indent++
					continuation_indent = true
				}
				if source := g.a.formatter_sources[int(id)] {
					// comptime method shorthand `recv.$method(args)`
					g.write('.${source}')
				} else if n.value == '$' {
					// comptime field access `recv.$(name_expr)`
					g.write('.\$(')
					g.expr(g.a.child(n, 1))
					g.write(')')
				} else {
					g.write('.${n.value}')
				}
				if continuation_indent {
					g.indent--
				}
			}
		}
		.index {
			g.index_expr(id)
		}
		.if_expr {
			g.if_expr(id)
		}
		.match_stmt {
			g.match_node(id)
		}
		.select_stmt {
			g.select_stmt(id)
		}
		.comptime_if {
			g.comptime_if_expr(id)
		}
		.struct_init {
			g.struct_init(id)
		}
		.assoc {
			g.assoc(id)
		}
		.array_literal {
			g.array_literal(id)
		}
		.array_init {
			if n.typ_text().len > 0 {
				g.write(g.type_text(n.typ_text()))
			} else if n.source_value_id() != 0 {
				g.write('[]${g.type_text(n.value_text())}')
			}
			g.write('{')
			g.init_fields(g.a.children_of(n))
			g.indent++
			g.advance_source_end_before_pending_comment(n.pos.end)
			g.emit_comments_before(n.pos.end)
			g.indent--
			g.write('}')
		}
		.map_init {
			g.map_init(id)
		}
		.field_init {
			if n.value.len > 0 {
				g.write('${n.value}: ')
			}
			g.expr(g.a.child(n, 0))
		}
		.fn_literal {
			g.fn_literal(id)
		}
		.lambda_expr {
			g.lambda(id)
		}
		.or_expr {
			g.or_expr(id)
		}
		.cast_expr {
			g.write(g.type_text(n.value_text()))
			g.write('(')
			g.expr(g.a.child(n, 0))
			g.write(')')
		}
		.as_expr {
			g.expr(g.a.child(n, 0))
			g.write(' as ${g.type_text(n.value_text())}')
		}
		.is_expr {
			if g.smartcast_operand_is_mut(g.a.child(n, 0)) {
				g.write('mut ')
			}
			g.expr(g.a.child(n, 0))
			g.write(' is ${g.type_text(n.value_text())}')
		}
		.in_expr {
			g.expr(g.a.child(n, 0))
			g.write(' in ')
			g.expr(g.a.child(n, 1))
		}
		.range {
			g.expr(g.a.child(n, 0))
			g.write(
				if n.value == '...' {
					'...'
				} else if g.in_index {
					'..'
				} else {
					' .. '
				},
			)
			if n.children_count > 1 {
				g.expr(g.a.child(n, 1))
			}
		}
		.spawn_expr {
			g.write(if n.value == 'go' { 'go ' } else { 'spawn ' })
			g.expr(g.a.child(n, 0))
		}
		.lock_expr {
			g.lock_expr(id)
		}
		.sizeof_expr {
			if source := g.a.formatter_sources[int(id)] {
				g.write(source.trim_space())
			} else if n.children_count > 0 {
				g.write('sizeof(')
				g.expr(g.a.child(n, 0))
				g.write(')')
			} else {
				g.write('sizeof(${g.type_text(n.value_text())})')
			}
		}
		.typeof_expr {
			if n.source_value_id() in g.a.synthesized_anon_struct_types {
				g.write(g.type_text(n.value_text()))
			} else if n.source_value_id() != 0 {
				g.write('typeof[${g.type_text(n.value_text())}]()')
			} else {
				g.write('typeof(')
				g.expr(g.a.child(n, 0))
				g.write(')')
			}
		}
		.dump_expr {
			g.write('dump(')
			g.expr(g.a.child(n, 0))
			g.write(')')
		}
		.offsetof_expr {
			g.write('__offsetof(${n.value_text()}, ${n.typ_text()})')
		}
		.block {
			g.block_expr(id)
		}
		.sql_expr {
			g.sql_expr(id)
		}
		.defer_result {
			if n.value.len > 0 {
				g.write('\$res(${n.value})')
			} else {
				g.write('\$res()')
			}
		}
		else {
			g.write('/* ${n.kind} */')
		}
	}
	if (n.kind == .sql_expr || n.typ_text() == '__v_formatter_raw') && int(id) in g.a.formatter_sources {
		g.skip_comments_before(n.pos.end + 1)
	} else if g.suppress_trailing_comments == 0 {
		g.emit_trailing_comments(n.pos.end)
	}
	g.source_end = int_max(g.source_end, n.pos.end)
}

// infix_expr prints a binary expression, keeping the line break the source had
// before a `&&`/`||` continuation instead of joining the operands into one long
// line.
fn (mut g Gen) infix_expr(id flat.NodeId) {
	n := g.a.node(id)
	lhs := g.a.child(n, 0)
	rhs := g.a.child(n, 1)
	g.expr(lhs)
	if g.infix_continues_on_next_line(lhs, rhs) {
		g.indent++
		if n.op in [.logical_and, .logical_or] {
			if !g.on_newline {
				g.writeln('')
			}
			g.write('${op_str(n.op)} ')
		} else {
			g.writeln(' ${op_str(n.op)}')
		}
		g.expr(rhs)
		g.indent--
		return
	}
	g.write(' ${op_str(n.op)} ')
	g.expr(rhs)
}

fn (g &Gen) infix_continues_on_next_line(lhs flat.NodeId, rhs flat.NodeId) bool {
	lhs_end := g.rightmost_source_end(lhs)
	rhs_start := g.leftmost_source_start(rhs)
	if lhs_end < 0 || rhs_start < lhs_end || g.has_comment_between(lhs_end, rhs_start) {
		return false
	}
	return g.source_has_line_break_between(lhs_end, rhs_start)
}

// leftmost_source_start returns the first source offset covered by `id`, walking
// down its leading operands. A few nodes are synthesized around their operand
// (`!in` wraps `in` in a `!`, for instance) and carry the position of a later
// token, so the node's own span alone is not enough.
fn (g &Gen) leftmost_source_start(id flat.NodeId) int {
	mut current := id
	mut start := -1
	for int(current) >= 0 {
		n := g.a.node(current)
		if n.pos.is_valid() && (start < 0 || n.pos.offset < start) {
			start = n.pos.offset
		}
		if n.children_count == 0 {
			break
		}
		current = g.a.child(n, 0)
	}
	return start
}

// rightmost_source_end returns the last source offset covered by `id`, walking
// down its trailing operands. See [leftmost_source_start] for why the node's own
// span is not enough.
fn (g &Gen) rightmost_source_end(id flat.NodeId) int {
	mut current := id
	mut end := -1
	for int(current) >= 0 {
		n := g.a.node(current)
		if n.pos.is_valid() && n.pos.end > end {
			end = n.pos.end
		}
		if n.children_count == 0 {
			break
		}
		current = g.a.child(n, int(n.children_count) - 1)
	}
	return end
}

fn (g &Gen) innermost_parenthesized_expr(id flat.NodeId) flat.NodeId {
	mut current := id
	for int(current) >= 0 {
		n := g.a.node(current)
		if n.kind != .paren || n.value.len > 0 || n.children_count == 0 {
			break
		}
		current = g.a.child(n, 0)
	}
	return current
}

fn (g &Gen) statement_expr_without_outer_parens(id flat.NodeId) flat.NodeId {
	n := g.a.node(id)
	if n.kind != .paren || n.value.len > 0 || g.has_comment_between(n.pos.offset, n.pos.end) {
		return id
	}
	return g.innermost_parenthesized_expr(id)
}

fn (mut g Gen) paren_expr(id flat.NodeId) {
	n := g.a.node(id)
	if n.value in ['_likely_', '_unlikely_'] {
		g.write('${n.value}(')
		g.expr(g.a.child(n, 0))
		g.write(')')
		return
	}
	inner := g.innermost_parenthesized_expr(id)
	has_comments := g.has_comment_between(n.pos.offset, n.pos.end)
	if has_comments {
		g.writeln('(')
		g.indent++
		g.expr(inner)
		g.advance_source_end_before_pending_comment(n.pos.end)
		g.emit_comments_before(n.pos.end)
		if !g.on_newline {
			g.writeln('')
		}
		g.indent--
		g.write(')')
		return
	}
	requires_parens := g.a.node(inner).kind != .ident
	if requires_parens {
		g.write('(')
	}
	g.expr(inner)
	if requires_parens {
		g.write(')')
	}
}

fn (g &Gen) rune_literal(n &flat.Node) string {
	if source := g.source_span(n.pos.offset, n.pos.end) {
		literal := source.trim_space()
		if literal.len >= 2 && literal[0] == `\`` && literal[literal.len - 1] == `\`` {
			return literal
		}
	}
	return '`${escape_string(n.value, `\``)}`'
}

fn (mut g Gen) array_literal(id flat.NodeId) {
	n := g.a.node(id)
	if prefix := g.a.formatter_sources[int(id)] {
		g.write(prefix.trim_space())
	}
	g.write('[')
	children := g.a.children_of(n)
	if children.len == 0 {
		if g.comments_inside(n.pos.offset, n.pos.end) {
			g.writeln('')
			g.indent++
			g.emit_comments_before(n.pos.end)
			g.indent--
		}
		g.write(']')
		return
	}
	g.array_depth++
	first := g.a.node(children[0])
	// An array whose source starts on the line below `[` keeps that layout even
	// when an earlier array at this nesting depth was written on one line.
	source_break := g.source_line(first.pos.offset) > g.source_line(n.pos.offset)
	if g.array_depth > g.array_breaks.len {
		// The width heuristic is decided once per nesting depth, so a row of
		// small nested arrays stays uniform instead of breaking at whichever
		// element happens to cross the limit.
		first_width := g.array_expr_width(children[0])
		g.array_breaks << source_break
			|| (first_width > 0 && g.output_line_len() + first_width > formatter_array_first_break)
	}
	line_break := source_break || (children.len > 1 && g.array_breaks[g.array_depth - 1])
	mut indented := false
	// If the source separates every pair of elements by a newline with no comma, the
	// closing element keeps that style too instead of gaining a lone trailing comma.
	mut source_omits_commas := children.len > 1
	// An element's trailing comment is held back until its separating comma has been written,
	// so that the source's `0, // 0` does not come out as `0 // 0` with the comma stranded on
	// the next line (which the following run then read as an element of its own).
	mut pending_comment_end := -1
	for i, child in children {
		if i == 0 {
			if line_break {
				g.writeln('')
				g.indent++
				indented = true
			}
		} else if line_break {
			previous := g.a.node(children[i - 1])
			current := g.a.node(child)
			if g.array_source_omits_comma_before_comment(previous.pos.end, current.pos.offset) {
				if !g.on_newline {
					g.writeln('')
				}
			} else {
				source_omits_commas = false
				g.end_array_element(pending_comment_end, true)
			}
			pending_comment_end = -1
		} else {
			width := g.array_expr_width(child)
			current_len := g.output_line_len()
			if current_len >= formatter_array_wrap_break
				|| (width > 0 && current_len + width > formatter_max_line_len) {
				g.end_array_element(pending_comment_end, true)
				pending_comment_end = -1
				if !indented {
					g.indent++
					indented = true
				}
			} else {
				ended := g.end_array_element(pending_comment_end, false)
				pending_comment_end = -1
				if ended {
					// the element's comment ended the line, so the rest has to be indented too
					if !indented {
						g.indent++
						indented = true
					}
				} else {
					g.write(', ')
				}
			}
		}
		cn := g.a.node(child)
		holds_comment := cn.pos.is_valid() && g.has_trailing_comment(cn.pos.end)
		if holds_comment {
			g.suppress_trailing_comments++
		}
		g.expr(child)
		if holds_comment {
			g.suppress_trailing_comments--
			pending_comment_end = cn.pos.end
		}
	}
	last := g.a.node(children.last())
	has_trailing_comments := g.has_comment_between(last.pos.end, n.pos.end)
	if line_break {
		break_line := !source_omits_commas
		g.end_array_element(pending_comment_end, break_line)
		if !break_line && !g.on_newline {
			g.writeln('')
		}
		if has_trailing_comments {
			g.advance_source_end_before_pending_comment(n.pos.end)
			g.emit_comments_before(n.pos.end)
		}
		g.indent--
	} else if has_trailing_comments {
		g.end_array_element(pending_comment_end, true)
		if !indented {
			g.indent++
		}
		g.advance_source_end_before_pending_comment(n.pos.end)
		g.emit_comments_before(n.pos.end)
		g.indent--
	} else {
		g.end_array_element(pending_comment_end, false)
		if indented {
			g.indent--
		}
	}
	g.write(']')
	g.array_depth--
	if g.array_depth == 0 {
		g.array_breaks.clear()
	}
}

fn (g &Gen) array_source_omits_comma_before_comment(start int, end int) bool {
	if start < 0 || end <= start || end > g.source.len {
		return false
	}
	mut limit := end
	for comment in g.comments {
		if comment.pos.offset >= start && comment.pos.offset < limit {
			limit = comment.pos.offset
			break
		}
	}
	gap := g.source[start..limit]
	return (gap.contains('\n') || gap.contains('\r')) && !gap.contains(',')
}

// end_array_element writes the comma that separates array elements, then the trailing comment
// that was held back while the element itself was written, and finally ends the line when the
// array is laid out one element per line.
fn (mut g Gen) end_array_element(pending_comment_end int, break_line bool) bool {
	if pending_comment_end >= 0 {
		if g.source_has_comma_before_trailing_comment(pending_comment_end) {
			g.write(',')
		}
		g.emit_trailing_comments(pending_comment_end)
		if !g.on_newline {
			g.writeln('')
		}
		return true
	}
	if break_line {
		g.writeln(',')
	}
	return break_line
}

fn (g &Gen) source_has_comma_before_trailing_comment(end int) bool {
	for comment in g.comments {
		if comment.pos.offset < end {
			continue
		}
		if comment.pos.offset > g.source.len
			|| g.source_line(comment.pos.offset) != g.source_line(end) {
			return false
		}
		return g.source[end..comment.pos.offset].contains(',')
	}
	return false
}

fn (g &Gen) array_expr_width(id flat.NodeId) int {
	n := g.a.node(id)
	if n.kind == .string_literal {
		return n.value_text().len
	}
	if source := g.source_span(n.pos.offset, n.pos.end) {
		trimmed := source.trim_space()
		if !trimmed.contains('\n') {
			return trimmed.len
		}
	}
	if n.kind in [.int_literal, .float_literal, .bool_literal, .char_literal, .string_literal,
		.ident, .enum_val] {
		return n.value_text().len
	}
	return 0
}

fn (g &Gen) output_line_len() int {
	mut line_len := 0
	for i := g.out.len - 1; i >= 0; i-- {
		ch := g.out.byte_at(i)
		if ch == `\n` {
			break
		}
		line_len += if ch == `\t` { 4 } else { 1 }
	}
	return line_len
}

fn (mut g Gen) prefix_expr(id flat.NodeId) {
	n := g.a.node(id)
	child := g.a.child(n, 0)
	cn := g.a.node(child)
	// `!is` / `!in` are parsed as a `.not` prefix wrapping the is/in expression.
	if n.op == .not && cn.kind == .is_expr {
		if g.smartcast_operand_is_mut(g.a.child(cn, 0)) {
			g.write('mut ')
		}
		g.expr(g.a.child(cn, 0))
		g.write(' !is ${cn.value_text()}')
		return
	}
	if n.op == .not && cn.kind == .in_expr {
		g.expr(g.a.child(cn, 0))
		g.write(' !in ')
		g.expr(g.a.child(cn, 1))
		return
	}
	if n.value == '...' {
		g.write('...')
		g.expr(child)
		return
	}
	if n.value == 'shared' {
		g.write('shared ')
		g.expr(child)
		return
	}
	g.write(op_str(n.op))
	g.expr(child)
}

fn (mut g Gen) call_expr(id flat.NodeId) {
	n := g.a.node(id)
	children := g.a.children_of(n)
	if children.len == 0 {
		return
	}
	if n.value.starts_with('__v_formatter_isreftype:') && children.len == 2 {
		form := n.value.all_after('__v_formatter_isreftype:')
		arg := g.a.node(children[1])
		if form == 'bracket' {
			g.write('isreftype[${g.type_text(arg.value_text())}]()')
			return
		}
		g.write('isreftype(')
		if form == 'type' {
			g.write(g.type_text(arg.value_text()))
		} else {
			g.expr(children[1])
		}
		g.write(')')
		return
	}
	if kind := g.json_migration_call_kind(children[0]) {
		g.json_migration_call(kind, children[0], children[1..])
		return
	}
	callee_continues := g.selector_starts_on_new_line(children[0])
	g.expr(children[0])
	if callee_continues {
		g.indent++
	}
	defer {
		if callee_continues {
			g.indent--
		}
	}
	args := children[1..]
	g.write('(')
	if !g.migrate_json2 && g.is_legacy_json_decode(children[0]) && args.len > 0 {
		first := g.a.node(args[0])
		// The type argument is not an expression: `[]Foo` parses as an empty array
		// literal, and `?Foo` as an empty node, which keeps only its source text.
		mut type_text := ''
		if first.kind == .array_init && first.children_count == 0 {
			type_text = first.typ_text()
		} else if first.kind == .empty && args.len > 1 {
			type_text = g.json_decode_type_arg_source(children[0], args[1]) or { '' }
		}
		if type_text.len > 0 {
			g.write(type_text)
			if args.len > 1 {
				g.write(', ')
				g.expr_list(args[1..], ', ')
			}
			g.write(')')
			return
		}
	}
	if g.call_args_expanded(id, args) {
		g.expanded_call_args(id, args)
		g.write(')')
		return
	}
	if g.call_args_hanging(args) {
		g.hanging_call_args(args)
		g.write(')')
		return
	}
	for i, aid in args {
		g.call_arg(aid)
		if i < args.len - 1 {
			g.write(', ')
		}
	}
	g.write(')')
}

fn (mut g Gen) regular_call_args(args []flat.NodeId) {
	mut continuation_indent := false
	for i, aid in args {
		if i > 0 {
			g.write(', ')
			width := g.node_source_width(aid)
			tail_width := if i < args.len - 1 { 2 } else { 1 }
			if !g.in_string_interp && width > 0
				&& g.output_line_len() + width + tail_width > formatter_max_line_len {
				if g.out.len > 0 && g.out.last_n(1) == ' ' {
					g.out.go_back(1)
				}
				g.writeln('')
				if !continuation_indent {
					g.indent++
					continuation_indent = true
				}
			}
		}
		g.call_arg(aid)
	}
	if continuation_indent {
		g.indent--
	}
}

fn (g &Gen) call_args_expanded(id flat.NodeId, args []flat.NodeId) bool {
	if args.len == 0 {
		return false
	}
	if g.a.formatter_expanded_calls[int(id)] {
		return true
	}
	source := g.a.formatter_sources[int(id)] or { return false }
	if source.len < 2 || source[0] != `(` || source[source.len - 1] != `)` {
		return false
	}
	mut has_named_args := false
	for arg in args {
		if g.a.node(arg).kind == .field_init {
			has_named_args = true
			break
		}
	}
	if !has_named_args {
		return false
	}
	layout := g.call_args_layout_source(id, source, args)
	// The opening parenthesis is already present in the output line and in source.
	projected_width := g.output_line_len() + layout.len - 1
	return layout.contains('\n') || projected_width > formatter_max_line_len
}

// call_args_layout_source is the source of a call's arguments with every multi-line
// argument cut down to its last line. A line break inside an argument, e.g. in
// `encode(Foo{\n\tx: 1\n}, pretty: true)` or a map literal written as a named
// argument's value, belongs to the argument itself and must not move the named
// arguments onto their own lines. Cutting named arguments down too keeps the
// formatter idempotent when formatting itself introduces the break, as it does
// for a map literal: the first pass expands the map, and the second pass must
// not then treat that break as a reason to expand the call.
fn (g &Gen) call_args_layout_source(id flat.NodeId, source string, args []flat.NodeId) string {
	args_end := g.a.formatter_node_ends[int(id)] or { return source }
	args_start := args_end - source.len
	mut b := strings.new_builder(source.len)
	mut cursor := 0
	for arg in args {
		start := g.leftmost_source_start(arg) - args_start
		end := g.rightmost_source_end(arg) - args_start
		if start < cursor || end <= start || end > source.len {
			continue
		}
		text := source[start..end]
		if !text.contains('\n') {
			continue
		}
		b.write_string(source[cursor..start])
		b.write_string(text.all_after_last('\n').trim_left(' \t'))
		cursor = end
	}
	b.write_string(source[cursor..])
	return b.str()
}

fn (g &Gen) call_args_hanging(args []flat.NodeId) bool {
	if g.in_string_interp || args.len < 2 {
		return false
	}
	for i := 1; i < args.len; i++ {
		previous_end := g.rightmost_source_end(args[i - 1])
		current_start := g.leftmost_source_start(args[i])
		if previous_end >= 0 && current_start >= previous_end
			&& g.source_has_line_break_between(previous_end, current_start) {
			return true
		}
	}
	return false
}

fn (mut g Gen) hanging_call_args(args []flat.NodeId) {
	mut hanging_indent := false
	mut mut_prefix_written := false
	for i, aid in args {
		a := g.a.node(aid)
		if a.is_mut && !mut_prefix_written {
			g.write('mut ')
		}
		mut_prefix_written = false
		g.expr(aid)
		if i >= args.len - 1 {
			continue
		}
		current_end := g.rightmost_source_end(aid)
		next_start := g.leftmost_source_start(args[i + 1])
		if current_end >= 0 && next_start >= current_end
			&& g.source_has_line_break_between(current_end, next_start) {
			gap := g.source_span(current_end, next_start) or { '' }
			next_is_mut := g.a.node(args[i + 1]).is_mut
			mut_before_break := next_is_mut && gap.contains('\n')
				&& gap.all_before_last('\n').contains('mut')
			if mut_before_break {
				g.writeln(', mut')
				mut_prefix_written = true
			} else {
				g.writeln(',')
			}
			if g.source_has_blank_line_between(current_end, next_start) {
				g.writeln('')
			}
			if !hanging_indent {
				g.indent++
				hanging_indent = true
			}
		} else {
			g.write(', ')
		}
	}
	if hanging_indent {
		g.indent--
	}
}

fn (g &Gen) selector_starts_on_new_line(id flat.NodeId) bool {
	n := g.a.node(id)
	if n.kind != .selector || n.children_count == 0 {
		return false
	}
	receiver_end := g.rightmost_source_end(g.a.child(n, 0))
	return receiver_end >= 0 && g.source_has_line_break_between(receiver_end, n.pos.end)
}

fn call_args_start_on_new_line(source string) bool {
	for i in 1 .. source.len {
		match source[i] {
			` `, `\t`, `\r` {
				continue
			}
			`\n` {
				return true
			}
			else {
				return false
			}
		}
	}
	return false
}

fn (mut g Gen) expanded_call_args(id flat.NodeId, args []flat.NodeId) {
	mut first_named := args.len
	for i, arg in args {
		if g.a.node(arg).kind == .field_init {
			first_named = i
			break
		}
	}
	if first_named == args.len {
		g.writeln('')
		g.indent++
		g.expanded_regular_call_args(args)
		g.emit_comments_before(g.a.formatter_node_ends[int(id)] or { g.a.node(id).pos.end })
		g.indent--
		return
	}
	source := g.a.formatter_sources[int(id)] or { '' }
	if first_named == 0 || call_args_start_on_new_line(source) {
		g.writeln('')
		g.indent++
		g.expanded_regular_call_args(args[..first_named])
	} else {
		g.regular_call_args(args[..first_named])
		g.writeln(',')
		g.indent++
	}
	g.named_init_fields(args[first_named..])
	g.emit_comments_before(g.a.formatter_node_ends[int(id)] or { g.a.node(id).pos.end })
	g.indent--
}

fn (mut g Gen) expanded_regular_call_args(args []flat.NodeId) {
	for i, arg in args {
		g.call_arg(arg)
		g.write(',')
		g.emit_trailing_comments(g.a.node(arg).pos.end)
		if g.on_newline {
			continue
		}
		if i == args.len - 1
			|| g.source_line(g.a.node(args[i + 1]).pos.offset) > g.source_line(
				g.a.node(arg).pos.end,
			) {
			g.writeln('')
		} else {
			g.write(' ')
		}
	}
}

fn (mut g Gen) call_arg(id flat.NodeId) {
	if g.a.node(id).is_mut {
		g.write('mut ')
	}
	g.expr(id)
}

// smartcast_operand_is_mut reports whether the operand of `if mut X is T` /
// `match mut X` was written with `mut`. The parser's prefix `mut` marks only the
// node parsed immediately after it, so for `mut a.b` / `mut a[0]` the flag lives on
// the leftmost `a`, not on the selector/index node the smartcast sees. Follow that
// chain so the `mut` is not dropped (it would silently make the smartcast immutable).
fn (g &Gen) smartcast_operand_is_mut(id flat.NodeId) bool {
	mut cur := g.a.node(id)
	for {
		if cur.is_mut {
			return true
		}
		if cur.kind !in [.selector, .index] || cur.children_count == 0 {
			return false
		}
		cur = g.a.child_node(cur, 0)
	}
	return false
}

fn (g &Gen) json_migration_call_kind(callee_id flat.NodeId) ?string {
	if !g.migrate_json2 {
		return none
	}
	callee := g.a.node(callee_id)
	if callee.kind == .selector && callee.children_count > 0 {
		receiver := g.a.child_node(callee, 0)
		if receiver.kind == .ident && receiver.value == 'json'
			&& callee.value in ['encode', 'decode', 'encode_pretty'] {
			return callee.value
		}
	}
	if g.selective_json && callee.kind == .ident
		&& callee.value in ['encode', 'decode', 'encode_pretty'] {
		return callee.value
	}
	return none
}

fn (g &Gen) is_legacy_json_decode(callee_id flat.NodeId) bool {
	return g.is_json_decode_callee(g.a.node(callee_id), g.selective_json)
}

fn (g &Gen) is_json_encode_callee(callee &flat.Node, selective bool) bool {
	if callee.kind == .selector && callee.children_count > 0
		&& callee.value in ['encode', 'encode_pretty'] {
		receiver := g.a.child_node(callee, 0)
		return receiver.kind == .ident && receiver.value == 'json'
	}
	return selective && callee.kind == .ident && callee.value in ['encode', 'encode_pretty']
}

fn (g &Gen) is_json_decode_callee(callee &flat.Node, selective bool) bool {
	if callee.kind == .selector && callee.children_count > 0 && callee.value == 'decode' {
		receiver := g.a.child_node(callee, 0)
		return receiver.kind == .ident && receiver.value == 'json'
	}
	return selective && callee.kind == .ident && callee.value == 'decode'
}

fn (mut g Gen) json_migration_call(kind string, callee flat.NodeId, args []flat.NodeId) {
	if kind == 'decode' && args.len >= 2 {
		g.write('${g.json_qualifier}.decode[')
		if source_type := g.json_decode_type_arg_source(callee, args[1]) {
			g.write(json_decode_type_text(source_type))
		} else {
			type_arg := g.a.node(args[0])
			if source_type := g.source_span(type_arg.pos.offset, type_arg.pos.end) {
				g.write(json_decode_type_text(source_type))
			} else {
				g.expr(args[0])
			}
		}
		g.write('](')
		g.expr_list(args[1..], ', ')
		g.write(')')
		return
	}
	options := if kind == 'encode_pretty' {
		['prettify', 'legacy_layout', 'escape_unicode', 'time_as_unix']
	} else {
		['escape_unicode', 'time_as_unix']
	}
	g.write('${g.json_qualifier}.encode(')
	open_len := g.output_line_len()
	args_start := g.out.len
	g.expr_list(args, ', ')
	inline := options.map('${it}: true').join(', ')
	// Named arguments that do not fit go one per line, as call_args_expanded does for any
	// call; otherwise formatting the migrated file again would change it. Like
	// call_args_layout_source, a multi-line argument counts only with its last line.
	written := g.out.after(args_start).all_after_last('\n').trim_left(' \t')
	sep := if args.len > 0 { 2 } else { 0 }
	if open_len + written.len + sep + inline.len + 1 > formatter_max_line_len {
		mut width := 0
		for option in options {
			if option.len > width {
				width = option.len
			}
		}
		g.writeln(if args.len > 0 { ',' } else { '' })
		g.indent++
		for option in options {
			g.writeln('${option}:${' '.repeat(width - option.len)} true')
		}
		g.indent--
		g.write(')')
		return
	}
	if args.len > 0 {
		g.write(', ')
	}
	g.write('${inline})')
}

// json_decode_type_arg_source returns the source of the type argument of
// `json.decode(T, s)`: the text between the callee and the second argument, without
// the surrounding `(` and `,`. The span of the type node itself does not always
// cover the type (anonymous structs, option types).
// json_decode_type_arg_is_option reports whether the type argument of the legacy
// `json.decode(T, s)` call is an option or result type, which json2 cannot take:
// V does not accept `?T` as a generic type argument.
fn (g &Gen) json_decode_type_arg_is_option(call &flat.Node) bool {
	type_arg := g.a.child_node(call, 1)
	type_text := g.json_decode_type_arg_text(call)
	return type_text.starts_with('?') || type_text.starts_with('!')
		|| type_arg.value_text().starts_with('?') || type_arg.value_text().starts_with('!')
}

// json_decode_type_arg_text is the source of the type argument of a legacy
// `json.decode(T, s)` call.
fn (g &Gen) json_decode_type_arg_text(call &flat.Node) string {
	type_arg := g.a.child_node(call, 1)
	return g.json_decode_type_arg_source(g.a.child(call, 0), g.a.child(call, 2)) or {
		g.source_span(type_arg.pos.offset, type_arg.pos.end) or { '' }.trim_space()
	}
}

// json_decode_type_text turns a legacy decode target into a type argument: the value
// form `map[string]int{}`, `[]Foo{}` or `Foo{}` names its type with an empty
// initializer, which is not part of the type.
fn json_decode_type_text(target string) string {
	text := target.trim_space()
	if text.ends_with('{}') && !text.starts_with('struct') {
		return text[..text.len - 2].trim_space()
	}
	return text
}

// json_decode_target_has_initializer reports a value target with a non-empty
// initializer (`[]int{len: 2}`), which names no type that can be spelled back.
fn json_decode_target_has_initializer(target string) bool {
	text := target.trim_space()
	return text.ends_with('}') && !text.ends_with('{}') && !text.starts_with('struct')
}

fn (g &Gen) json_decode_type_arg_source(callee flat.NodeId, second_arg flat.NodeId) ?string {
	between := g.source_span(g.a.node(callee).pos.end, g.a.node(second_arg).pos.offset)?.trim_space()
	if !between.starts_with('(') || !between.ends_with(',') {
		return none
	}
	type_text := between[1..between.len - 1].trim_space()
	if type_text.len == 0 {
		return none
	}
	return type_text
}

fn (mut g Gen) index_expr(id flat.NodeId) {
	n := g.a.node(id)
	children := g.a.children_of(n)
	if children.len == 0 {
		return
	}
	g.expr(children[0])
	gate := if n.op == .gated_index { '#' } else { '' }
	if n.value == 'range' {
		g.write('${gate}[')
		if children.len > 1 && int(children[1]) >= 0 {
			g.expr(children[1])
		}
		g.write('..')
		if children.len > 2 && int(children[2]) >= 0 {
			g.expr(children[2])
		}
		g.write(']')
		return
	}
	g.write('${gate}[')
	was_in_index := g.in_index
	g.in_index = true
	g.expr_list(children[1..], ', ')
	g.in_index = was_in_index
	g.write(']')
}

fn (mut g Gen) struct_init(id flat.NodeId) {
	n := g.a.node(id)
	if source := g.a.formatter_sources[int(id)] {
		g.write(source.trim_space())
		g.skip_comments_before(n.pos.end)
		g.source_end = int_max(g.source_end, n.pos.end)
		return
	}
	fields := g.a.children_of(n)
	g.write(g.type_text(n.value_text()))
	if fields.len == 0 {
		g.write('{')
		if g.comments_inside(n.pos.offset, n.pos.end) {
			g.writeln('')
			g.indent++
			g.emit_comments_before(n.pos.end)
			g.indent--
		}
		g.write('}')
		return
	}
	first := g.a.node(fields[0])
	if first.value.len > 0 {
		if g.source_line(n.pos.offset) == g.source_line(n.pos.end) {
			compact_chan := n.value_text().starts_with('chan ')
			g.write(if compact_chan { '{' } else { '{ ' })
			for i, fid in fields {
				f := g.a.node(fid)
				g.write('${f.value}: ')
				g.expr(g.a.child(f, 0))
				if i < fields.len - 1 {
					g.write(', ')
				}
			}
			g.write(if compact_chan { '}' } else { ' }' })
			return
		}
		// named fields, one per line
		g.writeln('{')
		in_init := g.in_init
		g.in_init = true
		g.indent++
		g.named_init_fields(fields)
		g.emit_comments_before(n.pos.end)
		g.indent--
		g.in_init = in_init
		g.write('}')
	} else {
		// positional
		g.write('{')
		for i, fid in fields {
			g.expr(g.a.child(g.a.node(fid), 0))
			if i < fields.len - 1 {
				g.write(', ')
			}
		}
		last := g.a.child_node(g.a.node(fields.last()), 0)
		if g.has_comment_between(last.pos.end, n.pos.end) {
			g.write(',')
			g.indent++
			g.advance_source_end_before_pending_comment(n.pos.end)
			g.emit_comments_before(n.pos.end)
			g.indent--
		}
		g.write('}')
	}
}

// init_field_alignments returns, per keyed initializer field, the column the value starts in
// and the column a trailing comment starts in. A field with no entry is written unpadded.
fn (mut g Gen) init_field_alignments(fields []flat.NodeId) (map[int]int, map[int]int) {
	mut value_align := FieldAlign{
		use_break_line: true
	}
	mut comment_align := FieldAlign{
		use_threshold: true
	}
	mut keyed := []flat.NodeId{}
	mut lines := map[int]int{}
	mut prev_end := -1
	for fid in fields {
		f := g.a.node(fid)
		if f.value.len == 0 || f.children_count == 0 {
			continue
		}
		v := g.a.child_node(f, 0)
		if !v.pos.is_valid() {
			continue
		}
		line := g.source_line(v.pos.offset)
		has_break := prev_end >= 0 && g.source_has_blank_line_between(prev_end, v.pos.offset)
		keyed << fid
		lines[int(fid)] = line
		value_align.add_info(f.value.len, line, has_break)
		if width := g.init_field_comment_width(fid) {
			comment_align.add_info(width, line, has_break)
		}
		prev_end = v.pos.end
	}
	mut values := map[int]int{}
	mut comments := map[int]int{}
	for fid in keyed {
		line := lines[int(fid)]
		values[int(fid)] = value_align.max_len(line)
		if _ := g.init_field_comment_width(fid) {
			comments[int(fid)] = comment_align.max_len(line)
		}
	}
	return values, comments
}

// init_field_comment_width returns the rendered width of an initializer field's value when
// that value is written on one line and is followed by a trailing comment.
fn (g &Gen) init_field_comment_width(fid flat.NodeId) ?int {
	f := g.a.node(fid)
	if f.children_count == 0 {
		return none
	}
	v := g.a.child_node(f, 0)
	if !v.pos.is_valid() || !g.has_trailing_comment(v.pos.end) {
		return none
	}
	width := g.array_expr_width(g.a.child(f, 0))
	if width <= 0 {
		return none
	}
	return width
}

// emit_blank_line_between_offsets keeps a blank line the source had between two constructs,
// given their source offsets. Used where the nodes themselves carry no usable span.
fn (mut g Gen) emit_blank_line_between_offsets(prev_end int, cur_start int) {
	if prev_end < 0 || cur_start < prev_end {
		return
	}
	mut limit := cur_start
	if g.comment_i < g.comments.len {
		// a comment in the gap keeps the blank lines that follow it, so only the part of the
		// gap before that comment decides the separator here
		comment_start := g.comments[g.comment_i].pos.offset
		if comment_start >= prev_end && comment_start < limit {
			limit = comment_start
		}
	}
	if !g.source_has_blank_line_between(prev_end, limit) {
		return
	}
	g.write_blank_line()
}

// named_init_fields writes a run of keyed initializer fields, one per line, keeping the blank
// lines the source used to separate them. Each such blank line also ends an alignment group.
fn (mut g Gen) named_init_fields(fields []flat.NodeId) {
	value_align, comment_align := g.init_field_alignments(fields)
	mut prev_end := -1
	for fid in fields {
		f := g.a.node(fid)
		if f.children_count > 0 {
			v := g.a.child_node(f, 0)
			if v.pos.is_valid() {
				g.emit_blank_line_between_offsets(prev_end, v.pos.offset)
				prev_end = v.pos.end
			}
		}
		g.named_init_field(fid, value_align[int(fid)] or { 0 }, comment_align[int(fid)] or { 0 })
	}
}

fn (mut g Gen) named_init_field(id flat.NodeId, value_width int, comment_width int) {
	f := g.a.node(id)
	value := g.a.child(f, 0)
	v := g.a.node(value)
	g.emit_comments_before(v.pos.offset)
	g.write('${f.value}: ')
	if value_width > f.value.len {
		g.write(' '.repeat(value_width - f.value.len))
	}
	if comment_width > 0 {
		// The value's own trailing-comment pass would print the comment before the padding
		// that lines it up, so hold it back until the column is reached. Only single line
		// values take this path, so no comment can be hidden inside the value.
		g.suppress_trailing_comments++
		g.expr(value)
		g.suppress_trailing_comments--
		width := g.array_expr_width(value)
		if width > 0 && comment_width >= width {
			calculated := comment_width - width + 1
			source_padding := g.source_spaces_before_trailing_comment(v.pos.end)
			g.write(' '.repeat(int_max(calculated, source_padding)))
		}
	} else {
		g.expr(value)
	}
	g.emit_trailing_comments(v.pos.end)
	if !g.on_newline {
		g.writeln('')
	}
	g.source_end = int_max(g.source_end, v.pos.end)
}

fn (g &Gen) source_spaces_before_trailing_comment(end int) int {
	for comment in g.comments {
		if comment.pos.offset < end {
			continue
		}
		if comment.pos.offset > g.source.len
			|| g.source_line(comment.pos.offset) != g.source_line(end) {
			return 0
		}
		mut i := comment.pos.offset
		for i > end && g.source[i - 1] in [` `, `\t`] {
			i--
		}
		return comment.pos.offset - i
	}
	return 0
}

fn (mut g Gen) assoc(id flat.NodeId) {
	n := g.a.node(id)
	children := g.a.children_of(n)
	if g.source_line(n.pos.offset) == g.source_line(n.pos.end)
		&& !g.comments_inside(n.pos.offset, n.pos.end) {
		g.write('${g.type_text(n.value_text())}{ ...')
		if children.len > 0 {
			g.expr(children[0])
		}
		for fid in children[1..] {
			f := g.a.node(fid)
			g.write(', ${f.value}: ')
			g.expr(g.a.child(f, 0))
		}
		g.write(' }')
		return
	}
	g.write(g.type_text(n.value_text()))
	g.writeln('{')
	g.indent++
	if children.len > 0 {
		g.emit_comments_before(g.a.node(children[0]).pos.offset)
	}
	g.write('...')
	if children.len > 0 {
		g.expr(children[0])
		g.emit_trailing_comments(g.a.node(children[0]).pos.end)
	}
	if !g.on_newline {
		g.writeln('')
	}
	g.named_init_fields(children[1..])
	g.advance_source_end_before_pending_comment(n.pos.end)
	g.emit_comments_before(n.pos.end)
	g.indent--
	g.write('}')
}

fn (mut g Gen) init_fields(ids []flat.NodeId) {
	for i, fid in ids {
		f := g.a.node(fid)
		if f.value.len > 0 {
			g.write('${f.value}: ')
		}
		was_in_array_init := g.in_array_init
		g.in_array_init = was_in_array_init || f.value == 'init'
		g.expr(g.a.child(f, 0))
		g.in_array_init = was_in_array_init
		if i < ids.len - 1 {
			g.write(', ')
		}
	}
}

fn (mut g Gen) map_init(id flat.NodeId) {
	n := g.a.node(id)
	if n.source_value_id() != 0 {
		g.write(g.type_text(n.value_text()))
	}
	children := g.a.children_of(n)
	if children.len == 0 {
		g.write('{')
		if g.source_line(n.pos.offset) < g.source_line(n.pos.end) {
			g.writeln('')
			g.indent++
			g.emit_comments_before(n.pos.end)
			g.indent--
		}
		g.write('}')
		return
	}
	g.writeln('{')
	g.indent++
	mut max_key_width := 0
	mut i := 0
	for i + 1 < children.len {
		key := g.a.node(children[i])
		width := if key.kind == .prefix && key.value == '...' {
			0
		} else {
			g.map_key_width(children[i])
		}
		if width > max_key_width {
			max_key_width = width
		}
		i += 2
	}
	i = 0
	for i + 1 < children.len {
		key := g.a.node(children[i])
		if key.kind == .prefix && key.value == '...' {
			g.expr(children[i])
			g.writeln('')
			i += 2
			continue
		}
		g.expr(children[i])
		g.write(': ')
		width := g.map_key_width(children[i])
		if width < max_key_width {
			g.write(' '.repeat(max_key_width - width))
		}
		g.expr(children[i + 1])
		if !g.on_newline {
			g.writeln('')
		}
		i += 2
	}
	g.emit_comments_before(n.pos.end)
	g.indent--
	g.write('}')
}

fn (g &Gen) map_key_width(id flat.NodeId) int {
	n := g.a.node(id)
	text := match n.kind {
		.string_literal {
			g.string_literal_text(n)
		}
		.char_literal {
			if n.value.starts_with('c:') {
				g.string_literal_text(n)
			} else {
				g.rune_literal(n)
			}
		}
		.enum_val {
			'.${n.value}'
		}
		.int_literal, .float_literal, .bool_literal, .ident {
			n.value_text()
		}
		else {
			if source := g.source_span(n.pos.offset, n.pos.end) {
				source.trim_space()
			} else {
				n.value_text()
			}
		}
	}
	return utf8_str_visible_length(text)
}

fn (mut g Gen) fn_literal(id flat.NodeId) {
	n := g.a.node(id)
	children := g.a.children_of(n)
	mut i := 0
	mut captures := []flat.NodeId{}
	for i < children.len && g.a.node(children[i]).kind == .ident {
		captures << children[i]
		i++
	}
	mut params := []flat.NodeId{}
	for i < children.len && g.a.node(children[i]).kind == .param {
		params << children[i]
		i++
	}
	body := children[i..]
	is_inline := g.fn_literal_is_inline(n)
	g.write('fn')
	gp := n.generic_params()
	if captures.len > 0 {
		g.write(' [')
		for capture_i, capture_id in captures {
			capture := g.a.node(capture_id)
			if capture.is_mut {
				g.write('mut ')
			}
			if capture.typ_text() in ['shared', 'atomic'] {
				g.write('${capture.typ_text()} ')
			}
			g.expr(capture_id)
			if capture_i < captures.len - 1 {
				g.write(', ')
			}
		}
		g.write(']')
	}
	// V spells a closure `fn [captures] [T](params)`: the capture list comes first, and the
	// generic list binds straight to the parameters with no space. Writing the generic list
	// first produced `fn[T] [captures] (params)`, which does not parse, and the run after that
	// read the captures as the generic list and dropped everything the two lists disagreed on.
	if gp.len > 0 {
		g.write(' [${gp.join(', ')}]')
	} else {
		g.write(' ')
	}
	g.params(id, params)
	if n.typ_text().len > 0 && n.typ_text() != 'void' {
		g.write(' ${g.type_text(n.typ_text())}')
	}
	if body.len == 0 && g.empty_braced_body_is_compact(n, n.pos.end)
		&& !g.has_comment_between(n.pos.offset, n.pos.end) {
		g.write(' {}')
		return
	}
	if is_inline && g.write_inline_body(' ', body, n.pos.end) {
		return
	}
	g.writeln(' {')
	g.stmt_list_ids(body)
	g.indent++
	g.emit_comments_before(n.pos.end)
	g.indent--
	g.write('}')
}

// fn_literal_is_inline reports whether an anonymous function written on one line, with a
// single-statement body, stays on that line.
fn (g &Gen) fn_literal_is_inline(n &flat.Node) bool {
	children := g.a.children_of(n)
	mut i := 0
	for i < children.len && g.a.node(children[i]).kind in [.ident, .param] {
		i++
	}
	return g.braced_body_is_inline(n.pos.offset, children[i..], n.pos.end)
}

fn (mut g Gen) lambda(id flat.NodeId) {
	n := g.a.node(id)
	children := g.a.children_of(n)
	if children.len == 0 {
		g.write('|| ')
		return
	}
	body := children.last()
	params := children[..children.len - 1]
	g.write('|')
	for i, pid in params {
		p := g.a.node(pid)
		if p.is_mut {
			g.write('mut ')
		}
		g.write(p.value)
		if i < params.len - 1 {
			g.write(', ')
		}
	}
	g.write('| ')
	g.expr(body)
}

fn (mut g Gen) or_expr(id flat.NodeId) {
	n := g.a.node(id)
	children := g.a.children_of(n)
	if children.len == 0 {
		return
	}
	if n.value == '!' {
		g.expr(children[0])
		g.write('!')
		return
	}
	if n.value == '?' {
		g.expr(children[0])
		g.write('?')
		return
	}
	g.expr(children[0])
	if children.len <= 1 {
		g.write(' or {}')
		return
	}
	blk := g.a.node(children[1])
	stmts := g.a.children_of(blk)
	if g.or_block_is_compact(blk) {
		g.write(' or {')
		if stmts.len > 0 {
			g.write(' ')
			g.compact_stmt(stmts[0])
			g.write(' ')
		}
		g.write('}')
		return
	}
	g.writeln(' or {')
	g.stmt_list_ids(stmts)
	g.indent++
	g.advance_source_end_before_pending_comment(blk.pos.end)
	g.emit_comments_before(blk.pos.end)
	g.indent--
	g.write('}')
}

// or_block_is_compact reports whether the block of an `or { ... }` stays on the line of its
// expression: it has at most one statement and the source wrote it on one line, without comments.
fn (g &Gen) or_block_is_compact(blk &flat.Node) bool {
	return blk.children_count <= 1 && g.source_block_is_compact(blk)
		&& !g.has_comment_between(blk.pos.offset, blk.pos.end)
}

fn (mut g Gen) compact_stmt(id flat.NodeId) {
	in_init := g.in_init
	g.in_init = true
	g.stmt(id)
	g.in_init = in_init
	if g.on_newline && g.out.len > 0 && g.out.last_n(1) == '\n' {
		g.out.go_back(1)
		g.on_newline = false
	}
}

fn (mut g Gen) block_expr(id flat.NodeId) {
	n := g.a.node(id)
	stmts := g.a.children_of(n)
	if n.value == 'comma_exprs' {
		// `a, b` in expression position is a comma group, not a `{}` block.
		g.comma_exprs(n)
		return
	}
	prefix := match n.value {
		'unsafe' { 'unsafe ' }
		'comptime' { '\$comptime ' }
		else { '' }
	}
	is_compact := if prefix.len > 0 {
		stmts.len <= 1 && g.source_block_is_compact(n)
			&& !g.has_comment_between(n.pos.offset, n.pos.end)
	} else {
		g.in_init || stmts.len <= 1
	}
	if is_compact {
		g.write('${prefix}{')
		has_padding := stmts.len > 0 || n.value != 'unsafe'
		if has_padding {
			g.write(' ')
		}
		in_init := g.in_init
		g.in_init = true
		for s in stmts {
			g.stmt(s)
		}
		g.in_init = in_init
		if has_padding {
			g.write(' ')
		}
		g.write('}')
	} else {
		g.writeln('${prefix}{')
		g.stmt_list_ids(stmts)
		g.indent++
		g.advance_source_end_before_pending_comment(n.pos.end)
		g.emit_comments_before(n.pos.end)
		g.indent--
		g.write('}')
	}
}

// comma_exprs prints the children of a synthetic `comma_exprs` block as the
// comma separated expression list they were parsed from.
fn (mut g Gen) comma_exprs(n &flat.Node) {
	mut first := true
	for stmt_id in g.a.children_of(n) {
		stmt := g.a.node(stmt_id)
		// A trailing comma (`dump(1,)`) leaves an empty entry behind; printing a separator for
		// it would end the statement with a stray `, `.
		if g.is_empty(stmt_id)
			|| (stmt.kind == .expr_stmt && stmt.children_count == 1
				&& g.is_empty(g.a.child(stmt, 0))) {
			continue
		}
		if !first {
			g.write(', ')
		}
		first = false
		if stmt.kind == .expr_stmt && stmt.children_count == 1 {
			g.expr(g.a.child(stmt, 0))
		} else {
			in_init := g.in_init
			g.in_init = true
			g.stmt(stmt_id)
			g.in_init = in_init
		}
	}
}

fn (g &Gen) source_block_is_compact(n &flat.Node) bool {
	if source := g.source_span(n.pos.offset, n.pos.end) {
		return !source.contains('\n') && !source.contains('\r')
	}
	return false
}

fn (mut g Gen) block_stmt(id flat.NodeId) {
	n := g.a.node(id)
	stmts := g.a.children_of(n)
	if n.value == 'for_c_style_multi' && stmts.len == 2 {
		// Compiler lowering scopes a multi-variable initializer through a synthetic
		// block; source formatting puts it back in the loop header.
		init := g.a.node(stmts[0])
		loop := g.a.node(stmts[1])
		if init.kind in [.assign, .decl_assign] && loop.kind == .for_stmt {
			g.for_stmt_with_init(stmts[1], stmts[0])
			return
		}
	}
	if n.value == 'comma_exprs' {
		// The parser groups `a, b` statements (e.g. the value of an `if`
		// expression branch) in a synthetic block; print the original commas.
		g.comma_exprs(n)
		if !g.in_init {
			g.writeln('')
		}
		return
	}
	prefix := if n.value == 'unsafe' { 'unsafe ' } else { '' }
	if n.value == 'unsafe' && stmts.len <= 1 && g.source_block_is_compact(n)
		&& !g.has_comment_between(n.pos.offset, n.pos.end) {
		g.write('${prefix}{')
		if stmts.len > 0 {
			g.write(' ')
			in_init := g.in_init
			g.in_init = true
			g.stmt(stmts[0])
			g.in_init = in_init
			g.write(' ')
		}
		// A compact block nested in another inline construct (`defer { unsafe { x } }`)
		// must not end the line: the enclosing construct still has its own `}` to write.
		if g.in_init {
			g.write('}')
		} else {
			g.writeln('}')
		}
		return
	}
	g.writeln('${prefix}{')
	g.stmt_list_ids(stmts)
	g.indent++
	g.advance_source_end_before_pending_comment(n.pos.end)
	g.emit_comments_before(n.pos.end)
	g.indent--
	g.writeln('}')
}

fn (mut g Gen) lock_expr(id flat.NodeId) {
	n := g.a.node(id)
	children := g.a.children_of(n)
	if children.len == 0 {
		g.write('lock {')
		g.write('}')
		return
	}
	body := children.last()
	objs := children[..children.len - 1]
	if n.value.starts_with('lock_modes:') {
		modes := n.value.all_after('lock_modes:')
		mut has_write := false
		mut has_read := false
		for i in 0 .. objs.len {
			if i < modes.len && modes[i] == `r` {
				has_read = true
			} else {
				has_write = true
			}
		}
		if has_write {
			g.write('lock ')
			mut wrote := false
			for i, obj in objs {
				if i < modes.len && modes[i] == `r` {
					continue
				}
				if wrote {
					g.write(', ')
				}
				g.expr(obj)
				wrote = true
			}
		}
		if has_read {
			if has_write {
				g.write('; ')
			}
			g.write('rlock ')
			mut wrote := false
			for i, obj in objs {
				if i >= modes.len || modes[i] != `r` {
					continue
				}
				if wrote {
					g.write(', ')
				}
				g.expr(obj)
				wrote = true
			}
		}
	} else {
		kw := if n.value.starts_with('rlock') { 'rlock' } else { 'lock' }
		g.write(kw)
		if objs.len > 0 {
			g.write(' ')
			g.expr_list(objs, ', ')
		}
	}
	g.writeln(' {')
	body_node := g.a.node(body)
	g.stmt_list_ids(g.a.children_of(body_node))
	g.indent++
	g.advance_source_end_before_pending_comment(body_node.pos.end)
	g.emit_comments_before(body_node.pos.end)
	g.indent--
	g.write('}')
}

fn (mut g Gen) sql_expr(id flat.NodeId) {
	n := g.a.node(id)
	if source := g.a.formatter_sources[int(id)] {
		g.write(source.trim_space())
		return
	}
	g.write('sql')
	if n.children_count > 0 {
		g.write(' ')
		g.expr(g.a.child(n, 0))
	}
	g.writeln(' {')
	g.write('}')
}

// interp_text_spans_lines reports whether the literal text of the interpolated
// string written as `source` contains a physical line break. Segment values are
// stored decoded, so this has to work on the source: a `\n` escape is not a
// physical break. Everything inside `${...}` is skipped too, since a break there
// only wraps the embedded expression.
fn interp_text_spans_lines(source string) bool {
	mut i := 0
	mut depth := 0
	for i < source.len {
		c := source[i]
		if c == `\\` {
			i += 2
			continue
		}
		if depth == 0 {
			if c == `\n` || c == `\r` {
				return true
			}
			if c == `$` && i + 1 < source.len && source[i + 1] == `{` {
				depth = 1
				i += 2
				continue
			}
			i++
			continue
		}
		// inside `${...}`: step over nested literals so that a brace of their
		// own does not throw off the depth count
		if c in [`'`, `"`, `\``] {
			i = interp_skip_nested_literal(source, i)
			continue
		}
		if c == `{` {
			depth++
		} else if c == `}` {
			depth--
		}
		i++
	}
	return false
}

// interp_skip_nested_literal returns the offset just past the string or rune
// literal opening at `start` inside an interpolated expression.
fn interp_skip_nested_literal(source string, start int) int {
	quote := source[start]
	mut i := start + 1
	for i < source.len {
		if source[i] == `\\` {
			i += 2
			continue
		}
		if source[i] == quote {
			return i + 1
		}
		i++
	}
	return source.len
}

fn (mut g Gen) string_interp(id flat.NodeId) {
	n := g.a.node(id)
	if source := g.source_span(n.pos.offset, n.pos.end) {
		// Physical newlines are part of a multiline literal's value and layout,
		// so keep such a literal exactly as written instead of re-escaping them
		// to `\n`. The comments of any embedded expression are copied along with
		// it, so they must not be emitted a second time later on.
		if interp_text_spans_lines(source) || interp_has_literal_dollar(source) {
			g.write(source)
			g.skip_comments_before(n.pos.end)
			return
		}
	}
	children := g.a.children_of(n)
	// prefer single quotes unless a literal segment contains `'` but no `"`
	mut has_single := false
	mut has_double := false
	for cid in children {
		c := g.a.node(cid)
		if c.kind == .string_literal {
			if c.value.contains("'") {
				has_single = true
			}
			if c.value.contains('"') {
				has_double = true
			}
		}
	}
	quote := if has_single && !has_double { `"` } else { `'` }
	quote_str := if quote == `"` { '"' } else { "'" }
	// Keep the source spelling of each literal part, as plain literals do.
	literal_spellings := g.interp_literal_spellings(n, children, quote)
	if n.typ_text().starts_with('js:') {
		g.write('js')
	}
	g.write(quote_str)
	for cid in children {
		c := g.a.node(cid)
		if c.kind == .string_literal {
			g.write(literal_spellings[int(cid)] or { escape_string(c.value, quote) })
		} else if c.kind == .directive && c.value == 'string_interp_format' {
			g.write('\${')
			was_in_string_interp := g.in_string_interp
			g.in_string_interp = true
			g.expr(g.a.child(c, 0))
			g.in_string_interp = was_in_string_interp
			g.write(':${c.typ_text()}')
			g.write('}')
		} else {
			g.write('\${')
			was_in_string_interp := g.in_string_interp
			g.in_string_interp = true
			g.expr(cid)
			g.in_string_interp = was_in_string_interp
			g.write('}')
		}
	}
	g.write(quote_str)
}

// interp_literal_spellings maps the literal parts of the interpolated string `n` to
// their source spelling under `quote`. Segment values are stored decoded, and
// re-escaping them would rewrite spellings like `\x41` or a bare `$` in `'$HOME'`.
// The map is empty when the source cannot be matched up with the parts.
fn (g &Gen) interp_literal_spellings(n &flat.Node, children []flat.NodeId, quote u8) map[int]string {
	mut spellings := map[int]string{}
	source := g.source_span(n.pos.offset, n.pos.end) or { return spellings }
	prefix_len := if n.typ_text().starts_with('js:') { 2 } else { 0 }
	parts := interp_literal_parts(source, prefix_len) or { return spellings }
	old_quote := source[prefix_len]
	mut ci := 0
	for pi, part in parts {
		if part.len > 0 {
			if ci >= children.len || g.a.node(children[ci]).kind != .string_literal {
				return map[int]string{}
			}
			spellings[int(children[ci])] = requote_literal_body(part, old_quote, quote)
			ci++
		}
		if pi < parts.len - 1 {
			if ci >= children.len || g.a.node(children[ci]).kind == .string_literal {
				return map[int]string{}
			}
			ci++
		}
	}
	if ci != children.len {
		return map[int]string{}
	}
	return spellings
}

// interp_literal_parts splits the source of an interpolated string literal into the
// source text of its literal parts: the one before, between and after each `${...}`.
fn interp_literal_parts(source string, prefix_len int) ?[]string {
	if source.len < prefix_len + 2 {
		return none
	}
	quote := source[prefix_len]
	if quote !in [`'`, `"`] || source[source.len - 1] != quote {
		return none
	}
	body_end := source.len - 1
	mut parts := []string{}
	mut part_start := prefix_len + 1
	mut i := part_start
	for i < body_end {
		c := source[i]
		if c == `\\` {
			i += 2
			continue
		}
		if c != `$` || i + 1 >= body_end || source[i + 1] != `{` {
			i++
			continue
		}
		parts << source[part_start..i]
		mut depth := 1
		i += 2
		for i < body_end && depth > 0 {
			ch := source[i]
			if ch in [`'`, `"`, `\``] {
				i = interp_skip_nested_literal(source, i)
				continue
			}
			// A brace in a comment of the embedded expression does not close it.
			if ch == `/` && i + 1 < body_end && source[i + 1] == `*` {
				i = interp_skip_block_comment(source, i)
				continue
			}
			if ch == `/` && i + 1 < body_end && source[i + 1] == `/` {
				for i < body_end && source[i] != `\n` {
					i++
				}
				continue
			}
			if ch == `{` {
				depth++
			} else if ch == `}` {
				depth--
			}
			i++
		}
		if depth != 0 {
			return none
		}
		part_start = i
	}
	if i != body_end {
		return none
	}
	parts << source[part_start..body_end]
	return parts
}

// interp_skip_block_comment returns the offset just past the block comment opening at
// `start`. Like the scanner, it nests comments, but `/*/` does not open another one.
fn interp_skip_block_comment(source string, start int) int {
	mut depth := 1
	mut i := start + 2
	for i + 1 < source.len {
		if source[i] == `/` && source[i + 1] == `*`
			&& (i + 2 >= source.len || source[i + 2] != `/`) {
			depth++
			i += 2
			continue
		}
		if source[i] == `*` && source[i + 1] == `/` {
			depth--
			i += 2
			if depth == 0 {
				return i
			}
			continue
		}
		i++
	}
	return source.len
}

fn interp_has_literal_dollar(source string) bool {
	for i := 0; i + 1 < source.len; i++ {
		if source[i] == `$` && source[i + 1] >= `0` && source[i + 1] <= `9` {
			return true
		}
	}
	return false
}

fn (mut g Gen) assign_stmt(id flat.NodeId) {
	n := g.a.node(id)
	children := g.a.children_of(n)
	if children.len == 0 {
		return
	}
	is_decl := n.kind == .decl_assign
	opstr := if is_decl {
		':='
	} else {
		g.a.formatter_assignment_ops[int(id)] or { op_str(n.op) }
	}
	modifier, count := parse_assign_meta(n.value)
	if modifier == 'atomic' {
		g.write('atomic ')
	} else if n.is_mut && modifier in ['static', 'volatile'] && !g.suppress_mut {
		g.write('mut ${modifier} ')
	} else if modifier.len > 0 {
		g.write('${modifier} ')
		if n.is_mut && !g.suppress_mut {
			g.write('mut ')
		}
	} else if n.is_mut && !g.suppress_mut {
		g.write('mut ')
	}
	if count <= 1 {
		if is_decl && !n.is_mut && g.a.node(children[0]).is_mut && !g.suppress_mut {
			g.write('mut ')
		}
		g.expr(children[0])
		g.assign_rhs(opstr, [children[0]], children[1..])
	} else {
		mut lhs := []flat.NodeId{}
		mut rhs := []flat.NodeId{}
		rhs_count := children.len - count
		mut child_index := 0
		for i in 0 .. count {
			if child_index >= children.len {
				break
			}
			lhs << children[child_index]
			child_index++
			if i < rhs_count && child_index < children.len {
				rhs << children[child_index]
				child_index++
			}
		}
		for i, lhs_id in lhs {
			if is_decl && g.a.node(lhs_id).is_mut && (!n.is_mut || i > 0) && !g.suppress_mut {
				g.write('mut ')
			}
			g.expr(lhs_id)
			if i < lhs.len - 1 {
				g.write(', ')
			}
		}
		g.assign_rhs(opstr, lhs, rhs)
	}
	if attr := g.a.formatter_sources[int(id)] {
		g.write(' ${attr.trim_space()}')
	}
	if !g.in_init && !g.on_newline {
		g.writeln('')
	}
}

// assign_rhs prints the assignment operator and the right hand side, keeping the
// right hand side on its own line when the source wrapped it there.
fn (mut g Gen) assign_rhs(opstr string, lhs []flat.NodeId, rhs []flat.NodeId) {
	if g.assign_rhs_on_next_line(lhs, rhs) {
		g.write(' ${opstr}')
		g.indent++
		g.writeln('')
		g.expr_list(rhs, ', ')
		g.indent--
		return
	}
	g.write(' ${opstr} ')
	g.expr_list(rhs, ', ')
}

fn (g &Gen) assign_rhs_on_next_line(lhs []flat.NodeId, rhs []flat.NodeId) bool {
	if g.in_init || lhs.len == 0 || rhs.len == 0 {
		return false
	}
	lhs_end := g.rightmost_source_end(lhs.last())
	rhs_start := g.leftmost_source_start(rhs[0])
	if lhs_end < 0 || rhs_start < lhs_end || g.has_comment_between(lhs_end, rhs_start) {
		return false
	}
	return g.source_has_line_break_between(lhs_end, rhs_start)
}

fn (mut g Gen) flow_control(kw string, label string) {
	if label.len > 0 {
		g.writeln('${kw} ${label}')
	} else {
		g.writeln(kw)
	}
}

fn (mut g Gen) for_stmt(id flat.NodeId) {
	g.for_stmt_with_init(id, flat.empty_node)
}

fn (mut g Gen) for_stmt_with_init(id flat.NodeId, init_override flat.NodeId) {
	n := g.a.node(id)
	children := g.a.children_of(n)
	init := if init_override != flat.empty_node {
		init_override
	} else if children.len > 0 {
		children[0]
	} else {
		flat.empty_node
	}
	cond := if children.len > 1 { children[1] } else { flat.empty_node }
	post := if children.len > 2 { children[2] } else { flat.empty_node }
	body := if children.len > 3 { children[3..] } else { []flat.NodeId{} }
	if body.len == 0 && g.is_empty(init) && g.is_empty(cond) && g.is_empty(post)
		&& g.empty_braced_body_is_compact(n, n.pos.end)
		&& !g.has_comment_between(n.pos.offset, n.pos.end) {
		g.write('for {}')
		if !g.in_init {
			g.writeln('')
		}
		return
	}
	is_inline := init_override == flat.empty_node
		&& g.braced_body_is_inline(n.pos.offset, body, n.pos.end)
	in_init := g.in_init
	g.in_init = true
	g.write('for')
	g.suppress_trailing_comments++
	if n.value == 'c_style' {
		g.write(' ')
		if !g.is_empty(init) {
			g.suppress_mut = true
			g.stmt(init)
			g.suppress_mut = false
		}
		g.write('; ')
		if !g.is_empty(cond) {
			g.expr(cond)
		}
		g.write('; ')
		if !g.is_empty(post) {
			g.for_post_clause(post)
		}
		if g.out.len == 0 || g.out.last_n(1) != ' ' {
			g.write(' ')
		}
	} else if !g.is_empty(cond) {
		g.write(' ')
		g.expr(cond)
		g.write(' ')
	} else {
		g.write(' ')
	}
	g.suppress_trailing_comments--
	g.in_init = in_init
	if is_inline && g.write_inline_body('', body, n.pos.end) {
		g.writeln('')
		return
	}
	g.write('{')
	header_end := if !g.is_empty(post) {
		g.rightmost_source_end(post)
	} else if !g.is_empty(cond) {
		g.rightmost_source_end(cond)
	} else if !g.is_empty(init) {
		g.rightmost_source_end(init)
	} else {
		n.pos.offset
	}
	body_start := if body.len > 0 { g.leftmost_source_start(body[0]) } else { n.pos.end }
	g.emit_header_trailing_comments(header_end, body_start)
	if !g.on_newline {
		g.writeln('')
	}
	g.stmt_list_ids(body)
	g.indent++
	g.advance_source_end_before_pending_comment(n.pos.end)
	g.emit_comments_before(n.pos.end)
	g.indent--
	g.writeln('}')
}

fn (mut g Gen) for_post_clause(id flat.NodeId) {
	n := g.a.node(id)
	if n.kind != .block {
		g.stmt(id)
		return
	}
	// Comma-separated post expressions are represented as a synthetic block.
	for i, stmt_id in g.a.children_of(n) {
		stmt := g.a.node(stmt_id)
		if stmt.kind == .expr_stmt && stmt.children_count > 0 {
			g.expr(g.a.child(stmt, 0))
		} else {
			g.stmt(stmt_id)
		}
		if i < int(n.children_count) - 1 {
			g.write(', ')
		}
	}
}

fn (mut g Gen) for_in_stmt(id flat.NodeId) {
	n := g.a.node(id)
	children := g.a.children_of(n)
	if children.len < 3 {
		g.writeln('for {')
		g.writeln('}')
		return
	}
	header := if n.value.len > 0 { n.value.int() } else { 3 }
	v0 := children[0]
	v1 := children[1]
	body_start := if header >= 4 && children.len >= 4 { 4 } else { 3 }
	body := unsafe { children[body_start..] }
	is_inline := g.braced_body_is_inline(n.pos.offset, body, n.pos.end)
	mut_val := n.op == .amp
	mutability := g.a.formatter_for_in_mut[int(id)] or { u8(0) }
	first_is_mut := if mutability > 0 {
		mutability & 1 != 0
	} else {
		g.is_empty(v1) && mut_val
	}
	second_is_mut := if mutability > 0 {
		mutability & 2 != 0
	} else {
		!g.is_empty(v1) && mut_val
	}
	g.write('for ')
	g.suppress_trailing_comments++
	if g.is_empty(v1) {
		if first_is_mut {
			g.write('mut ')
		}
		g.expr(v0)
	} else {
		if first_is_mut {
			g.write('mut ')
		}
		g.expr(v0)
		g.write(', ')
		if second_is_mut {
			g.write('mut ')
		}
		g.expr(v1)
	}
	g.write(' in ')
	g.expr(children[2])
	if body_start == 4 {
		range_op := g.a.formatter_sources[int(id)] or { '..' }
		g.write(' ${range_op} ')
		g.expr(children[3])
	}
	g.suppress_trailing_comments--
	if is_inline && g.write_inline_body(' ', body, n.pos.end) {
		g.writeln('')
		return
	}
	g.write(' {')
	header_end := g.rightmost_source_end(children[body_start - 1])
	body_source_start := if body.len > 0 { g.leftmost_source_start(body[0]) } else { n.pos.end }
	g.emit_header_trailing_comments(header_end, body_source_start)
	if !g.on_newline {
		g.writeln('')
	}
	g.stmt_list_ids(body)
	g.indent++
	g.advance_source_end_before_pending_comment(n.pos.end)
	g.emit_comments_before(n.pos.end)
	g.indent--
	g.writeln('}')
}

fn (mut g Gen) if_expr(id flat.NodeId) {
	g.if_expr_chain(id, false)
}

// if_expr_chain prints an `if` expression. `is_else_if` marks the `else if` part of a chain,
// which follows the layout of the expanded head: a compact head has no `else if`.
fn (mut g Gen) if_expr_chain(id flat.NodeId, is_else_if bool) {
	n := g.a.node(id)
	children := g.a.children_of(n)
	if children.len < 2 {
		return
	}
	if !is_else_if && g.if_expr_is_compact(n, children, g.output_line_len()) {
		// As in `write_inline_body`, the printed line decides: `if c {return x}` gains two
		// spaces, and a compact `if` that ends up over the limit is expanded on the next run.
		mark := g.output_mark()
		g.if_expr_layout(children, true)
		if g.printed_on_one_line(mark) {
			return
		}
		g.rollback_to(mark)
	}
	g.if_expr_layout(children, false)
}

// if_expr_layout prints an `if` expression with its branches either on the `if` line
// (`is_compact`) or expanded.
fn (mut g Gen) if_expr_layout(children []flat.NodeId, is_compact bool) {
	cond := children[0]
	cn := g.a.node(cond)
	g.write('if ')
	in_init := g.in_init
	g.in_init = true
	if cn.kind == .decl_assign {
		g.stmt(cond)
	} else {
		g.expr(cond)
	}
	then_blk := g.a.node(children[1])
	g.in_init = in_init
	cond_end := g.rightmost_source_end(cond)
	if cond_end >= 0 && g.source_has_line_break_between(cond_end, then_blk.pos.offset) {
		g.writeln('')
	} else {
		g.write(' ')
	}
	if is_compact {
		g.compact_expr_block(children[1])
	} else {
		g.writeln('{')
		g.source_end = int_max(g.source_end, then_blk.pos.offset)
		g.stmt_list_ids(g.a.children_of(then_blk))
		g.indent++
		g.emit_comments_before(then_blk.pos.end)
		g.indent--
		g.write('}')
	}
	if children.len > 2 {
		else_id := children[2]
		en := g.a.node(else_id)
		// A comment between `}` and `else` (`}\n// why\nelse if cond {`) must stay on its
		// own line: writing `} else ` first and letting the condition's leading-comment
		// emission break the line would leave `} else if ` with a trailing space.
		else_start := if en.kind == .if_expr && en.children_count > 0 {
			g.a.child_node(en, 0).pos.offset
		} else {
			en.pos.offset
		}
		if !is_compact && g.has_comment_between(then_blk.pos.end, else_start) {
			g.source_end = int_max(g.source_end, then_blk.pos.end)
			g.emit_comments_before(else_start)
			if !g.on_newline {
				g.writeln('')
			}
			g.write('else ')
		} else {
			g.write(' else ')
		}
		if en.kind == .if_expr {
			g.if_expr_chain(else_id, true)
		} else if is_compact {
			g.compact_expr_block(else_id)
		} else {
			g.writeln('{')
			g.source_end = int_max(g.source_end, en.pos.offset)
			g.stmt_list_ids(g.a.children_of(en))
			g.indent++
			g.emit_comments_before(en.pos.end)
			g.indent--
			g.write('}')
		}
	}
}

fn (g &Gen) if_expr_is_compact(n &flat.Node, children []flat.NodeId, start_line_len int) bool {
	if children.len !in [2, 3] || g.has_comment_between(n.pos.offset, n.pos.end) {
		return false
	}
	mut if_len := 0
	if source := g.source_span(n.pos.offset, n.pos.end) {
		if_len = source.trim_space().len
		if source.contains('\n') || source.contains('\r')
			|| start_line_len + if_len > formatter_max_line_len {
			return false
		}
	} else {
		return false
	}
	// `output_line_len` is 0 at the start of a statement; the indentation is written lazily.
	indent_len := if g.on_newline { g.indent * 4 } else { 0 }
	line_len := indent_len + start_line_len + if_len
	if !g.if_branch_is_compact(children[1], line_len) {
		return false
	}
	return children.len == 2
		|| (g.a.node(children[2]).kind == .block && g.if_branch_is_compact(children[2], line_len))
}

// if_branch_is_compact reports whether an `if` branch can stay on the `if` line: it holds
// expressions (the value of an `if` expression), or one `return`/assignment/jump statement,
// which a compact `match` branch already keeps inline.
fn (g &Gen) if_branch_is_compact(id flat.NodeId, line_len int) bool {
	if g.compact_block_expr_ids(id) != none {
		return true
	}
	n := g.a.node(id)
	if n.kind != .block || line_len > formatter_max_line_len {
		return false
	}
	stmt_id := g.compact_branch_stmt(g.a.children_of(n)) or { return false }
	return !g.node_forces_line_break(stmt_id)
}

// inline_body_stmt returns the statement of a braced body that can be printed on its header
// line: a single expression, `return`, assignment or jump statement.
fn (g &Gen) inline_body_stmt(body []flat.NodeId) ?flat.NodeId {
	if body.len != 1 {
		return none
	}
	mut stmt_id := body[0]
	mut stmt := g.a.node(stmt_id)
	if stmt.kind == .block && stmt.value.len == 0 && stmt.children_count == 1 {
		stmt_id = g.a.child(stmt, 0)
		stmt = g.a.node(stmt_id)
	}
	if stmt.kind != .if_expr && !(stmt.kind == .expr_stmt && stmt.children_count == 1) {
		stmt_id = g.compact_branch_stmt([stmt_id]) or { return none }
	}
	if g.node_forces_line_break(stmt_id) {
		return none
	}
	return stmt_id
}

// braced_body_is_inline reports whether the source wrote a loop or function, from its header
// at `start` to the closing `}` of `body` at `end`, on one line, and the body can stay there.
fn (g &Gen) braced_body_is_inline(start int, body []flat.NodeId, end int) bool {
	if g.has_comment_between(start, end) {
		return false
	}
	source := g.source_span(start, end) or { return false }
	// Some declarations (operator methods) do not span their body; never guess for those.
	if source.contains('\n') || source.contains('\r') || !source.trim_space().ends_with('}') {
		return false
	}
	line_len := if g.on_newline { g.indent * 4 } else { g.output_line_len() }
	if line_len + source.trim_space().len > formatter_max_line_len {
		return false
	}
	return g.inline_body_stmt(body) != none
}

// write_inline_body prints `sep` and a body accepted by `braced_body_is_inline` as `{ stmt }`,
// and reports whether that printed line fits in `formatter_max_line_len` columns. The source
// length is not enough: normalizing `{return x}` to `{ return x }` can push the line past the
// limit, and the next run would then expand it. A body that does not fit on one line is taken
// back out, so the caller prints it expanded.
fn (mut g Gen) write_inline_body(sep string, body []flat.NodeId, end int) bool {
	stmt_id := g.inline_body_stmt(body) or { return false }
	mark := g.output_mark()
	g.write(sep)
	g.write('{ ')
	g.compact_stmt(stmt_id)
	g.write(' }')
	if !g.printed_on_one_line(mark) {
		g.rollback_to(mark)
		return false
	}
	g.source_end = int_max(g.source_end, end)
	return true
}

// OutputMark is a point in the output that a one-line layout can be rolled back to, when the
// printed line turns out too long for it.
struct OutputMark {
	out_len    int
	on_newline bool
	source_end int
	comment_i  int
}

fn (g &Gen) output_mark() OutputMark {
	return OutputMark{
		out_len:    g.out.len
		on_newline: g.on_newline
		source_end: g.source_end
		comment_i:  g.comment_i
	}
}

// printed_on_one_line reports whether the output written since `mark` has no line break and
// ends a line of at most `formatter_max_line_len` columns.
fn (g &Gen) printed_on_one_line(mark OutputMark) bool {
	for i in mark.out_len .. g.out.len {
		if g.out.byte_at(i) == `\n` {
			return false
		}
	}
	return g.output_line_len() <= formatter_max_line_len
}

// rollback_to removes the output written since `mark`.
fn (mut g Gen) rollback_to(mark OutputMark) {
	g.out.go_back_to(mark.out_len)
	g.on_newline = mark.on_newline
	g.source_end = mark.source_end
	g.comment_i = mark.comment_i
}

// node_forces_line_break reports whether formatting `id` always breaks the line (a `match`,
// a non-empty map literal, a nested loop, ...), so a statement containing it cannot be kept
// inline even when its source is on one line.
fn (g &Gen) node_forces_line_break(id flat.NodeId) bool {
	if int(id) < 0 {
		return false
	}
	n := g.a.node(id)
	match n.kind {
		.match_stmt, .select_stmt, .comptime_if, .comptime_for, .for_stmt, .for_in_stmt,
		.asm_stmt, .sql_expr, .lock_expr, .defer_stmt, .label_stmt, .veb_template {
			return true
		}
		.map_init {
			if n.children_count > 0 {
				return true
			}
		}
		.if_expr {
			if !g.if_expr_is_compact(n, g.a.children_of(n), 0) {
				return true
			}
		}
		.fn_literal {
			if !g.fn_literal_is_inline(n) {
				return true
			}
		}
		.or_expr {
			// `x() or { a() b() }` is printed with one statement per line, see `or_expr`.
			if n.value !in ['!', '?'] && n.children_count > 1
				&& !g.or_block_is_compact(g.a.child_node(n, 1)) {
				return true
			}
		}
		else {}
	}
	for child in g.a.children_of(n) {
		if g.node_forces_line_break(child) {
			return true
		}
	}
	return false
}

fn (g &Gen) compact_block_expr_ids(id flat.NodeId) ?[]flat.NodeId {
	n := g.a.node(id)
	if n.kind != .block {
		return none
	}
	return g.compact_expr_ids(g.a.children_of(n))
}

fn (mut g Gen) compact_expr_block(id flat.NodeId) {
	n := g.a.node(id)
	expressions := g.compact_block_expr_ids(id) or {
		// A single `return`/assignment/jump statement, see `if_branch_is_compact`.
		if stmt_id := g.compact_branch_stmt(g.a.children_of(n)) {
			g.write('{ ')
			g.compact_stmt(stmt_id)
			g.write(' }')
			g.source_end = int_max(g.source_end, n.pos.end)
			return
		}
		[]flat.NodeId{}
	}
	g.write('{')
	if expressions.len > 0 {
		g.write(' ')
		in_init := g.in_init
		g.in_init = true
		g.expr_list(expressions, ', ')
		g.in_init = in_init
		g.write(' ')
	}
	g.write('}')
	g.source_end = int_max(g.source_end, n.pos.end)
}

fn (mut g Gen) match_node(id flat.NodeId) {
	n := g.a.node(id)
	children := g.a.children_of(n)
	if children.len == 0 {
		return
	}
	g.write('match ')
	if g.smartcast_operand_is_mut(children[0]) {
		g.write('mut ')
	}
	in_init := g.in_init
	g.in_init = true
	g.expr(children[0])
	g.in_init = in_init
	g.writeln(' {')
	g.indent++
	for bid in children[1..] {
		b := g.a.node(bid)
		g.emit_comments_before(b.pos.offset)
		g.source_end = int_max(g.source_end, b.pos.offset)
		bchildren := g.a.children_of(b)
		if b.value == 'else' {
			if g.match_branch_is_compact(b, bchildren) {
				g.write('else ')
				g.compact_match_branch(b, bchildren)
				g.emit_trailing_comments(b.pos.end)
				if !g.on_newline {
					g.writeln('')
				}
			} else {
				g.write('else')
				g.writeln(' {')
				g.stmt_list_ids(bchildren)
				g.indent++
				g.advance_source_end_before_pending_comment(b.pos.end)
				g.emit_comments_before(b.pos.end)
				g.indent--
				g.write('}')
				// A comment sitting after the branch's closing brace belongs to that branch.
				// Left for the next branch's leading-comment pass it would be re-emitted on its
				// own line, and the following run would then read it as a commented branch and
				// insert a blank line before it, so formatting twice differed from once.
				g.emit_trailing_comments(b.pos.end)
				if !g.on_newline {
					g.writeln('')
				}
			}
		} else {
			ncond := b.value.int()
			conds := if ncond <= bchildren.len { bchildren[..ncond] } else { bchildren }
			rest := if ncond <= bchildren.len { bchildren[ncond..] } else { []flat.NodeId{} }
			for i, c in conds {
				if i > 0 {
					width := g.array_expr_width(c)
					previous_end := g.rightmost_source_end(conds[i - 1])
					current_start := g.leftmost_source_start(c)
					source_break := previous_end >= 0 && current_start >= previous_end
						&& g.source_has_line_break_between(previous_end, current_start)
					if source_break
						|| (width > 0 && g.output_line_len() + width + 2 > formatter_max_line_len) {
						if g.out.len > 0 && g.out.last_n(1) == ' ' {
							g.out.go_back(1)
						}
						g.writeln('')
					}
				}
				g.match_cond(c)
				if i < conds.len - 1 {
					g.write(', ')
				}
			}
			if g.match_branch_is_compact(b, rest) {
				g.write(' ')
				g.compact_match_branch(b, rest)
				g.emit_trailing_comments(b.pos.end)
				if !g.on_newline {
					g.writeln('')
				}
			} else {
				g.writeln(' {')
				g.stmt_list_ids(rest)
				g.indent++
				g.advance_source_end_before_pending_comment(b.pos.end)
				g.emit_comments_before(b.pos.end)
				g.indent--
				g.write('}')
				// A comment sitting after the branch's closing brace belongs to that branch.
				// Left for the next branch's leading-comment pass it would be re-emitted on its
				// own line, and the following run would then read it as a commented branch and
				// insert a blank line before it, so formatting twice differed from once.
				g.emit_trailing_comments(b.pos.end)
				if !g.on_newline {
					g.writeln('')
				}
			}
		}
		// The branch's closing `}` is part of its span, but the statements inside only move
		// `source_end` up to the last one of them. Without advancing past the brace, a comment
		// on the following line looks like it is separated by a blank line and one is invented.
		g.source_end = int_max(g.source_end, b.pos.end)
	}
	g.indent--
	g.write('}')
}

fn (g &Gen) match_branch_is_compact(branch &flat.Node, body []flat.NodeId) bool {
	if g.has_comment_between(branch.pos.offset, branch.pos.end) {
		return false
	}
	if source := g.source_span(branch.pos.offset, branch.pos.end) {
		if source.contains('\n') || source.contains('\r')
			|| g.indent * 4 + source.trim_space().len > formatter_max_line_len {
			return false
		}
	} else {
		return false
	}
	return g.compact_expr_ids(body) != none || g.compact_branch_stmt(body) != none
}

// compact_branch_stmt returns the single statement of a match branch that can stay on the
// branch line. `compact_expr_ids` only accepts expression statements, but a branch whose body
// is one `return`/assignment/jump is just as short and the source usually writes it inline.
fn (g &Gen) compact_branch_stmt(body []flat.NodeId) ?flat.NodeId {
	if body.len != 1 {
		return none
	}
	mut id := body[0]
	mut stmt := g.a.node(id)
	if stmt.kind == .block && stmt.value.len == 0 && stmt.children_count == 1 {
		id = g.a.child(stmt, 0)
		stmt = g.a.node(id)
	}
	if stmt.kind in [.return_stmt, .assign, .decl_assign, .selector_assign, .index_assign, .break_stmt,
		.continue_stmt, .goto_stmt] {
		return id
	}
	return none
}

fn (g &Gen) compact_expr_ids(ids []flat.NodeId) ?[]flat.NodeId {
	if ids.len == 0 {
		return []flat.NodeId{}
	}
	if ids.len != 1 {
		return none
	}
	stmt := g.a.node(ids[0])
	if stmt.kind == .expr_stmt && stmt.children_count == 1 {
		return [g.a.child(stmt, 0)]
	}
	if stmt.kind != .block {
		return none
	}
	if stmt.value.len > 0 {
		return [ids[0]]
	}
	mut expressions := []flat.NodeId{}
	for stmt_id in g.a.children_of(stmt) {
		child := g.a.node(stmt_id)
		if child.kind != .expr_stmt || child.children_count != 1 {
			return none
		}
		expressions << g.a.child(child, 0)
	}
	return expressions
}

fn (mut g Gen) compact_match_branch(branch &flat.Node, body []flat.NodeId) {
	if expressions := g.compact_expr_ids(body) {
		g.write('{')
		if expressions.len > 0 {
			g.write(' ')
			in_init := g.in_init
			g.in_init = true
			g.expr_list(expressions, ', ')
			g.in_init = in_init
			g.write(' ')
		}
		g.write('}')
		g.source_end = int_max(g.source_end, branch.pos.end)
		return
	}
	if stmt_id := g.compact_branch_stmt(body) {
		g.write('{ ')
		g.compact_stmt(stmt_id)
		g.write(' }')
		g.source_end = int_max(g.source_end, branch.pos.end)
		return
	}
	g.write('{}')
	g.source_end = int_max(g.source_end, branch.pos.end)
}

fn (mut g Gen) defer_stmt(id flat.NodeId) {
	n := g.a.node(id)
	prefix := if n.value == 'function' { 'defer(fn) {' } else { 'defer {' }
	mut stmts := []flat.NodeId{}
	if n.children_count > 0 {
		stmts = g.a.children_of(g.a.child_node(n, 0))
	}
	is_compact := stmts.len <= 1 && g.source_block_is_compact(n)
		&& !g.has_comment_between(n.pos.offset, n.pos.end)
	if is_compact {
		g.write(prefix)
		if stmts.len > 0 {
			g.write(' ')
			in_init := g.in_init
			g.in_init = true
			g.stmt(stmts[0])
			g.in_init = in_init
			g.write(' ')
		}
		if g.in_init {
			g.write('}')
		} else {
			g.writeln('}')
		}
		return
	}
	g.writeln(prefix)
	g.stmt_list_ids(stmts)
	g.indent++
	g.advance_source_end_before_pending_comment(n.pos.end)
	g.emit_comments_before(n.pos.end)
	g.indent--
	g.writeln('}')
}

fn (mut g Gen) assert_stmt(id flat.NodeId) {
	n := g.a.node(id)
	children := g.a.children_of(n)
	if children.len == 0 {
		return
	}
	g.write('assert ')
	in_init := g.in_init
	g.in_init = true
	g.expr(g.statement_expr_without_outer_parens(children[0]))
	g.in_init = in_init
	if children.len > 1 {
		g.write(', ')
		g.expr(children[1])
	}
	// The condition can carry the statement's trailing comment, which ends the line itself.
	// Terminating again would leave a stray separator after every commented `assert`.
	if !g.in_init && !g.on_newline {
		g.writeln('')
	}
}

fn (mut g Gen) comptime_if(id flat.NodeId) {
	n := g.a.node(id)
	children := g.a.children_of(n)
	g.write('\$if ${n.value.trim_space()} {')
	g.writeln('')
	if children.len > 0 {
		then_blk := g.a.node(children[0])
		g.stmt_list_ids(g.a.children_of(then_blk))
		g.indent++
		g.advance_source_end_before_pending_comment(then_blk.pos.end)
		g.emit_comments_before(then_blk.pos.end)
		g.indent--
		// The branch's closing `}` is part of its span, but the statements inside only move
		// `source_end` up to the last one of them. Without advancing past the brace, the first
		// comment of the `$else` branch looks like it follows a blank line and one is invented.
		g.source_end = int_max(g.source_end, then_blk.pos.end)
	}
	g.write('}')
	if children.len > 1 {
		el := g.a.node(children[1])
		if el.kind == .comptime_if {
			g.write(' \$else ')
			g.comptime_if(children[1])
		} else {
			g.writeln(' \$else {')
			g.stmt_list_ids(g.a.children_of(el))
			g.indent++
			g.advance_source_end_before_pending_comment(el.pos.end)
			g.emit_comments_before(el.pos.end)
			g.indent--
			g.write('}')
		}
	}
}

fn (mut g Gen) comptime_if_expr(id flat.NodeId) {
	n := g.a.node(id)
	children := g.a.children_of(n)
	g.write('\$if ${n.value.trim_space()} ')
	if children.len == 0 {
		g.write('{}')
		return
	}
	g.comptime_if_expr_branch(children[0])
	if children.len > 1 {
		el := g.a.node(children[1])
		g.write(' \$else ')
		if el.kind == .comptime_if {
			g.comptime_if_expr(children[1])
		} else {
			g.comptime_if_expr_branch(children[1])
		}
	}
}

fn (mut g Gen) comptime_if_expr_branch(id flat.NodeId) {
	n := g.a.node(id)
	if n.kind == .block {
		if g.source_block_is_compact(n) && n.children_count <= 1 {
			g.write('{')
			if n.children_count == 1 {
				g.write(' ')
				in_init := g.in_init
				g.in_init = true
				g.stmt(g.a.child(n, 0))
				g.in_init = in_init
				g.write(' ')
			}
			g.write('}')
			return
		}
		g.writeln('{')
		g.stmt_list_ids(g.a.children_of(n))
		g.indent++
		g.advance_source_end_before_pending_comment(n.pos.end)
		g.emit_comments_before(n.pos.end)
		g.indent--
		g.write('}')
		return
	}
	g.write('{ ')
	g.expr(id)
	g.write(' }')
}

fn (mut g Gen) comptime_for(id flat.NodeId) {
	n := g.a.node(id)
	parts := n.value.split('|')
	loopvar := if parts.len > 0 { parts[0] } else { 'x' }
	kind := if parts.len > 1 { parts[1] } else { 'fields' }
	g.write('\$for ${loopvar} in ')
	if kind == 'strings' && n.children_count == 2 {
		g.expr(g.a.child(n, 1))
	} else {
		g.write('${g.type_text(n.typ_text())}.${kind}')
	}
	g.write(' {')
	g.writeln('')
	if n.children_count > 0 {
		blk := g.a.child_node(n, 0)
		g.stmt_list_ids(g.a.children_of(blk))
		g.indent++
		g.advance_source_end_before_pending_comment(blk.pos.end)
		g.emit_comments_before(blk.pos.end)
		g.indent--
	}
	g.write('}')
}

fn (g &Gen) should_rewrite_c_string_selector(n &flat.Node, receiver flat.NodeId) bool {
	if formatter_backend_is_js(g.backend) || n.value != 'str'
		|| g.a.node(receiver).kind != .string_literal {
		return false
	}
	file := g.a.source_files[g.file_id] or { return false }
	return !file.name.ends_with('.js.v')
		&& !file.name.ends_with(os.join_path('v', 'gen', 'js', 'tests', 'js.v'))
}

fn formatter_backend_is_js(backend string) bool {
	return backend in ['js', 'js_node', 'js_browser', 'js_freestanding']
}

fn (mut g Gen) select_stmt(id flat.NodeId) {
	n := g.a.node(id)
	g.writeln('select {')
	g.indent++
	for bid in g.a.children_of(n) {
		b := g.a.node(bid)
		g.emit_comments_before(b.pos.offset)
		g.source_end = int_max(g.source_end, b.pos.offset)
		bchildren := g.a.children_of(b)
		if b.value == 'else' {
			g.write('else')
			g.writeln(' {')
			g.stmt_list_ids(bchildren)
			g.indent++
			g.emit_comments_before(b.pos.end)
			g.indent--
			g.writeln('}')
			g.source_end = int_max(g.source_end, b.pos.end)
			continue
		}
		ncond := select_branch_cond_count(b.value)
		conds := if ncond <= bchildren.len { bchildren[..ncond] } else { bchildren }
		rest := if ncond <= bchildren.len { bchildren[ncond..] } else { []flat.NodeId{} }
		g.select_branch_header(b.value, conds)
		g.writeln(' {')
		g.stmt_list_ids(rest)
		g.indent++
		g.emit_comments_before(b.pos.end)
		g.indent--
		g.writeln('}')
		g.source_end = int_max(g.source_end, b.pos.end)
	}
	g.emit_comments_before(n.pos.end)
	g.indent--
	g.write('}')
}

// match_cond renders a match branch condition. A type pattern such as `[]T` or
// `map[K]V` is parsed as an empty composite-literal node; emit it as a bare type
// (without the `{}`) so it is not mistaken for the branch body.
fn (mut g Gen) match_cond(id flat.NodeId) {
	n := g.a.node(id)
	if n.kind == .array_init && n.children_count == 0 && n.typ_text().len > 0 {
		g.write(g.type_text(n.typ_text()))
		return
	}
	if n.kind == .map_init && n.children_count == 0 && n.source_value_id() != 0 {
		g.write(g.type_text(n.value_text()))
		return
	}
	g.expr(id)
}

// select_branch_header renders a select branch's guard: a receive binding
// (`x := <-ch` / `x = <-ch`) or a plain send/expression condition.
fn (mut g Gen) select_branch_header(value string, conds []flat.NodeId) {
	if conds.len == 2
		&& (value == 'recv' || value == 'recv_assign' || value.starts_with('recv_compound:')) {
		g.expr(conds[0])
		if value == 'recv' {
			g.write(' := ')
		} else if value == 'recv_assign' {
			g.write(' = ')
		} else {
			// `recv_compound:<op>` preserves a compound receive such as `x += <-ch`.
			g.write(' ${value.all_after('recv_compound:')} ')
		}
		g.expr(conds[1])
		return
	}
	g.expr_list(conds, ' ')
}

// Declarations ---------------------------------------------------------------

fn (mut g Gen) import_decl(id flat.NodeId) {
	n := g.a.node(id)
	if g.migrate_json2 && int(id) == g.json_import_id {
		g.writeln('import json2')
		return
	}
	g.write('import ${n.value}')
	last_seg := n.value.all_after_last('.')
	if n.typ_text().len > 0 && n.typ_text() != last_seg {
		g.write(' as ${n.typ_text()}')
	}
	symbols := g.a.children_of(n)
	if symbols.len > 0 {
		first := g.a.node(symbols[0])
		is_expanded := first.pos.is_valid()
			&& g.source_line(first.pos.offset) > g.source_line(n.pos.offset)
		if is_expanded {
			g.writeln(' {')
			g.indent++
			for symbol in symbols {
				s := g.a.node(symbol)
				g.emit_comments_before(s.pos.offset)
				g.write(s.value)
				g.write(',')
				g.emit_trailing_comments(s.pos.end)
				if !g.on_newline {
					g.writeln('')
				}
				g.source_end = int_max(g.source_end, s.pos.end)
			}
			g.advance_source_end_before_pending_comment(n.pos.end)
			g.emit_comments_before(n.pos.end)
			g.indent--
			g.write('}')
		} else {
			g.write(' { ')
			g.expr_list(symbols, ', ')
			g.write(' }')
		}
	}
	g.writeln('')
}

// write_generic_params writes the generic params of a declaration, each with
// the constraint it names, as in `[K, V Named]`.
fn (mut g Gen) write_generic_params(n flat.Node) {
	gp := n.generic_params()
	if gp.len == 0 {
		return
	}
	constraints := n.generic_constraints()
	mut items := []string{cap: gp.len}
	for i, param in gp {
		constraint := if i < constraints.len { constraints[i] } else { '' }
		items << if constraint.len > 0 { '${param} ${constraint}' } else { param }
	}
	g.write('[${items.join(', ')}]')
}

// write_fn_contract_message emits the optional `: 'message'` diagnostic suffix
// of a requires/ensures clause when formatting source contracts.
fn (mut g Gen) write_fn_contract_message(clause &flat.Node) {
	if clause.children_count == 2 {
		g.write(' : ')
		g.expr(g.a.child(clause, 1))
	}
}

fn (mut g Gen) fn_decl(id flat.NodeId) {
	n := g.a.node(id)
	was_in_c_function := g.in_c_function
	g.in_c_function = n.kind == .c_fn_decl && !n.value.starts_with('JS:')
		&& !n.value.starts_with('V:')
	defer {
		g.in_c_function = was_in_c_function
	}
	children := g.a.children_of(n)
	mut i := 0
	mut params := []flat.NodeId{}
	for i < children.len && g.a.node(children[i]).kind == .param {
		params << children[i]
		i++
	}
	mut contracts := []flat.NodeId{}
	mut named_returns := []flat.NodeId{}
	for i < children.len && g.a.node(children[i]).kind == .fn_contract {
		clause := g.a.node(children[i])
		if clause.value == 'returns' {
			named_returns = g.a.children_of(clause)
		} else {
			contracts << children[i]
		}
		i++
	}
	body := children[i..]
	// A declaration's position starts at its name, after `pub fn (receiver) `.
	is_inline := contracts.len == 0 && n.kind == .fn_decl && g.braced_body_is_inline(g.source_line_start(n.pos.offset),
		body, g.a.formatter_node_ends[int(id)] or { n.pos.end })
	is_comptime := n.kind == .fn_decl && g.decl_has_bare_attr(id, 'comptime')
	g.emit_attrs_except(id, if is_comptime { 'comptime' } else { '' })
	if n.op == .arrow {
		g.write('pub ')
	}
	if is_comptime {
		g.write('comptime ')
	}
	mut recv := flat.empty_node
	if params.len > 0 && g.a.node(params[0]).op == .dot {
		recv = params[0]
		params = unsafe { params[1..] }
	}
	g.write(if n.kind == .spec_fn_decl { 'spec fn ' } else { 'fn ' })
	name := n.value
	if int(recv) >= 0 {
		rn := g.a.node(recv)
		mut receiver_type := g.type_text(g.receiver_type(rn))
		g.write('(')
		if rn.is_mut {
			g.write('mut ')
		}
		if receiver_type.starts_with('shared ') {
			g.write('shared ')
			receiver_type = receiver_type[7..]
		}
		g.write(rn.value)
		g.write(' ')
		g.write(receiver_type)
		g.write(') ')
		method_name := g.a.formatter_sources[int(id)] or {
			if name.starts_with('C:') || name.starts_with('JS:') {
				name.replace(':', '.')
			} else {
				name.all_after_last('.')
			}
		}
		g.write(method_name)
		if method_name in ['+', '-', '*', '/', '%', '**', '==', '!=', '<', '<=', '>', '>=', '|',
			'^', '[]', '[]='] {
			g.write(' ')
		}
	} else if n.kind == .c_fn_decl || name.starts_with('C:') || name.starts_with('JS:') {
		if name.starts_with('JS:') {
			g.write('JS.${name[3..]}')
		} else if name.starts_with('C:') {
			g.write('C.${name[2..]}')
		} else if name.starts_with('V:') {
			// A body-less `fn Type.method(...)` declaration keeps the internal static-method
			// mangling in its name; print the source spelling instead of the marker.
			plain := name[2..]
			if receiver, method := flat.decode_static_type_method_name(plain) {
				g.write('${receiver}.${method}')
			} else {
				g.write(plain)
			}
		} else {
			g.write('C.${name}')
		}
	} else if n.is_static_type_method() {
		if receiver, method := flat.decode_static_type_method_name(name) {
			g.write('${receiver}.${method}')
		} else {
			g.write(name)
		}
	} else {
		g.write(name)
	}
	g.write_generic_params(n)
	g.params(id, params)
	if named_returns.len > 0 {
		g.write(' (')
		for j, rid in named_returns {
			if j > 0 {
				g.write(', ')
			}
			binding := g.a.node(rid)
			g.write('${binding.value} ${g.type_text(binding.typ_text())}')
		}
		g.write(')')
	} else if n.typ_text().len > 0 && n.typ_text() != 'void' {
		g.write(' ${g.type_text(n.typ_text())}')
	}
	if n.kind == .c_fn_decl {
		g.writeln('')
		return
	}
	if contracts.len > 0 {
		g.writeln('')
		base_indent := g.indent
		mut mode := ''
		for cid in contracts {
			clause := g.a.node(cid)
			if clause.value != mode {
				g.indent = base_indent + 1
				g.emit_comments_before(clause.pos.offset)
				g.writeln(clause.value)
				mode = clause.value
			}
			g.indent = base_indent + 2
			g.emit_comments_before(clause.pos.offset)
			g.expr(g.a.child(clause, 0))
			g.write_fn_contract_message(clause)
			g.writeln('')
		}
		g.indent = base_indent
	}
	formatter_end := g.a.formatter_node_ends[int(id)] or { n.pos.end }
	if contracts.len == 0 && body.len == 0 && g.empty_braced_body_is_compact(n, formatter_end)
		&& !g.has_comment_between(n.pos.offset, formatter_end) {
		g.writeln(' {}')
		return
	}
	if is_inline && g.write_inline_body(' ', body, formatter_end) {
		g.writeln('')
		return
	}
	g.writeln(if contracts.len > 0 { '{' } else { ' {' })
	g.stmt_list_ids(body)
	g.indent++
	g.emit_comments_before(formatter_end)
	g.indent--
	g.writeln('}')
}

fn (g &Gen) empty_braced_body_is_compact(n &flat.Node, end int) bool {
	if source := g.source_span(n.pos.offset, end) {
		close_pos := source.last_index_u8(`}`)
		if close_pos < 0 {
			return false
		}
		open_pos := source[..close_pos].last_index_u8(`{`)
		if open_pos < 0 {
			return false
		}
		body := source[open_pos + 1..close_pos]
		return !body.contains('\n') && !body.contains('\r')
	}
	return false
}

fn (mut g Gen) params(parent_id flat.NodeId, ids []flat.NodeId) {
	g.write('(')
	g.indent++
	parent := g.a.node(parent_id)
	mut previous_end := parent.pos.offset
	if parent.kind == .interface_field && parent.flags & flat.node_flag_unsafe_interface_method != 0 {
		previous_end += (g.a.formatter_sources[int(parent_id)] or { '' }).len
	}
	for i, pid in ids {
		p := g.a.node(pid)
		line_break := g.source_has_line_break_between(previous_end, p.pos.offset)
		g.emit_comments_before(p.pos.offset)
		if !g.on_newline {
			if line_break {
				g.writeln('')
			} else if i > 0 {
				g.write(' ')
			}
		}
		mut typ := g.type_text(g.param_type(p))
		if p.is_mut {
			g.write('mut ')
		}
		if typ.starts_with('shared ') {
			g.write('shared ')
			typ = typ[7..]
		}
		if typ.starts_with('atomic ') {
			g.write('atomic ')
			typ = typ[7..]
		}
		if p.value.len > 0 {
			g.write(p.value)
			g.write(' ')
		}
		g.write(typ)
		if i < ids.len - 1 {
			g.write(',')
		}
		param_end := g.a.formatter_node_ends[int(pid)] or { p.pos.end }
		g.source_end = int_max(g.source_end, param_end)
		g.emit_trailing_comments(param_end)
		previous_end = param_end
	}
	param_list_end := g.a.formatter_param_list_end[int(parent_id)] or { 0 }
	g.emit_comments_before(param_list_end)
	if !g.on_newline && g.source_has_line_break_between(previous_end, param_list_end) {
		g.writeln('')
	}
	g.indent--
	g.write(')')
}

fn (g &Gen) param_type(p &flat.Node) string {
	mut t := p.typ
	if p.is_mut && p.op != .amp && flat.source_type_shape(t).has(.pointer) {
		t = flat.source_type_syntax(t).raw_base()
	}
	return flat.source_type_name(t)
}

fn (g &Gen) receiver_type(rn &flat.Node) string {
	mut t := rn.typ
	if rn.is_mut && flat.source_type_shape(t).has(.pointer) {
		t = flat.source_type_syntax(t).raw_base()
	}
	return flat.source_type_name(t)
}

// struct_body_start finds the opening brace without mistaking header comments for the body.
fn (g &Gen) struct_body_start(n &flat.Node) int {
	if !n.pos.is_valid() || n.pos.end > g.source.len {
		return -1
	}
	mut cursor := n.pos.offset
	for i := g.comment_i; i < g.comments.len; i++ {
		comment := g.comments[i]
		if comment.pos.offset >= n.pos.end {
			break
		}
		if comment.pos.end <= cursor {
			continue
		}
		if comment.pos.offset > cursor {
			brace := g.source[cursor..comment.pos.offset].index('{') or { -1 }
			if brace >= 0 {
				return cursor + brace + 1
			}
		}
		cursor = comment.pos.end
	}
	if cursor < n.pos.end {
		brace := g.source[cursor..n.pos.end].index('{') or { return -1 }
		return cursor + brace + 1
	}
	return -1
}

fn (mut g Gen) struct_decl(id flat.NodeId) {
	n := g.a.node(id)
	g.emit_attrs(id)
	if n.op == .arrow {
		g.write('pub ')
	}
	tags := n.typ_text()
	kw := if tag_has(tags, 'union') { 'union ' } else { 'struct ' }
	g.write(kw)
	g.write(g.type_text(n.value))
	g.write_generic_params(n)
	impls := tag_value(tags, 'implements')
	if impls.len > 0 {
		g.write(' implements ${impls.replace('|', ', ')}')
	}
	fields := g.a.children_of(n)
	compact := fields.len == 0 && g.empty_braced_body_is_compact(n, n.pos.end)
		&& !g.has_comment_between(n.pos.offset, n.pos.end)
	if fields.len > 0 && g.a.node(fields.last()).kind == .fn_contract {
		clause := g.a.node(fields.last())
		g.struct_fields(fields[..fields.len - 1], g.struct_body_start(n), clause.pos.offset, compact, true)
		g.write(' ${clause.typ_text()} ')
		g.expr(g.a.child(clause, 0))
		g.writeln('')
	} else {
		g.struct_fields(fields, g.struct_body_start(n), n.pos.end, compact, false)
	}
}

fn (mut g Gen) struct_fields(fields []flat.NodeId, body_start int, end int, compact bool, has_invariant bool) {
	if fields.len > 0 || !compact {
		g.writeln(' {')
	} else {
		g.write(' {')
	}
	g.indent++
	alignments := g.aggregate_field_alignments(fields, false)
	default_align, attr_align, comment_align := g.struct_field_suffix_alignments(fields,
		alignments, body_start)
	mut cur_access := ''
	mut previous := flat.empty_node
	mut preserved_end := -1
	for fid in fields {
		f := g.a.node(fid)
		// Grouped declarations can have several nodes sharing one preserved source span.
		if f.kind == .field_decl && f.pos.offset >= 0 && f.pos.offset < preserved_end
			&& f.pos.end <= preserved_end {
			previous = fid
			continue
		}
		if f.kind != .field_decl {
			g.emit_blank_line_between(previous, fid)
			// e.g. a `$if` block inside the struct body
			g.emit_comments_before(f.pos.offset)
			g.source_end = int_max(g.source_end, f.pos.offset)
			g.stmt(fid)
			previous = fid
			continue
		}
		gp := f.generic_params()
		flags := if gp.len > 0 { gp[0] } else { '' }
		if g.struct_field_preserves_attr_prefix(fid, previous, body_start) {
			// Keep leading attributes on their original side of a formatting directive.
			comment_i := g.comment_i
			if int(previous) < 0 {
				g.emit_comments_before(body_start)
				g.source_end = int_max(g.source_end, body_start)
			}
			emitted_line_comment := g.comment_i > comment_i
				&& g.comments[g.comment_i - 1].text.starts_with('//')
			prefix := g.source[g.source_end..f.pos.end].replace('\r\n', '\n')
			needs_comment_separator := emitted_line_comment && prefix.all_before('\n').trim_space().len > 0
			// Retain the separator that terminates a header line comment.
			if g.on_newline && g.out.len > 0 && g.out.last_n(1) == '\n'
				&& (!needs_comment_separator || g.out.last_n(2) == '\n\n') {
				g.out.go_back(1)
			}
			g.out.write_string(prefix)
			g.on_newline = false
			g.skip_comments_before(f.pos.end)
			g.source_end = f.pos.end
			preserved_end = f.pos.end
			g.emit_trailing_comments(f.pos.end)
			if !g.on_newline {
				g.writeln('')
			}
			if !flags.contains('i') {
				cur_access = access_label(flags)
			}
			previous = fid
			continue
		}
		g.emit_blank_line_between(previous, fid)
		access := access_label(flags)
		if !flags.contains('i') && access != cur_access {
			// Doc comments written below `pub:` belong to the field, so only the
			// comments before the specifier itself are emitted ahead of it.
			if spec_end := g.access_specifier_end(g.source_end, f.pos.offset) {
				comment_i := g.comment_i
				g.emit_comments_before(spec_end)
				if g.comment_i > comment_i {
					g.emit_blank_line_after_comment(spec_end)
				}
				g.source_end = int_max(g.source_end, spec_end)
			}
			// access specifiers sit one level out from the fields they head
			g.indent--
			match access {
				'mut' { g.writeln('mut:') }
				'pub' { g.writeln('pub:') }
				'pub mut' { g.writeln('pub mut:') }
				'__global' { g.writeln('__global:') }
				'module' { g.writeln('module:') }
				else {}
			}
			g.indent++
			cur_access = access
		}
		g.emit_comments_before(f.pos.offset)
		g.source_end = int_max(g.source_end, f.pos.offset)
		is_embed := flags.contains('e')
		mut suffix_width := 0
		preserve_attr_suffix := g.struct_field_preserves_attr_suffix(fid)
		pads_comment := int(fid) in comment_align && !preserve_attr_suffix
		if is_embed {
			g.write(g.type_text(f.value))
			// An imported embed keeps its default (`mod.Inner = mod.Inner{}`).
			if f.children_count > 0 {
				g.write(' = ')
				g.expr(g.a.child(f, 0))
			}
		} else {
			prefix := inline_field_access(flags)
			g.write(prefix)
			if flags.contains('v') {
				g.write('volatile ')
			}
			g.write(f.value)
			width := alignments[int(fid)] or { prefix.len + f.value.len }
			type_text := g.type_text(f.typ_text())
			mut default_pad := 0
			if f.children_count > 0 {
				if pad := default_align[int(fid)] {
					default_pad = int_max(pad - type_text.len, 0)
				}
			}
			mut name_pad := width - prefix.len - f.value.len + 1
			// An embed with a default (`Inner = Inner{}`) is a field without a type. Its `=` can
			// only line up with the defaults of the fields around it. Without those, padding the
			// name to the empty type column would leave two or more spaces before ` = `.
			if type_text.len == 0 && f.children_count > 0 && default_pad == 0 {
				name_pad = 0
			}
			g.write(' '.repeat(name_pad))
			g.write(type_text)
			suffix_width = type_text.len
			if f.children_count > 0 {
				if default_pad > 0 {
					g.write(' '.repeat(default_pad))
					suffix_width = type_text.len + default_pad
				}
				g.write(' = ')
				default_start := g.out.len
				previous_comment_limit := g.trailing_comment_limit
				if pads_comment || gp.len > 1 {
					g.trailing_comment_limit = g.a.child_node(f, 0).pos.end
				}
				g.expr(g.a.child(f, 0))
				g.trailing_comment_limit = previous_comment_limit
				suffix_width = if gp.len > 1 {
					suffix_width + 3 + g.out.len - default_start
				} else {
					g.struct_field_default_width(fid) + 2
				}
			}
		}
		if gp.len > 1 {
			attr_text := '@[${gp[1..].join('; ')}]'
			if preserve_attr_suffix {
				g.write(g.source[g.a.child_node(f, 0).pos.end..f.pos.end])
				g.skip_comments_before(f.pos.end)
			} else {
				if pad := attr_align[int(fid)] {
					attr_suffix_width := suffix_width + if flags.contains('v') {
						'volatile '.len
					} else {
						0
					}
					if pad > attr_suffix_width {
						g.write(' '.repeat(pad - attr_suffix_width))
					}
				}
				g.write(' ${attr_text}')
			}
			suffix_width = attr_text.len
		}
		if pads_comment {
			pad := comment_align[int(fid)] or { 0 }
			if pad >= suffix_width {
				g.write(' '.repeat(pad - suffix_width + 1))
			}
		}
		if f.children_count > 0 && gp.len > 1 {
			g.emit_comments_before(f.pos.end)
		}
		g.emit_trailing_comments(f.pos.end)
		if !g.on_newline {
			g.writeln('')
		}
		g.source_end = int_max(g.source_end, f.pos.end)
		previous = fid
	}
	g.emit_comments_before(end)
	g.indent--
	if has_invariant { g.write('}') } else { g.writeln('}') }
}

fn (mut g Gen) enum_decl(id flat.NodeId) {
	n := g.a.node(id)
	g.emit_attrs(id)
	if n.op == .arrow {
		g.write('pub ')
	}
	g.write('enum ${n.value}')
	backing := n.enum_backing_type_id()
	if backing != 0 {
		g.write(' as ${flat.source_type_name(backing)}')
	}
	end := g.a.formatter_node_ends[int(id)] or { n.pos.end }
	// The parser can leave a nameless member behind, e.g. when the `{` sits on its own line
	// after a trailing comment. Writing it would emit a line holding only indentation.
	mut fields := []flat.NodeId{}
	for fid in g.a.children_of(n) {
		f := g.a.node(fid)
		if f.kind != .comptime_if && f.value.len == 0 && f.children_count == 0 {
			continue
		}
		fields << fid
	}
	if fields.len == 0 && g.empty_braced_body_is_compact(n, end)
		&& !g.has_comment_between(n.pos.offset, end) {
		g.writeln(' {}')
		return
	}
	g.writeln(' {')
	g.indent++
	alignments := g.enum_field_alignments(fields)
	attr_align, comment_align := g.enum_field_suffix_alignments(fields)
	mut previous := flat.empty_node
	for fid in fields {
		f := g.a.node(fid)
		g.emit_blank_line_between(previous, fid)
		g.emit_comments_before(f.pos.offset)
		g.source_end = int_max(g.source_end, f.pos.offset)
		if f.kind == .comptime_if {
			if source := g.a.formatter_sources[int(fid)] {
				g.writeln(source.trim_space())
			}
			g.source_end = int_max(g.source_end, f.pos.end)
			previous = fid
			continue
		}
		pads_comment := int(fid) in comment_align
		if pads_comment {
			g.suppress_trailing_comments++
		}
		g.write(f.value)
		mut suffix_width := f.value.len
		if f.children_count > 0 {
			width := alignments[int(fid)] or { f.value.len }
			g.write(' '.repeat(width - f.value.len))
			g.write(' = ')
			g.expr(g.a.child(f, 0))
			suffix_width = g.enum_field_value_width(fid) + 2
		}
		fattrs := f.generic_params()
		if fattrs.len > 0 {
			attr_text := '@[${fattrs.join('; ')}]'
			if pad := attr_align[int(fid)] {
				if pad >= suffix_width {
					g.write(' '.repeat(pad - suffix_width + 1))
				}
			}
			g.write(' ${attr_text}')
			suffix_width = attr_text.len
		}
		if pads_comment {
			g.suppress_trailing_comments--
			pad := comment_align[int(fid)] or { 0 }
			if pad >= suffix_width {
				g.write(' '.repeat(pad - suffix_width + 1))
			}
		} else if fattrs.len > 0 {
			source_padding := g.source_spaces_before_trailing_comment(f.pos.end)
			if source_padding > 0 {
				g.write(' '.repeat(source_padding))
			}
		}
		g.emit_trailing_comments(f.pos.end)
		if !g.on_newline {
			g.writeln('')
		}
		g.source_end = int_max(g.source_end, f.pos.end)
		previous = fid
	}
	g.emit_comments_before(end)
	g.indent--
	g.writeln('}')
}

// enum_field_value_width returns the rendered width of an enum member's value when it fits on
// one line, and 0 otherwise.
fn (g &Gen) enum_field_value_width(fid flat.NodeId) int {
	f := g.a.node(fid)
	if f.children_count == 0 {
		return 0
	}
	return g.array_expr_width(g.a.child(f, 0))
}

// enum_field_suffix_alignments returns the columns for a member's inline attributes and for
// its trailing comment, so that a run of members lines those up the way the `=` values are.
fn (g &Gen) enum_field_suffix_alignments(fields []flat.NodeId) (map[int]int, map[int]int) {
	mut attr_align := FieldAlign{
		use_threshold: true
	}
	mut comment_align := FieldAlign{
		use_threshold: true
	}
	mut entries := []flat.NodeId{}
	mut lines := map[int]int{}
	mut previous := flat.empty_node
	for fid in fields {
		f := g.a.node(fid)
		if f.kind != .enum_field || !f.pos.is_valid() {
			previous = flat.empty_node
			continue
		}
		line := g.source_line(f.pos.offset)
		has_break := int(previous) >= 0
			&& g.source_has_blank_line_between(g.a.node(previous).pos.end, f.pos.offset)
		fattrs := f.generic_params()
		mut suffix := f.value.len
		if f.children_count > 0 {
			suffix = g.enum_field_value_width(fid) + 2
		}
		if fattrs.len > 0 {
			attr_align.add_info(suffix, line, has_break)
			suffix = '@[${fattrs.join('; ')}]'.len
		}
		if g.has_trailing_comment(f.pos.end) {
			comment_align.add_info(suffix, line, has_break)
		}
		entries << fid
		lines[int(fid)] = line
		previous = fid
	}
	mut attrs := map[int]int{}
	mut comments := map[int]int{}
	for fid in entries {
		f := g.a.node(fid)
		line := lines[int(fid)]
		if f.generic_params().len > 0 {
			attrs[int(fid)] = attr_align.max_len(line)
		}
		if g.has_trailing_comment(f.pos.end) {
			comments[int(fid)] = comment_align.max_len(line)
		}
	}
	return attrs, comments
}

fn (g &Gen) enum_field_alignments(fields []flat.NodeId) map[int]int {
	mut alignments := map[int]int{}
	mut group := []flat.NodeId{}
	mut previous := flat.empty_node
	for fid in fields {
		f := g.a.node(fid)
		if f.kind != .enum_field {
			g.store_enum_field_alignments(mut alignments, group)
			group.clear()
			previous = flat.empty_node
			continue
		}
		if g.field_alignment_break(previous, fid) {
			g.store_enum_field_alignments(mut alignments, group)
			group.clear()
		}
		group << fid
		previous = fid
	}
	g.store_enum_field_alignments(mut alignments, group)
	return alignments
}

fn (g &Gen) store_enum_field_alignments(mut alignments map[int]int, fields []flat.NodeId) {
	mut width := 0
	for fid in fields {
		f := g.a.node(fid)
		if f.kind == .enum_field && f.children_count > 0 {
			width = int_max(width, f.value.len)
		}
	}
	for fid in fields {
		if g.a.node(fid).kind == .enum_field && g.a.node(fid).children_count > 0 {
			alignments[int(fid)] = width
		}
	}
}

fn (mut g Gen) type_decl(id flat.NodeId) {
	n := g.a.node(id)
	g.emit_attrs(id)
	if n.op == .arrow {
		g.write('pub ')
	}
	g.write('type ${n.value}')
	g.write_generic_params(n)
	variants := g.a.children_of(n)
	if variants.len > 0 {
		g.sum_type_variants(variants)
	} else if n.typ_text().len > 0 {
		g.write(' = ')
		if n.flags & flat.node_flag_distinct != 0 { g.write('distinct ') }
		g.write(g.type_text(n.typ_text()))
		if n.integer_range() != '' { g.write(' in ${n.integer_range()}') }
	}
	if !g.on_newline {
		g.writeln('')
	}
}

fn (mut g Gen) sum_type_variants(variants []flat.NodeId) {
	multiline := g.sum_type_is_multiline(variants)
	g.write(' = ')
	for i, vid in variants {
		variant := g.a.node(vid)
		if i > 0 {
			if multiline {
				if !g.on_newline {
					g.writeln('')
				}
				g.indent++
				g.emit_comments_before(variant.pos.offset)
				g.write('| ')
			} else {
				g.write(' | ')
			}
		} else {
			g.emit_comments_before(variant.pos.offset)
		}
		g.write(variant.value_text())
		g.source_end = int_max(g.source_end, variant.pos.end)
		g.emit_trailing_comments(variant.pos.end)
		if i > 0 && multiline {
			g.indent--
		}
	}
}

fn (g &Gen) sum_type_is_multiline(variants []flat.NodeId) bool {
	mut projected := g.output_line_len() + 3
	for i, vid in variants {
		variant := g.a.node(vid)
		projected += variant.value_text().len
		if i > 0 {
			projected += 3
			previous := g.a.node(variants[i - 1])
			if g.source_has_line_break_between(previous.pos.end, variant.pos.offset)
				|| g.has_comment_between(previous.pos.end, variant.pos.offset) {
				return true
			}
		}
	}
	return projected > formatter_max_line_len
}

fn (g &Gen) has_comment_between(start int, end int) bool {
	for i := g.comment_i; i < g.comments.len; i++ {
		comment := g.comments[i]
		if comment.pos.offset >= end {
			return false
		}
		if comment.pos.offset >= start {
			return true
		}
	}
	return false
}

fn (mut g Gen) advance_source_end_before_pending_comment(limit int) {
	if g.comment_i >= g.comments.len || g.comments[g.comment_i].pos.offset >= limit {
		return
	}
	mut previous := g.comments[g.comment_i].pos.offset
	for previous > 0 && g.source[previous - 1].is_space() {
		previous--
	}
	if previous > 0 {
		g.source_end = previous - 1
	}
}

fn (mut g Gen) interface_decl(id flat.NodeId) {
	n := g.a.node(id)
	g.emit_attrs(id)
	if n.op == .arrow {
		g.write('pub ')
	}
	is_spec := (n.flags & flat.node_flag_spec_interface) != 0
	g.write(if is_spec { 'spec interface ${n.value}' } else { 'interface ${n.value}' })
	g.write_generic_params(n)
	fields := g.a.children_of(n)
	if fields.len == 0 && g.empty_braced_body_is_compact(n, n.pos.end)
		&& !g.has_comment_between(n.pos.offset, n.pos.end) {
		g.writeln(' {}')
		return
	}
	g.writeln(' {')
	g.indent++
	alignments := g.aggregate_field_alignments(fields, true)
	comment_align := g.interface_comment_alignments(fields)
	mut cur_mut := false
	mut previous := flat.empty_node
	for fid in fields {
		f := g.a.node(fid)
		g.emit_blank_line_between(previous, fid)
		if f.is_mut && !cur_mut {
			// Doc comments written below `mut:` belong to the member, so only the
			// comments before the specifier itself are emitted ahead of it.
			if spec_end := g.access_specifier_end(g.source_end, f.pos.offset) {
				g.emit_comments_before(spec_end)
				g.source_end = int_max(g.source_end, spec_end)
			}
		}
		if f.is_mut != cur_mut {
			if f.is_mut {
				g.indent--
				g.writeln('mut:')
				g.indent++
			}
			cur_mut = f.is_mut
		}
		g.emit_comments_before(f.pos.offset)
		g.source_end = int_max(g.source_end, f.pos.offset)
		mut suffix_width := 0
		pads_comment := int(fid) in comment_align
		if pads_comment {
			g.suppress_trailing_comments++
		}
		if f.op == .dot {
			// method
			if f.flags & flat.node_flag_unsafe_interface_method != 0 {
				g.writeln('@[unsafe]')
				signature_start := f.pos.offset + (g.a.formatter_sources[int(fid)] or { '' }).len
				g.emit_comments_before(signature_start)
				g.source_end = int_max(g.source_end, signature_start)
			}
			g.write(f.value)
			mgp := f.generic_params()
			if mgp.len > 0 {
				g.write('[${mgp.join(', ')}]')
			}
			members := g.a.children_of(f)
			mut parameter_count := 0
			for parameter_count < members.len && g.a.node(members[parameter_count]).kind == .param {
				parameter_count++
			}
			g.params(fid, members[..parameter_count])
			if f.typ_text().len > 0 {
				g.write(' ${g.type_text(f.typ_text())}')
			}
			if is_spec {
				g.writeln(' {')
				base_indent := g.indent
				mut mode := ''
				for cid in members[parameter_count..] {
					clause := g.a.node(cid)
					if clause.value != mode {
						g.indent = base_indent + 1
						g.emit_comments_before(clause.pos.offset)
						g.writeln(clause.value)
						mode = clause.value
					}
					g.indent = base_indent + 2
					g.emit_comments_before(clause.pos.offset)
					g.expr(g.a.child(clause, 0))
					g.write_fn_contract_message(clause)
					g.writeln('')
				}
				g.indent = base_indent + 1
				g.emit_comments_before(f.pos.end)
				g.indent = base_indent
				g.write('}')
			}
			suffix_width = g.node_source_width(fid)
		} else {
			g.write(f.value)
			suffix_width = f.value.len
			if f.typ_text().len > 0 {
				width := alignments[int(fid)] or { f.value.len }
				g.write(' '.repeat(width - f.value.len + 1))
				type_text := g.type_text(f.typ_text())
				g.write(type_text)
				suffix_width = type_text.len
			}
		}
		if pads_comment {
			g.suppress_trailing_comments--
			pad := comment_align[int(fid)] or { 0 }
			if pad >= suffix_width {
				g.write(' '.repeat(pad - suffix_width + 1))
			}
		}
		g.emit_trailing_comments(f.pos.end)
		if !g.on_newline {
			g.writeln('')
		}
		g.source_end = int_max(g.source_end, f.pos.end)
		previous = fid
	}
	g.emit_comments_before(n.pos.end)
	g.indent--
	g.writeln('}')
}

// node_source_width returns the width of a node's own source text when it fits on one line,
// and 0 otherwise.
fn (g &Gen) node_source_width(id flat.NodeId) int {
	n := g.a.node(id)
	mut start := n.pos.offset
	if n.kind == .interface_field && n.flags & flat.node_flag_unsafe_interface_method != 0 {
		start += (g.a.formatter_sources[int(id)] or { '' }).len
	}
	if source := g.source_span(start, n.pos.end) {
		trimmed := source.trim_space()
		if !trimmed.contains('\n') && !trimmed.contains('\r') {
			return trimmed.len
		}
	}
	return 0
}

// interface_comment_alignments returns the column a trailing comment starts in for every
// interface member that has one. Fields and methods are aligned independently, since a method
// signature is usually much wider than a field type.
fn (mut g Gen) interface_comment_alignments(fields []flat.NodeId) map[int]int {
	mut field_align := FieldAlign{
		use_threshold: true
	}
	mut method_align := FieldAlign{
		use_threshold: true
	}
	mut entries := []flat.NodeId{}
	mut lines := map[int]int{}
	mut previous := flat.empty_node
	for fid in fields {
		f := g.a.node(fid)
		if !f.pos.is_valid() {
			previous = flat.empty_node
			continue
		}
		mut line := g.source_line(f.pos.offset)
		has_break := g.field_alignment_break(previous, fid)
		if g.has_trailing_comment(f.pos.end) {
			if f.op == .dot {
				width := g.node_source_width(fid)
				if f.flags & flat.node_flag_unsafe_interface_method != 0 {
					// The formatter always puts the attribute on its own line. Start an
					// alignment group at the signature even if the input put them together.
					if width == 0 {
						previous = fid
						continue
					}
					line = g.source_line(f.pos.end)
					method_align.add_new_info(width, line)
				} else {
					method_align.add_info(width, line, has_break)
				}
			} else {
				width := if f.typ_text().len > 0 {
					g.type_text(f.typ_text()).len
				} else {
					f.value.len
				}
				field_align.add_info(width, line, has_break)
			}
			entries << fid
			lines[int(fid)] = line
		}
		previous = fid
	}
	mut comments := map[int]int{}
	for fid in entries {
		line := lines[int(fid)]
		comments[int(fid)] = if g.a.node(fid).op == .dot {
			method_align.max_len(line)
		} else {
			field_align.max_len(line)
		}
	}
	return comments
}

// access_specifier_end returns the offset just past the `:` of the access
// specifier (`pub:`, `mut:`, ...) that sits between `start` and `end`, ignoring
// any comments in that gap. Returns none when no specifier is found.
fn (g &Gen) access_specifier_end(start int, end int) ?int {
	gap := g.source_span(start, end) or { return none }
	mut i := 0
	mut result := -1
	for i < gap.len {
		c := gap[i]
		if c == `/` && i + 1 < gap.len && gap[i + 1] == `/` {
			for i < gap.len && gap[i] != `\n` {
				i++
			}
			continue
		}
		if c == `/` && i + 1 < gap.len && gap[i + 1] == `*` {
			i += 2
			for i + 1 < gap.len && !(gap[i] == `*` && gap[i + 1] == `/`) {
				i++
			}
			i += 2
			continue
		}
		if c == `:` {
			result = i + 1
		}
		i++
	}
	if result < 0 {
		return none
	}
	return start + result
}

// struct_field_default_width returns the rendered width of a field's default value when it
// fits on one line, and 0 otherwise.
fn (g &Gen) struct_field_default_width(fid flat.NodeId) int {
	f := g.a.node(fid)
	if f.children_count == 0 {
		return 0
	}
	return g.array_expr_width(g.a.child(f, 0))
}

fn (g &Gen) has_vfmt_directive_between(start int, end int) bool {
	for comment in g.comments {
		if comment.pos.offset >= end {
			break
		}
		if comment.pos.offset >= start {
			text := comment.text.trim_space()
			if text.starts_with('// vfmt off') || text.starts_with('// vfmt on') {
				return true
			}
		}
	}
	return false
}

fn (g &Gen) struct_field_preserves_attr_suffix(fid flat.NodeId) bool {
	f := g.a.node(fid)
	return f.children_count > 0 && f.generic_params().len > 1 && f.pos.end <= g.source.len
		&& g.has_vfmt_directive_between(g.a.child_node(f, 0).pos.end, f.pos.end)
}

fn (g &Gen) struct_field_preserves_attr_prefix(fid flat.NodeId, previous flat.NodeId, body_start int) bool {
	f := g.a.node(fid)
	if f.generic_params().len < 2 {
		return false
	}
	mut start := body_start
	if int(previous) >= 0 {
		p := g.a.node(previous)
		start = p.pos.end
	}
	if start < 0 || start > f.pos.offset || f.pos.end > g.source.len
		|| !g.has_vfmt_directive_between(start, f.pos.offset) {
		return false
	}
	// Ignore attribute-like text in comments and directives before the first real attribute.
	mut cursor := start
	for comment in g.comments {
		if comment.pos.offset >= f.pos.offset {
			break
		}
		if comment.pos.end <= cursor {
			continue
		}
		if comment.pos.offset > cursor {
			attr_index := g.source[cursor..comment.pos.offset].index('@[') or { -1 }
			if attr_index >= 0 {
				return g.has_vfmt_directive_between(cursor + attr_index, f.pos.offset)
			}
		}
		cursor = comment.pos.end
	}
	if cursor < f.pos.offset {
		attr_index := g.source[cursor..f.pos.offset].index('@[') or { return false }
		return g.has_vfmt_directive_between(cursor + attr_index, f.pos.offset)
	}
	return false
}

// struct_field_attr_default_width measures the formatted default, including quotes and
// normalized expression spacing, without consuming the enclosing declaration's comments.
fn (g &Gen) struct_field_attr_default_width(fid flat.NodeId, column int) int {
	f := g.a.node(fid)
	if f.children_count == 0 {
		return 0
	}
	value := g.a.child_node(f, 0)
	// Leading and internal comments can make the default span several output lines.
	// Comments after the value are emitted after its attributes by struct_fields.
	if g.has_comment_between(f.pos.offset, value.pos.end) {
		return 0
	}
	mut preview := Gen{
		a:               g.a
		out:             strings.new_builder(64)
		indent:          g.indent
		file_id:         g.file_id
		source:          g.source
		is_new_int:      g.is_new_int
		is_translated:   g.is_translated
		backend:         g.backend
		formatter_types: g.formatter_types
		migrate_json2:   g.migrate_json2
		json_qualifier:  g.json_qualifier
		selective_json:  g.selective_json
	}
	// Wrapping decisions must see the same starting column as the field's actual output.
	preview.write(' '.repeat(column))
	preview.expr(g.a.child(f, 0))
	formatted := preview.out.str()[column..]
	return if formatted.contains('\n') || formatted.contains('\r') { 0 } else { formatted.len }
}

// struct_field_suffix_alignments returns the columns for the three things that can follow a
// field's type: its `= default`, its inline attributes and its trailing comment. The name and
// type columns are handled by aggregate_field_alignments; these three line up what comes after.
fn (mut g Gen) struct_field_suffix_alignments(fields []flat.NodeId, alignments map[int]int, body_start int) (map[int]int, map[int]int, map[int]int) {
	mut default_align := FieldAlign{
		use_threshold: true
	}
	mut attr_align := FieldAlign{
		use_threshold: true
	}
	mut comment_align := FieldAlign{
		use_threshold: true
	}
	mut entries := []flat.NodeId{}
	mut lines := map[int]int{}
	mut previous := flat.empty_node
	mut comment_suffixes := map[int]int{}
	mut comment_states := map[int]int{}
	mut comment_breaks := map[int]bool{}
	mut comment_groups := map[int]int{}
	mut preserved_fields := map[int]bool{}
	mut preserved_end := -1
	for field_i, fid in fields {
		f := g.a.node(fid)
		if f.kind != .field_decl || !f.pos.is_valid() {
			previous = flat.empty_node
			continue
		}
		if f.pos.offset < preserved_end && f.pos.end <= preserved_end {
			previous = fid
			continue
		}
		gp := f.generic_params()
		flags := if gp.len > 0 { gp[0] } else { '' }
		if flags.contains('e') {
			previous = flat.empty_node
			continue
		}
		line := g.source_line(f.pos.offset)
		has_break := g.field_alignment_break(previous, fid)
		source_previous := if field_i > 0 { fields[field_i - 1] } else { flat.empty_node }
		preserves_prefix := g.struct_field_preserves_attr_prefix(fid, source_previous, body_start)
		preserves_attrs := preserves_prefix || g.struct_field_preserves_attr_suffix(fid)
		if preserves_prefix {
			preserved_end = f.pos.end
		}
		if preserves_attrs {
			preserved_fields[int(fid)] = true
		}
		type_width := g.type_text(f.typ_text()).len
		mut suffix := type_width
		mut suffix_known := true
		if f.children_count > 0 {
			default_align.add_info(type_width, line, has_break)
			default_width := g.struct_field_default_width(fid)
			suffix = default_width + 2
			// A default that wraps over several lines has no single column to measure from.
			suffix_known = default_width > 0
		}
		if gp.len > 1 {
			suffix = '@[${gp[1..].join('; ')}]'.len
			suffix_known = true
		}
		// Inline comments between the root default and its attributes are emitted as suffixes.
		has_deferred_comment := f.children_count > 0 && gp.len > 1
			&& g.has_comment_between(g.a.child_node(f, 0).pos.end, f.pos.end)
			&& g.has_trailing_comment(g.a.child_node(f, 0).pos.end)
		if suffix_known && !preserves_attrs
			&& (has_deferred_comment || g.has_trailing_comment(f.pos.end)) {
			// Comments only line up across fields that end the same way. A `= default` or an
			// attribute makes the text in front of the comment a different shape, so the run
			// restarts there instead of pushing the plain fields far to the right.
			state := if gp.len > 1 {
				1
			} else if f.children_count > 0 {
				2
			} else {
				3
			}
			comment_suffixes[int(fid)] = suffix
			comment_states[int(fid)] = state
			comment_breaks[int(fid)] = has_break
		}
		entries << fid
		lines[int(fid)] = line
		previous = fid
	}
	mut defaults := map[int]int{}
	mut attrs := map[int]int{}
	mut comments := map[int]int{}
	mut attr_groups := map[int]int{}
	mut attr_group_break := false
	mut comment_group_break := false
	mut prev_state := 0
	for fid in entries {
		f := g.a.node(fid)
		line := lines[int(fid)]
		gp := f.generic_params()
		mut wraps_default := false
		if f.children_count > 0 {
			defaults[int(fid)] = default_align.max_len(line)
		}
		if gp.len > 1 {
			if int(fid) in preserved_fields {
				attr_group_break = true
				continue
			}
			type_width := g.type_text(f.typ_text()).len
			padded_type_width := int_max(type_width, defaults[int(fid)] or { 0 })
			flags := gp[0]
			// The volatile prefix shifts the type column beyond the aligned field name.
			volatile_width := if flags.contains('v') { 'volatile '.len } else { 0 }
			column := g.indent * 4 + (alignments[int(fid)] or { f.value.len }) + 1 +
				padded_type_width + 3 + volatile_width
			default_width := g.struct_field_attr_default_width(fid, column)
			if f.children_count == 0 || default_width > 0 {
				// Defaults must be aligned before measuring the column for attributes.
				suffix := volatile_width + if f.children_count > 0 {
					padded_type_width + 3 + default_width
				} else {
					type_width
				}
				if attr_group_break {
					attr_align.add_new_info(suffix, line)
				} else {
					attr_align.add_info(suffix, line, false)
				}
				attr_group_break = false
				// Semicolon-separated fields can open distinct groups on the same source line.
				attr_groups[int(fid)] = attr_align.infos.len - 1
			} else {
				// A multiline default separates its neighbors even on the same source line.
				attr_group_break = true
				wraps_default = true
			}
		}
		if suffix := comment_suffixes[int(fid)] {
			state := comment_states[int(fid)]
			if comment_group_break || prev_state != state {
				comment_align.add_new_info(suffix, line)
			} else {
				comment_align.add_info(suffix, line, comment_breaks[int(fid)])
			}
			prev_state = state
			comment_group_break = false
			comment_groups[int(fid)] = comment_align.infos.len - 1
		}
		// The next field starts several output lines later, even in compact source.
		if wraps_default {
			comment_group_break = true
		}
	}
	for fid, group in attr_groups {
		attrs[fid] = attr_align.infos[group].max_len
	}
	for fid, group in comment_groups {
		comments[fid] = comment_align.infos[group].max_len
	}
	return defaults, attrs, comments
}

// aggregate_field_alignments returns the widest field name in each adjacent
// access section. Blank lines and standalone comments start a fresh alignment
// group, matching the established formatter layout.
fn (g &Gen) aggregate_field_alignments(fields []flat.NodeId, is_interface bool) map[int]int {
	mut alignments := map[int]int{}
	mut group := []flat.NodeId{}
	mut group_access := ''
	mut previous := flat.empty_node
	for fid in fields {
		f := g.a.node(fid)
		mut section := ''
		mut alignable := false
		if is_interface {
			section = if f.is_mut { 'mut' } else { '' }
			alignable = f.kind == .interface_field && f.op != .dot && f.typ_text().len > 0
		} else if f.kind == .field_decl {
			gp := f.generic_params()
			flags := if gp.len > 0 { gp[0] } else { '' }
			section = if flags.contains('i') { group_access } else { access_label(flags) }
			alignable = !flags.contains('e')
		}
		if !alignable {
			g.store_field_alignment(mut alignments, group)
			group.clear()
			group_access = ''
			previous = flat.empty_node
			continue
		}
		if group.len > 0 && (section != group_access || g.field_alignment_break(previous, fid)) {
			g.store_field_alignment(mut alignments, group)
			group.clear()
		}
		if group.len == 0 {
			group_access = section
		}
		group << fid
		previous = fid
	}
	g.store_field_alignment(mut alignments, group)
	return alignments
}

fn (g &Gen) store_field_alignment(mut alignments map[int]int, fields []flat.NodeId) {
	mut width := 0
	for fid in fields {
		f := g.a.node(fid)
		gp := f.generic_params()
		flags := if gp.len > 0 { gp[0] } else { '' }
		width = int_max(width, inline_field_access(flags).len + f.value.len)
	}
	for fid in fields {
		alignments[int(fid)] = width
	}
}

// inline_field_access formats per-field access modifiers in a fixed-width prefix column.
fn inline_field_access(flags string) string {
	if !flags.contains('i') {
		return ''
	}
	return match access_label(flags) {
		'pub mut' { 'pub mut ' }
		'pub' { 'pub     ' }
		'mut' { 'mut     ' }
		else { '' }
	}
}

fn (g &Gen) field_alignment_break(previous flat.NodeId, current flat.NodeId) bool {
	if int(previous) < 0 {
		return false
	}
	prev := g.a.node(previous)
	cur := g.a.node(current)
	if !prev.pos.is_valid() || !cur.pos.is_valid() {
		return false
	}
	prev_line := g.source_line(prev.pos.end)
	if g.source_line(cur.pos.offset) <= prev_line + 1 {
		return false
	}
	if gap := g.source_span(prev.pos.end, cur.pos.offset) {
		lines := gap.replace('\r\n', '\n').split('\n')
		for i in 1 .. lines.len - 1 {
			if lines[i].trim_space().len == 0 {
				return true
			}
		}
	}
	for comment in g.comments {
		if comment.pos.offset >= prev.pos.end && comment.pos.offset < cur.pos.offset
			&& g.source_line(comment.pos.offset) > prev_line {
			return true
		}
	}
	return false
}

fn (mut g Gen) const_decl(id flat.NodeId) {
	n := g.a.node(id)
	g.emit_attrs(id)
	pub_prefix := if n.op == .arrow { 'pub ' } else { '' }
	for fid in g.a.children_of(n) {
		g.const_field(fid, pub_prefix)
	}
}

fn (mut g Gen) const_field(fid flat.NodeId, pub_prefix string) {
	f := g.a.node(fid)
	g.emit_comments_before(f.pos.offset)
	g.write('${pub_prefix}const ${f.value}')
	if f.children_count > 0 {
		g.write(' = ')
		g.expr(g.a.child(f, 0))
	} else if f.typ_text().len > 0 {
		g.write(' ${g.type_text(f.typ_text())}')
	}
	// `g.expr` already terminated the line when it flushed a trailing `//`
	// comment; a second newline here would add a blank line on every `vfmt`
	// pass.
	if !g.on_newline {
		g.writeln('')
	}
	g.source_end = int_max(g.source_end, f.pos.end)
}

fn (mut g Gen) global_decl(id flat.NodeId) {
	n := g.a.node(id)
	g.emit_attrs(id)
	group_pub := n.op == .arrow
	if group_pub {
		g.write('pub ')
	}
	fields := g.a.children_of(n)
	if n.value == 'ungrouped' {
		g.write('__global ')
		if fields.len > 0 {
			g.global_field(fields[0], group_pub, 0)
		} else {
			g.writeln('')
		}
		return
	}
	g.writeln('__global (')
	g.indent++
	mut field_width := 0
	for fid in fields {
		field_width = int_max(field_width, global_field_head(g.a.node(fid), group_pub).len)
	}
	for fid in fields {
		g.global_field(fid, group_pub, field_width)
	}
	g.advance_source_end_before_pending_comment(n.pos.end)
	g.emit_comments_before(n.pos.end)
	g.indent--
	g.writeln(')')
}

fn global_field_head(f &flat.Node, group_pub bool) string {
	mut head := ''
	if f.op == .arrow && !group_pub {
		head += 'pub '
	}
	if 'const' in f.generic_params() {
		head += 'const '
	}
	// `volatile` is not decoration: it is what keeps a global the bootloader or
	// the hardware writes from being optimised away. Dropping it here would have
	// let `v fmt` silently rewrite the declaration into a different program.
	if 'volatile' in f.generic_params() {
		head += 'volatile '
	}
	return head + f.value
}

fn (mut g Gen) global_field(fid flat.NodeId, group_pub bool, align_width int) {
	f := g.a.node(fid)
	g.emit_comments_before(f.pos.offset)
	g.source_end = int_max(g.source_end, f.pos.offset)
	head := global_field_head(f, group_pub)
	g.write(head)
	padding := if align_width > 0 { align_width - head.len + 1 } else { 1 }
	if f.children_count > 0 {
		if f.typ_text().len > 0 {
			g.write(' '.repeat(padding))
			g.write(g.type_text(f.typ_text()))
			g.write(' = ')
		} else {
			g.write(' '.repeat(padding))
			g.write('= ')
		}
		g.expr(g.a.child(f, 0))
	} else {
		g.write(' '.repeat(padding))
		g.write(g.type_text(f.typ_text()))
	}
	g.emit_trailing_comments(f.pos.end)
	if !g.on_newline {
		g.writeln('')
	}
	g.source_end = int_max(g.source_end, f.pos.end)
}

// is_line_directive reports whether `node` is a `#line` directive.
fn is_line_directive(node flat.Node) bool {
	return node.kind == .directive && (node.value == 'line' || node.value.starts_with('line\t'))
}

fn (mut g Gen) directive_stmt(id flat.NodeId) {
	n := g.a.node(id)
	if n.value.starts_with('@attributes:') || n.value == 'string_interp_format' {
		return
	}
	g.emit_attrs(id)
	g.write('#${n.value}')
	if n.typ_text().len > 0 {
		g.write(' ${n.typ_text()}')
	}
	g.writeln('')
}

fn (mut g Gen) emit_attrs(id flat.NodeId) {
	g.emit_attrs_except(id, '')
}

// decl_has_bare_attr reports whether declaration `id` has the argument-free attribute `name`.
fn (g &Gen) decl_has_bare_attr(id flat.NodeId, name string) bool {
	attrs := g.attrs[int(id)] or { return false }
	return name in attrs
}

// emit_attrs_except writes the attributes of declaration `id`, leaving out the
// bare attribute `skip`, which the declaration spells as a keyword instead.
fn (mut g Gen) emit_attrs_except(id flat.NodeId, skip string) {
	if source := g.attr_sources[int(id)] {
		groups := formatter_attribute_groups(source)
		if groups.len > 0 {
			parts_by_group := groups.map(formatter_attribute_parts(it).filter(skip == ''
				|| it.trim_space() != skip))
			mut schema_names := map[string]bool{}
			mut has_repeated_schema := false
			for parts in parts_by_group {
				for part in parts {
					name := part.all_before('(').all_before(':').trim_space()
					if name.len == 0 || name[0] in [`'`, `"`]
						|| !flat.attribute_schema_name_candidate(name) {
						continue
					}
					short := name.all_after_last('.')
					has_repeated_schema = has_repeated_schema || schema_names[short]
					schema_names[short] = true
				}
			}
			mut argument_groups := []string{}
			mut bare_attrs := []string{}
			for parts in parts_by_group {
				if parts.len == 0 {
					continue
				}
				if !has_repeated_schema && parts.all(is_bare_formatter_attribute(it)) {
					bare_attrs << parts
				} else {
					argument_groups << parts.join('; ')
				}
			}
			bare_attrs.sort()
			for group in argument_groups {
				g.writeln('@[${group}]')
			}
			if bare_attrs.len > 0 {
				g.writeln('@[${bare_attrs.join('; ')}]')
			}
			return
		}
	}
	attrs := (g.attrs[int(id)] or { []string{} }).filter(skip == '' || it != skip)
	if attrs.len > 0 {
		g.writeln('@[${attrs.join('; ')}]')
	}
}

fn formatter_attribute_groups(source string) []string {
	mut groups := []string{}
	mut start := -1
	mut depth := 0
	mut quote := u8(0)
	mut escaped := false
	for i := 0; i < source.len; i++ {
		c := source[i]
		if start < 0 {
			if c == `[` {
				start = if i > 0 && source[i - 1] == `@` { i - 1 } else { i }
				depth = 1
			}
			continue
		}
		if quote != 0 {
			if escaped {
				escaped = false
			} else if c == `\\` {
				escaped = true
			} else if c == quote {
				quote = 0
			}
			continue
		}
		if c == `'` || c == `"` {
			quote = c
		} else if c == `[` {
			depth++
		} else if c == `]` {
			depth--
			if depth == 0 {
				groups << source[start..i + 1].trim_space()
				start = -1
			}
		}
	}
	return groups
}

fn formatter_attribute_parts(group string) []string {
	open_index := group.index_u8(`[`)
	if open_index < 0 {
		return []
	}
	mut close_index := group.len
	for close_index > open_index + 1 && group[close_index - 1].is_space() {
		close_index--
	}
	if close_index <= open_index + 1 || group[close_index - 1] != `]` {
		return []
	}
	content := group[open_index + 1..close_index - 1]
	mut parts := []string{}
	mut start := 0
	mut paren_depth := 0
	mut bracket_depth := 0
	mut quote := u8(0)
	mut escaped := false
	for i := 0; i < content.len; i++ {
		c := content[i]
		if quote != 0 {
			if escaped {
				escaped = false
			} else if c == `\\` {
				escaped = true
			} else if c == quote {
				quote = 0
			}
			continue
		}
		if c == `'` || c == `"` {
			quote = c
		} else if c == `(` {
			paren_depth++
		} else if c == `)` {
			paren_depth--
		} else if c == `[` {
			bracket_depth++
		} else if c == `]` {
			bracket_depth--
		} else if (c == `;` || c == `,`) && paren_depth == 0 && bracket_depth == 0 {
			piece := content[start..i].trim_space()
			if piece.len > 0 {
				parts << piece
			}
			start = i + 1
		}
	}
	piece := content[start..].trim_space()
	if piece.len > 0 {
		parts << piece
	}
	return parts
}

fn is_bare_formatter_attribute(part string) bool {
	if part.len == 0 {
		return false
	}
	for c in part.bytes() {
		if !c.is_alnum() && c != `_` {
			return false
		}
	}
	return true
}

// Helpers --------------------------------------------------------------------

fn (g &Gen) stmt_source_span(n &flat.Node) (int, int) {
	if n.kind in [.expr_stmt, .assign, .selector_assign, .index_assign, .decl_assign, .return_stmt,
		.assert_stmt]
		&& n.children_count > 0 {
		mut start := n.pos.offset
		mut end := 0
		mut found := false
		for child_id in g.a.children_of(n) {
			child := g.a.node(child_id)
			if !child.pos.is_valid() {
				continue
			}
			if !found || child.pos.offset < start {
				start = child.pos.offset
			}
			end = int_max(end, child.pos.end)
			found = true
		}
		if found {
			return start, end
		}
	}
	return n.pos.offset, n.pos.end
}

fn (mut g Gen) emit_comments_before(limit int) {
	for g.comment_i < g.comments.len && g.comments[g.comment_i].pos.offset < limit {
		comment := g.comments[g.comment_i]
		is_inline := g.source_end >= 0
			&& g.source_line(g.source_end) == g.source_line(comment.pos.offset)
		if is_inline {
			mut removed_newlines := 0
			for g.out.len > 0 && g.out.last_n(1) == '\n' {
				g.out.go_back(1)
				removed_newlines++
			}
			g.on_newline = false
			if g.out.len > 0 && g.out.last_n(1) !in [' ', '\t', '\n'] {
				g.write(' ')
			}
			g.write_comment(comment.text)
			for _ in 1 .. removed_newlines {
				g.out.writeln('')
			}
		} else {
			if !g.on_newline && g.out.len > 0 {
				// An operator before the comment has written the space for its operand.
				for g.out.len > 0 && g.out.last_n(1) == ' ' {
					g.out.go_back(1)
				}
				g.writeln('')
			}
			// Only a genuinely empty line in the gap counts. Comparing line numbers alone
			// invented a blank line whenever something unwritten sat in between, such as the
			// `{` of a declaration whose header comment was already emitted.
			if g.source_end >= 0
				&& g.source_has_blank_line_between(g.source_end, comment.pos.offset)
				&& (g.out.len == 0 || !g.out.last_n(int_min(2, g.out.len)).ends_with('\n\n')) {
				g.out.writeln('')
			}
			g.write_comment(comment.text)
		}
		g.source_end = int_max(g.source_end, comment.pos.end)
		g.comment_i++
	}
}

fn (mut g Gen) emit_trailing_comments(end int) {
	mut prev_end := end
	for g.comment_i < g.comments.len {
		comment := g.comments[g.comment_i]
		if g.trailing_comment_limit >= 0 && comment.pos.offset >= g.trailing_comment_limit {
			return
		}
		if comment.pos.offset < prev_end || g.source_line(comment.pos.offset) != g.source_line(prev_end)
			|| comment.pos.offset > g.source.len
			|| g.source[prev_end..comment.pos.offset].trim_space().len > 0 {
			return
		}
		had_newline := g.out.len > 0 && g.out.last_n(1) == '\n'
		if had_newline {
			g.out.go_back(1)
			g.on_newline = false
		}
		if g.out.len > 0 && g.out.last_n(1) !in [' ', '\t', '\n'] {
			g.write(' ')
		}
		// A block comment with code after it on its closing line, as in `f(x /* c */, y)`,
		// stays inline when the caller has not already ended the statement with a newline.
		if !had_newline && comment.text.starts_with('/*') && g.code_follows_on_line(comment.pos.end) {
			g.write_inline_block_comment(comment.text)
		} else {
			g.write_comment(comment.text)
		}
		g.source_end = comment.pos.end
		prev_end = comment.pos.end
		g.comment_i++
	}
}

// write_inline_block_comment emits a block comment without a trailing newline so code that
// follows it on the same line stays on that line.
fn (mut g Gen) write_inline_block_comment(text string) {
	if !text.contains('\n') {
		g.write(text)
		return
	}
	lines := text.split('\n')
	for i, line in lines {
		if i == 0 {
			g.writeln(line)
		} else if i + 1 < lines.len {
			g.writeln_verbatim(line)
		} else {
			g.out.write_string(line)
			g.on_newline = false
		}
	}
}

// code_follows_on_line reports whether non-comment code follows `offset` on the same line,
// skipping any intervening whitespace and subsequent block comments.
fn (g &Gen) code_follows_on_line(offset int) bool {
	if offset < 0 || offset > g.source.len {
		return false
	}
	mut i := offset
	for i < g.source.len {
		ch := g.source[i]
		if ch == ` ` || ch == `\t` || ch == `\r` {
			i++
			continue
		}
		if ch == `\n` {
			return false
		}
		if ch == `/` && i + 1 < g.source.len && g.source[i + 1] == `/` {
			return false
		}
		if ch == `/` && i + 1 < g.source.len && g.source[i + 1] == `*` {
			mut depth := 1
			i += 2
			for i < g.source.len && depth > 0 {
				if g.source[i] == `/` && i + 1 < g.source.len && g.source[i + 1] == `*`
					&& !(i + 2 < g.source.len && g.source[i + 2] == `/`) {
					depth++
					i += 2
				} else if g.source[i] == `*` && i + 1 < g.source.len && g.source[i + 1] == `/` {
					depth--
					i += 2
				} else {
					i++
				}
			}
			if depth > 0 {
				return false
			}
			continue
		}
		return true
	}
	return false
}

fn (mut g Gen) emit_header_trailing_comments(header_end int, body_start int) {
	for g.comment_i < g.comments.len {
		comment := g.comments[g.comment_i]
		if comment.pos.offset < header_end || comment.pos.offset >= body_start
			|| g.source_line(comment.pos.offset) != g.source_line(header_end) {
			return
		}
		if g.out.len > 0 && g.out.last_n(1) !in [' ', '\t', '\n'] {
			g.write(' ')
		}
		g.write_comment(comment.text)
		g.source_end = int_max(g.source_end, comment.pos.end)
		g.comment_i++
	}
}

fn (mut g Gen) skip_comments_before(limit int) {
	for g.comment_i < g.comments.len && g.comments[g.comment_i].pos.offset < limit {
		g.source_end = int_max(g.source_end, g.comments[g.comment_i].pos.end)
		g.comment_i++
	}
}

fn (g &Gen) source_line(offset int) int {
	file := g.a.source_files[g.file_id] or { return 0 }
	return file.find_line(offset)
}

// source_line_start returns the offset of the first byte of the source line holding `offset`.
fn (g &Gen) source_line_start(offset int) int {
	if offset <= 0 || offset > g.source.len {
		return offset
	}
	return g.source[..offset].last_index_u8(`\n`) + 1
}

fn (g &Gen) source_span(start int, end int) ?string {
	if start < 0 || end < start || end > g.source.len {
		return none
	}
	return g.source[start..end]
}

fn (mut g Gen) write_comment(text string) {
	mut normalized := text
	if text.starts_with('//') && text.len > 2
		&& ((text[2] >= `a` && text[2] <= `z`) || (text[2] >= `A` && text[2] <= `Z`)
			|| (text[2] >= `0` && text[2] <= `9`)) {
		normalized = '// ${text[2..]}'
	}
	// A block comment inside `${...}` stays inline: a line break there would end the
	// line of a single-line string literal in the middle of its interpolation.
	if g.in_string_interp && normalized.starts_with('/*') && !normalized.contains('\n') {
		g.write(normalized)
		return
	}
	lines := normalized.split('\n')
	for i, line in lines {
		if i == lines.len - 1 && line == '' {
			continue
		}
		if i == 0 {
			g.writeln(line)
			continue
		}
		// A block comment's continuation lines already carry their own leading whitespace from
		// the source, so they are written through verbatim. Indenting them again would add a
		// level on every run and the formatter would never reach a fixed point.
		g.writeln_verbatim(line)
	}
}

struct VfmtDirective {
	is_off bool
	offset int
}

fn vfmt_directives(source string) []VfmtDirective {
	mut directives := []VfmtDirective{}
	mut file_set := token.FileSet.new()
	mut file := file_set.add_file('vfmt_source', source.len)
	file.index_lines(source)
	mut s := scanner.new_scanner(pref.new_preferences(), .scan_comments)
	s.init(file, source)
	for {
		tok := s.scan()
		if tok == .comment {
			text := s.lit.trim_space()
			if text.starts_with('// vfmt off') {
				directives << VfmtDirective{
					is_off: true
					offset: s.pos
				}
			} else if text.starts_with('// vfmt on') {
				directives << VfmtDirective{
					offset: s.pos
				}
			}
		}
		if tok == .eof {
			break
		}
	}
	return directives
}

fn vfmt_is_disabled_at(directives []VfmtDirective, offset int) bool {
	mut is_disabled := false
	for directive in directives {
		if directive.offset > offset {
			break
		}
		is_disabled = directive.is_off
	}
	return is_disabled
}

fn next_vfmt_directive(directives []VfmtDirective, offset int, is_off bool) ?VfmtDirective {
	for directive in directives {
		if directive.offset >= offset && directive.is_off == is_off {
			return directive
		}
	}
	return none
}

fn line_after(source string, offset int) int {
	return source.index_after('\n', offset) or { source.len - 1 } + 1
}

fn closing_lines_end(source string, offset int) int {
	mut pos := offset
	for pos < source.len {
		line_end := source.index_after('\n', pos) or { source.len }
		line := source[pos..line_end].trim_space()
		if line.len == 0 || line.bytes().any(it !in [`}`, `]`, `)`, `,`, `;`]) {
			break
		}
		pos = if line_end < source.len { line_end + 1 } else { source.len }
	}
	return pos
}

fn restore_vfmt_disabled_regions(formatted string, source string) string {
	source_directives := vfmt_directives(source)
	formatted_directives := vfmt_directives(formatted)
	mut source_pos := 0
	mut formatted_pos := 0
	mut out := strings.new_builder(formatted.len + source.len / 8)
	for {
		source_off := next_vfmt_directive(source_directives, source_pos, true) or { break }
		formatted_off := next_vfmt_directive(formatted_directives, formatted_pos, true) or { break }
		source_content := line_after(source, source_off.offset)
		formatted_content := line_after(formatted, formatted_off.offset)
		out.write_string(formatted[formatted_pos..formatted_content])
		source_on := next_vfmt_directive(source_directives, source_content, false) or {
			out.write_string(source[source_content..])
			return out.str()
		}
		formatted_on := next_vfmt_directive(formatted_directives, formatted_content, false) or {
			out.write_string(source[source_content..])
			return out.str()
		}
		mut source_resume := line_after(source, source_on.offset)
		mut formatted_resume := line_after(formatted, formatted_on.offset)
		source_resume = closing_lines_end(source, source_resume)
		formatted_resume = closing_lines_end(formatted, formatted_resume)
		for source_resume < source.len && source[source_resume] == `\n` {
			source_resume++
		}
		for formatted_resume < formatted.len && formatted[formatted_resume] == `\n` {
			formatted_resume++
		}
		out.write_string(source[source_content..source_resume])
		source_pos = source_resume
		formatted_pos = formatted_resume
	}
	out.write_string(formatted[formatted_pos..])
	return out.str()
}

fn (mut g Gen) expr_list(ids []flat.NodeId, sep string) {
	mut first := true
	for id in ids {
		if int(id) < 0 {
			continue
		}
		if !first {
			g.write(sep)
		}
		g.expr(id)
		first = false
	}
}

fn (g &Gen) is_empty(id flat.NodeId) bool {
	if int(id) < 0 {
		return true
	}
	return g.a.node(id).kind == .empty
}

@[inline]
fn (mut g Gen) write(str string) {
	if g.on_newline && g.indent > 0 {
		for _ in 0 .. g.indent {
			g.out.write_u8(`\t`)
		}
	}
	g.out.write_string(str)
	g.on_newline = false
}

// writeln_verbatim writes a line without the current indentation, for text that already carries
// its own.
fn (mut g Gen) writeln_verbatim(str string) {
	g.out.writeln(str)
	g.on_newline = true
}

@[inline]
fn (mut g Gen) writeln(str string) {
	// A blank separator line gets no indentation: writing it would leave a line of whitespace,
	// which V source never carries and which the next run reads back differently, so formatting
	// twice differed from once.
	if g.on_newline && g.indent > 0 && str.len > 0 {
		for _ in 0 .. g.indent {
			g.out.write_u8(`\t`)
		}
	}
	g.out.writeln(str)
	g.on_newline = true
}

// op_str returns the source spelling of a flat operator.
fn op_str(op flat.Op) string {
	return match op {
		.none { '' }
		.plus { '+' }
		.minus { '-' }
		.mul { '*' }
		.div { '/' }
		.mod { '%' }
		.eq { '==' }
		.ne { '!=' }
		.lt { '<' }
		.gt { '>' }
		.le { '<=' }
		.ge { '>=' }
		.amp { '&' }
		.pipe { '|' }
		.xor { '^' }
		.left_shift { '<<' }
		.right_shift { '>>' }
		.right_shift_unsigned { '>>>' }
		.logical_and { '&&' }
		.logical_or { '||' }
		.not { '!' }
		.bit_not { '~' }
		.assign { '=' }
		.plus_assign { '+=' }
		.minus_assign { '-=' }
		.mul_assign { '*=' }
		.div_assign { '/=' }
		.mod_assign { '%=' }
		.amp_assign { '&=' }
		.pipe_assign { '|=' }
		.xor_assign { '^=' }
		.left_shift_assign { '<<=' }
		.right_shift_assign { '>>=' }
		.right_shift_unsigned_assign { '>>>=' }
		.inc { '++' }
		.dec { '--' }
		.dot { '.' }
		.arrow { '<-' } // channel send/receive
		.gated_index { '#' }
		.power { '**' }
		.power_assign { '**=' }
	}
}

fn (g &Gen) string_literal_text(n &flat.Node) string {
	is_c_string := n.kind == .char_literal && n.value.starts_with('c:')
	prefix := if is_c_string {
		'c'
	} else if n.typ_text().starts_with('raw:') {
		'r'
	} else if n.typ_text().starts_with('js:') {
		'js'
	} else {
		''
	}
	mut start := n.pos.offset
	// The scanner starts C-string spans at the quote, unlike raw and JS strings.
	// Recover the adjacent prefix without changing scanner positions or synthesized nodes.
	if is_c_string && start > 0 && start < g.source.len
		&& g.source[start] in [`'`, `"`] && g.source[start - 1] == `c` {
		start--
	}
	if source := g.source_span(start, n.pos.end) {
		// Keep the original escapes, but normalize the delimiter, so that `'\0'` and
		// `'\x00'` both survive while `"text"` still becomes `'text'`.
		// Empty or non-literal spans can belong to synthesized nodes; use the fallback below.
		if source.len >= prefix.len + 2 && source.starts_with(prefix)
			&& source[prefix.len] in [`'`, `"`]
			&& source[source.len - 1] == source[prefix.len] {
			// A raw literal cannot escape its delimiter, so its quotes are part of
			// what it can hold and are kept as written, as they were before.
			if n.typ_text().starts_with('raw:') {
				return source
			}
			return requote_literal_text(source, prefix.len)
		}
	}
	if is_c_string {
		return c_string_literal_text(n.value)
	}
	if n.typ_text().starts_with('raw:') {
		quote := if n.typ_text().ends_with('"') { '"' } else { "'" }
		return 'r${quote}${n.value}${quote}'
	}
	if n.typ_text().starts_with('js:') {
		return 'js${quote_string(n.value)}'
	}
	return quote_string(n.value)
}

// preferred_quote picks the delimiter for a literal body: single quotes, unless
// the body holds a `'` but no `"`. `quote_string` and `string_interp` follow the
// same rule, so plain and interpolated literals are spelled consistently.
fn preferred_quote(body string) u8 {
	return if body.contains("'") && !body.contains('"') { `"` } else { `'` }
}

// requote_literal_text re-emits an escaped literal's own source spelling under
// the preferred delimiter. Only the quote escaping is rewritten: every other
// escape, including `\0` vs `\x00` and hex or Unicode forms, is copied byte for
// byte. `prefix_len` is the length of a `c` or `js` prefix.
fn requote_literal_text(source string, prefix_len int) string {
	old_quote := source[prefix_len]
	body := source[prefix_len + 1..source.len - 1]
	new_quote := preferred_quote(body)
	if new_quote == old_quote {
		return source
	}
	quote := new_quote.ascii_str()
	return source[..prefix_len] + quote + requote_literal_body(body, old_quote, new_quote) + quote
}

// requote_literal_body rewrites the quote escaping of a literal body written between
// `old_quote` delimiters for `new_quote` ones, copying every other escape unchanged.
fn requote_literal_body(body string, old_quote u8, new_quote u8) string {
	if new_quote == old_quote {
		return body
	}
	mut b := strings.new_builder(body.len + 8)
	mut i := 0
	for i < body.len {
		c := body[i]
		if c == `\\` && i + 1 < body.len {
			next := body[i + 1]
			// The former delimiter no longer needs escaping; `\\` and every other
			// escape sequence keep their original spelling.
			if next != old_quote {
				b.write_u8(c)
			}
			b.write_u8(next)
			i += 2
			continue
		}
		if c == new_quote {
			b.write_u8(`\\`)
		}
		b.write_u8(c)
		i++
	}
	return b.str()
}

// quote_string wraps a decoded string-literal value in quotes, preferring
// single quotes and falling back to double quotes when the value contains a
// `'` but no `"`. The contents are re-escaped because the parser stores fully
// decoded values.
fn quote_string(s string) string {
	if s.contains("'") && !s.contains('"') {
		return '"${escape_string(s, `"`)}"'
	}
	return "'${escape_string(s, `'`)}'"
}

fn c_string_literal_text(value string) string {
	raw := value.all_after('c:')
	// C-string nodes retain source escapes rather than a fully decoded value. Normalize quote
	// escapes before choosing a delimiter, while protecting literal doubled backslashes.
	unescaped := raw.replace('\\\\', '\x01').replace_each(["\\'", "'", '\\"', '"'])
	quote := if unescaped.contains("'") && !unescaped.contains('"') { '"' } else { "'" }
	escaped := unescaped.replace_each(['\x01', '\\\\', quote, '\\${quote}'])
	return 'c${quote}${escaped}${quote}'
}

// escape_string re-escapes a decoded string/char value for emission inside a
// literal delimited by `quote`. `$` is always escaped so a literal dollar is
// never reinterpreted as interpolation.
fn escape_string(s string, quote u8) string {
	mut b := strings.new_builder(s.len + 8)
	for c in s {
		match c {
			`\\` {
				b.write_string('\\\\')
			}
			`$` {
				b.write_string('\\\$')
			}
			`\n` {
				b.write_string('\\n')
			}
			`\r` {
				b.write_string('\\r')
			}
			`\t` {
				b.write_string('\\t')
			}
			7 {
				b.write_string('\\a')
			}
			8 {
				b.write_string('\\b')
			}
			11 {
				b.write_string('\\v')
			}
			12 {
				b.write_string('\\f')
			}
			else {
				// NUL is written as `\\x00`, never `\\0`: `u8.hex()` always emits two digits, so
				// the escape cannot absorb a following character, whereas `\\0` before an octal
				// digit re-parses as one octal escape and silently changes the string's bytes
				// (`'x\\x0041y'` would come back as `'x\\041y'`, i.e. `x!y`).
				if c < 32 || c == 127 {
					b.write_string('\\x${c.hex()}')
				} else if c == quote {
					b.write_u8(`\\`)
					b.write_u8(c)
				} else {
					b.write_u8(c)
				}
			}
		}
	}
	return b.str()
}

// access_label maps a struct field flag code (from generic_params()[0]) to its
// section keyword. Codes: `m`=mut, `p`=pub, `g`=global, `o`=module.
fn access_label(flags string) string {
	if flags.contains('g') {
		return '__global'
	}
	if flags.contains('o') {
		return 'module'
	}
	has_mut := flags.contains('m')
	has_pub := flags.contains('p')
	if has_pub && has_mut {
		return 'pub mut'
	}
	if has_pub {
		return 'pub'
	}
	if has_mut {
		return 'mut'
	}
	return ''
}

fn demangle_formatter_local_types(typ string) string {
	marker := '@local@'
	if !typ.contains(marker) {
		return typ
	}
	mut out := strings.new_builder(typ.len)
	mut i := 0
	for i < typ.len {
		marker_start := typ.index_after(marker, i) or {
			out.write_string(typ[i..])
			break
		}
		out.write_string(typ[i..marker_start])
		i = marker_start + marker.len
		for i < typ.len && is_type_ident_char(typ[i]) {
			i++
		}
	}
	return out.str()
}

fn (mut g Gen) format_anon_aggregate_source(source string) string {
	lines := source.split('\n')
	if lines.len <= 1 {
		return source
	}
	mut line_starts := []int{cap: lines.len}
	mut offset := 0
	for line in lines {
		line_starts << offset
		offset += line.len + 1
	}
	mut line_depths := []int{len: lines.len, init: g.indent}
	mut protected_lines := []bool{len: lines.len}
	mut file_set := token.FileSet.new()
	mut file := file_set.add_file('anonymous_aggregate', source.len)
	file.index_lines(source)
	mut s := scanner.new_scanner(pref.new_preferences(),
		scanner.Mode.scan_comments | scanner.Mode.skip_interpolation)
	s.init(file, source)
	mut line_nr := 0
	mut depth := g.indent
	for {
		tok := s.scan()
		for line_nr + 1 < lines.len && line_starts[line_nr + 1] <= s.pos {
			line_nr++
			line_depths[line_nr] = depth
		}
		if tok in [.string, .comment] {
			// Continuation whitespace belongs to the literal or comment, not the aggregate.
			mut continuation := line_nr + 1
			for continuation < lines.len && line_starts[continuation] < s.offset {
				protected_lines[continuation] = true
				continuation++
			}
		} else if tok == .lcbr {
			depth++
		} else if tok == .rcbr {
			depth--
		}
		if tok == .eof {
			break
		}
	}
	mut out := strings.new_builder(source.len)
	out.write_string(lines[0] + '\n')
	for i in 1 .. lines.len {
		trimmed := lines[i].trim_left(' \t')
		if protected_lines[i] {
			out.write_string(lines[i])
		} else if trimmed.len > 0 {
			mut indent := line_depths[i]
			section := trimmed.all_before(':').fields().join(' ')
			if trimmed.starts_with('}') || (trimmed.contains(':') && section in ['pub', 'pub mut',
				'pub module_mut', 'mut', '__global', 'module']) {
				indent--
			}
			out.write_string('\t'.repeat(int_max(0, indent)) + trimmed)
		}
		if i < lines.len - 1 {
			out.write_string('\n')
		}
	}
	return out.str()
}

fn (mut g Gen) type_text(typ string) string {
	demangled := demangle_formatter_local_types(typ)
	mut expanded := demangled
	if g.formatter_types.len > 0 {
		mut out := strings.new_builder(demangled.len)
		mut i := 0
		for i < demangled.len {
			if is_type_ident_char(demangled[i]) {
				start := i
				for i < demangled.len && is_type_ident_char(demangled[i]) {
					i++
				}
				name := demangled[start..i]
				if source := g.formatter_types[name] {
					formatted_source := g.format_anon_aggregate_source(source.text)
					out.write_string(formatted_source)
					g.skip_comments_in_source(source.start, source.end)
					g.source_end = int_max(g.source_end, source.end)
				} else {
					out.write_string(name)
				}
				continue
			}
			out.write_u8(demangled[i])
			i++
		}
		expanded = out.str()
	}
	if !g.is_new_int || (!g.is_translated && !g.in_c_function) || !expanded.contains('int') {
		return restore_fn_type_space(expanded)
	}
	mut out := strings.new_builder(expanded.len)
	mut i := 0
	for i < expanded.len {
		if i + 3 <= expanded.len && expanded[i..i + 3] == 'int'
			&& (i == 0 || !is_type_ident_char(expanded[i - 1]))
			&& (i + 3 == expanded.len || !is_type_ident_char(expanded[i + 3]))
			&& !type_ident_is_qualified(expanded, i) {
			out.write_string('i32')
			i += 3
			continue
		}
		out.write_u8(expanded[i])
		i++
	}
	return restore_fn_type_space(out.str())
}

// restore_fn_type_space rewrites `fn(` back to `fn (`. The type system spells a function type
// without the space internally, but V source style keeps it — `type Cb = fn (int) int`, and the
// same in field, parameter and return positions — so a type rendered straight from the internal
// name would reformat every function type in the file.
fn restore_fn_type_space(typ string) string {
	if !typ.contains('fn(') {
		return typ
	}
	mut out := strings.new_builder(typ.len + 4)
	mut i := 0
	for i < typ.len {
		// Only a standalone `fn` introduces a function type; `myfn(` is an ordinary name.
		if typ[i] == `f` && i + 3 <= typ.len && typ[i + 1] == `n` && typ[i + 2] == `(`
			&& (i == 0 || !is_type_ident_char(typ[i - 1])) {
			out.write_string('fn (')
			i += 3
			continue
		}
		out.write_u8(typ[i])
		i++
	}
	return out.str()
}

fn (mut g Gen) skip_comments_in_source(start int, end int) {
	if g.comment_i < g.comments.len && g.comments[g.comment_i].pos.offset < start {
		return
	}
	for g.comment_i < g.comments.len && g.comments[g.comment_i].pos.offset < end {
		g.source_end = int_max(g.source_end, g.comments[g.comment_i].pos.end)
		g.comment_i++
	}
}

fn is_type_ident_char(c u8) bool {
	return c == `_` || (c >= `0` && c <= `9`) || (c >= `A` && c <= `Z`) || (c >= `a` && c <= `z`)
}

fn type_ident_is_qualified(typ string, start int) bool {
	mut i := start
	for i > 0 {
		i--
		if typ[i] in [` `, `\t`, `\r`, `\n`] {
			continue
		}
		return typ[i] == `.`
	}
	return false
}

// tag_has reports whether a comma-joined struct tag string contains `name`.
fn tag_has(tags string, name string) bool {
	for part in tags.split(',') {
		if part.trim_space() == name {
			return true
		}
	}
	return false
}

// tag_value returns the value of a `key=value` entry in a comma-joined tag
// string, or '' when absent.
fn tag_value(tags string, key string) string {
	for part in tags.split(',') {
		p := part.trim_space()
		if p.starts_with('${key}=') {
			return p.all_after('${key}=')
		}
	}
	return ''
}

// parse_assign_meta decodes an assignment node's `value` field into an optional
// leading modifier keyword and the number of left-hand-side targets.
fn parse_assign_meta(value string) (string, int) {
	mut v := value
	mut modifier := ''
	for m in ['static', 'shared', 'atomic', 'volatile'] {
		if v == m {
			return m, 1
		}
		if v.starts_with('${m}:') {
			modifier = m
			v = v.all_after('${m}:')
			break
		}
	}
	if v.len == 0 {
		return modifier, 1
	}
	if v[0] >= `0` && v[0] <= `9` {
		return modifier, v.int()
	}
	return modifier, 1
}

// select_branch_cond_count returns how many leading children of a select branch
// are conditions (the remainder is the branch body).
fn select_branch_cond_count(value string) int {
	return match true {
		value == 'recv' || value == 'recv_assign' || value.starts_with('recv_compound') { 2 }
		value == '' { 1 }
		else { 0 }
	}
}
