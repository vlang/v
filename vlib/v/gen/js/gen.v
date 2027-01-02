module js

import os
import strings
import v.flat
import v.token
import v.types

// gen.v is the V3 JavaScript backend. Like the WASM backend's `Gen` it walks
// the flat AST directly and emits text (JavaScript instead of a binary
// module). Generics, sum types, interfaces, methods and comptime-heavy
// constructs are out of scope for now; the backend targets plain functions
// over ints, floats, bools and strings plus `println`/`print`/`eprintln`,
// verbatim `JS.eval` payloads and module-qualified calls.
//
// Reachability mirrors the WASM backend: main-module functions seed the
// output and direct calls pull in further functions, so builtin helpers that
// are never called are not emitted. Non-main functions are mangled as
// `mod__name` (the flat namespace has no modules); method declarations are
// skipped because call sites spell them as `obj.method()` with no static
// target to attach.
//
// JSDoc output lives in `jsdoc.v`. Every emitted function gets a synthesized
// block when `enable_doc` is set (off under `-prod` or `-d no_jsdoc`); the
// driver sets the flag right after `Gen.new`, mirroring the V1 default.

// js_reserved lists ECMAScript reserved words plus well-known globals that
// user identifiers must not shadow. Kept in sync with the V1 backend list.
const js_reserved = ['await', 'break', 'case', 'catch', 'class', 'const', 'continue', 'debugger',
	'default', 'delete', 'do', 'else', 'enum', 'export', 'extends', 'finally', 'for', 'function',
	'if', 'implements', 'import', 'in', 'instanceof', 'interface', 'let', 'new', 'package', 'private',
	'protected', 'public', 'return', 'static', 'super', 'switch', 'this', 'throw', 'try', 'typeof',
	'var', 'void', 'while', 'with', 'yield', 'Number', 'String', 'Boolean', 'Array', 'Map', 'document',
	'Promise', 'Math', 'console', 'process']

// print_fns are intercepted for host output and never emitted as functions.
const print_fns = ['println', 'print', 'eprintln', 'eprint']

struct ExportedGlobal {
	alias   string
	fn_name string
	line    int
}

@[heap]
pub struct Gen {
mut:
	a          &flat.FlatAst      = unsafe { nil }
	tc         &types.TypeChecker = unsafe { nil }
	used_fns   map[string]bool
	out        strings.Builder
	doc        &JsDoc = unsafe { nil }
	warnings   []string
	cur_module string
	// candidates maps `module::name` to the flat node index of every
	// non-generic function declaration, in source order (cand_order).
	candidates map[string]int
	cand_order []string
	// structs maps `module::Type` to its fields in declaration order.
	structs map[string][]DocField
	// struct_order preserves declaration order for deterministic output.
	struct_order []string
	// used_structs marks structs referenced by annotations, so builtin
	// internals that no annotation names are not emitted as interfaces.
	used_structs map[string]bool
	// enums maps `module::Enum` to its variants in declaration order.
	enums map[string][]EnumVariant
	// enum_order preserves declaration order for deterministic output.
	enum_order []string
	// used_enums marks enums actually referenced, so builtin enums that no
	// reachable function touches are not emitted.
	used_enums map[string]bool
	// modules holds every non-main module key seen during collection, for
	// module-qualified value resolution (`mymod__Color`).
	modules map[string]bool
	// emitted marks reachable JS names before emission so forward calls
	// resolve; done tracks names already written to skip duplicates.
	emitted  map[string]bool
	done     map[string]bool
	has_main bool
	// top_level_stmts are the statements outside functions of the main module, which a program
	// without a `main` function runs in its place.
	top_level_stmts []flat.NodeId
	// Only emit storage referenced by reachable functions.
	globals      map[string]flat.NodeId
	used_globals map[string]flat.NodeId
	// Main-module global callbacks backed by hoisted function declarations.
	exported_globals map[string]ExportedGlobal
	// for_temp numbers generated temporaries (`__for_it0`, `__match1`, …).
	for_temp int
	// init_calls holds the JS names of reached zero-parameter `init`
	// functions. Imported modules sort before the main module (best-effort
	// dependency order), like the C path's `_vinit`.
	init_calls []string
	// source_tests has the candidate keys of the `test_*` functions that a
	// source file in a named module declares.
	source_tests map[string]bool
pub mut:
	// enable_doc gates JSDoc emission. The driver sets it after `Gen.new`:
	// off under `-prod` or `-d no_jsdoc`, mirroring the V1 default.
	enable_doc bool = true
	// es_version is the ECMAScript target the output must run on. The driver
	// sets it from `-es <version>`; `.latest` emits the modern spelling of
	// every construct (see es.v for the lowering table).
	es_version EsVersion = .latest
	// Source statements lowered to BigInt before implicit string conversions.
	integer_statements map[u64]string
	// is_typescript switches the output from JavaScript to TypeScript:
	// function signatures and `let` bindings carry explicit type
	// annotations. The `v.gen.ts` wrapper enables it; the driver selects it
	// for `-b ts`.
	is_typescript bool
	// is_test switches the entrypoint from `main()` to calling every reached
	// `test_*` function of the main module, or of the source file when that
	// one is in a named module. The driver sets it for test commands; a
	// throwing assert then fails the run with a nonzero exit.
	is_test bool
	// sourcemap, when true, emits a `.map` file next to the output and a
	// `//# sourceMappingURL=` comment, mapping generated lines back to the
	// original V source. Enabled by default; disable with `-d no_sourcemap`.
	sourcemap bool = true
	// source_file is the main V input the map names and embeds. The driver
	// sets it; the flat AST alone cannot tell the user's file from builtin ones.
	source_file string
	// sourcemap_lines records, for each emitted output line, the 1-based V
	// source line it came from (0 = unknown). It is parallel to `out`.
	sourcemap_lines []int
	// current_src_line is the V source line the next emitted output line maps
	// to. Emit helpers update it from the node they are processing.
	current_src_line int
}

pub fn Gen.new(a &flat.FlatAst, tc &types.TypeChecker, used_fns map[string]bool) &Gen {
	mut g := &Gen{
		a:        a
		tc:       tc
		used_fns: used_fns
		out:      strings.new_builder(1024)
	}
	g.doc = new_jsdoc(&g.out)
	return g
}

pub fn (g &Gen) warnings_list() []string {
	return g.warnings
}

fn (mut g Gen) warn(msg string) {
	g.warnings << msg
}

// gen collects candidate functions, prunes to the reachable set and emits
// one JavaScript function per reached V function, then invokes reached
// zero-parameter `init` functions and `main` (or the `test_*` functions in
// test mode).
pub fn (mut g Gen) gen() {
	g.collect_candidates()
	g.collect_top_level_stmts()
	reached := g.reachable()
	if os.getenv('VJS_DUMP_FLAT') != '' {
		for idx in reached {
			eprintln('--- flat fn ${g.a.nodes[idx].value} ---')
			g.a.print_tree(flat.NodeId(idx), 0)
		}
	}
	for idx in reached {
		name := g.fn_js_name(g.cand_module(idx), g.a.nodes[idx].value)
		g.emitted[name] = true
	}
	mut last_ns := '#none#'
	for idx in reached {
		node := g.a.nodes[idx]
		mod := g.cand_module(idx)
		if mod != last_ns {
			if g.enable_doc {
				ns := if mod == '' { 'main' } else { mod }
				g.doc.gen_namespace(ns)
				g.sync_doc_lines()
			}
			last_ns = mod
		}
		g.emit_fn(idx, node, mod)
	}
	g.emit_top_level_main()
	// Type and enum declarations come after the functions that reference
	// them: only referenced enums are emitted, and calls run last anyway.
	if g.is_typescript {
		g.emit_struct_interfaces()
	}
	g.emit_enums()
	g.emit_globals()
	g.emit_exported_globals()
	for name in g.init_calls {
		g.writeln('${name}();')
	}
	if g.is_test {
		for idx in reached {
			node := g.a.nodes[idx]
			mod := g.cand_module(idx)
			if (mod == '' && node.value.starts_with('test_'))
				|| g.source_tests[fn_key(mod, node.value)] {
				name := g.fn_js_name(mod, node.value)
				g.writeln('${name}();')
			}
		}
	} else if g.has_main {
		g.writeln('main();')
	}
}

// writeln appends a line to the output and records the current V source line
// for the sourcemap. All emitters go through this so every output line gets a
// mapping entry.
pub fn (mut g Gen) writeln(s string) {
	g.out.writeln(s)
	g.sourcemap_lines << g.current_src_line
}

// sync_doc_lines records sourcemap entries for the lines JSDoc wrote directly
// to the output builder, which bypasses writeln's bookkeeping.
fn (mut g Gen) sync_doc_lines() {
	for _ in 0 .. g.doc.take_written_lines() {
		g.sourcemap_lines << g.current_src_line
	}
}

// source_line returns the 1-based V source line for a position, mirroring
// TypeChecker.import_line_number.
pub fn (g &Gen) source_line(pos token.Pos) int {
	file := g.a.source_files[pos.id] or { return 0 }
	source := g.tc.source_texts_by_file[file.name] or { return 0 }
	end := int(pos.offset)
	if end < 0 || end > source.len {
		return 0
	}
	mut line := 1
	for ch in source[..end] {
		if ch == 10 {
			line++
		}
	}
	return line
}

// write serializes the emitted JavaScript to `path` and, when sourcemaps are
// enabled, writes a companion `.map` file plus a sourceMappingURL comment.
pub fn (mut g Gen) write(path string) ! {
	if !g.is_test && !g.has_main {
		return error('program must define a main function')
	}
	mut content := g.out.str()
	if g.sourcemap {
		if !content.ends_with('\n') {
			content += '\n'
		}
		content += '//# sourceMappingURL=' + os.file_name(path) + '.map\n'
	}
	os.write_file(path, content)!
	if g.sourcemap {
		os.write_file(path + '.map', g.render_sourcemap(path))!
	}
}

// render_sourcemap builds the JSON sourcemap for the emitted output. The
// `sources`/`sourcesContent` entries name and embed the V input, so a debugger
// can show it without reading the original file; mappings are line-level.
pub fn (g &Gen) render_sourcemap(path string) string {
	mut source_name := os.file_name(path)
	mut source_text := ''
	if g.source_file != '' {
		source_name = os.file_name(g.source_file)
		source_text = os.read_file(g.source_file) or { '' }
	}
	mut b := strings.new_builder(256 + source_text.len)
	b.writeln('{')
	b.writeln('  "version": 3,')
	b.writeln('  "file": "${json_escape_string(os.file_name(path))}",')
	b.writeln('  "sourceRoot": "",')
	b.writeln('  "sources": ["${json_escape_string(source_name)}"],')
	b.writeln('  "sourcesContent": ["${json_escape_string(source_text)}"],')
	b.writeln('  "names": [],')
	b.writeln('  "mappings": "${g.encode_mappings()}"')
	b.writeln('}')
	return b.str()
}

// json_escape_string escapes `s` for a JSON string literal, as the sourcemap's
// file/sources/sourcesContent entries need.
pub fn json_escape_string(s string) string {
	mut out := strings.new_builder(s.len + 8)
	for ch in s {
		if ch == `"` {
			out.write_string('\\"')
		} else if ch == `\\` {
			out.write_string('\\\\')
		} else if ch == `\n` {
			out.write_string('\\n')
		} else if ch == `\r` {
			out.write_string('\\r')
		} else if ch == `\t` {
			out.write_string('\\t')
		} else if ch < 0x20 {
			out.write_string('\\u${ch:04x}')
		} else {
			out.write_u8(ch)
		}
	}
	return out.str()
}

// encode_mappings turns sourcemap_lines into the VLQ-encoded mappings string.
// Each output line becomes one line in `mappings` (separated by `;`); a known
// source line emits a single segment `AAAA`-style delta, unknown lines emit an
// empty segment list.
pub fn (g &Gen) encode_mappings() string {
	mut out := strings.new_builder(g.sourcemap_lines.len * 8)
	mut prev_src := 0
	mut prev_gen_col := 0
	for i, src in g.sourcemap_lines {
		if i > 0 {
			out.write_string(';')
		}
		if src > 0 {
			// One segment: generated col 0, source index 0, source line delta,
			// source col 0. VLQ values are deltas from the previous segment.
			delta_src := src - prev_src
			out.write_string(vlq_encode_value(0 - prev_gen_col)) // generated column
			out.write_string(vlq_encode_value(0)) // source index
			out.write_string(vlq_encode_value(delta_src)) // source line delta
			out.write_string(vlq_encode_value(0)) // source column
			prev_src = src
			prev_gen_col = 0
		}
	}
	return out.str()
}

// vlq_encode_value encodes a single signed integer in VLQ (base64) form, as
// used by sourcemaps. Negative values are encoded with the sign in bit 0.
pub fn vlq_encode_value(n int) string {
	mut value := if n < 0 { ((-n) << 1) | 1 } else { n << 1 }
	mut out := strings.new_builder(4)
	for {
		mut digit := value & 0x1f
		value >>= 5
		if value > 0 {
			digit |= 0x20 // continuation bit
		}
		out.write_string(vlq_char(digit))
		if value == 0 {
			break
		}
	}
	return out.str()
}

// vlq_char maps a 6-bit value to its sourcemap alphabet character.
pub fn vlq_char(v int) string {
	alphabet := 'ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/'
	if v >= 0 && v < alphabet.len {
		return alphabet[v..v + 1]
	}
	return 'A'
}

// ---- reachability ----

// fn_key joins a normalized module key and a function name.
fn fn_key(module_ string, name string) string {
	return '${module_}::${name}'
}

// norm_mod_key maps main-module spellings to the empty key.
fn norm_mod_key(module_ string) string {
	if module_ == '' || module_ == 'main' {
		return ''
	}
	return module_
}

// cand_module recovers the normalized module key of a candidate by scanning
// for its key. Candidates are few; clarity beats an extra index here.
fn (g &Gen) cand_module(idx int) string {
	for key in g.cand_order {
		if g.candidates[key] == idx {
			return key.all_before('::')
		}
	}
	return ''
}

// is_method reports whether a declaration is a method (`Type.name`).
// Methods emit as static functions (`Type__method`) taking the receiver as
// their first parameter; call sites rewrite through the receiver's type.
fn is_method(node flat.Node) bool {
	return node.value.contains('.')
}

// split_type_name splits a possibly module-qualified type name
// (`mymod.Point`, `Point`) into its module and bare parts.
fn split_type_name(tname string) (string, string) {
	clean := tname.trim_string_left('&').trim_string_left('?').trim_string_left('!')
	if clean.contains('.') {
		return clean.all_before_last('.'), clean.all_after_last('.')
	}
	return '', clean
}

fn (mut g Gen) collect_candidates() {
	source_path := if g.is_test { os.real_path(g.source_file) } else { '' }
	mut in_source_file := false
	mut cur_module := ''
	for i in 0 .. g.a.nodes.len {
		node := g.a.nodes[i]
		match node.kind {
			.file {
				cur_module = ''
				in_source_file = g.is_test && os.real_path(node.value) == source_path
			}
			.module_decl {
				cur_module = node.value
				if norm_mod_key(cur_module) != '' {
					g.modules[norm_mod_key(cur_module)] = true
				}
			}
			.global_decl {
				if norm_mod_key(cur_module) == '' {
					g.collect_exported_global(i, node)
				}
				for id in g.a.children_of(&node) {
					field := g.a.node(id)
					if field.kind == .field_decl {
						g.globals[fn_key(norm_mod_key(cur_module), field.value)] = id
					}
				}
			}
			.fn_decl {
				if node.value == '' {
					continue
				}
				if node.generic_params().len > 0 {
					continue
				}
				key := fn_key(norm_mod_key(cur_module), node.value)
				if key !in g.candidates {
					g.candidates[key] = i
					g.cand_order << key
				}
				if in_source_file && norm_mod_key(cur_module) != ''
					&& node.value.starts_with('test_') {
					g.source_tests[key] = true
				}
			}
			.struct_decl {
				if node.value == '' {
					continue
				}
				key := fn_key(norm_mod_key(cur_module), node.value)
				if key !in g.structs {
					mut fields := []DocField{}
					for f in 0 .. node.children_count {
						field := g.a.child_node(&node, f)
						if field.kind != .field_decl || field.value == '' {
							continue
						}
						fields << DocField{
							name: js_name(field.value)
							typ:  flat.source_type_name(field.typ)
						}
					}
					g.structs[key] = fields
					g.struct_order << key
				}
			}
			.enum_decl {
				if node.value == '' {
					continue
				}
				key := fn_key(norm_mod_key(cur_module), node.value)
				if key !in g.enums {
					mut variants := []EnumVariant{}
					mut next := 0
					for f in 0 .. node.children_count {
						field := g.a.child_node(&node, f)
						if field.kind != .enum_field || field.value == '' {
							continue
						}
						value := if field.children_count > 0 {
							vallit := g.a.child_node(field, 0)
							if vallit.kind == .int_literal {
								vallit.value.int()
							} else {
								g.warn('unsupported enum value: ${vallit.kind}')
								next
							}
						} else {
							next
						}
						variants << EnumVariant{
							name:  js_name(field.value)
							value: value
						}
						next = value + 1
					}
					g.enums[key] = variants
					g.enum_order << key
				}
			}
			else {}
		}
	}
}

// By the time the JS generator runs, the transformer has hoisted an
// anonymous function initializer and left its identifier on the field.
fn (mut g Gen) collect_exported_global(idx int, node flat.Node) {
	for attr in g.tc.declaration_attributes[idx] {
		if attr.all_before(':').trim_space() != 'export' {
			continue
		}
		for i in 0 .. node.children_count {
			field := g.a.child_node(&node, i)
			if field.kind != .field_decl || field.children_count != 1 {
				continue
			}
			init := g.a.child_node(field, 0)
			if init.kind != .ident {
				continue
			}
			alias := if attr.contains(':') {
				attr.all_after(':').trim_space().trim('\'"')
			} else {
				field.value
			}
			g.exported_globals[field.value] = ExportedGlobal{
				alias:   alias
				fn_name: g.fn_js_name('', init.value)
				line:    g.source_line(field.pos)
			}
		}
	}
}

// selector_module_name returns the module of `base.Type`. The checker names the module of a type
// that an import selects over one of the own module with a marker, where the source has no name.
fn (g &Gen) selector_module_name(base &flat.Node) string {
	if !flat.is_import_marker_name(base.value) {
		return base.value
	}
	return norm_mod_key(g.tc.imported_module_for_ident(base) or {
		flat.written_import_name(base.value)
	})
}

fn (mut g Gen) ident_name(written_name string) string {
	name := flat.written_import_name(written_name)
	if g.cur_module == '' && name in g.exported_globals {
		return '\$global.${name}'
	}
	return g.register_global(g.cur_module, name) or { js_name(name) }
}

fn (mut g Gen) register_global(module_ string, name string) ?string {
	id := g.globals[fn_key(module_, name)] or { return none }
	// Avoid strict-mode restrictions and preserve the built-in undefined value.
	storage := if module_ == '' && name in ['arguments', 'eval', 'undefined'] {
		'${name}\$'
	} else {
		g.fn_js_name(module_, js_name(name))
	}
	g.used_globals[storage] = id
	return storage
}

fn (mut g Gen) selector_global(base &flat.Node, name string) ?string {
	if g.globals.len == 0 {
		return none
	}
	mod := g.tc.imported_module_for_ident(base) or { return none }
	return g.register_global(mod, name)
}

// Declare storage before any module init runs, including globals first
// referenced by an assignment in init itself.
fn (mut g Gen) emit_globals() {
	for name, id in g.used_globals {
		field := g.a.node(id)
		g.current_src_line = g.source_line(field.pos)
		typ := flat.source_type_name(field.typ)
		value := if field.children_count > 0 {
			g.gen_expr(g.a.child(field, 0))
		} else if typ == 'rune' {
			'0'
		} else if typ.starts_with('&') || typ.ends_with('ptr') {
			'null'
		} else {
			g.zero_value_of(typ, 0)
		}
		g.writeln('${g.decl_keyword(false)} ${name} = ${value};')
	}
}

// Both names must keep pointing to the same mutable callback, including
// when the host replaces it before the next call from V.
fn (mut g Gen) emit_exported_globals() {
	mut started := false
	for name, global in g.exported_globals {
		if global.fn_name !in g.emitted {
			g.warn('unsupported global initializer: ${name}')
			continue
		}
		g.current_src_line = global.line
		if !started {
			annotation := if g.is_typescript { ': any' } else { '' }
			g.writeln('${g.decl_keyword(true)} \$global${annotation} = {};')
			started = true
		}
		storage := '\$global.__v_${js_name(name)}'
		g.writeln('${storage} = ${global.fn_name};')
		for target in ['\$global', 'globalThis'] {
			key := escape_js_string(if target == 'globalThis' { global.alias } else { name })
			g.writeln("Object.defineProperty(${target}, '${key}', {")
			g.writeln('  get: function() { return ${storage}; },')
			g.writeln('  set: function(value) { ${storage} = value; }')
			g.writeln('});')
		}
	}
}

// reachable returns reachable candidate node indices in source order:
// main-module functions plus every zero-parameter `init` (they run before
// `main`, dependencies first), then breadth-first over direct call edges.
fn (mut g Gen) reachable() []int {
	mut reached := map[string]bool{}
	mut work := []string{}
	for key in g.cand_order {
		if key.starts_with('::') || g.source_tests[key] {
			reached[key] = true
			work << key
			continue
		}
		if key.ends_with('::init') && g.is_zero_param_init(g.candidates[key]) {
			reached[key] = true
			work << key
		}
	}
	for id in g.top_level_stmts {
		for callee in g.called_candidate_keys(g.a.nodes[int(id)], '') {
			if callee !in reached {
				reached[callee] = true
				work << callee
			}
		}
	}
	for work.len > 0 {
		key := work.pop()
		idx := g.candidates[key]
		node := g.a.nodes[idx]
		mod := key.all_before('::')
		for callee in g.called_candidate_keys(node, mod) {
			if callee !in reached {
				reached[callee] = true
				work << callee
			}
		}
	}
	mut out := []int{}
	for key in g.cand_order {
		if reached[key] {
			out << g.candidates[key]
		}
	}
	return out
}

// is_zero_param_init reports whether the candidate is a parameterless
// `init` function. Such functions run automatically before `main`.
fn (g &Gen) is_zero_param_init(idx int) bool {
	node := g.a.nodes[idx]
	if node.value != 'init' {
		return false
	}
	for i in 0 .. node.children_count {
		if g.a.child_node(&node, i).kind == .param {
			return false
		}
	}
	return true
}

// called_candidate_keys returns the candidate keys directly called inside a
// function body: intercepted print calls and method calls contribute none.
fn (mut g Gen) called_candidate_keys(node flat.Node, cur_mod string) []string {
	mut keys := []string{}
	g.collect_call_keys(node, cur_mod, mut keys)
	return keys
}

fn (mut g Gen) collect_call_keys(node flat.Node, cur_mod string, mut keys []string) {
	if node.kind == .call && node.children_count > 0 {
		callee := g.a.child_node(&node, 0)
		if callee.kind == .ident {
			if callee.value !in print_fns && !g.is_intercepted_call(callee.value, cur_mod) {
				if key := g.resolve_ident_call(callee.value, cur_mod) {
					keys << key
				}
			}
		} else if callee.kind == .selector && callee.children_count > 0 {
			base_id := g.a.child(callee, 0)
			base := g.a.nodes[int(base_id)]
			if base.kind == .ident {
				_, key := g.resolve_selector_target(base, base_id, callee.value, cur_mod)
				if key != '' {
					keys << key
				}
			}
		}
	}
	for i in 0 .. node.children_count {
		cid := g.a.child(&node, i)
		if int(cid) >= 0 {
			g.collect_call_keys(g.a.nodes[int(cid)], cur_mod, mut keys)
		}
	}
}

// is_intercepted_call reports whether the emitter handles this callee
// without its declaration (runtime helpers and builtin-type methods), so no
// reachability edge is needed. User same-module and main-module functions
// always win and keep their edges.
fn (mut g Gen) is_intercepted_call(name string, cur_mod string) bool {
	for m in [cur_mod, ''] {
		key := fn_key(m, name)
		if key in g.candidates && !key.all_after('::').contains('.') {
			return false
		}
	}
	if name in ['new_map', 'map__set', 'map__get', 'array_get', 'array_set', 'array_push'] {
		return true
	}
	typepart, method, ok := split_qualified_name(name)
	if !ok {
		return false
	}
	if (method == 'plus' && typepart in ['string', 'array'])
		|| (method == '+' && typepart == 'string') {
		return true
	}
	if method == 'autostr' {
		return true
	}
	if typepart == 'string' || typepart.starts_with('[]') || typepart.starts_with('map[') {
		return true
	}
	if method == 'str'
		&& typepart in ['int', 'i8', 'i16', 'i32', 'i64', 'u8', 'u16', 'u32', 'u64', 'f32', 'f64',
			'bool', 'rune', 'char', 'int_literal', 'float_literal', 'usize', 'isize'] {
		return true
	}
	return false
}

// split_qualified_name splits `Type.method` / `Type__method` spellings.
fn split_qualified_name(name string) (string, string, bool) {
	if name.contains('.') {
		return name.all_before_last('.'), name.all_after_last('.'), true
	}
	if name.contains('__') {
		return name.all_before_last('__'), name.all_after_last('__'), true
	}
	return '', '', false
}

// resolve_ident_call maps a call name to a candidate key: same module first,
// then the main module, then any module (the import case).
fn (g &Gen) resolve_ident_call(name string, cur_mod string) ?string {
	k1 := fn_key(cur_mod, name)
	if k1 in g.candidates {
		return k1
	}
	k2 := fn_key('', name)
	if k2 in g.candidates {
		return k2
	}
	// Lowered calls to methods from imported modules arrive as mod.Type.method.
	if name.contains('.') {
		receiver := name.all_before_last('.')
		if receiver.contains('.') {
			return g.resolve_struct_method(receiver, name.all_after_last('.'), cur_mod)
		}
	}
	for key in g.cand_order {
		if key.ends_with('::${name}') && !key.all_after('::').contains('.') {
			return key
		}
	}
	return none
}

// ---- functions ----

fn (mut g Gen) emit_fn(idx int, node flat.Node, module_ string) {
	g.current_src_line = g.source_line(node.pos)
	name := g.fn_js_name(module_, node.value)
	if name in g.done {
		g.warn('duplicate function: ${name}')
		return
	}
	g.done[name] = true
	if module_ == '' && node.value == 'main' {
		g.has_main = true
	}
	if node.value == 'init' {
		// A zero-parameter init runs before `main`, like `_vinit`. Reached
		// inits of every module are recorded; imported modules sort before
		// the main module so dependencies initialize first.
		mut nparams := 0
		for i in 0 .. node.children_count {
			if g.a.child_node(&node, i).kind == .param {
				nparams++
			}
		}
		if nparams == 0 {
			if module_ == '' {
				g.init_calls << name
			} else {
				g.init_calls.prepend(name)
			}
		}
	}
	g.cur_module = module_
	mut params := []DocParam{}
	mut js_params := []string{}
	for i in 0 .. node.children_count {
		p := g.a.child_node(&node, i)
		if p.kind != .param || p.value == '' {
			continue
		}
		pname := js_name(p.value)
		ptyp_name := flat.source_type_name(p.typ)
		ptyp := js_type(ptyp_name)
		params << DocParam{
			name: pname
			typ:  ptyp
		}
		if g.is_typescript {
			if ptyp_name == '' {
				js_params << pname
			} else {
				js_params << '${pname}: ${g.ts_spelling(ptyp_name)}'
			}
		} else {
			js_params << pname
		}
	}
	if g.enable_doc {
		// Keep the V doc comments above the synthesized block.
		for comment in g.leading_doc_comments(node) {
			for line in comment.split_into_lines() {
				g.writeln(line)
			}
		}
		g.doc.gen_fn(name, params, js_type(flat.source_type_name(node.typ)),
			g.decl_is_deprecated(idx))
		g.sync_doc_lines()
	}
	if g.is_typescript {
		g.writeln('function ${name}(${js_params.join(', ')}): ${g.ts_spelling(flat.source_type_name(node.typ))} {')
	} else {
		g.writeln('function ${name}(${js_params.join(', ')}) {')
	}
	for i in 0 .. node.children_count {
		child := g.a.child_node(&node, i)
		if child.kind == .param {
			continue
		}
		g.gen_stmt(g.a.child(&node, i), '  ')
	}
	g.writeln('}')
	g.writeln('')
}

// collect_top_level_stmts records the statements outside functions of the program.
fn (mut g Gen) collect_top_level_stmts() {
	if g.is_test || fn_key('', 'main') in g.candidates {
		return
	}
	for i in g.a.user_code_start .. g.a.nodes.len {
		if g.a.nodes[i].kind != .file {
			continue
		}
		file := g.a.nodes[i]
		mut module_ := ''
		mut stmts := []flat.NodeId{}
		for child_id in g.a.children_of(&file) {
			child := g.a.node(child_id)
			if child.kind == .module_decl {
				module_ = norm_mod_key(child.value)
			} else if int(child_id) >= g.a.user_code_start && g.is_top_level_stmt(child_id) {
				stmts << child_id
			}
		}
		if module_ == '' {
			g.top_level_stmts << stmts
		}
	}
}

// is_top_level_stmt reports whether a node outside functions runs code, rather than declares.
fn (g &Gen) is_top_level_stmt(id flat.NodeId) bool {
	node := g.a.node(id)
	return match node.kind {
		.expr_stmt, .assign, .decl_assign, .selector_assign, .index_assign, .for_stmt,
		.for_in_stmt, .if_expr,
		.assert_stmt, .defer_stmt, .label_stmt {
			true
		}
		.block, .comptime_if {
			g.a.children_of(node).any(g.is_top_level_stmt(it))
		}
		else {
			false
		}
	}
}

// emit_top_level_main emits the `main` function of a program without one.
fn (mut g Gen) emit_top_level_main() {
	if g.top_level_stmts.len == 0 {
		return
	}
	g.has_main = true
	g.cur_module = ''
	g.writeln(if g.is_typescript { 'function main(): void {' } else { 'function main() {' })
	for id in g.top_level_stmts {
		g.gen_top_level_stmt(id)
	}
	g.writeln('}')
	g.writeln('')
}

fn (mut g Gen) gen_top_level_stmt(id flat.NodeId) {
	node := g.a.nodes[int(id)]
	// The selected branch of a compile time `$if` shares the scope of `main`.
	if node.kind in [.block, .comptime_if] && !node.opens_top_level_scope() {
		for child_id in g.a.children_of(&node) {
			if g.is_top_level_stmt(child_id) {
				g.gen_top_level_stmt(child_id)
			}
		}
		return
	}
	g.gen_stmt(id, '  ')
}

// decl_is_deprecated reports whether the declaration at `idx` carries a
// `@[deprecated]` attribute, which the parser mirrors onto the node.
fn (g &Gen) decl_is_deprecated(idx int) bool {
	return g.a.nodes[idx].is_deprecated()
}

// leading_doc_comments returns the source comments written directly above a
// declaration, so its synthesized JSDoc can keep the author's text. The parser
// collects comments for js/ts builds; the gap test stops at a blank line, at
// code, or at a comment that does not start its line.
fn (g &Gen) leading_doc_comments(node flat.Node) []string {
	mut result := []string{}
	source := g.a.source_texts[node.pos.id] or { return result }
	mut cursor := int(node.pos.offset)
	mut candidates := []flat.Comment{}
	for comment in g.a.comments {
		if comment.pos.id == node.pos.id && int(comment.pos.end) <= cursor {
			candidates << comment
		}
	}
	mut leading := []string{}
	for i := candidates.len - 1; i >= 0; i-- {
		comment := candidates[i]
		start := int(comment.pos.offset)
		end := int(comment.pos.end)
		if start < 0 || end > source.len || end > cursor {
			break
		}
		// A declaration's position starts at its name, so measure to the
		// start of its line: only whitespace may sit between it and the
		// comment above (one newline, no blank line).
		next_line_start := source[..cursor].last_index_u8(`\n`) + 1
		if end > next_line_start {
			break
		}
		gap := source[end..next_line_start]
		if gap.trim_space() != '' || gap.count('\n') > 1 {
			break
		}
		line_start := source[..start].last_index_u8(`\n`) + 1
		if source[line_start..start].trim_space() != '' {
			break
		}
		leading << comment.text.trim_right('\n')
		cursor = start
	}
	for i := leading.len - 1; i >= 0; i-- {
		result << leading[i]
	}
	return result
}

// fn_js_name mangles a candidate to its JavaScript name: plain for main,
// `mod__name` otherwise, with `.` (method receivers: `Type.method`) folded
// to `__` and generic spellings sanitized (`Box[int].get` becomes a valid
// identifier). The module may be in either raw or normalized form.
fn (g &Gen) fn_js_name(module_ string, name string) string {
	safe := js_sanitize(name.replace('.', '__'))
	mod := norm_mod_key(module_)
	if mod == '' {
		return safe
	}
	return '${js_name(mod.replace('.', '__'))}__${safe}'
}

// js_sanitize replaces characters that are invalid in JavaScript identifiers
// (generic spellings like `Box[int]`) with underscores.
fn js_sanitize(name string) string {
	mut out := name
	for ch in ['[', ']', ',', ' ', '?', '!', '&', '*', '<', '>', '|'] {
		out = out.replace(ch, '_')
	}
	return js_name(out)
}

// ---- statements ----

// integer_statement_key identifies the statement `node` of the checked main function.
// A transform may renumber nodes, so the key is made of its source file and byte offset. The
// offset of an expression statement can be the one of the next statement: tell them apart.
pub fn integer_statement_key(node &flat.Node) u64 {
	kind := if node.kind == .expr_stmt { u64(1) << 63 } else { u64(0) }
	return kind | (u64(u32(node.pos.id)) << 32) | u64(u32(node.pos.offset))
}

fn (mut g Gen) gen_stmt(id flat.NodeId, indent string) {
	if int(id) < 0 {
		return
	}
	node := g.a.nodes[int(id)]
	g.current_src_line = g.source_line(node.pos)
	if code := g.integer_statements[integer_statement_key(&node)] {
		for line in code.split_into_lines() {
			g.writeln(indent + line)
		}
		return
	}
	match node.kind {
		.expr_stmt {
			if node.children_count > 0 {
				expr := g.gen_expr(g.a.child(&node, 0))
				g.writeln('${indent}${expr};')
			}
		}
		.return_stmt {
			if node.children_count > 0 {
				expr := g.gen_expr(g.a.child(&node, 0))
				g.writeln('${indent}return ${expr};')
			} else {
				g.writeln('${indent}return;')
			}
		}
		.decl_assign {
			value := g.assign_str(&node, true)
			g.writeln('${indent}${g.decl_keyword(false)} ${value};')
		}
		.assign {
			value := g.assign_str(&node, false)
			g.writeln('${indent}${value};')
		}
		.index_assign {
			g.writeln('${indent}${g.gen_index_assign(node)};')
		}
		.selector_assign {
			g.writeln('${indent}${g.gen_selector_assign(node)};')
		}
		.block {
			g.writeln('${indent}{')
			for i in 0 .. node.children_count {
				g.gen_stmt(g.a.child(&node, i), indent + '  ')
			}
			g.writeln('${indent}}')
		}
		.if_expr {
			g.gen_if(node, indent)
		}
		.for_stmt {
			g.gen_for(node, indent)
		}
		.break_stmt {
			g.writeln('${indent}break;')
		}
		.continue_stmt {
			g.writeln('${indent}continue;')
		}
		.for_in_stmt {
			g.gen_for_in(node, indent)
		}
		.match_stmt {
			g.gen_match(node, indent)
		}
		.assert_stmt {
			if node.children_count > 0 {
				cond := g.gen_expr(g.a.child(&node, 0))
				g.writeln('${indent}if (!(${cond})) { throw new Error("assert failed"); }')
			}
		}
		else {
			g.warn('unsupported statement: ${node.kind}')
			g.writeln('${indent}// unsupported statement: ${node.kind}')
		}
	}
}

// assign_str renders `x = value`, honoring compound assignment (`+=`, …).
// Only single-target assignments are supported for now. In TypeScript mode a
// declaration (`declare`) also carries the declared type (`x: T = value`).
fn (mut g Gen) assign_str(node &flat.Node, declare bool) string {
	if node.children_count < 2 {
		g.warn('unsupported assignment shape')
		return 'undefined = undefined'
	}
	mut target := g.a.child_node(node, 0)
	// A value has no address in JavaScript, so `*name = value` assigns to the name itself.
	for (target.kind == .paren || (target.kind == .prefix && target.op == .mul))
		&& target.children_count == 1 {
		target = g.a.child_node(target, 0)
	}
	if target.kind != .ident {
		g.warn('unsupported assignment target: ${target.kind}')
		return 'undefined = undefined'
	}
	value := g.gen_expr(g.a.child(node, node.children_count - 1))
	name := if declare { js_name(target.value) } else { g.ident_name(target.value) }
	return g.named_assignment(node, name, value, declare)
}

fn (mut g Gen) named_assignment(node &flat.Node, name string, value string, declare bool) string {
	op := assign_op(node.op)
	if op == '' {
		g.warn('unsupported assignment operator: ${node.op}')
		return 'undefined = undefined'
	}
	if node.op == .div_assign && g.is_integer_type(g.a.child(node, 0)) {
		return '${name} = ${integer_quotient(name, value)}'
	}
	if g.is_typescript && declare && op == '=' {
		if tann := g.ts_decl_type(g.a.child(node, node.children_count - 1)) {
			return '${name}: ${tann} = ${value}'
		}
	}
	return '${name} ${op} ${value}'
}

// ts_spelling maps a V type spelling to a TypeScript annotation, falling
// back to `any` for unknown spellings so the output always parses.
fn (mut g Gen) ts_spelling(raw string) string {
	clean := raw.trim_space()
	if clean == '' || clean == 'void' || clean.starts_with('&') {
		return 'void'
	}
	nullable := clean.starts_with('?') || clean.starts_with('!')
	mut tclean := clean.trim_string_left('?').trim_string_left('!').trim_string_left('&')
	if tclean == '' {
		return 'any'
	}
	mapped := js_type(tclean)
	mut tann := ''
	if mapped in ['number', 'string', 'boolean', 'Array', 'Object', 'any'] {
		tann = mapped
	} else if tclean.starts_with('[') {
		tann = 'Array'
	} else if named := g.ts_named_type(tclean) {
		tann = named
	} else {
		tann = 'any'
	}
	if nullable {
		tann += ' | null'
	}
	return tann
}

// ts_decl_type maps an initializer to its TypeScript annotation, or none when
// the type is unknown, void, or has no named TS form.
fn (mut g Gen) ts_decl_type(id flat.NodeId) ?string {
	if int(id) < 0 {
		return none
	}
	raw := g.base_type_name(id).trim_space()
	if raw == '' || raw == 'void' || raw.starts_with('&') {
		return none
	}
	nullable := raw.starts_with('?') || raw.starts_with('!')
	clean := raw.trim_string_left('?').trim_string_left('!').trim_string_left('&')
	if clean == '' || clean == 'void' {
		return none
	}
	mapped := js_type(clean)
	mut tann := ''
	if mapped in ['number', 'string', 'boolean', 'Array', 'Object', 'any'] {
		tann = mapped
	} else if clean.starts_with('[') {
		tann = 'Array'
	} else if named := g.ts_named_type(clean) {
		tann = named
	} else {
		return none
	}
	if nullable {
		tann += ' | null'
	}
	return tann
}

// ts_named_type maps a type name to its declared TypeScript name (struct
// interface or enum), or none when the backend declares no such type.
fn (mut g Gen) ts_named_type(clean string) ?string {
	if skey := g.resolve_struct_key(clean, g.cur_module) {
		g.used_structs[skey] = true
		return g.fn_js_name(skey.all_before('::'), skey.all_after('::'))
	}
	for key in g.enum_order {
		mod := key.all_before('::')
		name := key.all_after('::')
		if clean == name || clean == '${mod}.${name}' {
			g.used_enums[key] = true
			return g.fn_js_name(mod, name)
		}
	}
	return none
}

// gen_index_assign renders `arr[i] = v`. Lowered index writes carry the
// index expression and the value as their two children.
fn (mut g Gen) gen_index_assign(node flat.Node) string {
	if node.children_count < 2 {
		g.warn('unsupported index assignment shape')
		return 'undefined = undefined'
	}
	target := g.a.child_node(&node, 0)
	if target.kind != .index || target.children_count < 2 {
		g.warn('unsupported index assignment target: ${target.kind}')
		return 'undefined = undefined'
	}
	base := g.gen_expr(g.a.child(target, 0))
	index := g.gen_expr(g.a.child(target, 1))
	value := g.gen_expr(g.a.child(&node, node.children_count - 1))
	if node.op == .div_assign && g.is_integer_type(g.a.child(&node, 0)) {
		arr := '\$arr${g.for_temp}'
		idx := '\$idx${g.for_temp}'
		g.for_temp++
		lhs := '${arr}[${idx}]'
		return '${g.decl_keyword(true)} ${arr} = ${base}, ${idx} = ${index}; ${lhs} = ${integer_quotient(lhs, value)}'
	}
	op := assign_op(node.op)
	if op == '' {
		g.warn('unsupported indexed assignment operator: ${node.op}')
		return 'undefined = undefined'
	}
	return '${base}[${index}] ${op} ${value}'
}

// gen_selector_assign renders `obj.field = v`, with the selector and the
// value as its two children.
fn (mut g Gen) gen_selector_assign(node flat.Node) string {
	if node.children_count < 2 {
		g.warn('unsupported selector assignment shape')
		return 'undefined = undefined'
	}
	target := g.a.child_node(&node, 0)
	if target.kind != .selector || target.children_count < 1 {
		g.warn('unsupported selector assignment target: ${target.kind}')
		return 'undefined = undefined'
	}
	base_id := g.a.child(target, 0)
	if name := g.selector_global(g.a.node(base_id), target.value) {
		value := g.gen_expr(g.a.child(&node, node.children_count - 1))
		return g.named_assignment(&node, name, value, false)
	}
	base := g.gen_expr(base_id)
	value := g.gen_expr(g.a.child(&node, node.children_count - 1))
	return '${base}.${js_name(target.value)} = ${value}'
}

// assign_op maps flat assignment operators to their JS spellings.
fn assign_op(op flat.Op) string {
	match op {
		.none, .assign {
			return '='
		}
		.plus_assign {
			return '+='
		}
		.minus_assign {
			return '-='
		}
		.mul_assign {
			return '*='
		}
		.div_assign {
			return '/='
		}
		.mod_assign {
			return '%='
		}
		.amp_assign {
			return '&='
		}
		.pipe_assign {
			return '|='
		}
		.xor_assign {
			return '^='
		}
		.left_shift_assign {
			return '<<='
		}
		.right_shift_assign {
			return '>>='
		}
		.right_shift_unsigned_assign {
			return '>>>='
		}
		else {
			return ''
		}
	}
}

fn (mut g Gen) gen_if(node flat.Node, indent string) {
	if node.children_count < 2 {
		g.warn('unsupported if shape')
		return
	}
	cond := g.gen_expr(g.a.child(&node, 0))
	g.writeln('${indent}if (${cond}) {')
	then_block := g.a.child_node(&node, 1)
	for i in 0 .. then_block.children_count {
		g.gen_stmt(g.a.child(then_block, i), indent + '  ')
	}
	if node.children_count > 2 {
		else_id := g.a.child(&node, 2)
		if int(else_id) >= 0 {
			else_node := g.a.nodes[int(else_id)]
			if else_node.kind == .if_expr {
				// Nested `else { if ... }` keeps indentation trivially
				// correct and is semantically identical to `else if`.
				g.writeln('${indent}} else {')
				g.gen_if(else_node, indent + '  ')
				g.writeln('${indent}}')
				return
			} else if else_node.kind == .block {
				g.writeln('${indent}} else {')
				for i in 0 .. else_node.children_count {
					g.gen_stmt(g.a.child(&else_node, i), indent + '  ')
				}
			}
		}
	}
	g.writeln('${indent}}')
}

// gen_body_stmts emits a body that is either a block or a single statement.
fn (mut g Gen) gen_body_stmts(id flat.NodeId, indent string) {
	g.gen_body_list([id], indent)
}

// gen_body_list emits statement lists whose members are blocks or single
// statements (loop and match bodies).
fn (mut g Gen) gen_body_list(ids []flat.NodeId, indent string) {
	for id in ids {
		if int(id) < 0 {
			continue
		}
		node := g.a.nodes[int(id)]
		if node.kind == .block {
			for i in 0 .. node.children_count {
				g.gen_stmt(g.a.child(&node, i), indent)
			}
		} else {
			g.gen_stmt(id, indent)
		}
	}
}

// gen_for_in renders `for x in arr`, `for i, x in arr`, `for k, v in m`,
// `for c in string` and `for i in lo..hi`. The iterated value binds once to
// a temp so side-effecting expressions evaluate a single time.
fn (mut g Gen) gen_for_in(node flat.Node, indent string) {
	if node.children_count < 4 {
		g.warn('unsupported for-in shape')
		g.writeln('${indent}// unsupported for-in statement')
		return
	}
	b1 := g.a.child_node(&node, 0)
	b2 := g.a.child_node(&node, 1)
	iter_id := g.a.child(&node, 2)
	iter_node := g.a.nodes[int(iter_id)]
	if b1.kind != .ident {
		g.warn('unsupported for-in binder')
		g.writeln('${indent}// unsupported for-in statement')
		return
	}
	// Body statements are children 3..n, like C-style for loops.
	mut body_ids := []flat.NodeId{}
	for i in 3 .. node.children_count {
		body_ids << g.a.child(&node, i)
	}
	has_val := b2.kind == .ident
	b1name := js_name(b1.value)
	iter := g.gen_expr(iter_id)
	tmp := '__for_it${g.for_temp}'
	g.for_temp++
	head := '${indent}${g.decl_keyword(true)} ${tmp} = ${iter};'
	if iter_node.kind == .range && iter_node.children_count >= 2 {
		lo := g.gen_expr(g.a.child(&iter_node, 0))
		hi := g.gen_expr(g.a.child(&iter_node, 1))
		g.writeln(head)
		g.writeln('${indent}for (${g.decl_keyword(false)} ${b1name} = ${lo}; ${b1name} < ${hi}; ${b1name}++) {')
		g.gen_body_list(body_ids, indent + '  ')
		g.writeln('${indent}}')
		return
	}
	tname := g.base_type_name(iter_id).trim_space()
	if iter_node.kind == .array_literal || tname.starts_with('[') {
		g.writeln(head)
		if has_val {
			vname := js_name(b2.value)
			g.writeln('${indent}for (${g.decl_keyword(false)} ${b1name} = 0; ${b1name} < ${tmp}.length; ${b1name}++) {')
			g.writeln('${indent}  ${g.decl_keyword(true)} ${vname} = ${tmp}[${b1name}];')
			g.gen_body_list(body_ids, indent + '  ')
			g.writeln('${indent}}')
		} else if g.es_version.at_least(.es2015) {
			g.writeln('${indent}for (const ${b1name} of ${tmp}) {')
			g.gen_body_list(body_ids, indent + '  ')
			g.writeln('${indent}}')
		} else {
			g.writeln('${indent}for (var __for_i${g.for_temp} = 0; __for_i${g.for_temp} < ${tmp}.length; __for_i${g.for_temp}++) {')
			g.writeln('${indent}  var ${b1name} = ${tmp}[__for_i${g.for_temp}];')
			g.gen_body_list(body_ids, indent + '  ')
			g.writeln('${indent}}')
			g.for_temp++
		}
		return
	}
	if iter_node.kind == .map_init || tname.starts_with('map[') {
		g.writeln(head)
		if g.es_version.at_least(.es2015) {
			if has_val {
				vname := js_name(b2.value)
				g.writeln('${indent}for (const ${b1name} of Object.keys(${tmp})) {')
				g.writeln('${indent}  const ${vname} = ${tmp}[${b1name}];')
				g.gen_body_list(body_ids, indent + '  ')
				g.writeln('${indent}}')
			} else {
				g.writeln('${indent}for (const ${b1name} of Object.keys(${tmp})) {')
				g.gen_body_list(body_ids, indent + '  ')
				g.writeln('${indent}}')
			}
		} else {
			g.writeln('${indent}var __for_keys${g.for_temp} = Object.keys(${tmp});')
			g.writeln('${indent}for (var __for_i${g.for_temp} = 0; __for_i${g.for_temp} < __for_keys${g.for_temp}.length; __for_i${g.for_temp}++) {')
			g.writeln('${indent}  var ${b1name} = __for_keys${g.for_temp}[__for_i${g.for_temp}];')
			if has_val {
				vname := js_name(b2.value)
				g.writeln('${indent}  var ${vname} = ${tmp}[${b1name}];')
			}
			g.gen_body_list(body_ids, indent + '  ')
			g.writeln('${indent}}')
			g.for_temp++
		}
		return
	}
	if iter_node.kind == .string_literal || tname == 'string' {
		g.writeln(head)
		if has_val {
			vname := js_name(b2.value)
			g.writeln('${indent}for (${g.decl_keyword(false)} ${b1name} = 0; ${b1name} < ${tmp}.length; ${b1name}++) {')
			g.writeln('${indent}  ${g.decl_keyword(true)} ${vname} = ${tmp}.charCodeAt(${b1name});')
			g.gen_body_list(body_ids, indent + '  ')
			g.writeln('${indent}}')
		} else {
			g.writeln('${indent}for (${g.decl_keyword(false)} __for_i${g.for_temp} = 0; __for_i${g.for_temp} < ${tmp}.length; __for_i${g.for_temp}++) {')
			g.writeln('${indent}  ${g.decl_keyword(true)} ${b1name} = ${tmp}.charCodeAt(__for_i${g.for_temp});')
			g.gen_body_list(body_ids, indent + '  ')
			g.writeln('${indent}}')
			g.for_temp++
		}
		return
	}
	g.warn('unsupported for-in over: ${tname}')
	g.writeln('${indent}// unsupported for-in statement')
}

// gen_match renders a match statement as an if/else chain over strict
// equality, evaluating the subject once. Range patterns map to bounds
// checks; type patterns (sum types) stay unsupported.
fn (mut g Gen) gen_match(node flat.Node, indent string) {
	if node.children_count < 2 {
		g.warn('unsupported match shape')
		g.writeln('${indent}// unsupported match statement')
		return
	}
	subj_id := g.a.child(&node, 0)
	tmp := '__match${g.for_temp}'
	g.for_temp++
	g.writeln('${indent}${g.decl_keyword(true)} ${tmp} = ${g.gen_expr(subj_id)};')
	mut first := true
	for b in 1 .. node.children_count {
		branch_id := g.a.child(&node, b)
		branch := g.a.nodes[int(branch_id)]
		if branch.kind != .match_branch || branch.children_count < 1 {
			g.warn('unsupported match branch')
			continue
		}
		if branch.value == 'else' {
			g.writeln('${indent}} else {')
			g.gen_body_stmts(g.a.child(&branch, 0), indent + '  ')
			continue
		}
		mut conds := []string{}
		mut ok := true
		for p in 0 .. branch.children_count - 1 {
			pat_id := g.a.child(&branch, p)
			pat := g.a.nodes[int(pat_id)]
			if pat.kind == .range && pat.children_count >= 2 {
				lo := g.gen_expr(g.a.child(&pat, 0))
				hi := g.gen_expr(g.a.child(&pat, 1))
				op := if pat.value == '..' { '<' } else { '<=' }
				conds << '(${tmp} >= ${lo} && ${tmp} ${op} ${hi})'
				continue
			}
			if pat.kind == .ident && g.is_type_pattern(pat.value) {
				g.warn('unsupported match type pattern: ${pat.value}')
				ok = false
				break
			}
			conds << '${tmp} === ${g.gen_expr(pat_id)}'
		}
		if !ok || conds.len == 0 {
			continue
		}
		prefix := if first { 'if' } else { '} else if' }
		first = false
		g.writeln('${indent}${prefix} (${conds.join(' || ')}) {')
		g.gen_body_stmts(g.a.child(&branch, branch.children_count - 1), indent + '  ')
	}
	if !first {
		g.writeln('${indent}}')
	}
}

// is_type_pattern reports whether an identifier names a type (sum-type match
// arms), as opposed to a value such as a constant.
fn (g &Gen) is_type_pattern(name string) bool {
	if name in ['int', 'i8', 'i16', 'i32', 'i64', 'u8', 'u16', 'u32', 'u64', 'f32', 'f64', 'bool',
		'string', 'rune', 'any'] {
		return true
	}
	if _ := g.resolve_struct_key(name, '') {
		return true
	}
	for key in g.enum_order {
		if key.all_after('::') == name {
			return true
		}
	}
	return false
}

fn (mut g Gen) gen_for(node flat.Node, indent string) {
	// for_stmt children: init, cond, post, body...
	if node.children_count < 4 {
		g.warn('unsupported for shape')
		g.writeln('${indent}// unsupported for statement')
		return
	}
	init_node := g.a.child_node(&node, 0)
	mut init := ''
	if init_node.kind != .empty {
		if init_node.kind == .decl_assign {
			init = '${g.decl_keyword(false)} ' + g.assign_str(init_node, true)
		} else if init_node.kind == .assign || init_node.kind == .expr_stmt {
			init = g.assign_str(init_node, false)
		}
	}
	cond_node := g.a.nodes[int(g.a.child(&node, 1))]
	mut cond := ''
	if cond_node.kind != .empty {
		cond = g.gen_expr(g.a.child(&node, 1))
	}
	post_node := g.a.child_node(&node, 2)
	mut post := ''
	if post_node.kind != .empty {
		if post_node.kind == .assign || post_node.kind == .decl_assign {
			post = g.assign_str(post_node, false)
		} else {
			post = g.gen_expr(g.a.child(&node, 2))
		}
	}
	g.writeln('${indent}for (${init}; ${cond}; ${post}) {')
	for i in 3 .. node.children_count {
		g.gen_stmt(g.a.child(&node, i), indent + '  ')
	}
	g.writeln('${indent}}')
}

// ---- expressions ----

fn (mut g Gen) gen_expr(id flat.NodeId) string {
	if int(id) < 0 {
		return 'undefined'
	}
	node := g.a.nodes[int(id)]
	match node.kind {
		.expr_stmt {
			// Expression wrappers appear in loop headers and other value
			// positions; unwrap to the inner expression.
			if node.children_count < 1 {
				return 'undefined'
			}
			return g.gen_expr(g.a.child(&node, 0))
		}
		.int_literal, .float_literal, .bool_literal {
			return node.value
		}
		.char_literal {
			return "'${escape_js_string(node.value)}'"
		}
		.string_literal {
			return "'${escape_js_string(node.value)}'"
		}
		.nil_literal {
			return 'null'
		}
		.none_expr {
			return 'undefined'
		}
		.ident {
			return g.ident_name(node.value)
		}
		.infix {
			return g.gen_infix(id, node)
		}
		.prefix {
			if node.children_count < 1 {
				return 'undefined'
			}
			// Address-of and dereference are no-ops in JavaScript: values
			// have no addresses, and every access is already by reference.
			if node.op in [.amp, .mul] {
				return g.gen_expr(g.a.child(&node, 0))
			}
			return prefix_op(node.op) + g.gen_expr(g.a.child(&node, 0))
		}
		.postfix {
			if node.children_count < 1 {
				return 'undefined'
			}
			return g.gen_expr(g.a.child(&node, 0)) + postfix_op(node.op)
		}
		.paren {
			if node.children_count < 1 {
				return 'undefined'
			}
			inner := g.gen_expr(g.a.child(&node, 0))
			return '(${inner})'
		}
		.call {
			return g.gen_call(node)
		}
		.selector {
			if node.children_count < 1 {
				return js_name(node.value)
			}
			base_id := g.a.child(&node, 0)
			base_node := g.a.nodes[int(base_id)]
			if storage := g.selector_global(&base_node, node.value) {
				return storage
			}
			if base_node.kind == .ident {
				module_name := g.selector_module_name(&base_node)
				if module_name in g.modules {
					g.mark_enum_use_in(module_name, node.value)
					return '${js_name(module_name)}__${js_name(node.value)}'
				}
			}
			base := g.gen_expr(base_id)
			if base_node.kind == .ident {
				g.mark_enum_use(base_node.value)
			}
			return '${base}.${g.selector_field(base_id, node.value)}'
		}
		.index {
			if node.children_count < 2 {
				return 'undefined'
			}
			base_id := g.a.child(&node, 0)
			base := g.gen_expr(base_id)
			index := g.gen_expr(g.a.child(&node, 1))
			// V strings index to bytes (`u8`); a JavaScript string indexes to
			// one-character strings, so numeric byte contexts need charCodeAt.
			// The checker only accepts numeric operands against bytes, which
			// makes this mapping correct for every valid program.
			if g.is_string_type(base_id) {
				return '${base}.charCodeAt(${index})'
			}
			return '${base}[${index}]'
		}
		.cast_expr, .as_expr {
			if node.children_count < 1 {
				return 'undefined'
			}
			return g.gen_expr(g.a.child(&node, 0))
		}
		.or_expr {
			// `x or { ... }` unwraps to x when no error; the default block is
			// a statement and has no expression form in JS.
			if node.children_count < 1 {
				return 'undefined'
			}
			return g.gen_expr(g.a.child(&node, 0))
		}
		.block {
			// Single-expression blocks (e.g. `unsafe { nil }` nil pointers)
			// unwrap; anything larger has no expression form in JS.
			if node.children_count != 1 {
				g.warn('unsupported block expression')
				return 'undefined'
			}
			return g.gen_expr(g.a.child(&node, 0))
		}
		.array_literal {
			mut elems := []string{}
			for i in 0 .. node.children_count {
				elems << g.gen_expr(g.a.child(&node, i))
			}
			return '[${elems.join(', ')}]'
		}
		.struct_init {
			return g.gen_struct_init(node)
		}
		else {
			g.warn('unsupported expression: ${node.kind}')
			return 'undefined'
		}
	}
}

// integer_quotient truncates toward zero even on ES5. The function evaluates
// each operand once without narrowing the quotient to a signed 32-bit value.
fn integer_quotient(left string, right string) string {
	return '(function (q) { return q - q % 1; })((${left}) / (${right}))'
}

fn (mut g Gen) gen_infix(id flat.NodeId, node flat.Node) string {
	if node.children_count < 2 {
		g.warn('unsupported infix shape')
		return 'undefined'
	}
	left := g.gen_expr(g.a.child(&node, 0))
	right := g.gen_expr(g.a.child(&node, 1))
	if node.op == .div && g.is_integer_type(id) {
		return integer_quotient(left, right)
	}
	if node.op == .power && !g.es_version.at_least(.es2016) {
		return 'Math.pow(${left}, ${right})'
	}
	op := infix_op(node.op)
	if op == '' {
		g.warn('unsupported infix operator: ${node.op}')
		return 'undefined'
	}
	return '${left} ${op} ${right}'
}

fn (mut g Gen) gen_call(node flat.Node) string {
	if node.children_count < 1 {
		return 'undefined'
	}
	callee := g.a.child_node(&node, 0)
	if callee.kind == .ident {
		if g.cur_module == '' && callee.value in g.exported_globals {
			mut args := []string{}
			for i in 1 .. node.children_count {
				args << g.gen_expr(g.a.child(&node, i))
			}
			return '\$global.${callee.value}(${args.join(', ')})'
		}
		if callee.value in print_fns {
			mut args := []string{}
			for i in 1 .. node.children_count {
				args << g.gen_print_arg(g.a.child(&node, i))
			}
			joined := args.join(', ')
			return print_call(callee.value, joined)
		}
		// Auto-qualified builtin calls (`string.to_upper(x)`,
		// `string__plus(a, b)`): the receiver is the first argument.
		if qcall := g.builtin_qualified_call(node, callee.value) {
			return qcall
		}
		if is_str_call(callee.value) {
			// Auto-stringified values (`int.str`, `bool.str`, …) are plain
			// `String(x)` in JavaScript.
			if node.children_count > 1 {
				inner := g.gen_expr(g.a.child(&node, 1))
				return 'String(${inner})'
			}
			return "'undefined'"
		}
		if key := g.resolve_ident_call(callee.value, g.cur_module) {
			name := g.fn_js_name(key.all_before('::'), key.all_after('::'))
			if name in g.emitted {
				mut args := []string{}
				for i in 1 .. node.children_count {
					args << g.gen_expr(g.a.child(&node, i))
				}
				return '${name}(${args.join(', ')})'
			}
		}
		g.warn('unsupported call: ${callee.value}')
		return 'undefined'
	}
	if callee.kind == .selector {
		return g.gen_selector_call(node, callee)
	}
	g.warn('unsupported call target')
	return 'undefined'
}

// print_call keeps V's distinction between writing a value and writing a line.
fn print_call(name string, value string) string {
	return match name {
		'print' {
			'(typeof process !== "undefined" && process.stdout ? process.stdout.write(String(${value})) : console.log(${value}))'
		}
		'eprint' {
			'(typeof process !== "undefined" && process.stderr ? process.stderr.write(String(${value})) : console.error(${value}))'
		}
		'eprintln' { 'console.error(${value})' }
		else { 'console.log(${value})' }
	}
}

// gen_print_arg renders one print argument. `console.log` stringifies like
// V's auto-`str`, so an argument the checker already wrapped as `X.str(x)`
// unwraps back to `x` instead of emitting a call to a nonexistent method.
fn (mut g Gen) gen_print_arg(id flat.NodeId) string {
	if int(id) >= 0 {
		arg := g.a.nodes[int(id)]
		if arg.kind == .call && arg.children_count > 1 {
			callee := g.a.child_node(&arg, 0)
			if callee.kind == .ident && is_str_call(callee.value) {
				return g.gen_expr(g.a.child(&arg, 1))
			}
		}
	}
	return g.gen_expr(id)
}

// is_str_call reports whether an ident callee is an auto-stringify method
// value (`int.str`, `bool.str`, …) rather than a plain function name.
fn is_str_call(name string) bool {
	return name.contains('.') && name.ends_with('.str')
}

// gen_selector_call handles `recv.method(args)`: a `C.` receiver is rejected
// (no C interop in JS output), a `JS.` receiver is stripped to the bare JS
// spelling, a module receiver calls the mangled function, and anything else
// is a plain method call.
enum SelectorTarget {
	none_target
	struct_method
	module_fn
}

// resolve_selector_target classifies `recv.method()` calls with an
// identifier receiver: user struct methods (by receiver type) become static
// calls with the receiver prepended, module functions become mangled calls,
// and builtin or foreign methods stay plain method calls (handled by the
// builtin table or emitted as-is).
fn (mut g Gen) resolve_selector_target(base flat.Node, base_id flat.NodeId, method string, cur_mod string) (SelectorTarget, string) {
	if base.value in ['C', 'JS', 'TS'] {
		return .none_target, ''
	}
	if base.value in g.modules {
		key := fn_key(base.value, method)
		if key in g.candidates {
			return .module_fn, key
		}
		return .none_target, ''
	}
	rname := g.base_type_name(base_id)
	if mkey := g.resolve_struct_method(rname, method, cur_mod) {
		return .struct_method, mkey
	}
	return .none_target, ''
}

// resolve_struct_method maps a receiver type and method name to a method
// candidate key: module-qualified types first, then the current module, then
// main, then any module.
fn (g &Gen) resolve_struct_method(rname string, method string, cur_mod string) ?string {
	tmod, tbase := split_type_name(rname.trim_space())
	if tbase == '' || tbase.starts_with('[') || tbase.starts_with('map[') {
		return none
	}
	if tmod != '' {
		key := fn_key(tmod, '${tbase}.${method}')
		if key in g.candidates {
			return key
		}
		return none
	}
	for m in [cur_mod, ''] {
		key := fn_key(m, '${tbase}.${method}')
		if key in g.candidates {
			return key
		}
	}
	for key in g.cand_order {
		if key.ends_with('::${tbase}.${method}') {
			return key
		}
	}
	return none
}

// builtin_qualified_call handles auto-qualified builtin calls, where the
// type and method arrive as one identifier and the receiver is the first
// argument: `string.to_upper(x)`, `[]string.join(a, b)`, `string__plus(a, b)`
// (lowered string concatenation).
fn (mut g Gen) builtin_qualified_call(node flat.Node, name string) ?string {
	// User code wins: a same-module or main-module function with this exact
	// name is a real function, not a builtin. Builtin-module runtime helpers
	// (`new_map`, `map__set`, …) still map below.
	for m in [g.cur_module, ''] {
		key := fn_key(m, name)
		if key in g.candidates && !key.all_after('::').contains('.') {
			return none
		}
	}
	// Lowered runtime helpers. `new_map(...)` builds a fresh object (its C
	// allocator arguments never evaluate); `map__set`/`map__get` are index
	// writes and reads; `array_get` is an index read.
	if name == 'new_map' {
		return '{}'
	}
	if name == 'map__set' {
		if node.children_count < 4 {
			return none
		}
		m := g.gen_expr(g.a.child(&node, 1))
		k := g.gen_expr(g.a.child(&node, 2))
		v := g.gen_expr(g.a.child(&node, 3))
		return '${m}[${k}] = ${v}'
	}
	if name == 'map__get' {
		if node.children_count < 3 {
			return none
		}
		m := g.gen_expr(g.a.child(&node, 1))
		k := g.gen_expr(g.a.child(&node, 2))
		return '${m}[${k}]'
	}
	if name == 'array__clone' && node.children_count == 2 {
		return '${g.gen_expr(g.a.child(&node, 1))}.slice()'
	}
	// The transformer lowers an array literal to an empty array and one push
	// for each element, and `a << x` to a push.
	if empty := g.empty_array_call(node, name) {
		return empty
	}
	if name == 'array_push' && node.children_count == 3 {
		return '${g.gen_expr(g.a.child(&node, 1))}.push(${g.gen_expr(g.a.child(&node, 2))})'
	}
	if name == 'array_get' {
		if node.children_count < 3 {
			return none
		}
		base_id := g.a.child(&node, 1)
		base := g.gen_expr(base_id)
		index := g.gen_expr(g.a.child(&node, 2))
		if g.is_string_type(base_id) {
			return '${base}.charCodeAt(${index})'
		}
		return '${base}[${index}]'
	}
	typepart, method, qok := split_qualified_name(name)
	if !qok {
		return none
	}
	if typepart == '' || method == '' {
		return none
	}
	if method == 'autostr' && node.children_count > 1 {
		recv := g.gen_expr(g.a.child(&node, 1))
		if out := g.autostr_value(typepart.replace('__', '.'), recv, 0) {
			return out
		}
		return none
	}
	if (method == 'plus' && typepart in ['string', 'array'])
		|| (method == '+' && typepart == 'string') {
		if node.children_count < 3 {
			return none
		}
		left := g.gen_expr(g.a.child(&node, 1))
		right := g.gen_expr(g.a.child(&node, 2))
		return '${left} + ${right}'
	}
	// Lowered string comparisons: `string__eq(a, b)` and `string__lt(a, b)`.
	if typepart == 'string' && method in ['eq', 'lt'] && node.children_count == 3 {
		left := g.gen_expr(g.a.child(&node, 1))
		right := g.gen_expr(g.a.child(&node, 2))
		op := if method == 'eq' { '===' } else { '<' }
		return '((${left}) ${op} (${right}))'
	}
	if typepart == 'string' || typepart.starts_with('[]') || typepart.starts_with('map[') {
		base := if typepart == 'string' {
			'string'
		} else if typepart.starts_with('[]') {
			'[]'
		} else {
			'map['
		}
		return g.builtin_qualified_method(base, method, node)
	}
	if typepart in ['int', 'i8', 'i16', 'i32', 'i64', 'u8', 'u16', 'u32', 'u64', 'f32', 'f64',
		'bool', 'rune', 'char', 'int_literal', 'float_literal', 'usize', 'isize'] && method == 'str' {
		if node.children_count < 2 {
			return none
		}
		return 'String(${g.gen_expr(g.a.child(&node, 1))})'
	}
	return none
}

// empty_array_call returns the array for a call of an array allocator with a
// length of 0. The capacity has no meaning in JavaScript, but its expression
// can have side effects, so it is still evaluated.
fn (mut g Gen) empty_array_call(node flat.Node, name string) ?string {
	len_idx := match name {
		'array_new' { 2 }
		'__new_array', '__new_array_noscan', '__new_array_aligned' { 1 }
		else { return none }
	}
	if node.children_count <= len_idx + 1 {
		return none
	}
	len_node := g.a.child_node(&node, len_idx)
	if len_node.kind != .int_literal || len_node.value != '0' {
		return none
	}
	cap_id := g.a.child(&node, len_idx + 1)
	if g.a.node(cap_id).kind in [.int_literal, .ident] {
		return '[]'
	}
	return '(${g.gen_expr(cap_id)}, [])'
}

// builtin_qualified_method applies the builtin method table with an explicit
// receiver expression (the first call argument).
fn (mut g Gen) builtin_qualified_method(base string, method string, node flat.Node) ?string {
	if node.children_count < 2 {
		return none
	}
	recv := g.gen_expr(g.a.child(&node, 1))
	mut rest := []string{}
	for i in 2 .. node.children_count {
		rest << g.gen_expr(g.a.child(&node, i))
	}
	joined := rest.join(', ')
	fake_base := if base == 'string' {
		'string'
	} else if base == '[]' {
		'[]'
	} else {
		'map['
	}
	return builtin_method_by_name(fake_base, method, recv, joined, g.es_version)
}

// builtin_method_call maps a small table of builtin-type methods to their
// JavaScript spellings. Anything unlisted falls through to a plain method
// call, which works when the JS value natively has that method.
fn (mut g Gen) builtin_method_call(base_id flat.NodeId, method string, joined string) ?string {
	recv := g.gen_expr(base_id)
	if method == 'str' {
		return 'String(${recv})'
	}
	rname := g.base_type_name(base_id).trim_space()
	return builtin_method_by_name(rname, method, recv, joined, g.es_version)
}

// builtin_method_by_name is the pure mapping core shared by both receiver
// spellings: `value.method(args)` and auto-qualified `Type.method(value)`.
fn builtin_method_by_name(rname string, method string, recv string, joined string, es EsVersion) ?string {
	if rname == 'string' {
		match method {
			'clone' {
				return recv
			}
			'split' {
				return '${recv}.split(${joined})'
			}
			'contains' {
				if !es.at_least(.es2015) {
					return '${recv}.indexOf(${joined}) !== -1'
				}
				return '${recv}.includes(${joined})'
			}
			'starts_with' {
				if !es.at_least(.es2015) {
					return '${recv}.indexOf(${joined}) === 0'
				}
				return '${recv}.startsWith(${joined})'
			}
			'ends_with' {
				if !es.at_least(.es2015) {
					return '(function (s, p) { return s.slice(s.length - p.length) === p; })(${recv}, ${joined})'
				}
				return '${recv}.endsWith(${joined})'
			}
			'trim_space' {
				return '${recv}.trim()'
			}
			'replace' {
				// Preserve commas inside literals and calls. Each argument is
				// evaluated once, even for an empty search string.
				return '(function (s, from, to) { return from.length ? s.split(from).join(to) : s; })(${recv}, ${joined})'
			}
			'to_upper' {
				return '${recv}.toUpperCase()'
			}
			'to_lower' {
				return '${recv}.toLowerCase()'
			}
			else {
				return none
			}
		}
	}
	if rname.starts_with('[') {
		match method {
			'is_slice_view' {
				// JS Array.slice copies elements. The ownership pass's guard
				// is only needed by runtimes that retain a view of the source.
				return 'false'
			}
			'clone' {
				return '${recv}.slice()'
			}
			'contains' {
				if !es.at_least(.es2016) {
					return '${recv}.indexOf(${joined}) !== -1'
				}
				return '${recv}.includes(${joined})'
			}
			'first' {
				return '${recv}[0]'
			}
			'last' {
				return '${recv}[${recv}.length - 1]'
			}
			'join' {
				return '${recv}.join(${joined})'
			}
			'index' {
				return '${recv}.indexOf(${joined})'
			}
			else {
				return none
			}
		}
	}
	if rname.starts_with('map[') {
		match method {
			'keys' {
				return 'Object.keys(${recv})'
			}
			'values' {
				if !es.at_least(.es2017) {
					return 'Object.keys(${recv}).map(function (__k) { return ${recv}[__k]; })'
				}
				return 'Object.values(${recv})'
			}
			'delete' {
				return '(delete ${recv}[${joined}])'
			}
			else {
				return none
			}
		}
	}
	return none
}

fn (mut g Gen) gen_selector_call(node flat.Node, callee &flat.Node) string {
	if callee.children_count < 1 {
		return 'undefined'
	}
	base := g.a.child_node(callee, 0)
	mut args := []string{}
	for i in 1 .. node.children_count {
		args << g.gen_expr(g.a.child(&node, i))
	}
	joined := args.join(', ')
	if base.kind == .ident {
		if base.value == 'C' {
			g.warn('unsupported C call: ${callee.value}')
			return 'undefined'
		}
		if base.value in ['JS', 'TS'] {
			// Verbatim `JS.eval('...')` / `TS.eval('...')` payloads, as in V1.
			// The payload is commonly spelled `'...'.str`; unwrap it so the
			// code is emitted as written instead of as a `.str` call.
			if callee.value == 'eval' && node.children_count > 1 {
				mut arg := g.a.nodes[int(g.a.child(&node, 1))]
				if arg.kind == .selector && arg.value == 'str' && arg.children_count == 1 {
					arg = g.a.nodes[int(g.a.child(&arg, 0))]
				}
				if arg.kind == .string_literal {
					return arg.value
				}
			}
			return '${js_name(callee.value)}(${joined})'
		}
		base_id := g.a.child(callee, 0)
		target, key := g.resolve_selector_target(base, base_id, callee.value, g.cur_module)
		if target == .struct_method {
			name := g.fn_js_name(key.all_before('::'), key.all_after('::'))
			recv := g.gen_expr(base_id)
			if joined == '' {
				return '${name}(${recv})'
			}
			return '${name}(${recv}, ${joined})'
		}
		if target == .module_fn {
			name := g.fn_js_name(base.value, callee.value)
			return '${name}(${joined})'
		}
		if mapped := g.builtin_method_call(base_id, callee.value, joined) {
			return mapped
		}
		return '${js_name(base.value)}.${js_name(callee.value)}(${joined})'
	}
	recv := g.gen_expr(g.a.child(callee, 0))
	if recv == 'JS' || recv == 'TS' {
		return '${js_name(callee.value)}(${joined})'
	}
	if recv.starts_with('JS.') || recv.starts_with('TS.') {
		return '${recv[3..]}.${js_name(callee.value)}(${joined})'
	}
	return '${recv}.${js_name(callee.value)}(${joined})'
}

// ---- structs ----

// resolve_struct_key maps a struct type spelling to its registry key:
// module-qualified first, then the current module, then main, then any
// module (the import case). Option/result/pointer wrappers unwrap.
fn (g &Gen) resolve_struct_key(tname string, cur_mod string) ?string {
	clean := tname.trim_string_left('&').trim_string_left('?').trim_string_left('!')
	if clean == '' {
		return none
	}
	if clean.contains('.') && !clean.starts_with('[') && !clean.starts_with('map[') {
		mod, typ := split_type_name(clean)
		if mod != '' {
			key := fn_key(mod, typ)
			if key in g.structs {
				return key
			}
		}
	}
	for m in [cur_mod, ''] {
		key := fn_key(m, clean)
		if key in g.structs {
			return key
		}
	}
	for key in g.struct_order {
		if key.ends_with('::${clean}') {
			return key
		}
	}
	if key := g.import_tc_struct(tname, cur_mod) {
		return key
	}
	return none
}

// import_tc_struct imports a struct from the checker's struct table into the
// registry. This covers monomorphized generics (`Box[int]`), whose
// declarations never reach the flat AST. Field types come from the checker.
fn (mut g Gen) import_tc_struct(tname string, cur_mod string) ?string {
	clean := tname.trim_space().trim_string_left('&').trim_string_left('?').trim_string_left('!')
	if clean == '' {
		return none
	}
	mut fallback_key := ''
	// Map iteration order is random: prefer the caller's own module (or an
	// unqualified match) over a foreign module with the same type name.
	for qid, _ in g.tc.structs {
		qname := flat.source_type_name(qid)
		if qname != clean && !qname.ends_with('.${clean}') {
			continue
		}
		short := qname.all_after_last('.')
		mod := norm_mod_key(qname.all_before_last('.'))
		key := fn_key(mod, short)
		if mod == cur_mod || mod == '' || cur_mod == '' {
			g.store_tc_struct(key, qid)
			return key
		}
		if fallback_key == '' {
			fallback_key = key
		}
		continue
	}
	if fallback_key != '' {
		for qid, _ in g.tc.structs {
			qname := flat.source_type_name(qid)
			short := qname.all_after_last('.')
			mod := norm_mod_key(qname.all_before_last('.'))
			if fn_key(mod, short) == fallback_key {
				g.store_tc_struct(fallback_key, qid)
				return fallback_key
			}
		}
	}
	return none
}

// store_tc_struct copies one checker struct entry into the registry.
fn (mut g Gen) store_tc_struct(key string, qid u32) {
	if key in g.structs {
		return
	}
	mut fields := []DocField{}
	for sf in g.tc.structs[qid] {
		fields << DocField{
			name: js_name(sf.name)
			typ:  sf.typ.name()
		}
	}
	g.structs[key] = fields
	g.struct_order << key
}

// resolve_struct maps a struct type spelling to its registry fields.
fn (g &Gen) resolve_struct(tname string, cur_mod string) ?[]DocField {
	key := g.resolve_struct_key(tname, cur_mod) or { return none }
	return g.structs[key]
}

// zero_value_of renders the V zero value of a type spelling for struct
// literals. Unknown and deeply nested types fall back to `null`.
fn (mut g Gen) zero_value_of(vtyp string, depth int) string {
	clean := vtyp.trim_space().trim_string_left('&').trim_string_left('?').trim_string_left('!')
	if clean == '' {
		return 'null'
	}
	if vtyp.trim_space().starts_with('?') || vtyp.trim_space().starts_with('!') {
		return 'null'
	}
	if clean == 'bool' {
		return 'false'
	}
	if clean in ['string', 'rune', 'char'] {
		return "''"
	}
	if clean in ['i8', 'i16', 'i32', 'int', 'i64', 'u8', 'u16', 'u32', 'u64', 'f32', 'f64',
		'int_literal', 'float_literal', 'usize', 'isize'] {
		return '0'
	}
	if clean == 'void' {
		return 'undefined'
	}
	if clean.starts_with('[]') {
		return '[]'
	}
	if clean.starts_with('map[') {
		return '{}'
	}
	if depth > 1 {
		return 'null'
	}
	if _ := g.resolve_struct(clean, g.cur_module) {
		return g.struct_default(clean, depth + 1)
	}
	g.warn('unsupported zero value for type `${vtyp}`')
	return 'null'
}

// struct_default renders a full zero-value literal for a known struct.
fn (mut g Gen) struct_default(tname string, depth int) string {
	fields := g.resolve_struct(tname, g.cur_module) or { return 'null' }
	mut parts := []string{}
	for f in fields {
		parts << '${f.name}: ${g.zero_value_of(f.typ, depth)}'
	}
	return '{${parts.join(', ')}}'
}

// gen_struct_init renders `Type{...}` as an object literal, filling omitted
// fields with their zero values from the struct registry.
fn (mut g Gen) gen_struct_init(node flat.Node) string {
	if node.source_value_id() in g.tc.interface_names {
		g.warn('unsupported interface initializer: ${node.value_text()}')
		return 'undefined'
	}
	fields := g.resolve_struct(node.value_text(), g.cur_module) or {
		g.warn('unsupported struct init: ${node.value_text()}')
		return '{}'
	}
	mut provided := map[string]string{}
	for i in 0 .. node.children_count {
		child := g.a.child_node(&node, i)
		if child.kind != .field_init || child.value == '' {
			g.warn('unsupported struct init member: ${child.kind}')
			continue
		}
		if child.children_count < 1 {
			continue
		}
		provided[js_name(child.value)] = g.gen_expr(g.a.child(child, child.children_count - 1))
	}
	mut parts := []string{}
	for f in fields {
		if v := provided[f.name] {
			parts << '${f.name}: ${v}'
		} else {
			parts << '${f.name}: ${g.zero_value_of(f.typ, 0)}'
		}
	}
	return '{${parts.join(', ')}}'
}

// autostr_value renders `Type__autostr(x)` (V's default string conversion)
// for enums and structs: enums map back to their variant names, structs to
// V-format object strings. Anything else falls through to the caller.
fn (mut g Gen) autostr_value(qname string, recv string, depth int) ?string {
	if depth > 2 {
		return none
	}
	for key in g.enum_order {
		mod := key.all_before('::')
		name := key.all_after('::')
		if qname == name || qname == '${mod}.${name}' || qname == g.fn_js_name(mod, name) {
			g.used_enums[key] = true
			mut pairs := []string{}
			for v in g.enums[key] {
				pairs << "${v.value}: '${v.name}'"
			}
			return '({${pairs.join(', ')}})[${recv}]'
		}
	}
	if skey := g.resolve_struct_key(qname, g.cur_module) {
		return g.struct_str_value(skey, recv, depth)
	}
	return none
}

// struct_str_value renders a V-format struct string:
// `{x: 1, name: 'hi'}`. Struct-typed expressions keep object identity; only
// their string form is synthesized here.
fn (mut g Gen) struct_str_value(skey string, recv string, depth int) string {
	mut parts := []string{}
	for f in g.structs[skey] {
		parts << '${f.name}: ' + g.str_field_value('(${recv}).${f.name}', f.typ, depth + 1)
	}
	return "'{'+ ${parts.join(" + ', ' + ")} + '}'"
}

// str_field_value renders one value in V string format: strings single-quoted,
// numbers and bools bare, nested aggregates recursed.
fn (mut g Gen) str_field_value(expr string, vtyp string, depth int) string {
	clean := vtyp.trim_space().trim_string_left('&').trim_string_left('?').trim_string_left('!')
	if clean in ['string', 'rune', 'char'] {
		return "'\\'' + ${expr} + '\\''"
	}
	if clean in ['i8', 'i16', 'i32', 'int', 'i64', 'u8', 'u16', 'u32', 'u64', 'f32', 'f64',
		'int_literal', 'float_literal', 'usize', 'isize', 'bool'] {
		return 'String(${expr})'
	}
	if depth > 2 {
		return 'String(${expr})'
	}
	if clean.starts_with('[') {
		elem := clean.all_after('[')
		if g.es_version.at_least(.es2015) {
			return "'[' + ${expr}.map(__e => ${g.str_field_value('__e', elem, depth + 1)}).join(', ') + ']'"
		}
		return "'[' + ${expr}.map(function (__e) { return ${g.str_field_value('__e', elem, depth + 1)}; }).join(', ') + ']'"
	}
	for key in g.enum_order {
		mod := key.all_before('::')
		name := key.all_after('::')
		if clean == name || clean == '${mod}.${name}' {
			g.used_enums[key] = true
			mut pairs := []string{}
			for v in g.enums[key] {
				pairs << "${v.value}: '${v.name}'"
			}
			return '({${pairs.join(', ')}})[${expr}]'
		}
	}
	if skey := g.resolve_struct_key(clean, g.cur_module) {
		return g.struct_str_value(skey, expr, depth)
	}
	return 'String(${expr})'
}

// emit_struct_interfaces emits one TypeScript interface per registry struct,
// in declaration order. Interface names reuse function mangling so type
// annotations and interfaces agree.
fn (mut g Gen) emit_struct_interfaces() {
	for key in g.struct_order {
		if key !in g.used_structs {
			continue
		}
		mod := key.all_before('::')
		name := key.all_after('::')
		g.writeln('interface ${g.fn_js_name(mod, name)} {')
		for f in g.structs[key] {
			mut member := g.ts_spelling(f.typ)
			if member == 'void' {
				member = 'any'
			}
			g.writeln('  ${f.name}: ${member};')
		}
		g.writeln('}')
		g.writeln('')
	}
}

// mark_enum_use records enums referenced by bare type name (`Color` in
// `Color.red`), so only referenced enums are emitted. Over-marking on name
// collisions is harmless: emission warns nothing and costs one constant.
fn (mut g Gen) mark_enum_use(base_name string) {
	for key in g.enum_order {
		if key.all_after('::') == base_name {
			g.used_enums[key] = true
		}
	}
}

// mark_enum_use_in records the enum `name` of one module (`mymod.Color`).
fn (mut g Gen) mark_enum_use_in(mod string, name string) {
	key := fn_key(mod, name)
	if key in g.enums {
		g.used_enums[key] = true
	}
}

// emit_enums emits one constant object per referenced registry enum (`const Color`;
// in TypeScript plus a `type` alias; both are erasable under Node type
// stripping, unlike real `enum`s. Enum values are always qualified
// (`Color.red`), so no bare variant constants are needed.
fn (mut g Gen) emit_enums() {
	for key in g.enum_order {
		if key !in g.used_enums {
			continue
		}
		mod := key.all_before('::')
		name := key.all_after('::')
		jsname := g.fn_js_name(mod, name)
		if g.enable_doc {
			g.doc.gen_enum()
			g.sync_doc_lines()
		}
		if g.is_typescript {
			mut members := []string{}
			for v in g.enums[key] {
				members << '${v.name}: ${v.value}'
			}
			// A `const` object plus a type alias: both are erasable, so the
			// output runs under Node type stripping (real `enum`s do not).
			g.writeln('${g.decl_keyword(true)} ${jsname} = {${members.join(', ')}};')
			g.writeln('type ${jsname} = number;')
		} else {
			mut members := []string{}
			for v in g.enums[key] {
				members << '${v.name}: ${v.value}'
			}
			g.writeln('${g.decl_keyword(true)} ${jsname} = {${members.join(', ')}};')
		}
		g.writeln('')
	}
}

// ---- names and types ----

// selector_field maps member accesses that differ in JavaScript. `.len` on
// strings and arrays becomes `.length`, resolved through the checker's types
// so struct fields named `len` keep their spelling. Map lengths have no JS
// equivalent and stay a warned limitation.
fn (mut g Gen) selector_field(base_id flat.NodeId, field string) string {
	if field != 'len' {
		return js_name(field)
	}
	tname := g.base_type_name(base_id)
	if tname == 'string' || tname == 'array' || tname.starts_with('[') {
		return 'length'
	}
	if tname.starts_with('map[') {
		g.warn('unsupported map.len')
	}
	return js_name(field)
}

// base_type_name resolves an expression to its V type name without the
// `main.` qualifier. A string held by reference, such as a `mut` parameter, is a string.
fn (mut g Gen) base_type_name(id flat.NodeId) string {
	typ := g.tc.resolve_type(id)
	if typ is types.Pointer && types.unalias_type(typ.base_type) is types.String {
		return 'string'
	}
	return typ.name().trim_string_left('main.')
}

// is_string_type reports whether an expression has V type `string`.
fn (mut g Gen) is_string_type(id flat.NodeId) bool {
	if int(id) < 0 {
		return false
	}
	return g.base_type_name(id) == 'string'
}

// is_integer_type reports whether an expression is an integer, also one of an alias type or
// one that a `mut` parameter holds by reference.
fn (mut g Gen) is_integer_type(id flat.NodeId) bool {
	return types.unalias_type(types.unwrap_pointer(g.tc.resolve_type(id))).is_integer()
}

// js_name escapes ECMAScript reserved words the way V1 did.
pub fn js_name(name string) string {
	if name in js_reserved {
		return name + '\$'
	}
	return name
}

// js_type maps a V type spelling to its JSDoc/JavaScript counterpart,
// following the V1 `styp` mapping.
pub fn js_type(vtyp string) string {
	if vtyp == '' || vtyp == 'void' {
		return 'void'
	}
	if vtyp in ['string', 'rune', 'char'] {
		return 'string'
	}
	if vtyp == 'bool' {
		return 'boolean'
	}
	if vtyp in ['i8', 'i16', 'i32', 'int', 'i64', 'u8', 'u16', 'u32', 'u64', 'f32', 'f64', 'int_literal',
		'float_literal', 'usize', 'isize'] {
		return 'number'
	}
	if vtyp in ['any', 'voidptr'] {
		return 'any'
	}
	if vtyp.starts_with('[]') {
		return 'Array'
	}
	if vtyp.starts_with('map[') {
		return 'Object'
	}
	if vtyp.starts_with('?') {
		return js_type(vtyp[1..])
	}
	if vtyp.starts_with('!') {
		return js_type(vtyp[1..])
	}
	return vtyp
}

fn infix_op(op flat.Op) string {
	match op {
		.plus {
			return '+'
		}
		.minus {
			return '-'
		}
		.mul {
			return '*'
		}
		.div {
			return '/'
		}
		.mod {
			return '%'
		}
		.eq {
			return '==='
		}
		.ne {
			return '!=='
		}
		.lt {
			return '<'
		}
		.gt {
			return '>'
		}
		.le {
			return '<='
		}
		.ge {
			return '>='
		}
		.amp {
			return '&'
		}
		.pipe {
			return '|'
		}
		.xor {
			return '^'
		}
		.left_shift {
			return '<<'
		}
		.right_shift {
			return '>>'
		}
		.right_shift_unsigned {
			return '>>>'
		}
		.logical_and {
			return '&&'
		}
		.logical_or {
			return '||'
		}
		.power {
			return '**'
		}
		else {
			return ''
		}
	}
}

fn prefix_op(op flat.Op) string {
	match op {
		.not {
			return '!'
		}
		.minus {
			return '-'
		}
		.bit_not {
			return '~'
		}
		.plus {
			return '+'
		}
		else {
			return ''
		}
	}
}

fn postfix_op(op flat.Op) string {
	match op {
		.inc {
			return '++'
		}
		.dec {
			return '--'
		}
		else {
			return ''
		}
	}
}

// escape_js_string re-escapes an already-unescaped literal value for a
// single-quoted JavaScript string (the flat `string_literal` value carries no
// quotes and no escapes).
fn escape_js_string(s string) string {
	return s.replace('\\', '\\\\').replace("'", "\\'").replace('\n', '\\n').replace('\r',
		'\\r').replace('\t', '\\t')
}
