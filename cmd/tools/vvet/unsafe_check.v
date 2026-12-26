module main

import os
import time
import v.cmdexec
import v.flat
import v.gen.v as vfmt
import v.parser
import v.pref

const check_timeout_ms = i64(120_000)
const max_fix_rounds = 100
// The compiler writes stdin sources under this name; a trial source uses it too,
// so a module scan treats it like the input file it is.
const stdin_source_prefix = '.v3_stdin_'

// UnsafeBlock is one `unsafe { ... }` block of a file, as source offsets.
struct UnsafeBlock {
	id           flat.NodeId
	source_start int // at the `unsafe` keyword
	body_start   int // after the `{`
	body_end     int // at the `}`
	source_end   int // after the `}`
}

// UnsafeSpan is a half-open source range that a removal deletes.
struct UnsafeSpan {
	start int
	end   int
}

// check_unsafe_blocks reports the `unsafe` blocks that the compiler accepts
// without `unsafe`, and removes them with -fix. The compiler decides: each
// candidate is checked again with the block unwrapped, and only a check that
// adds no diagnostic keeps the removal.
fn (mut vt Vet) check_unsafe_blocks() {
	if isnil(vt.a) || vt.source == '' {
		return
	}
	parents := unsafe_block_parents(vt.a)
	candidates := unsafe_blocks(vt.a, vt.source).filter(is_unsafe_candidate(vt.a, parents,
		vt.source, it))
	if candidates.len == 0 {
		return
	}
	if os.getenv('VEXE') == '' {
		vt.warn('skipping `unsafe` block check: `VEXE` is not set', 0, .unknown)
		return
	}
	baseline := vt.compiler_diagnostics(vt.source) or {
		vt.warn('skipping `unsafe` block check: the compiler did not accept the file', 0,
			.unknown)
		return
	}
	mut removable := vt.removable_unsafe_blocks(candidates, vt.source, baseline)
	removable.sort(a.source_start < b.source_start)
	for block in removable {
		vt.warn('unnecessary `unsafe` block', vt.unsafe_block_line(block) - 1, .unknown)
	}
	if vt.opt.fix_unsafe {
		vt.fix_unsafe_blocks(vt.source, baseline)
	}
}

// unsafe_block_line returns the one-based line of the `unsafe` keyword.
fn (vt &Vet) unsafe_block_line(block UnsafeBlock) int {
	node := vt.a.node(block.id)
	file := vt.a.source_files[node.pos.id] or { return 1 }
	return file.position_at(node.pos.offset).line
}

// unsafe_blocks collects the `unsafe` blocks of `a` with their brace offsets.
fn unsafe_blocks(a &flat.FlatAst, source string) []UnsafeBlock {
	mut blocks := []UnsafeBlock{}
	for idx, node in a.nodes {
		if node.kind != .block || node.value != 'unsafe' {
			continue
		}
		start := int(node.pos.offset)
		// The block span ends at its closing brace, which is included below.
		end := int_min(int(node.pos.end) + 1, source.len)
		if start < 0 || start >= end || end > source.len {
			continue
		}
		open := open_brace_after(source, start, end)
		if open < start || open >= end {
			continue
		}
		mut close := end - 1
		for close > open && source[close] != `}` {
			close--
		}
		if close <= open || source[close] != `}` {
			continue
		}
		blocks << UnsafeBlock{
			id:           flat.NodeId(idx)
			source_start: start
			body_start:   open + 1
			body_end:     close
			source_end:   close + 1
		}
	}
	return blocks
}

// open_brace_after finds the `{` that opens the block, skipping comments
// between the `unsafe` keyword and the brace.
fn open_brace_after(source string, start int, end int) int {
	mut i := start + 'unsafe'.len
	for i < end {
		if i + 1 < end && source[i] == `/` && source[i + 1] == `/` {
			for i < end && source[i] != `\n` {
				i++
			}
			continue
		}
		if i + 1 < end && source[i] == `/` && source[i + 1] == `*` {
			i += 2
			for i + 1 < end && !(source[i] == `*` && source[i + 1] == `/`) {
				i++
			}
			i += 2
			continue
		}
		if source[i] == `{` {
			return i
		}
		i++
	}
	return -1
}

// unsafe_block_parents maps each node to the node that holds it.
fn unsafe_block_parents(a &flat.FlatAst) map[flat.NodeId]flat.NodeId {
	mut parents := map[flat.NodeId]flat.NodeId{}
	for idx, node in a.nodes {
		for i in 0 .. node.children_count {
			parents[a.child(&node, i)] = flat.NodeId(idx)
		}
	}
	return parents
}

// is_unsafe_candidate reports whether `block` can be unwrapped and is checked
// on this host: a block in another `$if` branch is not, and would look
// removable whatever platform it is for.
fn is_unsafe_candidate(a &flat.FlatAst, parents map[flat.NodeId]flat.NodeId, source string, block UnsafeBlock) bool {
	return !node_under_comptime_if(a, parents, block.id) && is_simple_wrapper(a, parents, source,
		block)
}

// node_under_comptime_if reports whether a `$if` branch holds `id`.
fn node_under_comptime_if(a &flat.FlatAst, parents map[flat.NodeId]flat.NodeId, id flat.NodeId) bool {
	mut current := id
	for _ in 0 .. a.nodes.len {
		parent := parents[current] or { return false }
		if a.node(parent).kind == .comptime_if {
			return true
		}
		current = parent
	}
	return false
}

// is_simple_wrapper reports whether unwrapping `block` keeps its meaning.
// Declarations would move to the outer scope, a `defer` would change its scope,
// and a multi-statement block in expression position has no expression form.
// Comments are left out: the braces around them would go away.
fn is_simple_wrapper(a &flat.FlatAst, parents map[flat.NodeId]flat.NodeId, source string, block UnsafeBlock) bool {
	node := a.node(block.id)
	body := source[block.body_start..block.body_end]
	if body.contains('//') || body.contains('/*') || node.children_count == 0 {
		return false
	}
	if node.children_count == 1 {
		child := a.node(a.child(node, 0))
		if child.kind == .expr_stmt && child.children_count == 1 {
			// A successful type check cannot detect a change in grouping, e.g.
			// 2 * unsafe { a + b }. Only unwrap expressions that bind as a unit.
			expr := a.node(a.child(child, 0))
			return expr.kind in [.ident, .int_literal, .float_literal, .char_literal,
				.bool_literal, .string_literal, .string_interp, .nil_literal, .none_expr,
				.paren, .call, .selector, .index, .cast_expr]
		}
	}
	parent := parents[block.id] or { return false }
	if a.node(parent).kind !in [.block, .fn_decl, .match_branch, .comptime_if, .defer_stmt] {
		return false
	}
	for i in 0 .. node.children_count {
		child := a.node(a.child(node, i))
		match child.kind {
			.decl_assign, .const_decl, .type_decl, .struct_decl, .enum_decl, .interface_decl,
			.global_decl, .fn_decl, .defer_stmt {
				return false
			}
			else {}
		}
	}
	return true
}

// removable_unsafe_blocks splits the blocks until each group is known to be
// removable together (the check adds no diagnostic) or is a single block.
fn (mut vt Vet) removable_unsafe_blocks(blocks []UnsafeBlock, source string, baseline map[string]int) []UnsafeBlock {
	mut removable := []UnsafeBlock{}
	mut pending := [blocks.clone()]
	for pending.len > 0 {
		group := pending.pop()
		if group.len == 0 {
			continue
		}
		trial := remove_unsafe_blocks(source, group)
		if trial != source && vt.trial_is_clean(trial, baseline) {
			removable << group
			continue
		}
		if group.len == 1 {
			continue
		}
		middle := group.len / 2
		pending << group[..middle].clone()
		pending << group[middle..].clone()
	}
	return removable
}

// trial_is_clean reports whether `source` checks without a new diagnostic.
fn (mut vt Vet) trial_is_clean(source string, baseline map[string]int) bool {
	trial_diagnostics := vt.compiler_diagnostics(source) or { return false }
	return !has_new_diagnostics(baseline, trial_diagnostics)
}

// fix_unsafe_blocks removes the unsafe blocks that the compiler accepts
// without unsafe, one verified group at a time, and writes the file formatted.
fn (mut vt Vet) fix_unsafe_blocks(source string, baseline map[string]int) {
	mut current := source
	for _ in 0 .. max_fix_rounds {
		a := vt.parse_source(current) or { break }
		parents := unsafe_block_parents(a)
		candidates := unsafe_blocks(a, current).filter(is_unsafe_candidate(a, parents, current,
			it))
		if candidates.len == 0 {
			break
		}
		removable := vt.removable_unsafe_blocks(candidates, current, baseline)
		if removable.len == 0 {
			break
		}
		mut next := remove_unsafe_blocks(current, removable)
		if next == current || !vt.trial_is_clean(next, baseline) {
			// Blocks can be removable one by one but not together (nested
			// ones); take one group that is.
			mut accepted := false
			for group in removable {
				candidate := remove_unsafe_blocks(current, [group])
				if candidate != current && vt.trial_is_clean(candidate, baseline) {
					next = candidate
					accepted = true
					break
				}
			}
			if !accepted {
				break
			}
		}
		current = next
	}
	if current == source {
		return
	}
	vt.write_fixed_source(current, baseline)
}

// write_fixed_source formats `source` and writes it over the vetted file, only
// when the formatter kept every unsafe block and the result still checks.
fn (mut vt Vet) write_fixed_source(source string, baseline map[string]int) {
	formatted := vt.format_source(source) or {
		vt.warn('cannot reformat the file after removing unsafe blocks', 0, .unknown)
		return
	}
	if formatted.trim_space() == '' && source.trim_space() != '' {
		vt.warn('not removing the unsafe blocks: the formatter returned an empty file', 0,
			.unknown)
		return
	}
	formatted_ast := vt.parse_source(formatted) or {
		vt.warn('not removing the unsafe blocks: the formatted file does not parse', 0,
			.unknown)
		return
	}
	before := vt.parse_source(source) or { return }
	if unsafe_blocks(formatted_ast, formatted).len != unsafe_blocks(before, source).len {
		vt.warn('not removing the unsafe blocks: formatting changed the unsafe blocks', 0,
			.unknown)
		return
	}
	final_diagnostics := vt.compiler_diagnostics(formatted) or { return }
	if has_new_diagnostics(baseline, final_diagnostics) {
		vt.warn('not removing the unsafe blocks: the file would no longer check', 0,
			.unknown)
		return
	}
	disk := os.read_file(vt.file) or { return }
	if disk != vt.source {
		vt.warn('not removing unsafe blocks because the file changed while checking', 0,
			.unknown)
		return
	}
	os.write_file(vt.file, formatted) or {
		vt.warn('cannot write the fixed file: ${err.msg()}', 0, .unknown)
		return
	}
	vt.vprintln("removed unsafe blocks from '${vt.file}'")
}

// parse_source parses `source` with the formatter's preferences.
fn (vt &Vet) parse_source(source string) ?&flat.FlatAst {
	path := os.join_path(os.vtmp_dir(), 'vvet_unsafe_${os.getpid()}_${time.now().unix_nano()}.v')
	os.write_file(path, source) or { return none }
	defer {
		os.rm(path) or {}
	}
	mut prefs := pref.new_preferences()
	prefs.is_fmt = true
	prefs.preserve_comptime_conditionals = true
	prefs.supports_inline_asm = true
	mut p := parser.Parser.new(prefs)
	return p.parse_file(path)
}

// format_source parses `source` and returns it formatted like `v fmt`.
fn (vt &Vet) format_source(source string) ?string {
	a := vt.parse_source(source) or { return none }
	return vfmt.format_with_options(a, is_debug: false, is_new_int: false, backend: 'c')
}

// remove_unsafe_blocks returns `source` with the `unsafe` keyword and braces of
// `blocks` removed. Each block contributes two spans, and overlapping spans
// (nested blocks) are merged, so every wrapper is removed exactly once.
fn remove_unsafe_blocks(source string, blocks []UnsafeBlock) string {
	mut spans := []UnsafeSpan{cap: blocks.len * 2}
	for block in blocks {
		if block.source_start < 0 || block.source_end > source.len
			|| block.body_start < block.source_start || block.body_end < block.body_start
			|| block.source_end < block.body_end {
			continue
		}
		spans << UnsafeSpan{
			start: block.source_start
			end:   block.body_start
		}
		spans << UnsafeSpan{
			start: block.body_end
			end:   block.source_end
		}
	}
	if spans.len == 0 {
		return source
	}
	spans.sort(a.start < b.start)
	mut out := []u8{cap: source.len}
	mut pos := 0
	for span in spans {
		if span.end <= pos {
			continue
		}
		if span.start > pos {
			out << source[pos..span.start].bytes()
		}
		pos = span.end
	}
	out << source[pos..].bytes()
	return out.bytestr()
}

// compiler_diagnostics counts the compiler diagnostics of `source`, keyed by
// severity and message. File names and lines differ between trials, so they
// are left out. A run that exits non zero is not comparable: the file has
// errors, or the check failed.
fn (mut vt Vet) compiler_diagnostics(source string) ?map[string]int {
	res := vt.run_compiler_check(source) or { return none }
	if res.exit_code != 0 {
		return none
	}
	mut counts := map[string]int{}
	for line in res.output.split_into_lines() {
		trimmed := line.trim_space()
		if !trimmed.starts_with('{') {
			continue
		}
		severity := json_string_field(trimmed, 'severity')
		message := json_string_field(trimmed, 'message')
		counts['${severity}\x01${message}']++
	}
	return counts
}

// run_compiler_check checks `source` with the compiler that runs the tool, from
// the folder of the vetted file, so that imports resolve as they do for it.
fn (mut vt Vet) run_compiler_check(source string) ?os.Result {
	vexe := os.getenv('VEXE')
	if vexe == '' || !os.exists(vexe) {
		return none
	}
	if vt.opt.check_module {
		return vt.run_module_check(source, os.real_path(vexe))
	}
	work_folder := os.dir(os.real_path(vt.file))
	trial := os.join_path(work_folder,
		'${stdin_source_prefix}${os.getpid()}_${vt.unsafe_trial_id}.v')
	vt.unsafe_trial_id++
	os.write_file(trial, source) or { return none }
	defer {
		os.rm(trial) or {}
	}
	mut args := ['-check', '-json-errors']
	if vt.mod != 'main' {
		// A library module has no main module; it checks as a shared library.
		args << '-shared'
	}
	args << trial
	return cmdexec.run_in_with_timeout(vexe, args, work_folder, check_timeout_ms)
}

// run_module_check checks a copy of this module. Keep the trial under the
// project so imports still resolve, and never swap or restore a user's source.
fn (mut vt Vet) run_module_check(source string, vexe string) ?os.Result {
	path := os.real_path(vt.file)
	if !path.ends_with('.v') || path.ends_with('_test.v') {
		return none
	}
	module_dir := os.dir(path)
	stage := os.join_path(module_dir, '.vvet_trial_${os.getpid()}_${time.now().unix_nano()}')
	os.mkdir(stage) or { return none }
	defer {
		os.rmdir_all(stage) or {}
	}
	trial := os.join_path(stage, os.file_name(module_dir))
	os.mkdir(trial) or { return none }
	files := os.ls(module_dir) or { return none }
	for name in files {
		if !name.ends_with('.v') || name.starts_with('.') || name.ends_with('_test.v')
			|| name == os.file_name(path) {
			continue
		}
		os.copy_file(os.join_path(module_dir, name), os.join_path(trial, name)) or { return none }
	}
	os.write_file(os.join_path(trial, os.file_name(path)), source) or { return none }
	mut args := ['-check', '-json-errors']
	if vt.mod != 'main' {
		args << '-shared'
	}
	args << trial
	return cmdexec.run_in_with_timeout(vexe, args, module_dir, check_timeout_ms)
}

// json_string_field reads a JSON string member of a one-line diagnostic
// without unescaping it: equal messages compare as equal raw text.
fn json_string_field(line string, name string) string {
	marker := '"${name}":"'
	at := line.index(marker) or { return '' }
	mut i := at + marker.len
	start := i
	for i < line.len {
		if line[i] == `\\` {
			i += 2
			continue
		}
		if line[i] == `"` {
			break
		}
		i++
	}
	return line[start..int_min(i, line.len)]
}

fn has_new_diagnostics(baseline map[string]int, trial map[string]int) bool {
	for key, count in trial {
		if count > (baseline[key] or { 0 }) {
			return true
		}
	}
	return false
}
