module verify

import os

fn text_config() ?SolverConfig {
	kind := if os.getenv('VVERIFY_TEST_SOLVER') == 'cvc5' { SolverKind.cvc5 } else { SolverKind.z3 }
	variable := if kind == .cvc5 { 'CVC5_EXE' } else { 'Z3_EXE' }
	solver := os.find_abs_path_of_executable(os.getenv_opt(variable) or { kind.str() }) or {
		return none
	}
	return SolverConfig{ kind: kind, executable: solver, timeout_ms: 20000 }
}

const text_methods = SourceFile{
	file:            'builtin/text.v'
	module_name:     'builtin'
	signatures_only: true
	source:          'module builtin
pub fn (s string) starts_with(p string) bool { return false }
pub fn (s string) ends_with(p string) bool { return false }
pub fn (s string) trim_space() string { return s }
pub fn (s string) to_lower() string { return s }
pub fn (s string) contains(p string) bool { return false }
pub fn (s string) index(p string) ?int { return none }
pub fn (s string) last_index(p string) ?int { return none }
pub fn (s string) index_after(p string, start int) ?int { return none }
pub fn (s string) index_after_(p string, start int) int { return -1 }
pub fn (s string) index_u8(c u8) int { return -1 }
pub fn (s string) split(d string) []string { return []string{} }
'
}

fn text_unproved(source string) !map[string][]string {
	config := text_config() or { return map[string][]string{} }
	program := generate_sources([text_methods, SourceFile{
		file:        'main.v'
		module_name: 'main'
		source:      source
	}], 64)!
	assert program.skipped.len == 0, program.skipped.str()
	mut left := map[string][]string{}
	for goal in program.obligations {
		if goal.function_name !in left { left[goal.function_name] = []string{} }
		if check(goal, config)!.status != .proved { left[goal.function_name] << goal.description }
	}
	return left
}

fn test_the_length_facts_hold_for_builtin() {
	texts := ['', ' ', 'a', '-', ' a ', 'a-b', '--', 'a--b-', 'abab', '\t x\n', 'İx', 'é-é',
		'import os']
	for s in texts {
		for p in texts {
			if s.starts_with(p) {
				assert s.len >= p.len
			}
			if s.ends_with(p) {
				assert s.len >= p.len
			}
			if s.contains(p) {
				assert s.len >= p.len
			}
			mut found := [s.index_(p), s.index(p) or { -1 }, s.last_index(p) or { -1 }]
			for start in -2 .. s.len + 3 {
				found << s.index_after(p, start) or { -1 }
				found << s.index_after_(p, start)
			}
			for index in found {
				assert index == -1 || (index >= 0 && index <= s.len - p.len), '${s} / ${p}'
			}
			assert s.index_any(p) >= -1 && s.index_any(p) < s.len
			for c in p.bytes() {
				assert s.index_u8(c) >= -1 && s.index_u8(c) < s.len
				assert s.last_index_u8(c) >= -1 && s.last_index_u8(c) < s.len
			}
			if p != '' {
				assert s.split(p).len > 0, '${s} / ${p}'
			}
			results := {
				'trim_space':        s.trim_space()
				'trim_space_left':   s.trim_space_left()
				'trim_space_right':  s.trim_space_right()
				'trim':              s.trim(p)
				'trim_left':         s.trim_left(p)
				'trim_right':        s.trim_right(p)
				'trim_string_left':  s.trim_string_left(p)
				'trim_string_right': s.trim_string_right(p)
				'all_before':        s.all_before(p)
				'all_before_last':   s.all_before_last(p)
				'all_after':         s.all_after(p)
				'all_after_last':    s.all_after_last(p)
				'all_after_first':   s.all_after_first(p)
				'find_between':      s.find_between(p, p)
			}
			assert results.len == shortening_text_methods.len
			for method in shortening_text_methods {
				result := results[method] or { panic(method) }
				assert result.len <= s.len, '${method} ${s} ${p}'
			}
		}
	}
	assert ''.split('').len == 0
}

fn test_results_of_string_methods_have_known_bounds() ! {
	left := text_unproved('const mark_text = "// mark"
fn constant(line string) string {
	return if line.starts_with(mark_text) { line[mark_text.len..] } else { line }
}
fn after(line string) string {
	if line.starts_with("import ") { return line["import ".len..] }
	return line
}
fn both(line string, mark string) string {
	if !line.starts_with(mark) || line.len == mark.len { return "" }
	assert line[mark.len] >= 0
	return line[mark.len..]
}
fn before(line string) string {
	return if line.ends_with("abc") { line[..line.len - 3] } else { line }
}
fn trimmed(line string) int {
	text := line.trim_space()
	if text.len > 3 { assert line.len > 3 }
	return text.len
}
fn part(line string) string { return line.split("-")[0] }
fn too_far(line string) string {
	if line.starts_with("import ") { return line[8..] }
	return line
}
fn not_matched(line string) string {
	if !line.starts_with("import ") { return line[7..] }
	return line
}
fn longer(line string) {
	text := line.to_lower()
	assert text.len <= line.len
}
fn second(line string) string { return line.split("-")[1] }
fn no_delimiter(line string) string { return line.split("")[0] }
fn any_delimiter(line string, mark string) string { return line.split(mark)[0] }
fn replaced(first string, mark_ string) string {
	mut line := first
	mut mark := mark_
	if line.starts_with(mark) {
		mark = "longer"
		return line[mark.len..]
	}
	return line
}
')!
	if left.len == 0 { return }
	for name in ['constant', 'after', 'both', 'before', 'trimmed', 'part'] {
		assert name in left && left[name] == [], name
	}
	for name in ['too_far', 'not_matched', 'longer', 'second', 'no_delimiter', 'any_delimiter',
		'replaced'] {
		assert left[name].len > 0, name
	}
}

fn test_found_text_is_inside_of_the_string() ! {
	left := text_unproved('fn after(line string) string {
	end := line.index("*/") or { return "" }
	return line[end + 2..]
}
fn guard(line string) string {
	if end := line.last_index("//") { return line[end + 2..] }
	return line
}
fn marker(file string, mark string) string {
	at := file.index(mark) or { return "" }
	return file[at + mark.len..]
}
fn before(line string) string { return line[..line.index("x") or { return "" }] }
fn or_zero(line string) string { return line[line.index("x") or { 0 }..] }
fn later(line string) string {
	at := line.index_after("ab", 4) or { return "" }
	return line[at + 2..]
}
fn or_minus_one(line string) string {
	at := line.index_after_("ab", 4)
	return if at >= 0 { line[at + 2..] } else { "" }
}
fn byte(line string) u8 {
	at := line.index_u8(`x`)
	return if at >= 0 { line[at] } else { 0 }
}
fn contained(line string) string { return if line.contains("ab") { line[2..] } else { "" } }
fn tab(line string) string { return if line.starts_with("a\\tb") { line[3..] } else { "" } }
fn raw(line string) string { return if line.starts_with(r"a\\tb") { line[4..] } else { "" } }
fn dotted(name string, module_name string) string {
	return if name.starts_with(module_name + ".") { name[module_name.len + 1..] } else { "" }
}
fn too_far(line string) string {
	end := line.index("*/") or { return "" }
	return line[end + 3..]
}
fn handler(line string) string {
	line.index("longer text") or {
		// Nothing follows from a search that fails.
		assert line.len >= 11
		return ""
	}
	return line
}
fn pseudo(line string) string { return if line.starts_with(@FILE) { line[5..] } else { "" } }
fn minus_one(line string) u8 { return line[line.index_u8(`x`)] }
fn not_contained(line string) string { return if line.contains("ab") { "" } else { line[2..] } }
fn tab_too_far(line string) string { return if line.starts_with("a\\tb") { line[4..] } else { "" } }
fn raw_too_far(line string) string { return if line.starts_with(r"a\\tb") { line[5..] } else { "" } }
fn dotted_too_far(name string, module_name string) string {
	return if name.starts_with(module_name + ".") { name[module_name.len + 2..] } else { "" }
}
')!
	if left.len == 0 { return }
	for name in ['after', 'guard', 'marker', 'before', 'or_zero', 'later', 'or_minus_one', 'byte',
		'contained', 'tab', 'raw'] {
		assert name in left && left[name] == [], name
	}
	// Only the length of the joined text is open.
	assert left['dotted'].all(it.starts_with('sequence length')), left['dotted'].str()
	for name in ['too_far', 'handler', 'minus_one', 'not_contained', 'tab_too_far', 'raw_too_far',
		'dotted_too_far', 'pseudo'] {
		assert left[name].any(!it.starts_with('sequence length')), name
	}
}
