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
