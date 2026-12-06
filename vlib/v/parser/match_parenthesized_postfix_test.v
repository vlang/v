module parser

import os
import v.pref

fn test_parenthesized_match_header_accepts_postfix_expressions() {
	mut cases := []string{cap: 8}
	for expression in ['(*value)[0]', '(((*value)))[indices[index(0)]]', '(*value)[0..2][1]',
		'(*value)[index(Holder{value: 0})]', '(*holder).value', '(*holder).byte()',
		'(*holder).bytes()[0]', '(factory)()[0]'] {
		cases << 'fn check_${cases.len}() {
	match ${expression} { `a` {} else {} }
	result := match ${expression} { `a` { 1 } else { 0 } }
	_ = result
}
'
	}
	mut p := Parser.new(pref.new_preferences())
	a := p.parse_text('match_parenthesized_postfix.v', cases.join(''))
	assert p.diagnostics.len == 0, p.diagnostics.str()
	matches := a.nodes.filter(it.kind == .match_stmt)
	assert matches.len == 2 * cases.len
	mut offset := 0
	for source in cases {
		next_offset := offset + source.len
		assert matches.count(it.pos.offset >= offset && it.pos.offset < next_offset) == 2, source
		offset = next_offset
	}
}

fn test_keyword_match_calls_with_postfix_remain_calls() {
	source := 'fn match() string { return "abc" }
fn main() {
	match()
	_ = match()[0]
	_ = match().len
	_ = match().bytes()[0]
	_ = match() or { "fallback" }
}
'
	mut p := Parser.new(pref.new_preferences())
	a := p.parse_text('match_keyword_postfix.v', source)
	assert p.diagnostics.len == 0, p.diagnostics.str()
	assert a.nodes.count(it.kind == .match_stmt) == 0
}

fn test_match_array_subjects_in_expressions_are_match_headers() {
	path := os.join_path(os.vtmp_dir(), 'match_array_subject_${os.getpid()}.v')
	defer { os.rm(path) or {} }
	os.write_file(path, 'fn f() int {
	return match []int{} { else { 3 } }
}
fn g(a int) int {
	x := match [a, 2] { [1, 2] { 1 } else { 0 } }
	return x + match [a].len { 1 { 4 } else { 5 } }
}
')!
	mut p := Parser.new(pref.new_preferences())
	a := p.parse_file(path)
	assert p.diagnostics.len == 0, p.diagnostics.str()
	assert a.nodes.count(it.kind == .match_stmt) == 3
}

fn test_keyword_match_with_adjacent_bracket_remains_a_name() {
	source := 'fn match[T](x T) T { return x }
fn main() {
	_ = match[int](1)
	_ = match[string]("a").len
}
'
	mut p := Parser.new(pref.new_preferences())
	a := p.parse_text('match_keyword_bracket.v', source)
	assert p.diagnostics.len == 0, p.diagnostics.str()
	assert a.nodes.count(it.kind == .match_stmt) == 0
}
