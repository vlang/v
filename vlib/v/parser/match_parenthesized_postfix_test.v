module parser

import v.flat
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

fn test_parenthesized_match_header_keeps_infix_subject() {
	cases := {
		'(a << 4) | b':                                     flat.Op.pipe
		'((a << 4) | b) & mask':                            .amp
		'(a + b) * c':                                      .mul
		'(a + b) > c':                                      .gt
		'(*holder).bytes()[index(0)] ^ b':                  .xor
		'(factory)()[0] + values[index(Holder{value: 0})]': .plus
		'(a << 4)\n\t\t| b':                                .pipe
	}
	for is_fmt in [false, true] {
		for expression, op in cases {
			mut prefs := pref.new_preferences()
			prefs.is_fmt = is_fmt
			mut p := Parser.new(prefs)
			a := p.parse_text('match_parenthesized_infix.v', 'fn main() {
	match ${expression} { 18 {} else {} }
	result := match ${expression} { 18 { 1 } else { 0 } }
	_ = result
}
')
			assert p.diagnostics.len == 0, '${expression}: ${p.diagnostics}'
			matches := a.nodes.filter(it.kind == .match_stmt)
			assert matches.len == 2, expression
			for node in matches {
				subject := a.child_node(&node, 0)
				assert subject.kind == .infix, expression
				assert subject.op == op, expression
			}
		}
	}
}

fn test_match_keyword_separator_before_parenthesized_subject() {
	for separator in [' ', ' /* subject */ ', '\n\t\t'] {
		mut p := Parser.new(pref.new_preferences())
		a := p.parse_text('match_parenthesized_separator.v', 'fn main() {
	match${separator}(a << 4) | b { 18 {} else {} }
	result := match${separator}(a << 4) | b { 18 { 1 } else { 0 } }
	_ = result
}
')
		assert p.diagnostics.len == 0, p.diagnostics.str()
		matches := a.nodes.filter(it.kind == .match_stmt)
		assert matches.len == 2, separator
		for node in matches {
			subject := a.child_node(&node, 0)
			assert subject.kind == .infix
			assert subject.op == .pipe
		}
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

fn test_keyword_match_calls_with_infix_remain_calls() {
	source := 'fn match(value int) int { return value }
fn main() {
	_ = match(1) | 2
	_ = match(1) + Holder{value: 2}.value
	_ = match(1) + index(Holder{value: 2})
	_ = match(1) + result() or { 0 }
	consume(match(1) | 2, Holder{value: 3})
	_ = (match(1) + 2)
	_ = [match(1) + 2]
	if true { _ = match(1) == 1 }
}
'
	mut p := Parser.new(pref.new_preferences())
	a := p.parse_text('match_keyword_infix.v', source)
	assert p.diagnostics.len == 0, p.diagnostics.str()
	assert a.nodes.count(it.kind == .match_stmt) == 0
}

fn test_match_array_subjects_in_expressions_are_match_headers() {
	source := 'fn f() int {
	return match []int{} { else { 3 } }
}
fn g(a int) int {
	x := match [a, 2] { [1, 2] { 1 } else { 0 } }
	return x + match [a].len { 1 { 4 } else { 5 } }
}
'
	mut p := Parser.new(pref.new_preferences())
	a := p.parse_text('match_array_subject.v', source)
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
