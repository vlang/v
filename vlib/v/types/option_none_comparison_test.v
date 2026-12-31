module types

import v.parser
import v.pref

fn option_none_comparison_errors(expression string) []TypeError {
	path := 'option_none_comparison.v'
	mut p := parser.Parser.new(pref.new_preferences())
	p.keep_source_texts = true
	a := p.parse_text(path, 'fn value() ?int { return 42 }
fn side_effect() {}
fn compare() ?bool {
 number := 1
 items := [1]
 text := \'x\'
 return ${expression}
}
fn main() {}
')
	assert p.diagnostics.len == 0, p.diagnostics.str()
	mut tc := TypeChecker.new(a)
	tc.collect(a)
	tc.diagnostic_files[path] = true
	tc.check_semantics()
	return tc.errors.clone()
}

fn test_unwrapped_option_cannot_be_compared_with_none() {
	for expression in ['value()? == none', 'value()? != none', 'none == value()?', 'none != value()?',
		'(value() or { 0 }) == none', '42 != none'] {
		errors := option_none_comparison_errors(expression)
		assert errors.any(it.msg == 'cannot compare with `none` because `int` is not an Option'), errors.str()
	}
}

fn test_void_return_cannot_be_compared_with_none() {
	for expression in ['side_effect() == none', 'side_effect() != none', 'none == side_effect()',
		'none != side_effect()'] {
		errors := option_none_comparison_errors(expression)
		assert errors.any(it.msg == 'cannot compare with `none` because `void` is not an Option'), errors.str()
	}
}

fn test_option_can_be_compared_with_none() {
	for expression in ['value() == none', 'value() != none', 'none == value()', 'none != value()'] {
		errors := option_none_comparison_errors(expression)
		assert errors.len == 0, errors.str()
	}
}

fn test_plain_variable_cannot_be_compared_with_none() {
	for expression, typ in {
		'number == none':   'int'
		'items == none':    '[]int'
		'none != (number)': 'int'
		'text != none':     'string'
		'none == text':     'string'
	} {
		errors := option_none_comparison_errors(expression)
		assert errors.any(it.msg == 'cannot compare with `none` because `${typ}` is not an Option'), errors.str()
	}
}
