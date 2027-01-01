// Comparing strings evaluates the operands from left to right.
type StrAlias = string

struct StringOrderLog {
mut:
	calls []string
	text  string
	n     int
}

fn (mut l StringOrderLog) get(tag string, value string) string {
	l.calls << tag
	return value
}

fn (mut l StringOrderLog) maybe(tag string, value string) !string {
	l.calls << tag
	return value
}

fn (mut l StringOrderLog) replace(tag string, value string) string {
	l.calls << tag
	l.text = value
	return value
}

fn (mut l StringOrderLog) alias_get(tag string, value string) StrAlias {
	l.calls << tag
	return StrAlias(value)
}

fn (mut l StringOrderLog) step(tag string) string {
	l.calls << tag
	l.n++
	return '${l.n}'
}

fn (mut l StringOrderLog) num(tag string, value int) int {
	l.calls << tag
	return value
}

fn return_eq(mut l StringOrderLog) bool {
	return l.get('L', 'a') == l.get('R', 'a')
}

fn return_gt(mut l StringOrderLog) bool {
	return l.get('L', 'b') > l.get('R', 'a')
}

fn pair_bool(a bool, b bool) bool {
	return a && b
}

struct OrderedResult {
	before int
	equal  bool
	after  int
}

fn test_string_comparison_operators_evaluate_left_to_right() {
	mut l := StringOrderLog{}
	assert !(l.get('L', 'a') == l.get('R', 'b'))
	assert l.calls == ['L', 'R']
	l.calls = []
	assert l.get('L', 'a') != l.get('R', 'b')
	assert l.calls == ['L', 'R']
	l.calls = []
	assert l.get('L', 'a') < l.get('R', 'b')
	assert l.calls == ['L', 'R']
	l.calls = []
	assert l.get('L', 'a') <= l.get('R', 'b')
	assert l.calls == ['L', 'R']
	l.calls = []
	assert !(l.get('L', 'a') > l.get('R', 'b'))
	assert l.calls == ['L', 'R']
	l.calls = []
	assert !(l.get('L', 'a') >= l.get('R', 'b'))
	assert l.calls == ['L', 'R']
	l.calls = []
	assert !(l.alias_get('L', 'a') == l.alias_get('R', 'b'))
	assert l.calls == ['L', 'R']
	l.calls = []
	assert l.alias_get('L', 'b') > l.alias_get('R', 'a')
	assert l.calls == ['L', 'R']
}

fn test_string_comparison_operand_order_in_expressions() {
	mut l := StringOrderLog{}
	same := l.get('L', 'x') == l.get('R', 'x')
	assert same
	assert l.calls == ['L', 'R']
	l.calls = []
	assert return_eq(mut l)
	assert l.calls == ['L', 'R']
	l.calls = []
	assert return_gt(mut l)
	assert l.calls == ['L', 'R']
	l.calls = []
	if l.get('L', 'a') == l.get('R', 'b') {
		assert false
	} else if l.get('E1', 'c') <= l.get('E2', 'd') {
		assert l.calls == ['L', 'R', 'E1', 'E2']
	} else {
		assert false
	}
	l.calls = []
	assert !(l.get('L', 'a') == l.get('R', 'b'))
	assert l.calls == ['L', 'R']
	l.calls = []
	assert !(false && (l.get('L', 'a') == l.get('R', 'a')))
	assert l.calls == []
	assert true && (l.get('L', 'a') == l.get('R', 'a'))
	assert l.calls == ['L', 'R']
	l.calls = []
	assert true || (l.get('L', 'a') == l.get('R', 'b'))
	assert l.calls == []
	assert false || (l.get('L', 'a') != l.get('R', 'b'))
	assert l.calls == ['L', 'R']
	l.calls = []
	assert pair_bool(l.get('L', 'a') == l.get('R', 'a'), true)
	assert l.calls == ['L', 'R']
	l.calls = []
	assert pair_bool(true, l.get('L', 'c') != l.get('R', 'd'))
	assert l.calls == ['L', 'R']
	l.calls = []
	holder := OrderedResult{
		before: l.num('before', 1)
		equal:  l.get('L', 'a') == l.get('R', 'a')
		after:  l.num('after', 2)
	}
	assert holder.before == 1
	assert holder.equal
	assert holder.after == 2
	assert l.calls.len == 4
	assert 'before' in l.calls
	assert 'after' in l.calls
	assert 'L' in l.calls
	assert 'R' in l.calls
	assert l.calls.index('L') < l.calls.index('R')
}

fn test_string_comparison_order_with_loops_mutations_and_or_expr() {
	mut l := StringOrderLog{}
	mut iters := 0
	for l.n < 4 && l.step('L') < l.step('R') {
		iters++
	}
	assert iters == 2
	assert l.calls == ['L', 'R', 'L', 'R']

	l.calls = []
	l.text = 'old'
	diff := l.text != l.replace('R', 'new')
	assert diff
	assert l.calls == ['R']
	assert l.text == 'new'

	l.calls = []
	l.text = 'old'
	eq_after_replace := l.replace('L', 'new') == l.text
	assert eq_after_replace
	assert l.calls == ['L']

	l.calls = []
	l.text = 'b'
	gt_before_replace := l.text > l.replace('R', 'a')
	assert gt_before_replace
	assert l.calls == ['R']

	l.calls = []
	l.text = 'b'
	le_after_replace := l.replace('L', 'a') <= l.text
	assert le_after_replace
	assert l.calls == ['L']

	l.calls = []
	l.n = 0
	mut solo_iters := 0
	for l.step('L') < l.step('R') {
		solo_iters++
		if l.n >= 4 {
			break
		}
	}
	assert solo_iters == 2
	assert l.calls == ['L', 'R', 'L', 'R']

	l.calls = []
	eq_or_rhs := l.get('L', 'a') == (l.maybe('R', 'a') or { 'fallback' })
	assert eq_or_rhs
	assert l.calls == ['L', 'R']

	l.calls = []
	ne_or_lhs := (l.maybe('L', 'a') or { 'fallback' }) != l.get('R', 'b')
	assert ne_or_lhs
	assert l.calls == ['L', 'R']

	l.calls = []
	l.text = 'old'
	same_before_unsafe_rhs := l.text == unsafe {
		l.replace('R', 'new')
		'old'
	}
	assert same_before_unsafe_rhs
	assert l.calls == ['R']
	assert l.text == 'new'

	l.calls = []
	assert l.get('L', 'a') == 'a'
	assert l.calls == ['L']
	l.calls = []
	assert 'a' == l.get('R', 'a')
	assert l.calls == ['R']
}
