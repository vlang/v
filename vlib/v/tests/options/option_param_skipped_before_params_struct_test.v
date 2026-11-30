// Regression test for https://github.com/vlang/v/issues/33076
enum Mode {
	slow
	fast
}

@[params]
struct Params {
	key   string
	count int = 7
	mode  Mode
}

fn one(id string, opt ?string, params Params) string {
	return '${id} [${opt or { 'none' }}] [${params.key}]'
}

fn two(id string, a ?string, b ?int, params Params) string {
	return '${id} ${a or { 'none' }} ${b or { -1 }} ${params.key} ${params.count} ${params.mode}'
}

fn three(id string, a ?string, b ?int, c ?f64, params Params) string {
	return '${id} ${a or { 'none' }} ${b or { -1 }} ${c or { -1.5 }} ${params.key} ${params.count} ${params.mode}'
}

fn by_ref(opt ?string, params &Params) string {
	return '${opt or { 'none' }} ${params.key}'
}

fn generic[T](x T, opt ?T, params Params) string {
	return '${x} ${opt or { x }} ${params.key}'
}

struct Receiver {
	name string
}

fn (r Receiver) method(opt ?int, params Params) string {
	return '${r.name} ${opt or { -1 }} ${params.key} ${params.count}'
}

fn (r Receiver) method_two(a ?string, b ?int, params Params) string {
	return '${r.name} ${a or { 'none' }} ${b or { -1 }} ${params.key} ${params.count} ${params.mode}'
}

fn (r Receiver) method_three(a ?string, b ?int, c ?f64, params Params) string {
	return '${r.name} ${a or { 'none' }} ${b or { -1 }} ${c or { -1.5 }} ${params.key} ${params.count} ${params.mode}'
}

fn test_named_params_arg_after_a_skipped_optional_arg() {
	assert one('42', key: '0') == '42 [none] [0]'
	assert one('42', none, key: '0') == '42 [none] [0]'
	assert one('42', 'x', key: '0') == '42 [x] [0]'
	assert one('42') == '42 [none] []'
}

fn test_named_params_args_after_several_skipped_optional_args() {
	assert two('x', key: 'k') == 'x none -1 k 7 slow'
	assert two('x', mode: .fast) == 'x none -1  7 fast'
	assert two('x', key: 'k', count: 1, mode: .fast) == 'x none -1 k 1 fast'
	assert two('x', 'a', key: 'k') == 'x a -1 k 7 slow'
	assert two('x', none, key: 'k') == 'x none -1 k 7 slow'
	assert two('x', 'a', 5, key: 'k') == 'x a 5 k 7 slow'
	assert two('x', none, none, key: 'k') == 'x none -1 k 7 slow'
	assert two('x') == 'x none -1  7 slow'
}

fn test_named_params_arg_after_a_skipped_optional_arg_in_other_call_forms() {
	assert by_ref(key: 'ref') == 'none ref'
	assert generic(1, key: 'gen') == '1 1 gen'
	assert generic('s', key: 'gen') == 's s gen'
	r := Receiver{'r'}
	assert r.method(key: 'k') == 'r -1 k 7'
	assert r.method(count: 9) == 'r -1  9'
	assert r.method(3, key: 'k') == 'r 3 k 7'
	f := one
	assert f('42', key: '0') == '42 [none] [0]'
}

fn test_explicit_optional_args_then_skipped_ones_then_several_named_params_args() {
	assert two('x', 'a', key: 'k', count: 3, mode: .fast) == 'x a -1 k 3 fast'
	assert two('x', none, 5, key: 'k', count: 3, mode: .fast) == 'x none 5 k 3 fast'
	assert three('x', 'a', key: 'k', count: 3, mode: .fast) == 'x a -1 -1.5 k 3 fast'
	assert three('x', none, 5, key: 'k', count: 3, mode: .fast) == 'x none 5 -1.5 k 3 fast'
	assert three('x', 'a', 5, key: 'k', count: 3, mode: .fast) == 'x a 5 -1.5 k 3 fast'
	r := Receiver{'r'}
	assert r.method_two('a', key: 'k', count: 3, mode: .fast) == 'r a -1 k 3 fast'
	assert r.method_two(none, 5, key: 'k', count: 3, mode: .fast) == 'r none 5 k 3 fast'
	assert r.method_three('a', key: 'k', count: 3, mode: .fast) == 'r a -1 -1.5 k 3 fast'
	assert r.method_three(none, 5, key: 'k', count: 3, mode: .fast) == 'r none 5 -1.5 k 3 fast'
	assert r.method_three('a', 5, key: 'k', count: 3, mode: .fast) == 'r a 5 -1.5 k 3 fast'
}
