pub const forward_copy = forward_source
pub const forward_sum = forward_copy + forward_source
pub const forward_source = 1
pub const division_result = (division_input / 2) + 7
pub const division_input = 9

pub const unused_number = 10

fn test_const() {
	assert division_result == 11

	assert forward_source == 1
	assert forward_copy == 1
	assert forward_sum == forward_copy + forward_source
	assert division_input == 9
	assert division_result == (division_input / 2) + 7
}

// const option test
struct Foo {
	name string = 'foo'
}

fn foo_decode(name string) !Foo {
	if name == 'baz' {
		return error('baz is not allowed')
	}
	return Foo{name}
}

pub const fallback_foo = foo_decode('baz') or { Foo{} }
pub const bar = foo_decode('bar')!

fn test_opt_const() {
	assert fallback_foo.name == 'foo'
	assert bar.name == 'bar'
}

// const with expressions that compile to multiple C statements
pub const squared_numbers = [1, 2, 3].map(it * it)
pub const ghi = [1, 2, 3, 4, 5].filter(it % 2 == 0)
pub const jkl = [`a`, `b`, `c`].contains(`d`)

fn test_multistmt_const() {
	assert squared_numbers[2] == 9
	assert ghi.len == 2
	assert jkl == false
}

const aaa = iopt()?
const bbb = sopt()!

fn iopt() ?int {
	return 1234
}

fn sopt() !string {
	return 'xyz'
}

fn test_iconsts_are_resolved() {
	z := aaa
	assert z == 1234
}

fn test_sconsts_are_resolved() {
	z := bbb
	assert z == 'xyz'
}

const result_input = 5
const propagated_value = init_const(result_input)!

fn test_const_propagate_result() {
	assert propagated_value == 5
}

fn init_const(c int) !int {
	return c
}
