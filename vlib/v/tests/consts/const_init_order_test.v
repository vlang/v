import os
import rand

const my_random_letter_const = u8(65) + (rand.u8() % 26)

fn test_rand_is_initialized_before_main() {
	eprintln('random letter: ${my_random_letter_const.str()} | ASCII code: ${my_random_letter_const}')
	assert my_random_letter_const.is_capital()
}

//

const last_constant = fn_that_calls_a_method_on_a_constant()
const a_constant = os.join_path(@VEXEROOT, 'a')

fn fn_that_calls_a_method_on_a_constant() string {
	return a_constant.replace('\\', '/')
}

fn test_consts_initialised_with_a_function_that_uses_other_consts_as_receivers_are_properly_ordered() {
	assert last_constant != ''
}

struct Abc {
	version string
	name    string
}

fn abc() !Abc {
	return Abc{
		version: 'abc'
		name:    'xyz'
	}
}

// Note: version depends on a field in manifest, even though it is declared before it
pub const version = manifest.version

pub const manifest = abc() or { panic(err) }

// Note: manifest_name depends on a field in manifest too, but it is declared after it
pub const manifest_name = manifest.name

fn test_order_of_const_initialisation_should_take_into_account_selector_expressions() {
	println(version)
	println(manifest_name)
	assert version == 'abc'
	assert manifest_name == 'xyz'
}

struct Cfg {
	id   string
	name string
}

pub const cfg1 = Cfg{
	...cfg0
	name: 'name1'
}
pub const cfg0 = Cfg{
	id:   'cfg0'
	name: 'name'
}

fn test_const_struct_update_dependency() {
	assert cfg1.id == 'cfg0'
}

enum Foo {
	foo
}

struct Something {}

const something = new(.foo) or { panic(err.str()) }

const bar = {
	Foo.foo: 'some_string'
}

fn new(foo Foo) !Something {
	println(bar[foo])
	return Something{}
}

fn test_const_call_result_struct_dep_order() {
	assert something == Something{}
	assert bar[.foo] == 'some_string'
}
