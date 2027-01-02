module main

import lib

// An alias of a module's type with its own method, and with the name of that type.
type Box = lib.Box

fn (b Box) names[U](u U) string {
	return 'main box ${b.z} ${u}'
}

type Renamed = lib.Box

fn (r Renamed) names[U](u U) string {
	return 'renamed ${r.z} ${u}'
}

// A struct with the name of one of the module.
struct Wide {
	lib.Box
}

fn (w Wide) names[U](u U) string {
	return 'main wide ${u}'
}

fn local[R, T](r R, x T) string {
	f := r.names[T]
	return f(x) + '|' + r.names[T](x) + '|' + r.names(x)
}

fn of_box[T](b Box, x T) string {
	f := b.names[T]
	return f(x) + '|' + b.names[T](x) + '|' + b.names(x)
}

fn of_lib_box[T](b lib.Box, x T) string {
	f := b.names[T]
	return f(x) + '|' + b.names[T](x) + '|' + b.names(x)
}

fn thrice(s string) string {
	return '${s}|${s}|${s}'
}

fn test_a_value_selects_the_method_of_its_own_type_across_modules() {
	b := lib.Box{1}
	assert of_box(Box(b), 5) == thrice('main box 1 5')
	assert of_lib_box(b, 5) == thrice('lib box 1 5')
	assert local(Renamed(b), 5) == thrice('renamed 1 5')
	assert local(Wide{b}, 5) == thrice('main wide 5')
	assert local(lib.Wide{b}, 5) == thrice('lib wide 5')
	assert local(lib.Other(b), 5) == thrice('lib other 5')
}

fn test_a_generic_function_of_the_module_selects_the_same_methods() {
	b := lib.Box{1}
	assert lib.call_and_value(Renamed(b), 5) == thrice('renamed 1 5')
	assert lib.call_and_value(Wide{b}, 5) == thrice('main wide 5')
	assert lib.call_and_value(lib.Wide{b}, 5) == thrice('lib wide 5')
	assert lib.call_and_value(lib.Other(b), 5) == thrice('lib other 5')
	assert lib.call_and_value(b, 5) == thrice('lib box 1 5')
}
