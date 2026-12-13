module main

import dep

type Box[T] = []T

fn check_module_generic_struct() {
	box := dep.box[int](7)
	assert box.value == 7
}

fn check_multiple_explicit_arguments() {
	value := dep.first[Item, string](Item{ id: 7 }, 'unused')
	assert value.id == 7
	assert dep.first[Item, string](Item{ id: 9 }, 'unused').id == 9
	assert dep.first[[]Item, string]([Item{ id: 11 }], 'unused')[0].id == 11
}
