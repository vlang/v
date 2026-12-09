module main

import dep

type Box[T] = []T

fn check_module_generic_struct() {
	box := dep.box[int](7)
	assert box.value == 7
}

@[manualfree]
fn check_multiple_explicit_arguments() {
	value := dep.first[Item, string](Item{ id: 7 }, 'unused')
	assert value.id == 7
	assert dep.first[Item, string](Item{ id: 9 }, 'unused').id == 9
	items := dep.first[[]Item, string]([Item{ id: 11 }], 'unused')
	defer {
		unsafe { items.free() }
	}
	assert items[0].id == 11
}
