module main

import getters

struct DispatchItem {
	id int
}

struct ItemGetter {
	value DispatchItem
}

fn (getter ItemGetter) get() DispatchItem { return getter.value }

struct ArrayGetter {
	value []DispatchItem
}

fn (getter ArrayGetter) get() []DispatchItem { return getter.value }

struct IntGetter {
	value int
}

fn (getter IntGetter) get() int { return getter.value }

fn check_generic_interface_dispatch() {
	value := getters.read[DispatchItem](ItemGetter{ value: DispatchItem{ id: 7 } })
	assert value.id == 7
	values := getters.read_array[DispatchItem](ArrayGetter{
		value: [
			DispatchItem{ id: 7 },
			DispatchItem{ id: 9 },
		]
	})
	assert values[0].id == 7 && values[1].id == 9
	// A copy into the module's homonym would keep the values readable but not their storage.
	assert values.element_size == int(sizeof(DispatchItem))
	assert getters.read_scalar[int](IntGetter{ value: 17 }) == 17
}
