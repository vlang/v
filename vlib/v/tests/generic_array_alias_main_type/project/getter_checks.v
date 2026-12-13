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

struct ModuleArrayGetter {
	value []getters.DispatchItem
}

fn (getter ModuleArrayGetter) get() []getters.DispatchItem { return getter.value }

struct IntGetter {
	value int
}

fn (getter IntGetter) get() int { return getter.value }

@[manualfree]
fn check_generic_interface_dispatch() {
	value := getters.read[DispatchItem](ItemGetter{ value: DispatchItem{ id: 7 } })
	assert value.id == 7
	values := getters.read_array[DispatchItem](ArrayGetter{
		value: [
			DispatchItem{ id: 7 },
			DispatchItem{ id: 9 },
		]
	})
	defer {
		unsafe { values.free() }
	}
	// Check storage too, since the wrong element type can leave the values readable.
	assert values.element_size == int(sizeof(DispatchItem))
	assert values[0].id == 7 && values[1].id == 9
	module_values := getters.read_array[getters.DispatchItem](ModuleArrayGetter{
		value: [getters.DispatchItem{}, getters.DispatchItem{}]
	})
	defer {
		unsafe { module_values.free() }
	}
	assert module_values.len == 2
	assert module_values.element_size == int(sizeof(getters.DispatchItem))
	assert getters.read_scalar[int](IntGetter{ value: 17 }) == 17
}
