// vtest ownership
// vtest vflags: -autofree -gc none

@[has_globals]
module main

__global map_deleted_values int

struct MapDeletedValue {
	id int
}

fn (value &MapDeletedValue) free() {
	unsafe { map_deleted_values += value.id }
}

type MapDeleteString = string

fn test_delete_fixed_array_key_destroys_stored_value_once() {
	unsafe { map_deleted_values = 0 }
	key := ['left'.clone(), 'right'.clone()]!
	mut values := map[[2]string]MapDeletedValue{}
	values[key] = MapDeletedValue{ id: 1 }
	assert values.len == 1
	assert unsafe { map_deleted_values } == 0
	values.delete(key)
	assert values.len == 0
	assert unsafe { map_deleted_values } == 1
	assert key == ['left', 'right']!
	values.delete(key)
	assert values.len == 0
	assert unsafe { map_deleted_values } == 1
	values[key] = MapDeletedValue{ id: 2 }
	values.delete(key)
	assert values.len == 0
	assert unsafe { map_deleted_values } == 3
}

fn test_delete_fixed_array_key_with_aliased_strings_preserves_the_lookup_key() {
	key := [MapDeleteString('first'.clone()), MapDeleteString('second'.clone())]!
	mut values := map[[2]MapDeleteString][]string{}
	values[key] = ['stored'.repeat(2)]
	assert values[key] == ['storedstored']
	values.delete(key)
	assert values.len == 0
	assert key[0] == 'first'
	assert key[1] == 'second'
	values.delete(key)
	assert values.len == 0
}

fn test_delete_nested_fixed_array_string_key_with_primitive_value() {
	key := [['a', 'b']!, ['c', 'd']!]!
	mut values := map[[2][2]string]int{}
	values[key] = 7
	assert values[key] == 7
	values.delete(key)
	assert values.len == 0
	assert key == [['a', 'b']!, ['c', 'd']!]!
	values.delete(key)
	assert values.len == 0
}
