import datatypes

struct FixedArrayKeyMapDefault {
mut:
	counts map[[2]string]int
}

fn test_omitted_fixed_array_key_map_field() {
	mut box := FixedArrayKeyMapDefault{}
	key := ['first', 'second']!
	box.counts[key] = 7
	assert box.counts[['first', 'second']!] == 7
}

// A different key length makes the generic case independent of the field above.
fn test_generic_set_fixed_array_key_default() {
	mut set := datatypes.Set[[3]string]{}
	key := ['first', 'second', 'third']!
	set.add(key)
	assert set.exists(['first', 'second', 'third']!)
	assert set.size() == 1
}
