import v.tests.testdata.reference_value

fn set_entry_id(mut entry reference_value.Entry, id int) {
	entry.id = id
}

fn test_nested_map_reference_value_for_in_mut_type() {
	mut entries := map[string]map[string]&reference_value.Entry{}
	original := &reference_value.Entry{}
	entries['outer'] = {
		'inner': original
	}

	// The outer key is present, so the inner map can be accessed directly.
	for _, mut entry in unsafe { entries['outer'] } {
		assert typeof(entry).name == '&reference_value.Entry'
		set_entry_id(mut entry, 42)
		assert voidptr(entry) == voidptr(original)
	}
	assert original.id == 42
}
