interface NamedSlot {
mut:
	name string
}

// A generic struct has the field of the interface too. Only its instances have values.
struct NamedKey[K] {
mut:
	name string
	key  K
}

struct PlainNamed {
mut:
	name string
}

fn read_by_value(slot NamedSlot) string {
	return slot.name
}

fn read_by_reference(slot &NamedSlot) string {
	return slot.name
}

fn rename(mut slot NamedSlot, name string) {
	slot.name = name
}

fn test_interface_field_with_a_generic_implementer() {
	mut plain := PlainNamed{'plain'}
	mut key := NamedKey[int]{'key', 1}
	assert read_by_value(plain) == 'plain'
	assert read_by_value(key) == 'key'
	assert read_by_reference(&NamedSlot(plain)) == 'plain'
	rename(mut plain, 'p2')
	rename(mut key, 'k2')
	assert plain.name == 'p2'
	assert key.name == 'k2'
}

fn test_interface_values_with_a_generic_implementer() {
	first := NamedSlot(NamedKey[int]{'same', 1})
	second := NamedSlot(NamedKey[int]{'same', 1})
	third := NamedSlot(NamedKey[string]{'same', '1'})
	assert first == second
	assert first != third
	assert '${first}'.contains('same')
	assert [first, third].clone()[1].name == 'same'
}

// No instance of this one exists.
struct UnusedNamedKey[K] {
	name string
	key  K
}

fn test_unused_generic_struct_is_no_implementer() {
	assert read_by_value(PlainNamed{'x'}) == 'x'
}
