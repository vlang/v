// A pointer to an enum with a narrow backing type must address only the enum's
// own storage. Typed as `int*`, a store through it overwrote the next field.
enum Narrow as u16 {
	a = 1
	b = 2
}

struct Packed {
mut:
	key  Narrow
	next u16
}

fn first_key(mut items []Packed) ?&Narrow {
	if items.len == 0 {
		return none
	}
	return unsafe { &items[0].key }
}

fn test_store_through_a_narrow_enum_pointer_keeps_the_next_field() {
	mut item := Packed{
		key:  .b
		next: 7
	}
	mut key := &item.key
	unsafe {
		*key = .a
	}
	assert item.key == .a
	assert item.next == 7
}

fn test_option_of_a_narrow_enum_pointer() {
	mut items := [Packed{
		key:  .b
		next: 9
	}]
	key := first_key(mut items) or { panic('expected a key') }
	assert *key == .b
	unsafe {
		*key = .a
	}
	assert items[0].key == .a
	assert items[0].next == 9
	mut empty := []Packed{}
	if _ := first_key(mut empty) {
		assert false
	}
}
