// Backs the "Generic methods and pointer fields" section of SKILL.md: a generic
// method can share the name of a `voidptr` field on its receiver.
struct State {
	value int
}

struct Slot {
	state voidptr
}

fn (slot &Slot) state[T]() &T {
	// The caller uses the same type as the original pointer.
	return unsafe { &T(slot.state) }
}

fn test_generic_method_shares_the_name_of_a_voidptr_field() {
	data := State{
		value: 42
	}
	slot := Slot{
		state: &data
	}
	assert slot.state == voidptr(&data)
	assert slot.state[State]().value == 42
}
