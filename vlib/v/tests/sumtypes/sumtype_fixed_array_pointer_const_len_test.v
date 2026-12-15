const size = 8
const other_size = 10

type Number = i64
type Fixed = &[size]int | &[size]Number
type GenericFixed[T] = &[other_size]T | bool

fn test_sumtype_fixed_array_pointers_with_const_sizes() {
	a := [size]int{init: index}
	b := [other_size]int{init: index}
	// Both arrays stay in scope for the lifetime of the pointers.
	first := Fixed(unsafe { &a })
	mut second := GenericFixed[int](unsafe { &b })
	assert first is &[size]int
	assert (*(first as &[size]int))[size - 1] == 7
	if mut second is &[other_size]int {
		// Taking the address of the variant borrows the pointer slot in second.
		slot := unsafe { &second }
		assert (**slot)[other_size - 1] == 9
	} else {
		assert false
	}
}

type Slot = &&[3]int
type Nested = &[2]Slot | bool

fn test_sumtype_fixed_array_of_indirect_pointers() {
	nested := Nested(true)
	assert nested is bool
}
