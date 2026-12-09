struct Word {
	value int
}

struct Box[T] {
	value T
}

fn (box &Box[T]) maybe(present bool) ?&T {
	if present {
		return &box.value
	}
	return none
}

fn (box &Box[T]) required(present bool) !&T {
	if present {
		return &box.value
	}
	return error('missing')
}

fn test_option_and_result_pointers_to_a_fixed_array_of_structs() {
	box := Box[[2]Word]{ value: [Word{11}, Word{22}]! }
	first := box.maybe(true) or { panic('missing array') }
	second := box.required(true) or { panic(err) }
	assert voidptr(first) == voidptr(&box.value)
	assert voidptr(second) == voidptr(first)
	assert (*first)[0].value == 11
	assert (*second)[1].value == 22
	assert box.maybe(false) == none
	if _ := box.required(false) {
		assert false
	} else {
		assert err.msg() == 'missing'
	}
}

struct Lookup {
	words ?&[3]Word
}

interface HasWords {
	words ?&[3]Word
}

struct BorrowedPair {
	words &[2]Word
}

fn test_struct_field_with_optional_fixed_array_pointer() {
	box := Box[[3]Word]{ value: [Word{1}, Word{2}, Word{3}]! }
	lookup := HasWords(Lookup{ words: box.maybe(true) })
	words := lookup.words or { panic('missing array') }
	assert voidptr(words) == voidptr(&box.value)
	assert (*words)[2].value == 3
}

fn test_struct_field_with_fixed_array_pointer() {
	box := Box[[2]Word]{ value: [Word{4}, Word{5}]! }
	pair := BorrowedPair{ words: &box.value }
	assert (*pair.words)[1].value == 5
}
