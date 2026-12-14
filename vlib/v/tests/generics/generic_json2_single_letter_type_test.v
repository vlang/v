import v.tests.testdata.generic_method_values

type LetterValue = int | string

struct T {
	id    int         = 3
	flags u32         = 4
	value LetterValue = LetterValue('cd')
}

fn same_letter_identity[T](value T) T {
	return value
}

fn same_letter_forward[T](value T) T {
	return same_letter_identity[T](value)
}

struct SingleLetterBox[T] {
	value T
}

fn (box SingleLetterBox[T]) get() T {
	return same_letter_identity[T](box.value)
}

fn test_imported_generics_keep_concrete_single_letter_type_arguments() {
	mut ts := generic_method_values.default_value[[]T]('[]') or { panic(err) }
	assert ts.len == 0
	ts << T{ id: 1, flags: 2, value: 'ab' }
	assert ts.len == 1
	assert ts[0].id == 1
	assert ts[0].flags == 2
	assert ts[0].value as string == 'ab'
	item := generic_method_values.default_value[T]('{}') or { panic(err) }
	assert item.id == 3
	assert item.flags == 4
	assert item.value as string == 'cd'
}

fn test_generic_parameter_shadows_concrete_single_letter_type_in_forwarded_calls() {
	assert same_letter_forward[int](7) == 7
	item := same_letter_forward[T](T{ id: 9 })
	assert item.id == 9
	int_box := SingleLetterBox[int]{ value: 5 }
	assert int_box.get() == 5
	struct_box := SingleLetterBox[T]{ value: T{ id: 11 } }
	assert struct_box.get().id == 11
}
