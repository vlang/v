fn test_reference_of_option_preserves_payload() {
	opt := ?int(-1)
	ref_opt := &opt

	assert *ref_opt? == opt?
}

fn test_reference_of_option_preserves_none() {
	opt := ?int(none)
	ref_opt := &opt

	assert ref_opt == none
}

fn test_reference_of_option_updates_original_payload() {
	mut opt := ?int(1)
	ref_opt := &opt

	unsafe {
		*ref_opt? = 2
	}
	assert opt? == 2
}

struct Abc {
	a int
}

fn test_option_init() {
	a := ?Abc{
		a: 1
	}
	dump(a)
	b := &?Abc{
		a: 1
	}
	dump(b)

	assert *b? == a?
}

fn test_option_empty() {
	a := ?Abc{}
	dump(a)
	b := &?Abc{}
	dump(b)

	assert a == none
	assert b == none
}

fn takes_optional_pointer(maybe_ptr ?&int) int {
	if ptr := maybe_ptr {
		return *ptr
	} else {
		return 0
	}
}

fn test_none_as_optional_pointer_argument() {
	val := takes_optional_pointer(none)
	assert val == 0
}
