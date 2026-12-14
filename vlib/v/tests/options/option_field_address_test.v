struct Token {
mut:
	letter ?rune
}

fn set_letter(field &?rune) {
	// Writing through a pointer requires unsafe.
	unsafe {
		*field = `é`
	}
}

fn test_address_of_optional_field_updates_original_option() {
	mut token := Token{}
	set_letter(&token.letter)
	assert token.letter? == `é`
	field := &token.letter
	unsafe {
		*field = none
	}
	assert token.letter == none
}

fn test_option_field_pointer_follows_assignments() {
	mut token := Token{}
	field := &(token.letter)
	assert typeof(field).name == '&?rune'
	assert *field == none
	token.letter = `é`
	if letter := *field {
		assert letter == `é`
	} else {
		assert false
	}
	token.letter = none
	assert *field == none
}

fn test_option_field_in_array_of_pointers() {
	mut tokens := [&Token{}]
	field := &tokens[0].letter
	tokens << &Token{}
	set_letter(field)
	assert tokens[0].letter? == `é`
}
