struct Token {
mut:
	letter ?rune
}

fn set_letter(field &?rune) {
	unsafe {
		*field = `é`
	}
}

fn test_address_of_optional_field_updates_original_option() {
	mut token := Token{}
	set_letter(unsafe { &token.letter })
	assert token.letter? == `é`
	field := unsafe { &token.letter }
	unsafe {
		*field = none
	}
	assert token.letter == none
}
