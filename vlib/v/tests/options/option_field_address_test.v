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

struct TokenList {
mut:
	tokens []&Token
	values []Token
}

fn test_option_field_in_parenthesized_array_field() {
	mut list := TokenList{ tokens: [&Token{}] }
	field := &(list.tokens)[0].letter
	list.tokens << &Token{}
	list.tokens[0].letter = `é`
	assert ((*field) or { `X` }) == `é`

	frozen := TokenList{ values: [Token{ letter: `a` }] }
	value := &frozen.values[0].letter
	assert ((*value) or { `X` }) == `a`
}

fn read_letter(letter &rune) rune {
	return *letter
}

fn test_explicit_option_payload_pointer_argument() {
	token := Token{ letter: `é` }
	assert read_letter(&token.letter?) == `é`
}
