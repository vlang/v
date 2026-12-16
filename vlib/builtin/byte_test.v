fn test_clone() {
	a := [u8(0), 1, 2]
	b := a.clone()
	assert b.len == 3
	assert b[0] == 0
	assert b[1] == 1
	assert b[2] == 2
	assert b[1].str() == '1'
	xx := u8(35)
	assert xx.str() == '35'
	assert xx.ascii_str() == '#'
	println(typeof(`A`).name)
	assert typeof(`A`).name == 'rune'
	x := rune(`A`)
	assert x.str() == 'A'
	assert typeof(x).name == 'rune'
	//
	y := `Z`
	assert typeof(y).name == 'rune'
	assert y.str() == 'Z'
	// assert b[1].str() == '1' TODO
}

fn test_hex_methods_on_u8() {
	assert u8(1).hex() == '01'
	assert u8(` `).hex() == '20'
	assert u8(255).hex() == 'ff'
}

fn test_hex_methods_on_char() {
	assert char(1).hex() == '01'
	assert char(` `).hex() == '20'
	assert char(255).hex() == 'ff'
}

fn test_hex_method_on_runes() {
	assert ` `.hex() == '20'
	assert `喂`.hex() == '5582'
	// latin:
	assert `A`.hex() == '41'
	assert `Z`.hex() == '5a'
	// cyrillic:
	assert `Д`.hex() == '414'
	assert `Я`.hex() == '42f'
	// emojies:
	assert `💣`.hex() == '1f4a3'
}

fn test_print_character() {
	assert print_character(u8(`a`)) > 0
	assert print_character(u8(`A`)) > 0
	println('')
	assert print_character(rune(`a`)) > 0
	assert print_character(rune(`A`)) > 0
	println('')
	assert print_character(u8(char(`a`))) > 0
	assert print_character(u8(char(`A`))) > 0
	println('')
	assert print_character(u8(int(`a`))) > 0
	assert print_character(u8(int(`A`))) > 0
	println('')
}

fn test_input_character() {
	// TODO: add an `expect` based test on Linux
}
