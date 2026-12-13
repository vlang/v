module eval

fn test_eval_fixed_array_literals_keep_inferred_dimensions_without_repeating_elements() {
	mut e := create()
	e.run_text('
fn counted(calls &int, value u8) u8 {
	unsafe { *calls += 1 }
	return value
}
fn main() {
	row := [u16(1), 2, 3]!
	assert sizeof(row) == 3 * sizeof(u16)
	assert typeof(row).name == "[3]u16"
	matrix := [[u16(1), 2]!, [u16(3), 4]!]!
	assert sizeof(matrix) == 4 * sizeof(u16)
	assert matrix[1][0] == 3
	for item in [[u16(5), 6]!, [u16(7), 8]!] {
		assert sizeof(item) == 2 * sizeof(u16)
		assert item[0] > 0
	}
	values := {"row": [u32(1), 2]!}
	from_map := values["row"]
	assert sizeof(from_map) == 2 * sizeof(u32)
	mut calls := 0
	bytes := [counted(&calls, 1), counted(&calls, 2)]!
	assert calls == 2
	assert sizeof(bytes) == 2
	assert bytes[1] == 2
	assert typeof(counted(&calls, 9)).name == "u8"
	assert calls == 2
}
') or { panic(err) }
}

fn test_eval_rune_literals_keep_unicode_values_and_fixed_array_layout() {
	mut e := create()
	e.run_text(r'
fn main() {
	ascii := `A`
	lambda := `λ`
	face := `🙂`
	assert int(ascii) == 65, "ASCII value"
	assert int(lambda) == 955, "Unicode BMP value"
	assert int(face) == 128578, "Unicode supplementary value"
	assert sizeof(ascii) == sizeof(rune), "ASCII width"
	assert sizeof(lambda) == sizeof(rune), "Unicode width"
	assert typeof(ascii).name == "rune", "rune inferred type"
	assert int(`\u03bb`) == 955, "Unicode BMP escape"
	assert int(`\U0001f642`) == 128578, "Unicode supplementary escape"
	assert int(`\x41`) == 65, "hex escape"
	assert int(`\n`) == 10, "newline escape"
	assert int(`\0`) == 0, "nul escape"
	assert int(`\\`) == 92, "backslash escape"
	assert int(`\``) == 96, "backtick escape"
	runes := [`A`, `λ`, `🙂`]!
	assert typeof(runes).name == "[3]rune", "rune fixed array type"
	assert sizeof(runes) == 3 * sizeof(rune), "rune fixed array width"
	assert int(runes[1]) == 955, "rune fixed array BMP value"
	assert int(runes[2]) == 128578, "rune fixed array supplementary value"
}
') or { panic(err) }
}
