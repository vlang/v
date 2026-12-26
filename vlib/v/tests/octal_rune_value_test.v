const octal_max = `\377`

fn test_octal_rune_value() {
	assert int(`\177`) == 127
	assert int(`\200`) == 128
	assert int(`\377`) == 255
	assert octal_max == `\xff`
}
