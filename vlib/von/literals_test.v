module von

fn test_radix_integer_literals() {
	source := 'App { hex: 0xff upper: 0X10 oct: 0o17 bin: 0b1010 sep: 0x_1_f }'
	doc := parse(source)!
	assert (doc.fields[0].value as u64) == 255
	assert (doc.fields[1].value as u64) == 16
	assert (doc.fields[2].value as u64) == 15
	assert (doc.fields[3].value as u64) == 10
	assert (doc.fields[4].value as u64) == 31
	assert parse(encode_document(&doc))!.fields.len == 5

	for bad in ['App { a: 0x }', 'App { a: 0xZZ }', 'App { a: -0x10 }', 'App { a: 0o9 }',
		'App { a: 0b2 }'] {
		mut failed := false
		parse(bad.clone()) or { failed = true }
		assert failed, bad
	}
}

fn test_char_literals() {
	source := 'App { letter: `A` digit: `7` }'
	doc := parse(source)!
	assert (doc.fields[0].value as i64) == 65
	assert (doc.fields[1].value as i64) == 55
	assert parse(encode_document(&doc))!.fields[0].value is i64

	for bad in ['App { a: ` }', 'App { a: `ab` }'] {
		mut failed := false
		parse(bad.clone()) or { failed = true }
		assert failed, bad
	}
}

struct VonLiteralCfg {
	code   int
	fields []string
}

fn test_char_literal_decodes_into_int() {
	cfg := decode[VonLiteralCfg]('VonLiteralCfg { code: `A` fields: [] }')!
	assert cfg.code == 65
}

fn test_enum_literals_and_multiline_strings() {
	source := 'App {
		mode: .fast
		text: \'\'\'first line
		second line\'\'\'
		other: """raw
		lines"""
	}'
	doc := parse(source)!
	assert (doc.fields[0].value as string) == '.fast'
	assert (doc.fields[1].value as string).contains('\n')
	assert (doc.fields[2].value as string).contains('\n')
	encoded := encode_document(&doc)
	again := parse(encoded)!
	assert (again.fields[0].value as string) == '.fast'
	assert (again.fields[1].value as string) == (doc.fields[1].value as string)
	assert (again.fields[2].value as string) == (doc.fields[2].value as string)

	parse("App { text: '''unterminated") or {
		e := err as Error
		assert e.detail.contains('multiline')
		return
	}
	assert false
}
