module von

fn test_parse_all_value_kinds() {
	source := '// header
	App {
		name: \'my-service\' // inline
		label: "double quoted"
		tag: bare.word-1
		port: 8080
		delta: -42
		ratio: 0.75
		scientific: -2.5e-2
		debug: true
		off: false
		hosts: [\'localhost\', \'127.0.0.1\',]
		db: {
			\'quoted key\': \'v\'
			port: 5432
		}
	}'
	doc := parse(source)!
	assert doc.root == 'App'
	assert doc.fields.len == 11
	assert doc.fields[0].name == 'name'
	assert doc.fields[0].value is string
	assert (doc.fields[0].value as string) == 'my-service'
	assert (doc.fields[2].value as string) == 'bare.word-1'
	assert (doc.fields[3].value as i64) == 8080
	assert (doc.fields[4].value as i64) == -42
	assert (doc.fields[5].value as f64) == 0.75
	assert (doc.fields[6].value as f64) == -2.5e-2
	assert (doc.fields[7].value as bool) == true
	assert (doc.fields[8].value as bool) == false
	hosts := doc.fields[9].value as []Value
	assert hosts.len == 2
	assert (hosts[0] as string) == 'localhost'
	db := doc.fields[10].value as []Field
	assert db.len == 2
	assert db[0].name == 'quoted key'
	assert (db[0].value as string) == 'v'
	assert db[1].name == 'port'
	assert (db[1].value as i64) == 5432
}

fn test_parse_escapes_and_utf8() {
	source := 'App {
		a: \'line\\nnext\\tend\'
		b: "it\'s ok"
		c: \'both \\\' and " quotes\'
		d: \'café 🎼\'
		e: \'slash\\\\here\'
	}'
	doc := parse(source)!
	assert (doc.fields[0].value as string) == 'line\nnext\tend'
	assert (doc.fields[1].value as string) == "it's ok"
	assert (doc.fields[2].value as string) == 'both \' and " quotes'
	assert (doc.fields[3].value as string) == 'café 🎼'
	assert (doc.fields[4].value as string) == 'slash\\here'
	roundtrip := parse(encode_document(&doc))!
	assert (roundtrip.fields[0].value as string) == (doc.fields[0].value as string)
	assert (roundtrip.fields[1].value as string) == (doc.fields[1].value as string)
	assert (roundtrip.fields[2].value as string) == (doc.fields[2].value as string)
	assert (roundtrip.fields[3].value as string) == (doc.fields[3].value as string)
	assert (roundtrip.fields[4].value as string) == (doc.fields[4].value as string)
}

fn test_parse_control_character_escapes() {
	source := "App { a: 'nul\\u0000 esc\\u001b del\\u007f' }"
	doc := parse(source)!
	value := doc.fields[0].value as string
	assert value == 'nul\x00 esc\x1b del\x7f'
	encoded := encode_document(&doc)
	assert encoded.contains('\\u0000')
	assert encoded.contains('\\u001b')
	assert encoded.contains('\\u007f')
	assert (parse(encoded)!.fields[0].value as string) == value
}

fn test_parse_optional_commas() {
	doc := parse('App { a: 1, b: 2, c: [3, 4,], d: { x: 5, }, }')!
	assert doc.fields.len == 4
	arr := doc.fields[2].value as []Value
	assert arr.len == 2
}

fn test_parse_errors_report_line_and_column() {
	cases := [
		'App { a: 1 a: 2 }',
		"App { a: 'bad\\q' }",
		"App { a: 'unterminated }",
		'App { a 1 }',
		'App { a: [1, 2 }',
		'App { a: { x: 1 }',
		'App { a: @ }',
		"App { a: '\\u12' }",
		"App { a: '\\u00zz' }",
		"App { a: '\\u0100' }",
		'App { a: 99999999999999999999999 }',
		'App { a: 1e }',
		'App { a: 1 } trailing',
		'123 { a: 1 }',
		'App { : 1 }',
	]
	for source in cases {
		mut failed := false
		parse(source.clone()) or {
			assert err is Error
			assert err.line >= 1
			assert err.column >= 1
			assert err.code() == 1
			assert err.msg().starts_with('von: ')
			failed = true
		}
		assert failed, 'expected error for: ${source}'
	}
}

fn test_parse_duplicate_and_error_positions() {
	parse('App {\n\ta: 1\n\ta: 2\n}') or {
		e := err as Error
		assert e.line == 3
		assert e.column == 2
		assert e.detail.contains('duplicate')
		return
	}
	assert false
}

fn test_parse_depth_limit() {
	mut source := 'App {'
	for _ in 0 .. 300 {
		source += ' a: {'
	}
	source += ' x: 1'
	for _ in 0 .. 300 {
		source += ' }'
	}
	source += ' }'
	parse(source.clone()) or {
		e := err as Error
		assert e.detail.contains('nesting depth')
		return
	}
	assert false
}

fn test_comments_preserved_on_round_trip() {
	source := "// header comment
	// second header
	App {
		// leading for name
		name: 'demo' // trailing for name
		db: {
			// nested comment
			port: 5432 // nested trailing
		}
		port: 8080
	}"
	doc1 := parse(source)!
	assert doc1.header_comments == [' header comment', ' second header']
	assert doc1.fields[0].leading_comments == [' leading for name']
	assert doc1.fields[0].trailing_comment == ' trailing for name'
	text := encode_document(&doc1)
	doc2 := parse(text)!
	assert doc2.header_comments == doc1.header_comments
	assert doc2.fields[0].leading_comments == doc1.fields[0].leading_comments
	assert doc2.fields[0].trailing_comment == doc1.fields[0].trailing_comment
	nested1 := doc1.fields[1].value as []Field
	nested2 := doc2.fields[1].value as []Field
	assert nested1[0].leading_comments == nested2[0].leading_comments
	assert nested1[0].trailing_comment == nested2[0].trailing_comment
	assert encode_document(&doc2) == text
}

fn test_encode_document_is_deterministic() {
	mut items := []Value{}
	items << Value('x')
	items << Value('y')
	doc := Document{
		root:   'App'
		fields: [
			Field{ name: 'z', value: Value(i64(1)), line: 1, column: 1 }
			Field{
				name:   'map'
				value:  Value(map[string]Value{
					'b': Value(i64(2))
					'a': Value(i64(1))
				})
				line:   2
				column: 1
			}
			Field{ name: 'items', value: Value(items), line: 3, column: 1 }
		]
	}
	expected := "App {
	z: 1
	map: { a: 1, b: 2 }
	items: ['x', 'y']
}"
	assert encode_document(&doc) == expected
	assert encode_document(&doc) == encode_document(&doc)
}

fn test_encode_document_multiline_containers() {
	mut items := []Value{}
	for i in 0 .. 20 {
		items << Value('long-item-number-${i}')
	}
	doc := Document{
		root:   'App'
		fields: [Field{ name: 'items', value: Value(items), line: 1, column: 1 }]
	}
	text := encode_document(&doc)
	assert text.contains('[\n')
	assert text.contains("\t\t'long-item-number-0',")
	assert parse(text)!.fields.len == 1
}
