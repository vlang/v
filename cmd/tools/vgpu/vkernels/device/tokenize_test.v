module device

fn test_tokenize_file_range() {
	mut src := 'skip /* a /* nested */ b */ value |= 0x2a // ignored\n\$if x'.bytes()
	end := u32(src.len)
	src << [u8(0), 0, 0, 0]
	mut tokens := []Token{len: src.len + 1}
	assert tokenize(src, mut tokens, 5, end)
	assert tokens[4] == Token{}
	assert src[tokens[5].start..tokens[5].end].bytestr() == 'value'
	assert tokens[5].kind == u32(Kind.name)
	assert tokens[6].kind == u32(Kind.or_assign)
	assert tokens[7].kind == u32(Kind.number)
	assert tokens[8].kind == `$`
	assert tokens[10].end == end
	for i in 11 .. 15 {
		assert tokens[i] == Token{end, end, u32(Kind.eof)}
	}
	assert tokens[15] == Token{}
}

fn test_startup_string_arguments() {
	for input, expected in {
		'f()':                2
		"f('a')":             3
		"f('a', 'b,c', 'd')": 7
		"f('a',)":            3
		"f('a', 1)":          3
		"f('a' 'b')":         3
		"f('a', 'b'":         5
	} {
		mut src := input.bytes()
		src << [u8(0), 0, 0, 0]
		mut tokens := []Token{len: src.len}
		tokenize(src, mut tokens, 0, u32(input.len))
		assert string_arguments_end(tokens, 2) == u32(expected)
	}
}

fn test_unterminated_input() {
	for input in ['/*', '/* /* */', '"', "r'", '`'] {
		mut src := input.bytes()
		src << [u8(0), 0, 0, 0]
		mut tokens := []Token{len: src.len}
		assert !tokenize(src, mut tokens, 0, u32(input.len))
		assert tokens[0] == Token{0, u32(input.len), u32(Kind.bad)}
		assert tokens[1].kind == u32(Kind.eof)
	}
}

fn test_matrix_dimensions() {
	for tag in 0 .. 11 {
		for cols in [u32(1), 8, 1024] {
			row := fixed_base + u32(tag) * fixed_unit + cols - 1
			assert fixed_i32(row) == (tag == 3)
			for rows in [u32(1), 16, 1024] {
				t := matrix_of(rows, row)
				assert matrix_type(t)
				assert !fixed_i32(t)
				assert fixed_length(t) == rows
				assert matrix_row(t) == row
				assert fixed_length(matrix_row(t)) == cols
				assert matrix_of(1, t) == 0
			}
		}
	}
	assert matrix_of(0, fixed_base) == 0
	assert matrix_of(1025, fixed_base) == 0
	assert matrix_of(1, fixed_base + 1024) == 0
	assert matrix_of(1, array_unit) == 0
	for n in ['0', '131073', '1.2', '0xff'] {
		assert dimension_value(n.bytes(), Token{0, u32(n.len), u32(Kind.number)}) == 0
	}
	assert dimension_value('32768'.bytes(), Token{0, 5, u32(Kind.number)}) == 32768
}

fn test_fixed_row_lengths_and_element_tags() {
	assert dimension_value('131072'.bytes(), Token{0, 6, u32(Kind.number)}) == max_row_length
	for tag in 0 .. 11 {
		for n in [u32(1), 32768, 32769, 65535, 65536, 65537, 131072] {
			t := fixed_row(n, u32(tag) * fixed_unit, 0)
			assert fixed_length(t) == n
			assert row_tag(t) == u32(tag)
			assert fixed_i32(t) == (tag == 3)
			assert !matrix_type(t) && !record_array(t) && !alias_array(t)
		}
	}
	assert fixed_row(131073, 0, 0) == 0
	assert fixed_row(32769, 0, 1) == 0
	assert fixed_row(32768, 0, 1) == array_unit + fixed_base + 32767
}

fn test_startup_branch_stays_in_function() {
	mut a := ArrayCode{ code: []u32{len: 16}, limit: 16 }
	ready := begin_startup(mut a, 254)
	put(mut a, 0xd2800000)
	end_startup(mut a, 254, ready)
	assert a.err == 0
	assert ready + (a.code[ready] >> 5 & 0x7ffff) == a.pc - 1
	for limit in 0 .. int(a.pc) {
		mut small := ArrayCode{ code: []u32{len: limit + 1, init: 123}, limit: u32(limit) }
		branch := begin_startup(mut small, 254)
		put(mut small, 0xd2800000)
		end_startup(mut small, 254, branch)
		assert small.err == 11
		assert small.code[limit] == 123
	}
}

fn test_array_emission_stays_in_function() {
	row := fixed_base + 2 * fixed_unit + 7
	t := matrix_of(16, row)
	for duplicate in [true, false] {
		mut a := ArrayCode{ code: []u32{len: 64}, limit: 64 }
		fixed_storage(mut a, t, row, false, duplicate)
		assert a.err == 0
		assert a.relocs == 2
		assert a.code.filter(it == call_malloc).len == 2
		for limit in 0 .. int(a.pc) {
			mut small := ArrayCode{ code: []u32{len: limit + 1, init: 123}, limit: u32(limit) }
			fixed_storage(mut small, t, row, false, duplicate)
			assert small.err == 11
			assert small.pc == limit
			assert small.code[limit] == 123
		}
	}
}

fn test_rune_value() {
	for input, expected in {
		'`x`':                u32(120)
		r'`\n`':              u32(10)
		'`é`':                u32(233)
		'`界`':               u32(0x754c)
		'`🌊`':               u32(0x1f30a)
		'``':                 bad_rune
		'`yz`':               bad_rune
		r'`\q`':              bad_rune
		'`\xc0\x80`':         bad_rune
		'`\xe0\x80\x80`':     bad_rune
		'`\xed\xa0\x80`':     bad_rune
		'`\xf4\x90\x80\x80`': bad_rune
		'`\xe2\x82`':         bad_rune
		'`\xe2A\xac`':        bad_rune
	} {
		assert rune_value(input.bytes(), Token{0, u32(input.len), u32(Kind.rune_lit)}) == expected
	}
}

fn test_fixed_sum_identity() {
	for id in [u32(0), 1, 65535] {
		for n in [u32(1), 256, 4096] {
			t := array_of_sums(n, id)
			assert sum_array(t)
			assert array_sum_id(t) == id
			assert fixed_length(t) == n
			assert !alias_array(t) && !record_array(t) && !fixed_i32(t)
			assert matrix_of(2, t) == 0
		}
	}
	assert array_of_sums(0, 0) == 0
	assert array_of_sums(4097, 0) == 0
	assert array_of_sums(1, 65536) == 0
	assert !sum_array(array_of_alias(1, 1 << 16))
	assert array_of_alias(1, 0) == 0
}

fn test_fixed_alias_identity() {
	for kind in [u32(1), alias_i32, alias_last] {
		for id in [u32(0), 1, 65535] {
			alias_id := (kind << 16) | id
			for n in [u32(1), 20, 256] {
				t := array_of_alias(n, alias_id)
				assert alias_array(t)
				assert fixed_length(t) == n
				assert array_alias_id(t) == alias_id
				assert fixed_i32(t) == (kind == alias_i32)
				assert matrix_of(1, t) == 0
			}
			assert array_of_alias(0, alias_id) == 0
			assert array_of_alias(257, alias_id) == 0
		}
	}
}

fn test_target_predicate() {
	for name in ['js', 'wasm', 'native', 'arm64', 'macos', 'unknown'] {
		expected := if name in ['macos', 'arm64'] {
			1
		} else if name == 'unknown' {
			2
		} else {
			0
		}
		assert target_predicate(name.bytes(), Token{0, u32(name.len), u32(Kind.name)}) == expected
	}
}

fn test_record_array_layout() {
	for id in [u32(0), 1, 65535] {
		for n in [u32(1), 64, 256] {
			t := array_of_records(n, id)
			assert record_array(t)
			assert !alias_array(t) && !matrix_type(t) && !fixed_i32(t)
			assert fixed_length(t) == n
			assert array_record_id(t) == id
			assert matrix_of(2, t) == 0
		}
	}
	assert array_of_records(0, 0) == 0
	assert array_of_records(257, 0) == 0
	assert array_of_records(1, 65536) == 0
	assert record_stride(0, 0) == 8
	assert record_stride(1, 64) == 64
	assert record_stride(9, 64 | owns_fixed_arrays) == 128
	assert record_stride(3, 16) == 32
	assert pair_kind(`>`, `>`) == u32(Kind.right_shift)
	for duplicate in [true, false] {
		mut a := ArrayCode{ code: []u32{len: 64}, limit: 64 }
		record_storage(mut a, 256, 64, 64, duplicate)
		assert a.err == 0
		assert a.relocs == 1
		assert a.code.filter(it == call_malloc).len == 1
		for limit in 0 .. int(a.pc) {
			mut small := ArrayCode{ code: []u32{len: limit + 1, init: 123}, limit: u32(limit) }
			record_storage(mut small, 256, 64, 64, duplicate)
			assert small.err == 11
			assert small.pc == limit
			assert small.code[limit] == 123
		}
	}
}
