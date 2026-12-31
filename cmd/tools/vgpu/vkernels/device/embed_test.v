module device

fn parse_embed(input string) (string, bool) {
	mut src := input.bytes()
	src << [u8(0), 0, 0, 0]
	mut tokens := []Token{len: src.len}
	tokenize(src, mut tokens, 0, u32(input.len))
	path := embed_path(src, tokens, 0)
	return input[path.start..path.start + path.len], path.root
}

fn test_embed_path() {
	local, rooted := parse_embed(r"$embed_file(r'../a b').to_string()")
	assert local == '../a b'
	assert !rooted
	path, root := parse_embed(r'$embed_file("@VEXEROOT/lib/data").to_string()')
	assert path == 'lib/data'
	assert root
	for expr in [r"$embed_file('').to_string()", r"$embed_file('/tmp/data').to_string()",
		r"$embed_file('@VEXEROOT/').to_string()", r"$embed_file('a').to_bytes()",
		r"$embed_file('a', .zlib).to_string()", r"$embed_file('$name').to_string()",
		r"$embed_file('a').to_string("] {
		invalid, _ := parse_embed(expr)
		assert invalid == '', expr
	}
}

fn test_embedded_data_layout() {
	// Two source ranges, two module ids, then two records and three payload words.
	files := [u32(0), 40, 90, 0, 1, 2, 3, 12, 0, 55, 2, 0x64636261, 0, 0x65]
	assert embed_offset(files, 2, 12) == 0
	assert embed_offset(files, 2, 55) == 2
	assert embed_offset(files, 2, 40) == 0xffffffff
	mut output := []u32{len: 5, init: 1}
	write_embeds(files, 2, mut output, 4, 1, 2)
	assert output == [u32(1), 1, 0, 1, 1]
	write_embeds(files, 2, mut output, 4, 0, 2)
	assert output == [u32(1), 0x64636261, 0, 0x65, 1]
}

fn test_embedded_address_fixups() {
	for offset in [u32(0), 0x4000, 0x7fffff] {
		mut a := ArrayCode{ code: []u32{len: 5}, limit: 5 }
		embed_address(mut a, offset)
		assert a.err == 0 && a.pc == 5
		low := embed_fixup(a.code[1], 101, 112)
		high := embed_fixup(a.code[2], 102, 112)
		assert low & 0xffe0001f == 0x52800009
		assert high & 0xffe0001f == 0x72a00009
		assert ((low >> 5) & 0xffff) | (((high >> 5) & 0xffff) << 16) == (offset + 12) * 4
	}
}
