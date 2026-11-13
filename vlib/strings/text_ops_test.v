module strings

fn test_split_after() {
	assert split_after('a.b.c', '.') == ['a.', 'b.', 'c']
	assert split_after('a.b.', '.') == ['a.', 'b.', ''], 'trailing separator yields a final empty piece, like Go'
	assert split_after('abc', '.') == ['abc']
	assert split_after('', '.') == ['']
	assert split_after('a::b::c', '::') == ['a::', 'b::', 'c']
	assert split_after('a-b', 'xyz') == ['a-b']
	assert split_after('abc', '') == ['abc']
	assert split_after('...', '.') == ['.', '.', '.', '']
}

fn test_equal_fold() {
	assert equal_fold('Go', 'GO')
	assert equal_fold('go', 'GO')
	assert equal_fold('', '')
	assert equal_fold('Abc123!', 'aBC123!')
	assert !equal_fold('Go', 'Go!')
	assert !equal_fold('abc', 'abd')
	assert !equal_fold('Ä', 'ä'), 'non-ASCII is not folded'
	assert equal_fold('Ä', 'Ä')
}

fn test_last_index_any() {
	assert last_index_any('abcabc', 'bc') == 5
	assert last_index_any('hello', 'lo') == 4
	assert last_index_any('hello', 'z') == -1
	assert last_index_any('', 'a') == -1
	assert last_index_any('abc', '') == -1
	assert last_index_any('aaa', 'a') == 2
	assert last_index_any('a.b.c', '.') == 3
}

fn test_last_index_any_all_byte_values() {
	mut bytes := []u8{len: 256}
	for i in 0 .. bytes.len {
		bytes[i] = u8(i)
	}
	source := bytes.bytestr()
	for count in [1, 2, 4, 5, 8, 16, 31, 64, 256] {
		assert last_index_any(source, bytes[..count].bytestr()) == count - 1
		assert last_index_any(source, bytes[256 - count..].bytestr()) == 255
	}
	assert last_index_any(bytes[..64].bytestr(), bytes[64..128].bytestr()) == -1
	assert last_index_any('abcabc', 'zzzzy') == -1
	assert last_index_any('abcabc', 'zzzcb') == 5
}

fn test_last_index_any_short_input_fallback() {
	// s.len < chars.len / 4: both hits and misses must use the direct scan.
	assert last_index_any('za', 'abcdefghijklmnop') == 1
	assert last_index_any('az', 'abcdefghijklmnop') == 0
	assert last_index_any('yz', 'abcdefghijklmnop') == -1
}

fn test_last_index_any_last_byte_fast_path() {
	assert last_index_any('xxxxxxxxz', 'yz') == 8
	assert last_index_any('xxxxxxxxz', 'abcdeyz') == 8
	assert last_index_any('xxxxxxxxz', 'abcde') == -1
}

fn test_contains_rune() {
	assert contains_rune('héllo', `é`)
	assert !contains_rune('hello', `é`)
	assert contains_rune('abc', `b`)
	assert !contains_rune('', `a`)
	assert contains_rune('日本語', `本`)
}

fn test_text_ops_boundaries_and_unicode_contracts() {
	assert split_after('é::文::', '::') == ['é::', '文::', '']
	assert split_after('', '') == ['']
	assert split_after('aba', 'aba') == ['aba', '']
	assert last_index_any('aéz', 'é') == 2
	assert last_index_any('é', 'ø') == 0, 'this API intentionally searches bytes'
	assert contains_rune('x😀y', `😀`)
	assert !contains_rune('é', `ø`)
	assert equal_fold('Vé', 'vé')
	assert !equal_fold('VÉ', 'vé')
}

fn test_title() {
	assert title('hello world') == 'Hello World'
	assert title('already Title') == 'Already Title'
	assert title('') == ''
}

fn test_fields() {
	assert fields('  a b  c ') == ['a', 'b', 'c']
	assert fields('') == []
	assert fields('   ') == []
}

fn test_fields_func() {
	f := fn (r rune) bool { return r == `,` }
	assert fields_func('a,b,,c', f) == ['a', 'b', 'c']
}

fn test_count_rune() {
	assert count_rune('hello', `l`) == 2
}

fn test_index_rune() {
	assert index_rune('hello', `e`) == 1
	assert index_rune('hello', `z`) == -1
}

fn test_last_index_rune() {
	assert last_index_rune('hello', `l`) == 3
	assert last_index_rune('hello', `z`) == -1
}

fn test_reader() {
	mut r := new_reader('hello')
	mut buf := []u8{len: 3}
	n := r.read(mut buf) or { 0 }
	assert n == 3
	assert buf.bytestr() == 'hel'
	assert r.len() == 2
	r.reset('world')
	assert r.len() == 5
}

fn test_to_valid_utf8() {
	assert to_valid_utf8('abc', '') == 'abc'
}
