import strings { center, contains_rune, cut, cut_last, cut_prefix, cut_suffix, equal_fold, indent, last_index_any, pad_left, pad_right, split_after, zfill }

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

fn test_cut() {
	before, after, found := cut('a=b', '=')
	assert found
	assert before == 'a'
	assert after == 'b'
	b2, a2, f2 := cut('a=b=c', '=')
	assert f2
	assert b2 == 'a'
	assert a2 == 'b=c'
	b3, a3, f3 := cut('nope', '=')
	assert !f3
	assert b3 == 'nope'
	assert a3 == ''
}

fn test_cut_prefix() {
	s, ok := cut_prefix('abc', 'ab')
	assert ok
	assert s == 'c'
	s2, ok2 := cut_prefix('abc', 'x')
	assert !ok2
	assert s2 == 'abc'
}

fn test_cut_suffix() {
	s, ok := cut_suffix('abc', 'bc')
	assert ok
	assert s == 'a'
	s2, ok2 := cut_suffix('abc', 'x')
	assert !ok2
	assert s2 == 'abc'
}

fn test_cut_unicode() {
	// V strings are UTF-8 and indexing/slicing are byte-based, matching Go.
	before, after, found := cut('café=rest', '=')
	assert found
	assert before == 'café'
	assert after == 'rest'
	// multibyte separator
	b, a, f := cut('hello—world', '—')
	assert f
	assert b == 'hello'
	assert a == 'world'
	// absent separator with multibyte content
	b2, a2, f2 := cut('café', '=')
	assert !f2
	assert b2 == 'café'
	assert a2 == ''
	// unicode separator
	bu, au, fu := cut('αβγ—δε', '—')
	assert fu
	assert bu == 'αβγ'
	assert au == 'δε'
	// unicode separator absent
	bu2, au2, fu2 := cut('αβγδε', '—')
	assert !fu2
	assert bu2 == 'αβγδε'
	assert au2 == ''
	// empty separator
	be, ae, fe := cut('café', '')
	assert fe
	assert be == ''
	assert ae == 'café'
}

fn test_cut_prefix_unicode() {
	s, ok := cut_prefix('cafésuffix', 'café')
	assert ok
	assert s == 'suffix'
	s2, ok2 := cut_prefix('cafésuffix', 'cafe')
	assert !ok2
	assert s2 == 'cafésuffix'
}

fn test_cut_suffix_unicode() {
	s, ok := cut_suffix('prefixcafé', 'café')
	assert ok
	assert s == 'prefix'
	s2, ok2 := cut_suffix('prefixcafé', 'cafe')
	assert !ok2
	assert s2 == 'prefixcafé'
}

fn test_cut_empty_inputs_and_boundaries() {
	b0, a0, f0 := cut('', '')
	assert f0
	assert b0 == ''
	assert a0 == ''
	b1, a1, f1 := cut('', '=')
	assert !f1
	assert b1 == ''
	assert a1 == ''
	b2, a2, f2 := cut('abc', 'abc')
	assert f2
	assert b2 == ''
	assert a2 == ''
	b3, a3, f3 := cut('=abc=', '=')
	assert f3
	assert b3 == ''
	assert a3 == 'abc='
	b4, a4, f4 := cut('abc=', '=')
	assert f4
	assert b4 == 'abc'
	assert a4 == ''
	b5, a5, f5 := cut('abc', 'abcd')
	assert !f5
	assert b5 == 'abc'
	assert a5 == ''
}

fn test_cut_empty_affixes() {
	for s in ['', 'abc'] {
		without_prefix, has_prefix := cut_prefix(s, '')
		assert has_prefix
		assert without_prefix == s
		without_suffix, has_suffix := cut_suffix(s, '')
		assert has_suffix
		assert without_suffix == s
	}
}

fn test_cut_affixes_match_whole_strings_and_remove_once() {
	for s in ['abc', 'café'] {
		without_prefix, has_prefix := cut_prefix(s, s)
		assert has_prefix
		assert without_prefix == ''
		without_suffix, has_suffix := cut_suffix(s, s)
		assert has_suffix
		assert without_suffix == ''
		prefix_once, prefix_found := cut_prefix(s + s, s)
		assert prefix_found
		assert prefix_once == s
		suffix_once, suffix_found := cut_suffix(s + s, s)
		assert suffix_found
		assert suffix_once == s
		long_prefix, no_prefix := cut_prefix(s, s + s)
		assert !no_prefix
		assert long_prefix == s
		long_suffix, no_suffix := cut_suffix(s, s + s)
		assert !no_suffix
		assert long_suffix == s
	}
}

fn test_cut_preserves_binary_content() {
	s := [u8(0xff), 0, 0xfe].bytestr()
	before, after, found := cut(s, '\x00')
	assert found
	assert before.bytes() == [u8(0xff)]
	assert after.bytes() == [u8(0xfe)]
	without_prefix, has_prefix := cut_prefix(s, [u8(0xff), 0].bytestr())
	assert has_prefix
	assert without_prefix.bytes() == [u8(0xfe)]
	without_suffix, has_suffix := cut_suffix(s, [u8(0), 0xfe].bytestr())
	assert has_suffix
	assert without_suffix.bytes() == [u8(0xff)]
}

fn test_cut_last() {
	b, a, f := cut_last('a=b', '=')
	assert f && b == 'a' && a == 'b'
	b2, a2, f2 := cut_last('a=b=c', '=')
	assert f2 && b2 == 'a=b' && a2 == 'c'
	b3, a3, f3 := cut_last('nope', '=')
	assert !f3 && b3 == 'nope' && a3 == ''
	// An empty separator matches at the end, unlike cut:
	b4, a4, f4 := cut_last('abc', '')
	assert f4 && b4 == 'abc' && a4 == ''
	b5, a5, f5 := cut_last('', '')
	assert f5 && b5 == '' && a5 == ''
	b6, a6, f6 := cut_last('', '=')
	assert !f6 && b6 == '' && a6 == ''
	// Separator at the start or the end:
	b7, a7, f7 := cut_last('=abc', '=')
	assert f7 && b7 == '' && a7 == 'abc'
	b8, a8, f8 := cut_last('abc=', '=')
	assert f8 && b8 == 'abc' && a8 == ''
	// Only the last occurrence is cut:
	b9, a9, f9 := cut_last('x.y.z', '.')
	assert f9 && b9 == 'x.y' && a9 == 'z'
}

fn test_cut_last_unicode() {
	b, a, f := cut_last('café=rest', '=')
	assert f && b == 'café' && a == 'rest'
	b2, a2, f2 := cut_last('hello—world', '—')
	assert f2 && b2 == 'hello' && a2 == 'world'
	b3, a3, f3 := cut_last('αβγ—δε', '—')
	assert f3 && b3 == 'αβγ' && a3 == 'δε'
	b4, a4, f4 := cut_last('αβγδε', '—')
	assert !f4 && b4 == 'αβγδε' && a4 == ''
}

fn test_cut_last_preserves_binary_content() {
	s := [u8(0xff), 0, 0xfe].bytestr()
	before, after, found := cut_last(s, '\x00')
	assert found
	assert before.bytes() == [u8(0xff)]
	assert after.bytes() == [u8(0xfe)]
}

fn test_pad_left() {
	assert pad_left('abc', 6, ' ') == '   abc'
	assert pad_left('abc', 6, '-') == '---abc'
	assert pad_left('abc', 3, '-') == 'abc'
	assert pad_left('abc', 6, 'xy') == 'xyxabc'
	assert pad_left('', 3, '-') == '---'
	assert pad_left('abc', 6, '') == 'abc'
}

fn test_pad_right() {
	assert pad_right('abc', 6, ' ') == 'abc   '
	assert pad_right('abc', 6, '-') == 'abc---'
	assert pad_right('abc', 6, 'xy') == 'abcxyx'
}

fn test_center() {
	assert center('abc', 7, ' ') == '  abc  '
	assert center('abc', 8, ' ') == '  abc   '
	assert center('abc', 6, '-') == '-abc--'
	assert center('abc', 3, '-') == 'abc'
}

fn test_zfill() {
	assert zfill('42', 5) == '00042'
	assert zfill('-42', 5) == '-0042'
	assert zfill('+42', 5) == '+0042'
	assert zfill('42', 2) == '42'
	assert zfill('', 3) == '000'
}

fn test_pad_unicode() {
	assert pad_left('😀', 3, '-') == '--😀'
	assert zfill('😀', 4) == '000😀'
}

fn test_padding_nonpositive_and_short_widths() {
	for width in [-10, 0, 1, 2] {
		assert pad_left('é😀', width, '界') == 'é😀'
		assert pad_right('é😀', width, '界') == 'é😀'
		assert center('é😀', width, '界') == 'é😀'
		assert zfill('é😀', width) == 'é😀'
	}
	assert pad_right('abc', 8, '') == 'abc'
	assert center('abc', 8, '') == 'abc'
	assert pad_left('', 0, '-') == ''
	assert pad_right('', -1, '-') == ''
	assert center('', 0, '-') == ''
	assert zfill('', -1) == ''
}

fn test_padding_repeats_complete_unicode_runes() {
	assert pad_left('é', 4, '界😀') == '界😀界é'
	assert pad_right('é', 4, '界😀') == 'é界😀界'
	assert center('é', 6, '界😀') == '界😀é界😀界'
	assert pad_right('', 3, '界😀') == '界😀界'
	assert center('', 3, '界😀') == '界界😀'
}

fn test_center_extra_padding_is_always_on_the_right() {
	assert center('ab', 5, '-') == '-ab--'
	assert center('abc', 6, '-') == '-abc--'
	assert center('ab', 3, 'xy') == 'abx'
}

fn test_zfill_sign_and_unicode() {
	assert zfill('+', 3) == '+00'
	assert zfill('-', 3) == '-00'
	assert zfill('-é😀', 5) == '-00é😀'
	assert zfill('+é😀', 5) == '+00é😀'
	assert zfill('−42', 5) == '00−42'
	assert zfill(' -42', 6) == '00 -42'
	assert zfill('--42', 6) == '-00-42'
}

fn test_zfill_preserves_body_bytes_after_sign() {
	for sign in [u8(`+`), u8(`-`)]! {
		input := [sign, u8(0xff), u8(0)].bytestr()
		expected := [sign, u8(`0`), u8(`0`), u8(0xff), u8(0)].bytestr()
		assert zfill(input, 5) == expected
	}
}

fn test_indent() {
	assert indent('a\nb', '> ', false) == '> a\n> b'
	assert indent('a\nb', '> ', true) == 'a\n> b'
	assert indent('', '--', false) == '--'
	assert indent('x', '--', true) == 'x'
}

fn test_indent_code_block() {
	src := 'fn main() {\nprintln(1)\n}'
	assert indent(src, '\t', true) == 'fn main() {\n\tprintln(1)\n\t}'
}
