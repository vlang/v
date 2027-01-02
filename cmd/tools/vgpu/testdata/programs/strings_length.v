// Strings with NUL bytes, and every routine that reads or stores a length.
struct Item {
	name string
	size int
}

fn pick(s string) ?string {
	if s.len > 3 {
		return s[..3]
	}
	return none
}

fn main() {
	z := 'a\x00b\x00'
	println(z.len)
	println(z.bytes().hex())
	println((z + 'c').len)
	println(z == 'a')
	println(z[2])
	println(z.contains('\x00b'))
	println(z.index('b') or { -1 })
	println(z.split('\x00').len)
	println(z.replace('\x00', '00'))
	println([u8(65), 0, 66].bytestr().len)
	println([u8(65), 200, 66].bytestr().bytes().hex())
	println(z < 'a')
	println('a' < z)
	mut m := map[string]int{}
	m[z] = 4
	m['a'] = 5
	println(m[z] + m['a'] * 10)
	println(m['zz'])
	for c in z {
		println(c)
	}
	for i, c in 'héllo' {
		println('${i}=${c}')
	}
	println('  x y\t'.trim_space() + '|')
	println('a b c'.all_after(' ') + 'a b c'.all_after_last(' ') + 'a b c'.all_before(' ') + 'a b c'.all_before_last(' '))
	println('xxhixx'.trim('x') + 'xxhixx'.trim_left('x') + 'xxhixx'.trim_right('x') + 'xxhi'.trim_string_left('xx').len.str() + 'hixx'.trim_string_right('xx').len.str())
	println('a\r\nb\rc\n\nd'.split_into_lines().len)
	println('a\r\nb\rc\n\nd'.split_into_lines().join('|'))
	println(-123.str() + 0.str() + 9223372036854775807.str())
	println((-123).str().len)
	println('${z.len} ${true} ${false} ${`x`}'.len)
	println(pick('abcdef') or { '' })
	println((pick('ab') or { 'none' }).len)
	println(['b', 'a', 'c'].index('c'))
	println('c' in ['b', 'a', 'c'])
	println('HeLLo'.to_lower_ascii().len)
	println('HeLLo'.to_upper_ascii() + 'HeLLo'.to_lower())
	println('a.b.c'.split_nth('.', 2).join('/'))
	println('añb'.split('').len)
	println('añb'.runes().len)
	println('añb'.runes().string())
	i := Item{'x', 1}
	println(i == Item{'x', 1})
	println(i.name.len)
	s := match 'abc' {
		'ab' { 1 }
		'abc', 'd' { 2 }
		else { 3 }
	}
	println(s)
	println('abc'.starts_with('ab') && !'ab'.starts_with('abc') && 'abc'.ends_with('bc') && !'c'.ends_with('bc') && 'x'.ends_with(''))
	println('a-b'.replace('-', '+++') + 'aaa'.replace('a', ''))
	println(''.split(',').len)
	println(''.split_into_lines().len)
	println(Item{}.name.len)
	mut names := [3]string{}
	names[1] = 'q'
	println(names[0] + names[1] + names[2])
	println(rune(0).str().len)
	err := error('bad')
	println(err)
	println('0x1F'.int() + '12abc'.int())
}
