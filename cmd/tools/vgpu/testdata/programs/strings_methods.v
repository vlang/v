fn show(a []string) {
	println(a.len.str() + ':' + a.join('|'))
}

fn bytes(a []u8) {
	println(a.len.str() + ':' + a.hex())
}

fn main() {
	for s in ['', 'a', 'a-b', '-a--b-', 'äöü', 'a-b-c-d', '--'] {
		show(s.rsplit('-'))
		show(s.rsplit(''))
		show(s.rsplit('--'))
		for n in 0 .. 4 {
			show(s.rsplit_nth('-', n))
			show(s.rsplit_nth('', n))
		}
		show(s.rsplit_any('-b'))
		println(s.len_utf8())
		println(s.expand_tabs(4) + s.rfill(`x`, 5) + s.lfill(`ü`, 4))
	}
	for s in ['helloWorld', 'XMLHttpRequest', 'XML2JSON', 'HTTPServer', 'getHTTPSUrl', 'aB', 'AB',
		'Ab', 'a_B', 'a__b', 'A1B2c', 'fooBar_baz', 'ABcd', 'aBcd', 'HTTP2Server', 'X', ''] {
		println(s.camel_to_snake() + ' ' + s.snake_to_camel() + ' ' + s.camel_to_snake().snake_to_camel())
	}
	for s in ['0x1f', '0xGG', '-0x1', '+0b10', '0b12', '0o17', '0o18', '0x', '0', '', 'x', '-',
		'0XAF', '0B1', '-0O7'] {
		println('${s.is_hex()} ${s.is_bin()} ${s.is_oct()}')
	}
	for s in ['0x1F2', '0x', '0b101', '0b111100001', '0x12_34', 'abc', '0xzz', ''] {
		bytes(s.u8_array())
	}
	println('a\tbc\td\n\te'.expand_tabs(4))
	println('\ta\n\t  b\n\n\tc\n'.trim_indent())
	println('\n    a\n      b\n  '.trim_indent())
	println('abc'.trim_indent() + ''.trim_indent())
	println('|a\n  |b\n   |c'.strip_margin())
	println('x|a\r\n  |b\n   c  \n\n'.strip_margin().replace('\r', 'R'))
	println('a\n#b\n#c'.strip_margin_custom(`#`))
	println('{0} {1} {2} {{x}} {a} {0}{'.format('p', 'q'))
	println('a\tb\t'.normalize_tabs(3) + 'aXbX'.replace_char(`X`, `-`, 2))
	println('hello'.substr_ni(-3, 10) + '.' + 'hello'.substr_ni(1, -1) + '.' + 'hello'.substr_ni(7, 9) + '.' + 'hello'.substr_ni(-10, 2))
	println('hello'.substr_or(1, 3, 'x') + 'hello'.substr_or(3, 1, 'x') + 'hello'.substr_or(0, 9, 'y'))
	println('hello'.substr_with_check(1, 9) or { err.msg() })
	println('hello'.substr_with_check(1, 3) or { err.msg() })
	a, b := 'xxhixx'.trim_indexes('x')
	c, d := 'xxxx'.trim_indexes('x')
	println('${a} ${b} ${c} ${d}')
	println('  a '.trim_space_left() + '|' + '  a '.trim_space_right() + '|')
	println('${'Hello World'.is_title()} ${'Hello world'.is_title()} ${''.is_title()} ${'true'.bool()} ${'t'.bool()} ${'x'.bool()}')
	println('${'é'.utf32_code()} ${'€'.utf32_code()} ${'a'.utf32_code()} ${''.utf32_code()} ${'😀'.utf32_code()} ${'abcde'.utf32_code()}')
	println([u8(0xe2), 0x82, 0xac].byterune() or { `?` })
	println([u8(1), 2, 3, 4, 5].byterune() or { `?` })
	println('${`é`.length_in_bytes()} ${`a`.length_in_bytes()} ${`€`.length_in_bytes()} ${`😀`.length_in_bytes()}')
	bytes(`€`.bytes())
	println(`é`.repeat(3) + `a`.repeat(-1) + u8(65).repeat(2) + '.')
	for i in 0 .. 256 {
		print(u8(i).str_escaped())
	}
	println('')
	mut names := ['ccc', 'B', 'aa', 'A', 'b', 'dd']
	names.sort_by_len()
	show(names)
	names.sort_ignore_case()
	println(names[0].to_lower() + names[5])
	s := 'abcdef'
	println(s#[-3..] + '.' + s#[1..-1] + '.' + s#[..3] + '.' + s#[-10..2] + '.' + s#[4..20] + '.' + s#[..-2] + '.' + s#[5..2] + '.' + s#[9..] + '.' + s#[..])
	n := [1, 2, 3, 4]
	for x in n#[-2..] {
		println(x)
	}
	println(n#[1..-1].len + n#[..9].len * 10 + n#[-9..].len * 100 + n#[3..1].len * 1000)
	i := 2
	println(s[..i] + s#[-i..])
	println(1.5.strg() + f32(2.25).strg() + 1e10.strg())
}
