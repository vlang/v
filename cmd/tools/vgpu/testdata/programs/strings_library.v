// Methods that the compiler loads as V code from cmd/tools/vgpu/builtin.
type Path = string

fn (p Path) kind() string {
	return 'path'
}

fn show(words []string) {
	println('${words.len}: ' + words.join('|'))
}

fn pair(s string, sep string) ?(string, string) {
	i := s.index(sep) or { return none }
	return s[..i], s[i + sep.len..]
}

fn checked(s string) !(string, int) {
	i := s.index('=') or { return error('no value in ' + s) }
	return s[..i], i
}

fn main() {
	for s in ['', 'a', 'hello brave new world', ' b\tc\n d ', 'naïve 猫', '-12', '+', '0x1f',
		'a_1', '9z', 'Title Case', 'UPPER', 'lower'] {
		println('[' + s + ']')
		println(s.index_u8(`e`))
		println(s.last_index_u8(`e`))
		println(s.contains_u8(` `))
		println(s.index_any('xyz e'))
		println(s.contains_any('w1'))
		println(s.contains_only('0123456789-'))
		println(s.contains_any_substr(['zz', 'ne']))
		println(s.index_after_('e', 2))
		println(s.index_after('', 1) or { -5 })
		println(s.index_after('e', -4) or { -5 })
		println(s.count('e'))
		println(s.count(''))
		show(s.fields())
		show(s.split_any(' ï'))
		show(s.split_any(''))
		show(s.split_by_space())
		println(s.replace_once('e', 'EE') + s.replace_once('', '.') + s.replace_once('q', ''))
		println(s.replace_each(['a', '1', 'e', '22', 'ne', 'x', 'w', '']))
		println(s.repeat(0) + '/' + s.repeat(1) + '/' + s.repeat(6))
		println(s.limit(6) + s.limit(0) + s.limit(-1))
		println(s.is_lower())
		println(s.is_upper())
		println(s.is_capital())
		println(s.starts_with_capital())
		println(s.capitalize() + s.uncapitalize() + s.title())
		println(s.is_int())
		println(s.is_blank())
		println(s.is_ascii())
		println(s.is_pure_ascii())
		println(s.is_identifier())
		println(s.indent_width())
		println(s.hash())
		println(s.hex())
		println(s.rpad('.', 3) + s.lpad('<>', 2) + s.lpad('x', -1))
		println(s.compare('hello'))
		println(s.after_char(`e`) + s.before('e') + s.after('e') + s.find_between('e', 'e'))
		println(s.match_glob('*e*'))
		println(s.match_glob('[^a-]*'))
		println(s.match_glob('?'))
	}
	println('abc'.substr(1, 3) + unsafe { 'abcdef'.substr_unsafe(2, 4) })
	mut name, mut ext := 'file.ts.dts'.split_once('.') or { return }
	println(name + ' ' + ext)
	name, ext = 'file.ts.dts'.rsplit_once('.') or { return }
	println(name + ' ' + ext)
	a, b := 'nothing'.split_once('.') or { 'x', 'y' }
	println(a + b)
	if i := 'one two'.index_after('t', 1) {
		println(i)
	}
	path := Path('dir/name')
	println(path.kind())
	println(path.index_u8(`/`))
	show(path.split('/'))
	println(['a', 'b'].join_lines())
	c, d := pair('left=>right', '=>') or { return }
	println(c + d)
	e, f := pair('left', '=>') or { 'none', 'at all' }
	println(e + f)
	g, h := checked('key=1') or { return }
	println(g + h.str())
	checked('key') or { println(err.msg()) }
}
