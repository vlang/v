// The field is_lit of strings, which string{} literals can set, and the pointer that they keep.
const c1 = 'abc'

struct S {
	a string = 'def'
	b string
}

fn rt(n int) string {
	return 'ab${n}cd'
}

fn view(p &u8, n int, flag int) string {
	return unsafe { string{ str: p, len: n, is_lit: flag } }
}

fn main() {
	r := rt(3)
	l := c1
	e := rt(3)[5..]
	println('1 ${l.is_lit} ${''.is_lit} ${c1.is_lit} ${S{}.a.is_lit} ${S{}.b.is_lit} ${r.is_lit} ${e.is_lit}')
	println('2 ${(r + 'x').is_lit} ${r.clone().is_lit} ${l.clone().is_lit} ${l[..1].is_lit} ${r[..2].is_lit} ${unsafe { tos(l.str, 2) }.is_lit}')
	mut a := ['x', r, rt(4)]
	println('3 ${a[0].is_lit} ${a[1].is_lit} ${a.clone()[0].is_lit} ${a.join(',').is_lit} ${a.len}')
	m := {
		'k': 'v'
		r:   r
	}
	println('4 ${m['k'].is_lit} ${m[r].is_lit} ${m['zz'].is_lit}')
	for flag in [-98761234, 0, 1, 2, -1, 2147483647, -2147483648] {
		for n in 0 .. 4 {
			u := view(r.str, n, flag)
			w := u
			list := [u, w]
			println('5 ${flag} ${n} ${u.is_lit} ${w.is_lit} ${list[1].is_lit} ${u} ${u.len} ${(u + 'z').clone().is_lit} ${(u + 'y').is_lit} ${u == r[..n]} ${u.str == r.str} ${w.str == u.str}')
		}
	}
	z := unsafe { string{ str: nil, len: 0, is_lit: 0 } }
	y := unsafe { string{ str: nil, len: 0 } }
	println('6 ${z.is_lit} ${z.str == unsafe { nil }} ${isnil(z.str)} ${z.len} ${z == ''} ${y.is_lit} ${isnil(y.str)} "${y}"')
	println('7 ${string{}.is_lit} ${isnil(string{}.str)} ${isnil(l.str)} ${isnil(r.str)}')
	// Every way to make strings keeps them apart from those with a flag.
	mut made := []string{}
	for i in 1 .. 1235 {
		made << i.str()
		made << i64(-i * 7919).str()
		made << u64(i).hex()
		made << '${i}:${i * 3}'
		made << 'x'.repeat(i % 7 + 2) + 'y'
	}
	for sep in [',', ', ', ''] {
		made << 'a,bb, ccc,dddd,,eeeee, f'.split(sep)
		made << 'a,bb, ccc,dddd,,eeeee, f'.split_nth(sep, 3)
	}
	made << 'one\ntwo\r\nthree\n\nfour5\n'.split_into_lines()
	made << ' one two  three\tfour '.fields()
	made << r.replace('a', 'xyz')
	made << r.to_upper()
	made << r.trim('a')
	made << [u8(1), 20].hex()
	made << [`a`, `é`].string()
	made << `é`.str()
	made << u8(65).ascii_str()
	made << 1.5.str()
	made << a.str()
	mut flagged := 0
	mut size := 0
	for s in made {
		// An empty part and the text of zero are literals in V.
		if s != '' {
			flagged += s.is_lit
		}
		size += s.len
		assert s == s.clone()
	}
	println('8 ${flagged} ${size} ${made.len} ${made[6170..]}')
	unsafe {
		p := l.str
		println('9 ${p.vstring_literal().is_lit} ${p.vstring_literal_with_len(2).is_lit} ${p.vstring().is_lit} ${p.vstring_literal_with_len(2)} ${p.vstring_literal().str == p}')
	}
	mut q := view(r.str, 2, 1)
	q += 'z'
	println('10 ${q} ${q.is_lit}')
}
