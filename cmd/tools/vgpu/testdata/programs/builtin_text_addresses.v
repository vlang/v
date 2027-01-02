fn main() {
	p := unsafe { malloc(6) }
	unsafe {
		vmemcpy(p, c'hello', 6)
		a := tos(p, 3)
		println('${a} ${a.str == p} ${a.len}')
		b := p.vstring()
		println('${b} ${b.str == p} ${b.len}')
		d := p.vstring_with_len(4)
		println('${d} ${d.str == p} ${d.len}')
		e := string{
			str: p
			len: 2
		}
		println('${e} ${e.str == p} ${e.is_lit}')
		f := tos_clone(p)
		println('${f} ${f.str == p}')
		g := tos3(&char(p))
		println('${g} ${g.str == p}')
		h := tos5(&char(nil))
		println('${h} ${h.len}')
		mut m := map[string]int{}
		m[a] = 3
		println('${m['hel']} ${a == 'hel'} ${a + 'p'} ${a[1..]}')
		println(tos(c'a\0b', 3).len)
		C.free(b.str)
	}
}
