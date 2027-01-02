@[flag]
enum Acc {
	a
	b
	c
}

struct T {
mut:
	m  map[int]Acc
	f  []Acc
	in Box
}

struct Box {
mut:
	a Acc
}

fn main() {
	mut x := Acc.a | .b
	x |= .c
	x &= Acc.b | .c
	x ^= .c
	println(int(x))
	mut t := T{}
	t.f = [Acc.a, .b]
	t.f[1].set(.a)
	t.f[0].clear(.a)
	t.in.a.set_all()
	t.in.a.toggle(.b)
	t.in.a |= x
	t.in.a.clear(.c)
	t.m[1] = .c
	t.m[1] |= .b
	t.f[0] |= .c
	println('${int(t.f[0])} ${int(t.f[1])} ${int(t.in.a)} ${int(t.m[1])} ${t.m.len}')
	t.in.a.clear_all()
	println(int(t.in.a))
}
