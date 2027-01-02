struct Small {
mut:
	a u8
	b u16
	c u8
	d i32
}

struct Mid {
mut:
	on   bool
	s    Small
	name string
	f    f32
	list []int
	arr  [3]i16
}

struct Base {
mut:
	id   int
	flag bool
}

struct Top {
	Base
mut:
	x    i8
	mid  Mid
	y    u64
	r    rune
	next &Top = unsafe { nil }
}

enum Kind {
	a
	b
}

struct E {}

struct Tail {
	k Kind
	o ?int
	e E
	m map[string]Small
	g f64
}

fn (mut s Small) inc() {
	s.a++
	s.d -= 2
}

fn (s Small) sum() int {
	return int(s.a) + int(s.b) + int(s.c) + int(s.d)
}

fn set(mut s Small) {
	s.c = 200
	s = Small{1, 2, 3, 4}
	s.a = 9
}

fn by(p &Small) int {
	return p.sum()
}

fn mk(i int) Top {
	return Top{
		id:  i
		mid: Mid{
			name: 'n${i}'
			s:    Small{255, 65535, 7, -5}
			list: [i, i]
		}
		r:   `z`
	}
}

fn main() {
	println(int(sizeof(Small)))
	println(sizeof(Base))
	mut t := mk(4)
	println(t.mid)
	t.flag = true
	t.x = -3
	t.mid.s.inc()
	println(t.mid.s)
	println(t.mid.s.sum())
	u := t
	t.mid.s.b = 3
	t.mid.arr[1] = -4
	println(u.mid.s.b)
	println(u.mid.arr)
	println(t.mid.arr)
	println(t == u)
	t.mid.s.b = 65535
	t.mid.arr[1] = 0
	println(t == u)
	set(mut t.mid.s)
	println(t.mid)
	p := unsafe { &t.mid.s }
	println(by(p))
	println(by(&u.mid.s))
	t.mid.s.d = 77
	println(p.d)
	q := unsafe { &t.mid.s.d }
	unsafe {
		*q = -1
	}
	println(t.mid.s.d)
	mut l := [t, u]
	l[0].mid.s.a = 42
	l[1].mid = l[0].mid
	l[0].mid.s.a++
	println(l[1].mid.s)
	println(l[0].mid.s)
	l[1].next = unsafe { &l[0] }
	println(l[1].next.mid.s.a)
	mut c := Small{
		...l[0].mid.s
		b: 1
	}
	println(c)
	l[0].mid.s = c
	l[0].Base = Base{5, false}
	println(l[0].Base)
	c.a = 0
	println(l[0].mid.s)
	w := Tail{
		k: .b
		o: 3
		m: {
			'a': c
		}
		g: 1.5
	}
	println(w)
	v := Tail{
		...w
		g: 2.5
	}
	println(v == w)
	unsafe {
		mut raw := &Small(malloc(int(sizeof(Small))))
		vmemcpy(raw, &l[0].mid.s, int(sizeof(Small)))
		println(*raw)
		vmemset(&l[0].mid.s, 0, int(sizeof(Small)))
	}
	println(l[0].mid.s)
	l[1].mid.s.b += 2
	l[1].mid.s.b <<= 1
	println(l[1].mid.s.b)
	println(l.map(it.mid.s.b))
}
