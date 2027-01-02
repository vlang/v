module main

struct S {
mut:
	x int
	t string
}

struct Args {
	s    &S = unsafe { nil }
	size int
}

fn take(p voidptr) bool {
	return p != unsafe { nil }
}

fn work(arg voidptr) int {
	mut a := unsafe { &Args(arg) }
	mut s := unsafe { &S(voidptr(a.s)) }
	s.x += a.size
	return s.x
}

fn grow(mut s S) voidptr {
	s.x++
	return voidptr(s)
}

fn sum(p &int, n int) int {
	mut total := 0
	for i in 0 .. n {
		total += unsafe { p[i] }
	}
	return total
}

const fixed = S{
	x: 40
}

fn constant() &S {
	return &fixed
}

fn main() {
	mut s := S{
		x: 1
		t: 'abc'
	}
	r := &s
	println(work(voidptr(&Args{ s: r, size: 4 })))
	println('${s.x} ${r.x}')
	p := grow(mut s)
	println(p == voidptr(r))
	println(p == r && r == p)
	println(unsafe { (&S(p)).x })
	again := &S(p)
	s.x = 11
	println(again.x)
	println(take(r) && take(&s) && take(voidptr(&s.x)) && !take(unsafe { nil }) && !take(0))
	println(take(s.t.str))
	mut a := [1, 2, 3, 4]
	println(unsafe { sum(&a[0], a.len) })
	println(unsafe { sum(&a[1], 2) })
	unsafe {
		q := &a[3]
		println(*(q - 2))
		println(*q + q[-3])
		z := &a[0] + 1
		println(*z)
	}
	text := 'hello'
	println(unsafe { text.str[1] })
	b := unsafe { text.str + 2 }
	println(unsafe { *b })
	f := 1.5
	println(unsafe { *&u64(&f) })
	n := 77
	println(unsafe { *&int(voidptr(&n)) })
	println(u64(p) == u64(voidptr(r)))
	println(i64(voidptr(9)) + 1)
	println(u8(voidptr(0x1234)))
	flag := true
	println(unsafe { *&bool(voidptr(&flag)) })
	println(constant().x)
	println(&S(unsafe { nil }) == unsafe { nil })
}
