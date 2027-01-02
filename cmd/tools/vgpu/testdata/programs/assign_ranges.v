struct S {
mut:
	m   map[string]int
	ids []int
	in  map[int][]int
}

fn f(n u64, k i64, b u8, w u16) {
	mut t := i64(0)
	for i in 0 .. n { t += i }
	for i in k .. 9 { t += i * 2 }
	for i in b .. w { t += i }
	for _ in 0 .. k {
		for _ in 0 .. 2 { t++ }
	}
	println(t)
	for i in u8(250) .. u8(253) { println(i + 10) }
	for i in `a` .. `d` { println(i) }
}

fn pick(a []string, i int) (string, bool) {
	s := a[i] or { return 'none', false }
	return s, true
}

fn cut(mut a []int, n int) int {
	unsafe {
		a.len = n
		a.len--
	}
	return a.len
}

fn check(n int) int {
	assert n > 0, 'n is ${n}'
	assert n < 10
	return n
}

fn main() {
	mut s := S{}
	s.m['a'] = 1
	s.m['b'] = 2
	s.in[1] = [1]
	s.in[2] = [2, 3]
	for _, mut v in s.m { v += 5 }
	for k, _ in s.m { println(k) }
	for _, v in s.m { println(v) }
	for _, mut v in s.in { v << 9 }
	for k, v in s.in { println('${k} ${v.len} ${v[v.len - 1]}') }
	for i, _ in [4, 5] { println(i) }
	for _, x in [4, 5] {
		for _, y in [x] { println(y) }
	}
	f(3, 7, 1, 4)
	a, ok := pick(['x'], 0)
	c, no := pick(['x'], 1)
	println('${a} ${ok} ${c} ${no}')
	s.ids = [1, 2, 3, 4]
	old := s.ids
	mut ids := s.ids.clone()
	println(cut(mut ids, 3))
	s.ids = ids
	unsafe {
		s.ids.len -= 1
	}
	s.ids << 7
	println('${s.ids.len} ${s.ids[0]} ${s.ids[1]} ${old.len} ${old[3]}')
	println(check(5))
}
