struct N {
mut:
	i    int
	next &N = unsafe { nil }
	a    []int
}

fn (mut n N) step() { n.i += 3 }

fn lim() int {
	println('lim')
	return 3
}

fn two() (int, int) { return 1, 10 }

fn main() {
	for i := u8(0); i < 5; i += 2 { println(i) }
	for i := 10; i > 0; i /= 2 {
		if i == 5 { continue }
		println(i)
	}
	mut k := 0
	for ; k < 3; k++ { println(k) }
	for k = 7; k < 9; {
		println(k)
		k++
	}
	for ; ; {
		k++
		if k > 12 { break }
	}
	println(k)
	mut n := N{}
	for n.i = 1; n.i < 9; n.step() { println(n.i) }
	for n.i = 1; n.i < 9; n.i *= 2 { println(n.i) }
	for i, j := 0, 9; i < j; i++ {
		println(i)
		j--
	}
	for i, j := 0, 9; i < j; i, j = i + 1, j - 2 {
		println(j)
	}
	for s := 'a'; s.len < 4; s += 'b' { println(s) }
	for x := 0.5; x < 2; x += 0.5 { println(x) }
	for i := 0; i < lim(); i++ {
		for i2 := i; i2 < 2; i2++ {
			if i2 == 1 { continue }
			println('${i} ${i2}')
		}
	}
	a := [3, 4, 5]
	for i := a.len - 1; i >= 0; i-- { println(a[i]) }
	mut l := N{ i: 1, next: &N{ i: 2 } }
	for p := l.next; p != unsafe { nil }; p = p.next { println(p.i) }
	for i := u64(3); i < 1000; i <<= 3 { println(i) }
	for i := 0; i < 3; n.a << i { i++ }
	println(n.a.len)
	for i := 0; i < 3; i++ {
		defer { println('d${i}') }
	}
	for i in 0 .. 2 {
		for j := i; j < 2; j++ {
			if j == 1 { break }
			println(j)
		}
	}
}
