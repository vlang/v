fn halves(value int) u64 {
	return value >>> 1
}

fn main() {
	println(i8(-3) >>> 1)
	println(i32(-3) >>> 1)
	println(i64(-3) >>> 0)
	println(~(i8(-3) >>> 1))
	println((i64(-3) >>> 0) > 5)
	println((i64(-3) >>> 0) / 5)
	mut a := i16(-3)
	a >>>= 2
	println(a)
	mut b := i64(-3)
	b >>>= 0
	println(b)
	c := int(-9)
	println(int(c >>> 1))
	println(halves(c))
}
