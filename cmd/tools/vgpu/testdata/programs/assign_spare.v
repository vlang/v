fn main() {
	mut a := []u8{cap: 12}
	if a.len < a.cap { println(1) }
	a << 42
	if _unlikely_(a.len < a.cap) { println(2) }
	println(a[0])
}
