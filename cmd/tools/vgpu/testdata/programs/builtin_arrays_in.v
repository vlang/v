fn main() {
	x := u8(0)
	println(x in [`a`, `\0`])
	println(x in [`\0`, `\0`])
	y := [`\v`, `\0`]
	println(int(y[0]))
	println(int(y[1]))
	println(y.len)
	println(x in [`\0`, `a`])
	println(x in [`\v`, `\n`])
}
