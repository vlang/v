// V rejects an unwrapped ?bool as an operand of `&&`.
fn main() {
	x := ?bool(true)
	ok := true
	if x && ok {
		println('yes')
	}
}
