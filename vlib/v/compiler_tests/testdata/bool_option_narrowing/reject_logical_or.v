// V rejects an unwrapped ?bool as an operand of `||`.
fn main() {
	x := ?bool(true)
	ok := false
	if x || ok {
		println('yes')
	}
}
