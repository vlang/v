// V rejects a bare ?bool in an if condition.
fn main() {
	x := ?bool(false)
	if x {
		println('yes')
	}
}
