// V rejects `!` on an unwrapped ?bool.
fn main() {
	x := ?bool(false)
	if !x {
		println('no')
	}
}
