// The else branch of `if x != none` does not unwrap x to bool.
fn main() {
	x := ?bool(false)
	if x != none {
		println('present')
	} else {
		if x {
			println('yes')
		}
	}
}
