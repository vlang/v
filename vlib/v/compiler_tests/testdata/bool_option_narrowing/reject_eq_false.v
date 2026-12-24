// V requires unwrapping before comparing a ?bool with a bool literal.
fn main() {
	x := ?bool(false)
	if x == false {
		println('no')
	}
}
