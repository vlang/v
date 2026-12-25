// V requires unwrapping before comparing a ?bool with a bool literal.
fn main() {
	x := ?bool(true)
	if x == true {
		println('yes')
	}
}
