// `||` short-circuits, so the left `x != none` does not narrow x in the RHS.
fn main() {
	x := ?bool(false)
	if x != none || x {
		println('yes')
	}
}
