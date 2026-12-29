// A `&&` none-guard exit cannot unwrap x: the condition is false when ok is
// true even if x is none.
fn main() {
	x := ?bool(false)
	ok := true
	if x == none && !ok {
		return
	}
	if x {
		println('yes')
	}
}
