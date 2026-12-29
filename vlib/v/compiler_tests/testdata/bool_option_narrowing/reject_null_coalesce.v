// V has no `??` null-coalescing operator; use `or { ... }`.
fn main() {
	x := ?bool(false)
	value := x??
	false
	assert value == false
}
