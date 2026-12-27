module retrytty

// handoff is unnecessary on Windows, where the child shares the console.
pub fn handoff(_ int) int {
	return 0
}

// restore is unnecessary on Windows.
pub fn restore(_ int, _ int) {
}
