type Callback = fn (int) int

fn invoke(p voidptr) int {
	cb := Callback(p)
	return cb(2)
}

fn test_capturing_closure_through_voidptr() {
	base := 40
	cb := fn [base] (n int) int {
		return base + n
	}
	assert invoke(cb) == 42
}
