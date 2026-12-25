// H SPEC 3.3: a present `false` is a value, not an absent flag that triggers a
// truthy fallback. `or { ... }` runs only when the Option is `none`.

fn fallback_true(x ?bool) bool {
	return x or { true }
}

fn fallback_false(x ?bool) bool {
	return x or { false }
}

fn counting_fallback(x ?bool) (bool, int) {
	mut hits := 0
	value := x or {
		hits++
		true
	}
	return value, hits
}

fn in_condition(x ?bool) string {
	if x or { true } {
		return 'true'
	}
	return 'false'
}

fn optional_fallback(x ?bool) ?bool {
	return x or { none }
}

fn main() {
	// Present false must not be replaced by the fallback.
	assert fallback_true(none) == true
	assert fallback_true(false) == false
	assert fallback_true(true) == true
	assert fallback_false(none) == false
	assert fallback_false(false) == false
	assert fallback_false(true) == true

	v1, n1 := counting_fallback(false)
	assert v1 == false && n1 == 0
	v2, n2 := counting_fallback(true)
	assert v2 == true && n2 == 0
	v3, n3 := counting_fallback(none)
	assert v3 == true && n3 == 1

	assert in_condition(none) == 'true'
	assert in_condition(false) == 'false'
	assert in_condition(true) == 'true'

	assert (optional_fallback(false) or { true }) == false
	assert (optional_fallback(true) or { false }) == true
	assert (optional_fallback(none) or { true }) == true
	println('ok')
}
