// Backs the "Raw pointers passed to generic callbacks" section of SKILL.md: a raw
// pointer from `array.pointers()` is converted to `&T` and dereferenced before a
// callback that takes `T` receives it.
struct Item {
	value int
}

fn any_value[T](values []T, pred fn (T) bool) bool {
	for raw in unsafe { values.pointers() } {
		typed := unsafe { &T(raw) }
		if pred(*typed) {
			return true
		}
	}
	return false
}

fn test_raw_pointer_is_converted_before_a_generic_value_callback() {
	assert any_value([Item{2}], fn (item Item) bool {
		return item.value == 2
	})
	assert !any_value([Item{1}, Item{3}], fn (item Item) bool {
		return item.value == 2
	})
}
