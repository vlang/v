type NoneCompareInt = int

fn test_option_can_still_be_compared_with_none_after_smartcast() {
	value := ?int(42)
	if value != none {
		assert value != none
		assert none != value
		// vfmt off
		assert (value) != none
		assert none != (value)
		// vfmt on
		assert !(value == none)
		assert !(none == value)
	}
	alias_value := ?NoneCompareInt(NoneCompareInt(42))
	if alias_value != none {
		assert alias_value != none
		assert none != alias_value
	}
}

fn test_string_option_comparison_after_smartcast() {
	text := ?string('x')
	if text != none {
		assert none != text
		assert text != none
	}
}
