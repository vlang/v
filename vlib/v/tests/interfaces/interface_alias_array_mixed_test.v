interface MixedArrayBox {}

type MixedNumber = int

fn check_mixed_array(value MixedArrayBox) {
	assert value is []MixedNumber
	assert value is []int
	assert value !is []string
	match value {
		[]int {
			assert value[0] == 3
		}
		else {
			assert false
		}
	}
}

fn test_interface_matches_both_array_spellings_when_both_are_boxed() {
	check_mixed_array(MixedArrayBox([MixedNumber(3)]))
	check_mixed_array(MixedArrayBox([3]))
}
