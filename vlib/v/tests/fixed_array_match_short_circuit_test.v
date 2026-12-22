@[has_globals]
module main

__global fixed_array_match_trace int

fn stamp_fixed_array_case(tag int, value int) [2]int {
	fixed_array_match_trace = fixed_array_match_trace * 10 + tag
	return [value, 0]!
}

fn test_fixed_array_match_skips_later_case_values() {
	fixed_array_match_trace = 0
	matched := match stamp_fixed_array_case(1, 2) {
		stamp_fixed_array_case(2, 1), stamp_fixed_array_case(3, 2), stamp_fixed_array_case(4, 3) {
			true
		}
		else {
			false
		}
	}
	assert matched
	assert fixed_array_match_trace == 123
}
