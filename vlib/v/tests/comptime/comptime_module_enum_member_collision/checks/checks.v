module checks

const time = 42
const ring = 7

fn check_constants() {
	assert time == 42
	assert ring == 7
}

$comptime(check_constants())

// total returns the sum of the two local constants.
pub fn total() int {
	return time + ring
}
