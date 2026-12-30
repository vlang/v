struct ReturnPair {
	first  i64
	second i64
}

type ReturnChoice = ReturnPair | i64

@[noinline]
fn optional_pair(n i64) ?ReturnPair {
	if n < 0 {
		return none
	}
	return ReturnPair{n, n + 7}
}

@[noinline]
fn optional_choice(n i64) ?ReturnChoice {
	if n < 0 {
		return none
	}
	return ReturnChoice(n)
}

fn test_returning_fresh_option_values_preserves_payload_and_state() {
	for n in [i64(1), -1, 0, i64(1) << 40, -2] {
		if pair := optional_pair(n) {
			assert n >= 0
			assert pair.first == n
			assert pair.second == n + 7
		} else {
			assert n < 0
		}
		if choice := optional_choice(n) {
			assert n >= 0
			assert choice is i64
			assert i64(choice) == n
		} else {
			assert n < 0
		}
	}
}
