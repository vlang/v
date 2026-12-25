module bytes

const split_safe_inputs = [
	[]u8{},
	[u8(1)],
	[u8(1), 2, 1, 2, 1],
	[u8(1), 1, 0, 1, 1],
	[u8(0xff), 0, 0xfe, 1],
]

const split_safe_seps = [
	[]u8{},
	[u8(1)],
	[u8(1), 2],
	[u8(9)],
]

fn test_split_safe_matches_split() {
	for s in split_safe_inputs {
		for sep in split_safe_seps {
			assert split_safe(s, sep)! == split(s, sep)
		}
	}
}

fn test_split_n_safe_matches_split_n() {
	for s in split_safe_inputs {
		for sep in split_safe_seps {
			for n in [-2, -1, 0, 1, 2, 3, 10] {
				assert split_n_safe(s, sep, n)! == split_n(s, sep, n)
			}
		}
	}
}

fn test_split_after_safe_matches_split_after() {
	for s in split_safe_inputs {
		for sep in split_safe_seps {
			assert split_after_safe(s, sep)! == split_after(s, sep)
		}
	}
}

fn test_split_after_n_safe_zero_and_negative() {
	for s in split_safe_inputs {
		for sep in split_safe_seps {
			assert split_after_n_safe(s, sep, 0)! == [][]u8{}
			assert split_after_n_safe(s, sep, -1)! == split_after(s, sep)
		}
	}
}

fn test_split_after_n_safe_limits_parts() {
	s := [u8(1), 44, 2, 44, 3]
	sep := [u8(44)]
	assert split_after_n_safe(s, sep, 1)! == [s.clone()]
	assert split_after_n_safe(s, sep, 2)! == [[u8(1), 44], [u8(2), 44, 3]]
	assert split_after_n_safe(s, sep, 3)! == [[u8(1), 44], [u8(2), 44], [u8(3)]]
	assert split_after_n_safe(s, sep, 5)! == [[u8(1), 44], [u8(2), 44], [u8(3)]]
	assert split_after_n_safe([u8(1), 44], sep, 2)! == [[u8(1), 44], []u8{}]
	assert split_after_n_safe([], []u8{}, 2)! == [[]u8{}]
}

fn test_split_safe_returns_independent_copies() {
	mut s := [u8(1), 44, 2]
	sep := [u8(44)]
	parts := split_safe(s, sep)!
	assert parts == [[u8(1)], [u8(2)]]
	s[0] = 99
	assert parts == [[u8(1)], [u8(2)]]
	after_parts := split_after_safe(s, sep)!
	s[2] = 99
	assert after_parts == [[u8(99), 44], [u8(2)]]
}
