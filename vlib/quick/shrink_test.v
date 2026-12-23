module quick

fn short_property(s string) bool {
	return s.len < 4
}

fn test_rng_tape_replays_draws() {
	mut r := new_rng(123)
	mut expected := []u64{}
	for _ in 0 .. 5 {
		expected << r.next_u64()
	}
	tape := r.recorded_draws()
	assert tape == expected
	mut replaying := new_replay_rng(tape)
	for want in expected {
		assert replaying.next_u64() == want
	}
	assert !replaying.exhausted()
	_ := replaying.next_u64()
	assert replaying.exhausted()
}

fn test_replay_preserves_int_range() {
	mut r := new_rng(5)
	mut g := IntGenerator{ lo: -10, hi: 10 }
	mut values := []int{}
	for _ in 0 .. 20 {
		values << g.generate(mut r)
	}
	mut replaying := new_replay_rng(r.recorded_draws())
	mut g2 := IntGenerator{ lo: -10, hi: 10 }
	for want in values {
		assert g2.generate(mut replaying) == want
	}
}

fn test_report_minimal_string() {
	mut g := StringGenerator{ max_len: 16 }
	report := check_report(mut g, short_property, seed: 7) or {
		assert false, 'expected a counterexample'
		return
	}
	// ShortLex: the shortest failing string, with every rune minimized.
	assert report.failure.value == 'aaaa'
	assert report.failure.rendered == '"aaaa"'
	failure := replay(mut g, short_property, report.token)!
	assert failure.value == report.failure.value
}

fn test_report_minimal_int() {
	mut g := IntGenerator{ lo: 0, hi: 1000 }
	report := check_report(mut g, fn (x int) bool {
		return x < 10
	}, seed: 3) or {
		assert false, 'expected a counterexample'
		return
	}
	assert report.failure.value == 10
}

fn test_report_is_deterministic() {
	mut a := StringGenerator{ max_len: 16 }
	mut b := StringGenerator{ max_len: 16 }
	ra := check_report(mut a, short_property, seed: 9) or {
		assert false
		return
	}
	rb := check_report(mut b, short_property, seed: 9) or {
		assert false
		return
	}
	assert ra.token == rb.token
	assert ra.failure.value == rb.failure.value
}

fn test_passing_property_reports_nothing() {
	mut g := IntGenerator{ lo: 0, hi: 100 }
	if _ := check_report(mut g, fn (x int) bool {
		return x >= 0
	}) {
		assert false, 'a passing property must not produce a report'
	}
}

fn test_shrink_budget_zero_keeps_original() {
	mut g := StringGenerator{ max_len: 16 }
	unshrunk := check_report(mut g, short_property, seed: 7, shrink_budget: 0) or {
		assert false
		return
	}
	mut g2 := StringGenerator{ max_len: 16 }
	shrunk := check_report(mut g2, short_property, seed: 7) or {
		assert false
		return
	}
	assert unshrunk.failure.value.len > 4
	assert unshrunk.failure.value.len >= shrunk.failure.value.len
	failure := replay(mut g, short_property, unshrunk.token)!
	assert failure.value == unshrunk.failure.value
}

fn test_check_message_contains_shrunken_value_and_token() {
	mut g := StringGenerator{ max_len: 16 }
	check(mut g, short_property, seed: 7) or {
		assert err.msg().contains('"aaaa"')
		assert err.msg().contains('replay: q1.')
		return
	}
	assert false
}

fn test_replay_detects_drift() {
	mut g := StringGenerator{ max_len: 16 }
	report := check_report(mut g, short_property, seed: 7) or {
		assert false
		return
	}
	replay(mut g, fn (s string) bool {
		return true
	}, report.token) or {
		assert err.msg() == 'quick: replay token no longer fails'
		return
	}
	assert false
}

fn test_corrupt_token_is_rejected() {
	mut g := StringGenerator{ max_len: 16 }
	report := check_report(mut g, short_property, seed: 7) or {
		assert false
		return
	}
	last := report.token[report.token.len - 1].ascii_str()
	replacement := if last == '0' { '1' } else { '0' }
	bad := report.token[..report.token.len - 1] + replacement
	replay(mut g, short_property, bad) or {
		assert err.msg() == 'quick: replay token checksum mismatch'
		return
	}
	assert false
}

fn test_unknown_token_version_is_rejected() {
	mut g := StringGenerator{ max_len: 16 }
	replay(mut g, short_property, 'q2.AAAA.00000000') or {
		assert err.msg() == 'quick: invalid replay token'
		return
	}
	assert false
}
