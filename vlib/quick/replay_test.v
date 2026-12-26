module quick

// GreedyGenerator consumes more draws than most generators, to exercise
// replay drift when the recorded tape is too short.
struct GreedyGenerator {}

fn (mut g GreedyGenerator) generate(mut rng Rng) int {
	mut v := 0
	for _ in 0 .. 8 {
		v = int(rng.next_u64() % 100)
	}
	return v
}

fn (mut g GreedyGenerator) render(v int) string {
	return v.str()
}

// ConstantGenerator consumes no draws at all.
struct ConstantGenerator {}

fn (mut g ConstantGenerator) generate(mut _ Rng) int {
	return 7
}

fn (mut g ConstantGenerator) render(v int) string {
	return v.str()
}

fn failing_int_report(seed u64) Failure[int] {
	mut g := IntGenerator{ lo: 0, hi: 100 }
	report := check_report(mut g, fn (x int) bool {
		return x < 50
	}, Config{ seed: seed })
	return report.failure or { panic('expected a counterexample') }
}

fn test_token_round_trip() {
	f := failing_int_report(1)
	t := f.token()
	assert t.starts_with('qk1.')
	tok := decode_token(t)!
	assert tok.state == f.state
	assert tok.tape == f.tape
	mut g := IntGenerator{ lo: 0, hi: 100 }
	v := replay(mut g, fn (x int) bool {
		return x < 50
	}, t)!
	assert v == f.value
}

fn test_token_deterministic() {
	f1 := failing_int_report(5)
	f2 := failing_int_report(5)
	assert f1.token() == f2.token()
}

fn test_malformed_tokens_are_rejected() {
	bad := [
		'',
		'qk1',
		'qk1.1.1.a',
		'qk2.1.1.a.dead',
		'qk1.zz.1.a.dead',
		'qk1.1.x.a.dead',
		'qk1.1.2.a.dead',
		'qk1.1.1.zz.dead',
		'qk1.1.1.a.zz',
	]
	for t in bad {
		if _ := decode_token(t) {
			assert false, 'expected `${t}` to be rejected'
		}
	}
}

fn test_token_checksum_detects_edits() {
	f := failing_int_report(1)
	t := f.token()
	flip := if t[4] == `0` { '1' } else { '0' }
	tampered := 'qk1.' + flip + t[5..]
	if _ := decode_token(tampered) {
		assert false, 'expected the checksum to reject an edited token'
	} else {
		assert err.msg().contains('checksum')
	}
}

fn test_replay_detects_a_property_that_no_longer_fails() {
	f := failing_int_report(1)
	mut g := IntGenerator{ lo: 0, hi: 100 }
	if _ := replay(mut g, fn (x int) bool {
		return true
	}, f.token()) {
		assert false, 'expected replay of a passing property to fail'
	} else {
		assert err.msg().contains('no longer fails')
	}
}

fn test_replay_detects_tape_exhaustion() {
	f := failing_int_report(1)
	mut g := GreedyGenerator{}
	if _ := replay(mut g, fn (x int) bool {
		return x < 50
	}, f.token()) {
		assert false, 'expected replay with a longer generator to fail'
	} else {
		assert err.msg().contains('drifted')
	}
}

fn test_replay_detects_unused_draws() {
	f := failing_int_report(1)
	mut g := ConstantGenerator{}
	if _ := replay(mut g, fn (x int) bool {
		return x < 50
	}, f.token()) {
		assert false, 'expected replay with a shorter generator to fail'
	} else {
		assert err.msg().contains('drifted')
	}
}

fn test_empty_tape_token_round_trips() {
	mut g := ConstantGenerator{}
	report := check_report(mut g, fn (x int) bool {
		return x != 7
	}, Config{ seed: 1 })
	f := report.failure or { panic('expected a counterexample') }
	assert f.tape.len == 0
	t := f.token()
	tok := decode_token(t)!
	assert tok.tape.len == 0
	mut g2 := ConstantGenerator{}
	assert replay(mut g2, fn (x int) bool {
		return x != 7
	}, t)! == 7
}
