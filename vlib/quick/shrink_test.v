module quick

fn test_check_report_passing() {
	mut g := IntGenerator{ lo: 0, hi: 10 }
	report := check_report(mut g, fn (x int) bool {
		return x >= 0 && x < 10
	}, Config{ seed: 3 })
	if _ := report.failure {
		assert false, 'expected no counterexample'
	}
	assert report.passed == 100
}

fn test_check_report_counterexample() {
	mut g := IntGenerator{ lo: 0, hi: 100 }
	report := check_report(mut g, fn (x int) bool {
		return x < 50
	}, Config{ seed: 1 })
	f := report.failure or { panic('expected a counterexample') }
	assert f.value >= 50
	assert f.tape.len > 0
	assert f.draws.len == f.tape.len
	assert f.original.len > 0
}

fn test_shrink_finds_the_boundary() {
	mut g := IntGenerator{ lo: 0, hi: 1000 }
	report := check_report(mut g, fn (x int) bool {
		return x < 500
	}, Config{ seed: 2, max_shrinks: 10_000 })
	f := report.failure or { panic('expected a counterexample') }
	assert f.value == 500
}

fn test_shrink_budget_is_bounded() {
	mut g := IntGenerator{ lo: 0, hi: 1000 }
	report := check_report(mut g, fn (x int) bool {
		return x != 0
	}, Config{ seed: 2, max_shrinks: 2 })
	f := report.failure or { panic('expected a counterexample') }
	assert f.value == 0
	assert f.shrinks <= 2
}

fn test_shrink_budget_zero_disables_shrinking() {
	mut g := IntGenerator{ lo: 0, hi: 1000 }
	report := check_report(mut g, fn (x int) bool {
		return x < 500
	}, Config{ seed: 2, max_shrinks: 0 })
	f := report.failure or { panic('expected a counterexample') }
	assert f.shrinks == 0
	assert f.rendered == f.original
	assert f.tape.len == f.original_draws
}

fn test_shrink_disabled_keeps_first_failure() {
	mut g := IntGenerator{ lo: 0, hi: 1000 }
	report := check_report(mut g, fn (x int) bool {
		return x < 500
	}, Config{ seed: 2, shrink: false })
	f := report.failure or { panic('expected a counterexample') }
	assert f.shrinks == 0
	assert f.rendered == f.original
	assert f.tape.len == f.original_draws
}

fn test_shrinking_never_accepts_a_passing_value() {
	mut g := IntGenerator{ lo: 0, hi: 100 }
	report := check_report(mut g, fn (x int) bool {
		return x < 10
	}, Config{ seed: 11 })
	f := report.failure or { panic('expected a counterexample') }
	assert f.value >= 10
}

fn test_string_shrinks_to_the_shortest_failing_length() {
	mut g := StringGenerator{ max_len: 64 }
	report := check_report(mut g, fn (s string) bool {
		return s.len < 4
	}, Config{ seed: 7, max_shrinks: 10_000 })
	f := report.failure or { panic('expected a counterexample') }
	assert f.value.len == 4, 'expected the shortest failing length, got ${f.value.len}'
	assert f.tape.len < f.original_draws
}

fn test_shrinking_is_deterministic() {
	mut g1 := StringGenerator{ max_len: 32 }
	mut g2 := StringGenerator{ max_len: 32 }
	r1 := check_report(mut g1, fn (s string) bool {
		return s.len < 4
	}, Config{ seed: 9 })
	r2 := check_report(mut g2, fn (s string) bool {
		return s.len < 4
	}, Config{ seed: 9 })
	f1 := r1.failure or { panic('expected a counterexample') }
	f2 := r2.failure or { panic('expected a counterexample') }
	assert f1.value == f2.value
	assert f1.token() == f2.token()
}

fn test_check_error_reports_shrunken_value_and_token() {
	mut g := StringGenerator{ max_len: 64 }
	if _ := check(mut g, fn (s string) bool {
		return s.len < 4
	}, Config{ seed: 7 }) {
		assert false, 'expected a counterexample'
	} else {
		assert err.msg().contains('replay: qk1.')
		assert err.msg().contains('"')
	}
}
