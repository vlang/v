module verify

// drop the outer guard: opening inner while outer is open now succeeds
fn airlock_drop_inner_guard_step(s Airlock, a Act) ?Airlock {
	mut n := s
	match a {
		.open_inner { n.inner = true }
		.open_outer {
			if s.inner {
				return none
			}
			n.outer = true
		}
		.close_inner { n.inner = false }
		.close_outer { n.outer = false }
	}
	return n
}

// drop the inner guard: opening outer while inner is open now succeeds
fn airlock_drop_outer_guard_step(s Airlock, a Act) ?Airlock {
	mut n := s
	match a {
		.open_inner {
			if s.outer {
				return none
			}
			n.inner = true
		}
		.open_outer { n.outer = true }
		.close_inner { n.inner = false }
		.close_outer { n.outer = false }
	}
	return n
}

// a harmless mutation: the doors never open, so the property still holds
fn airlock_never_open_step(_ Airlock, _ Act) ?Airlock {
	return Airlock{}
}

// every action is disabled, so the initial state deadlocks
fn airlock_noop_step(_ Airlock, _ Act) ?Airlock {
	return none
}

fn test_mutation_gate_kills_guard_removals() {
	base := airlock_model(true)
	assert explore(base, Options{}).verdict == .proved
	mutants := [
		mutate_step(base, 'drop inner guard', airlock_drop_inner_guard_step),
		mutate_step(base, 'drop outer guard', airlock_drop_outer_guard_step),
		mutate_step(base, 'all actions disabled', airlock_noop_step),
	]
	report := breaks(mutants, Options{})
	assert report.total == 3
	assert report.killed == 3
	assert report.all_killed
	assert report.survived.len == 0
	assert report.results[0].killed
	assert report.results[0].proof.verdict == .violated
	assert report.results[0].proof.detail.contains('both doors open')
	assert report.results[2].proof.detail.contains('deadlock')
	report.assert_all_killed()
}

fn test_mutation_gate_reports_survivors() {
	base := airlock_model(true)
	mutants := [
		mutate_step(base, 'drop inner guard', airlock_drop_inner_guard_step),
		mutate_step(base, 'never open', airlock_never_open_step),
	]
	report := breaks(mutants, Options{})
	assert report.total == 2
	assert report.killed == 1
	assert !report.all_killed
	assert report.survived == ['never open']
	assert report.results[1].proof.verdict == .proved
	assert report.str().contains('survived: never open')
}
