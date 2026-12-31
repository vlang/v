module verify

// LiveKill records whether one mutant was detected by a liveness property.
pub struct LiveKill[A] {
pub:
	name   string
	killed bool
	proof  LivenessProof[A]
}

// LiveBreakReport summarizes a liveness mutation gate run.
pub struct LiveBreakReport[A] {
pub:
	results    []LiveKill[A]
	total      int
	killed     int
	survived   []string
	all_killed bool
}

// str formats the liveness mutation gate result as a short human readable report.
pub fn (r LiveBreakReport[A]) str() string {
	mut lines := ['liveness mutation gate: ${r.killed}/${r.total} killed']
	if r.survived.len > 0 {
		lines << 'survived: ${r.survived.join(', ')}'
	}
	for res in r.results {
		if !res.killed {
			lines << '  ${res.name}: ${res.proof.verdict} (${res.proof.detail})'
		}
	}
	return lines.join('\n')
}

// assert_all_killed panics unless every mutant was killed.
pub fn (r LiveBreakReport[A]) assert_all_killed() {
	if !r.all_killed {
		panic('verify: ${r.survived.len}/${r.total} liveness mutants survived: ${r.survived.join(', ')}')
	}
}

// breaks_liveness runs liveness on every mutant and reports which ones are
// killed by the property. A mutant is killed when its `LivenessProof` verdict
// is `.violated` (a fair counterexample lasso was found). A `.proved` or
// `.bounded` mutant survived.
pub fn breaks_liveness[S, A](mutants []Mutant[S, A], property Property[S], opts LivenessOptions) LiveBreakReport[A] {
	mut results := []LiveKill[A]{cap: mutants.len}
	mut killed := 0
	mut survived := []string{}
	for mutant in mutants {
		proof := liveness(mutant.model, property, opts)
		is_killed := proof.verdict == .violated
		if is_killed {
			killed++
		} else {
			survived << mutant.name
		}
		results << LiveKill[A]{
			name:   mutant.name
			killed: is_killed
			proof:  proof
		}
	}
	return LiveBreakReport[A]{
		results:    results
		total:      mutants.len
		killed:     killed
		survived:   survived
		all_killed: survived.len == 0
	}
}
