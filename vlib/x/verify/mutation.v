module verify

// Mutant is one fault-injected variant of a model, identified by name.
pub struct Mutant[S, A] {
pub:
	name  string
	model Model[S, A]
}

// mutate_step derives a mutant by replacing the model's transition function.
// init, actions, key and check stay identical to the base model.
pub fn mutate_step[S, A](base Model[S, A], name string, step fn (S, A) ?S) Mutant[S, A] {
	return Mutant[S, A]{
		name:  name
		model: Model[S, A]{
			init:    base.init
			actions: base.actions
			step:    step
			key:     base.key
			check:   base.check
		}
	}
}

// Kill records whether one mutant was detected by the model's property.
pub struct Kill[A] {
pub:
	name   string
	killed bool
	proof  Proof[A]
}

// BreakReport summarizes a mutation gate run.
pub struct BreakReport[A] {
pub:
	results    []Kill[A]
	total      int
	killed     int
	survived   []string
	all_killed bool
}

// str formats the mutation gate result as a short human readable report.
pub fn (r BreakReport[A]) str() string {
	mut lines := ['mutation gate: ${r.killed}/${r.total} killed']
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
pub fn (r BreakReport[A]) assert_all_killed() {
	if !r.all_killed {
		panic('verify: ${r.survived.len}/${r.total} mutants survived: ${r.survived.join(', ')}')
	}
}

// breaks runs explore on every mutant and reports which ones are killed by
// the property. A mutant is killed when its exploration ends in `.violated`
// (an invariant failure or, with Options.deadlock, a deadlock). A `.proved`
// or `.bounded` mutant survived, which means the property is too weak or the
// exploration bound was too small to expose the injected fault.
pub fn breaks[S, A](mutants []Mutant[S, A], opts Options) BreakReport[A] {
	mut results := []Kill[A]{cap: mutants.len}
	mut killed := 0
	mut survived := []string{}
	for mutant in mutants {
		proof := explore(mutant.model, opts)
		is_killed := proof.verdict == .violated
		if is_killed {
			killed++
		} else {
			survived << mutant.name
		}
		results << Kill[A]{
			name:   mutant.name
			killed: is_killed
			proof:  proof
		}
	}
	return BreakReport[A]{
		results:    results
		total:      mutants.len
		killed:     killed
		survived:   survived
		all_killed: survived.len == 0
	}
}
