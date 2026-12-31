module verify

// Machine is a table driven model: `trans[control][action]` is the next
// control state, or -1 when the action is disabled. Every test embeds its own
// table in the initial state, so one set of model functions serves them all.
struct Machine {
	control int
	trans   [][]int
}

fn machine_actions(s Machine) []int {
	mut out := []int{cap: s.trans[s.control].len}
	for a in 0 .. s.trans[s.control].len {
		out << a
	}
	return out
}

fn machine_step(s Machine, a int) ?Machine {
	next := s.trans[s.control][a]
	if next < 0 {
		return none
	}
	return Machine{
		control: next
		trans:   s.trans
	}
}

fn machine_key(s Machine) string {
	return s.control.str()
}

fn machine_check(_ Machine) []string {
	return []
}

fn machine_model(init fn () Machine) Model[Machine, int] {
	return Model[Machine, int]{
		init:    init
		actions: machine_actions
		step:    machine_step
		key:     machine_key
		check:   machine_check
	}
}

// live_loop_init is one state looping on itself forever.
fn live_loop_init() Machine {
	return Machine{
		trans: [[0]]
	}
}

// live_toggle_init is 0 <-> 1 with a distinct action per direction, so every
// cycle takes both actions.
fn live_toggle_init() Machine {
	return Machine{
		trans: [[1], [-1, 0]]
	}
}

// live_terminal_init is 0 -> 1 where 1 has no enabled action.
fn live_terminal_init() Machine {
	return Machine{
		trans: [[1], []]
	}
}

// live_dead_end_init loops on action 0 in state 0 while action 1 is enabled,
// and action 1 leads to a terminal state.
fn live_dead_end_init() Machine {
	return Machine{
		trans: [[0, 1], []]
	}
}

// live_pq_init is 0 -> 1 with a loop in 1.
fn live_pq_init() Machine {
	return Machine{
		trans: [[1], [1]]
	}
}

// live_reach_init reaches a loop after a mandatory q state: 0 -> 1 -> 2, loop in 2.
fn live_reach_init() Machine {
	return Machine{
		trans: [[1], [2], [2]]
	}
}

// live_strong_init has a cycle 0 <-> 1 that never takes action 1, enabled only
// in 0 and leading to the terminal state 2.
fn live_strong_init() Machine {
	return Machine{
		trans: [[1, 2], [0], []]
	}
}

// live_chain_init is an endless chain of fresh states.
fn live_chain_init() Machine {
	mut trans := [][]int{len: 100}
	for i in 0 .. 99 {
		trans[i] = [i + 1]
	}
	trans[99] = [99]
	return Machine{
		trans: trans
	}
}

// live_limited_loop_init has a loop in state 1 and a fresh state 2 behind the
// second action of 1, so a small limit stops exploration while the loop is
// already known.
fn live_limited_loop_init() Machine {
	return Machine{
		trans: [[1], [1, 2], [2]]
	}
}

// live_p_then_loop_init visits P (state 1) on the only path to a loop in 2.
fn live_p_then_loop_init() Machine {
	return Machine{
		trans: [[1], [2], [2]]
	}
}

fn test_always_eventually_violated_on_loop() {
	proof := liveness(machine_model(live_loop_init), always_eventually(fn (s Machine) bool {
		return s.control == 1
	}), LivenessOptions{})
	assert proof.verdict == .violated
	assert proof.detail == 'always_eventually violated'
	assert proof.lasso.stem.len == 0
	assert proof.lasso.cycle == [0]
}

fn test_always_eventually_proved_when_every_cycle_has_p() {
	// 0 <-> 1 with P exactly in 1: every cycle visits a P state.
	proof := liveness(machine_model(live_toggle_init), always_eventually(fn (s Machine) bool {
		return s.control == 1
	}), LivenessOptions{})
	assert proof.verdict == .proved
	proof.assert_proved()
}

fn test_eventually_violated_on_terminal_state() {
	proof := liveness(machine_model(live_terminal_init), eventually(fn (s Machine) bool {
		return s.control == 2
	}), LivenessOptions{})
	assert proof.verdict == .violated
	assert proof.lasso.stem == [0]
	assert proof.lasso.cycle.len == 0
}

fn test_eventually_satisfied_on_stem_is_proved() {
	// Every run passes through the P state 1 before looping in 2, so <>P holds
	// even though the loop itself never satisfies P.
	proof := liveness(machine_model(live_p_then_loop_init), eventually(fn (s Machine) bool {
		return s.control == 1
	}), LivenessOptions{})
	assert proof.verdict == .proved
	proof.assert_proved()
}

fn test_eventually_always_violation() {
	// The cycle 0 <-> 1 contains state 1 where P is false, so P does not hold
	// forever.
	proof := liveness(machine_model(live_toggle_init), eventually_always(fn (s Machine) bool {
		return s.control == 0
	}), LivenessOptions{})
	assert proof.verdict == .violated
	assert 0 in proof.lasso.cycle
	assert 1 in proof.lasso.cycle
}

fn test_leads_to_violation() {
	// P holds in 0, Q never holds, and 0 reaches the loop of 1.
	proof := liveness(machine_model(live_pq_init), leads_to(fn (s Machine) bool {
		return s.control == 0
	}, fn (s Machine) bool {
		return s.control == 2
	}), LivenessOptions{})
	assert proof.verdict == .violated
	assert proof.lasso.stem == [0]
	assert proof.lasso.cycle == [0]
}

fn test_leads_to_success() {
	// Every path out of the P state 0 passes through the Q state 1.
	proof := liveness(machine_model(live_reach_init), leads_to(fn (s Machine) bool {
		return s.control == 0
	}, fn (s Machine) bool {
		return s.control == 1
	}), LivenessOptions{})
	assert proof.verdict == .proved
	proof.assert_proved()
}

fn test_weak_fairness_hides_unfair_loop() {
	// In state 0 the loop on action 0 is possible while action 1 is enabled
	// but never taken, so the loop is not weakly fair. The terminal state 1
	// satisfies P, so no violation remains.
	model := machine_model(live_dead_end_init)
	property := eventually_always(fn (s Machine) bool {
		return s.control == 1
	})
	unfair := liveness(model, property, LivenessOptions{ fairness: .none })
	assert unfair.verdict == .violated
	fair := liveness(model, property, LivenessOptions{ fairness: .weak })
	assert fair.verdict == .proved
}

fn test_weak_fairness_keeps_fair_loop() {
	// The only cycle takes both actions, so weak fairness accepts it and the
	// !P state inside it still violates the property.
	proof := liveness(machine_model(live_toggle_init), eventually_always(fn (s Machine) bool {
		return s.control == 0
	}), LivenessOptions{ fairness: .weak })
	assert proof.verdict == .violated
}

fn test_strong_fairness_rejects_partially_enabled_action() {
	// The cycle 0 <-> 1 never takes action 1, which is enabled in state 0, so
	// it is weakly fair but not strongly fair. With strong fairness the run
	// must take action 1 and end in the terminal P state 2.
	model := machine_model(live_strong_init)
	property := eventually_always(fn (s Machine) bool {
		return s.control == 2
	})
	weak := liveness(model, property, LivenessOptions{ fairness: .weak })
	assert weak.verdict == .violated
	strong := liveness(model, property, LivenessOptions{ fairness: .strong })
	assert strong.verdict == .proved
}

fn test_limit_is_bounded_never_proved() {
	proof := liveness(machine_model(live_chain_init), always_eventually(fn (s Machine) bool {
		return s.control < 0
	}), LivenessOptions{ max_states: 5 })
	assert proof.verdict == .bounded
	assert proof.verdict != .proved
	assert proof.stats.states == 5
}

fn test_violation_wins_over_limit() {
	proof := liveness(machine_model(live_limited_loop_init), always_eventually(fn (s Machine) bool {
		return s.control == 2
	}), LivenessOptions{ max_states: 2, fairness: .none })
	assert proof.verdict == .violated
	assert proof.stats.states == 2
}

fn test_lasso_replays_to_a_bad_cycle() {
	// The reported lasso must be executable: its stem reaches a cycle that
	// closes on itself and keeps visiting the !P state.
	model := machine_model(live_pq_init)
	proof := liveness(model, eventually_always(fn (s Machine) bool {
		return s.control == 0
	}), LivenessOptions{})
	assert proof.verdict == .violated
	mut s := model.init()
	for a in proof.lasso.stem {
		s = model.step(s, a) or { panic('stem action ${a} is disabled') }
	}
	cycle_start := s.control
	mut saw_bad := false
	for _ in 0 .. 2 {
		for a in proof.lasso.cycle {
			s = model.step(s, a) or { panic('cycle action ${a} is disabled') }
			if s.control != 0 {
				saw_bad = true
			}
		}
		assert s.control == cycle_start
	}
	assert saw_bad
}

// live_terminal_init_state is one terminal state.
fn live_terminal_init_state() Machine {
	return Machine{
		trans: [[]]
	}
}

fn test_eventually_proved_when_p_holds_initially() {
	proof := liveness(machine_model(live_loop_init), eventually(fn (s Machine) bool {
		return s.control == 0
	}), LivenessOptions{})
	assert proof.verdict == .proved
}

fn test_always_eventually_violated_at_terminal_without_p() {
	proof := liveness(machine_model(live_terminal_init_state), always_eventually(fn (s Machine) bool {
		return s.control == 1
	}), LivenessOptions{})
	assert proof.verdict == .violated
	assert proof.lasso.stem.len == 0
	assert proof.lasso.cycle.len == 0
}

fn test_leads_to_proved_when_q_always_holds() {
	proof := liveness(machine_model(live_loop_init), leads_to(fn (s Machine) bool {
		return s.control == 0
	}, fn (s Machine) bool {
		return s.control == 0
	}), LivenessOptions{})
	assert proof.verdict == .proved
}

fn test_strong_fairness_keeps_leads_to_prefix() {
	// The self-loop at 0 is unfair, but leaving 0 for the terminal state
	// is fair. P held at 0 and Q never holds on that run.
	proof := liveness(machine_model(live_dead_end_init), leads_to(fn (s Machine) bool {
		return s.control == 0
	}, fn (_ Machine) bool {
		return false
	}), LivenessOptions{ fairness: .strong })
	assert proof.verdict == .violated
	assert proof.lasso.stem == [1]
	assert proof.lasso.cycle.len == 0
}
