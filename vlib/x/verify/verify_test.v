module verify

struct Airlock {
mut:
	inner bool
	outer bool
}

enum Act {
	open_inner
	open_outer
	close_inner
	close_outer
}

fn airlock_init() Airlock {
	return Airlock{}
}

fn airlock_actions(_ Airlock) []Act {
	return [.open_inner, .open_outer, .close_inner, .close_outer]
}

fn airlock_step(s Airlock, a Act) ?Airlock {
	mut n := s
	match a {
		.open_inner { n.inner = true }
		.open_outer { n.outer = true }
		.close_inner { n.inner = false }
		.close_outer { n.outer = false }
	}
	return n
}

fn airlock_safe_step(s Airlock, a Act) ?Airlock {
	mut n := s
	match a {
		.open_inner {
			if s.outer {
				return none
			}
			n.inner = true
		}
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

fn airlock_key(s Airlock) string {
	return '${s.inner},${s.outer}'
}

fn airlock_check(s Airlock) []string {
	if s.inner && s.outer {
		return ['both doors open']
	}
	return []
}

fn airlock_model(safe bool) Model[Airlock, Act] {
	return Model[Airlock, Act]{
		init:    airlock_init
		actions: airlock_actions
		step:    if safe { airlock_safe_step } else { airlock_step }
		key:     airlock_key
		check:   airlock_check
	}
}

struct Counter {
	value int
}

fn counter_init() Counter {
	return Counter{}
}

fn counter_actions(_ Counter) []int {
	return [1]
}

fn counter_step(s Counter, a int) ?Counter {
	return Counter{ value: s.value + a }
}

fn counter_key(s Counter) string {
	return s.value.str()
}

fn counter_check(_ Counter) []string {
	return []
}

fn counter_model() Model[Counter, int] {
	return Model[Counter, int]{
		init:    counter_init
		actions: counter_actions
		step:    counter_step
		key:     counter_key
		check:   counter_check
	}
}

struct Lock {
	held bool
}

fn lock_init() Lock {
	return Lock{}
}

fn lock_actions(s Lock) []int {
	if s.held {
		return []
	}
	return [1]
}

fn lock_step(s Lock, a int) ?Lock {
	if !s.held && a == 1 {
		return Lock{ held: true }
	}
	return none
}

fn lock_key(s Lock) string {
	return s.held.str()
}

fn lock_check(_ Lock) []string {
	return []
}

fn lock_model() Model[Lock, int] {
	return Model[Lock, int]{
		init:    lock_init
		actions: lock_actions
		step:    lock_step
		key:     lock_key
		check:   lock_check
	}
}

struct Diamond {
mut:
	a bool
	b bool
}

fn diamond_init() Diamond {
	return Diamond{}
}

fn diamond_actions(_ Diamond) []int {
	return [0, 1]
}

fn diamond_step(s Diamond, a int) ?Diamond {
	mut n := s
	if a == 0 {
		n.a = !n.a
	} else {
		n.b = !n.b
	}
	return n
}

fn diamond_key(s Diamond) string {
	return '${s.a},${s.b}'
}

fn diamond_check(_ Diamond) []string {
	return []
}

fn diamond_model() Model[Diamond, int] {
	return Model[Diamond, int]{
		init:    diamond_init
		actions: diamond_actions
		step:    diamond_step
		key:     diamond_key
		check:   diamond_check
	}
}

struct Flag {
	value int
}

fn flag_init() Flag {
	return Flag{ value: 2 }
}

fn flag_actions(_ Flag) []int {
	return [1]
}

fn flag_step(_ Flag, _ int) ?Flag {
	return none
}

fn flag_key(s Flag) string {
	return s.value.str()
}

fn flag_check(s Flag) []string {
	if s.value > 1 {
		return ['value too large']
	}
	return []
}

fn flag_model() Model[Flag, int] {
	return Model[Flag, int]{
		init:    flag_init
		actions: flag_actions
		step:    flag_step
		key:     flag_key
		check:   flag_check
	}
}

fn test_buggy_airlock_is_violated_with_shortest_trace() {
	proof := explore(airlock_model(false), Options{ max_states: 1_000 })
	assert proof.verdict == .violated
	assert proof.detail == 'both doors open'
	assert proof.trace == [Act.open_inner, Act.open_outer]
	assert proof.stats.depth == 2
}

fn test_safe_airlock_is_proved() {
	proof := explore(airlock_model(true), Options{})
	assert proof.verdict == .proved
	assert proof.stats.states == 3
	proof.assert_proved()
}

fn test_options_can_be_omitted() {
	proof := explore(airlock_model(true))
	assert proof.verdict == .proved
}

fn test_zero_state_limit_is_bounded() {
	proof := explore(airlock_model(true), Options{ max_states: 0 })
	assert proof.verdict == .bounded
	assert proof.stats.states == 1
}

fn test_state_dedup_visits_each_state_once() {
	proof := explore(diamond_model(), Options{})
	assert proof.verdict == .proved
	assert proof.stats.states == 4
	assert proof.stats.edges == 8
}

fn test_exact_state_limit_is_still_proved() {
	proof := explore(diamond_model(), Options{ max_states: 4 })
	assert proof.verdict == .proved
	assert proof.stats.states == 4
}

fn test_counter_is_bounded_never_proved() {
	proof := explore(counter_model(), Options{ max_states: 10 })
	assert proof.verdict == .bounded
	assert proof.verdict != .proved
	assert proof.stats.states == 10
}

fn test_counter_depth_limit_is_bounded() {
	proof := explore(counter_model(), Options{ max_states: 1_000, max_depth: 5 })
	assert proof.verdict == .bounded
	assert proof.stats.depth == 5
}

fn test_deadlock_is_violated() {
	proof := explore(lock_model(), Options{})
	assert proof.verdict == .violated
	assert proof.detail == 'deadlock'
	assert proof.trace == [1]
}

fn test_deadlock_can_be_disabled() {
	proof := explore(lock_model(), Options{ deadlock: false })
	assert proof.verdict == .proved
}

fn test_violating_initial_state_has_empty_trace() {
	proof := explore(flag_model(), Options{})
	assert proof.verdict == .violated
	assert proof.detail == 'value too large'
	assert proof.trace.len == 0
	assert proof.stats.depth == 0
}

struct Jump {
	value int
}

fn jump_init() Jump {
	return Jump{}
}

fn jump_actions(_ Jump) []int {
	return [1, 2]
}

fn jump_step(s Jump, a int) ?Jump {
	return Jump{ value: s.value + a }
}

fn jump_key(s Jump) string {
	return s.value.str()
}

fn jump_check(s Jump) []string {
	if s.value == 2 {
		return ['reached two']
	}
	return []
}

fn jump_model() Model[Jump, int] {
	return Model[Jump, int]{
		init:    jump_init
		actions: jump_actions
		step:    jump_step
		key:     jump_key
		check:   jump_check
	}
}

fn test_trace_is_shortest() {
	proof := explore(jump_model(), Options{})
	assert proof.verdict == .violated
	// +2 reaches the violation in one step, while +1 +1 needs two.
	assert proof.trace == [2]
	assert proof.stats.depth == 1
}

fn test_proof_str() {
	proof := explore(airlock_model(false), Options{})
	text := proof.str()
	assert text.contains('violated: both doors open')
	assert text.contains('trace: open_inner, open_outer')
	assert text.contains('states: 4, edges: 6, depth: 2')
}
