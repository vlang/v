module verify

struct Pulse {
	on bool
}

enum PulseAct {
	tick
}

fn pulse_init() Pulse {
	return Pulse{}
}

fn pulse_actions(_ Pulse) []PulseAct {
	return [.tick]
}

fn pulse_step(s Pulse, _ PulseAct) ?Pulse {
	return Pulse{ on: !s.on }
}

fn pulse_stuck_step(_ Pulse, _ PulseAct) ?Pulse {
	return none
}

fn pulse_always_on_step(_ Pulse, _ PulseAct) ?Pulse {
	return Pulse{ on: true }
}

fn pulse_key(s Pulse) string {
	return '${s.on}'
}

fn pulse_model() Model[Pulse, PulseAct] {
	return Model[Pulse, PulseAct]{
		init:    pulse_init
		actions: pulse_actions
		step:    pulse_step
		key:     pulse_key
		check:   fn (_ Pulse) []string { return []string{} }
	}
}

fn test_breaks_liveness_kills_and_survivors() {
	base := pulse_model()
	property := eventually(fn (s Pulse) bool {
		return s.on
	})
	assert liveness(base, property, LivenessOptions{}).verdict == .proved
	mutants := [
		mutate_step(base, 'stuck off', pulse_stuck_step),
		mutate_step(base, 'always on', pulse_always_on_step),
	]
	report := breaks_liveness(mutants, property, LivenessOptions{})
	assert report.total == 2
	assert report.killed == 1
	assert !report.all_killed
	assert report.survived == ['always on']
	assert report.results[0].killed
	assert report.results[0].proof.verdict == .violated
	assert report.results[1].proof.verdict == .proved
	assert report.str().contains('survived: always on')
}

fn test_breaks_liveness_all_killed() {
	base := pulse_model()
	property := always_eventually(fn (s Pulse) bool {
		return s.on
	})
	mutants := [mutate_step(base, 'stuck off', pulse_stuck_step)]
	report := breaks_liveness(mutants, property, LivenessOptions{})
	assert report.all_killed
	report.assert_all_killed()
}
