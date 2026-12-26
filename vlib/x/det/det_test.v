module det

import time

struct Counter {
mut:
	value   int
	events  []string
	minimum int
}

fn make_counter() Model[Counter] {
	return new_model(Counter{}, Config{ seed: 7, max_steps: 200 })
}

fn inc_once(mut ctx Context[Counter]) Step {
	ctx.shared.value++
	ctx.shared.events << 'inc'
	return step_finish()
}

fn dec_once(mut ctx Context[Counter]) Step {
	ctx.shared.value--
	ctx.shared.events << 'dec'
	return step_finish()
}

fn yield_three(prefix string) fn (mut Context[Counter]) Step {
	return fn [prefix] (mut ctx Context[Counter]) Step {
		ctx.shared.events << '${prefix}${ctx.task_steps}'
		if ctx.task_steps >= 1 {
			return step_finish()
		}
		return step_yield()
	}
}

fn test_virtual_time_and_sleep_order() {
	mut m := new_model(Counter{}, Config{ start: 100 * time.millisecond })
	m.go('short', fn (mut ctx Context[Counter]) Step {
		ctx.shared.events << 'short@${ctx.now}'
		return step_finish()
	})
	m.go('long', fn (mut ctx Context[Counter]) Step {
		if ctx.steps == 0 {
			return step_sleep(50 * time.millisecond)
		}
		ctx.shared.events << 'long@${ctx.now}'
		return step_finish()
	})
	res := m.run()
	assert res.status == .completed, res.message
	assert res.final_time == 150 * time.millisecond
	assert m.shared.events.len == 2
	assert m.shared.events[0].starts_with('short@100')
	assert m.shared.events[1].starts_with('long@150')
	assert res.trace == [1, 0, 1]
	assert res.names == ['long', 'short', 'long']
}

fn test_seeded_order_is_reproducible() {
	mut a := make_counter()
	a.go('inc', inc_once)
	a.go('dec', dec_once)
	res_a := a.run()
	mut b := make_counter()
	b.go('inc', inc_once)
	b.go('dec', dec_once)
	res_b := b.run()
	assert res_a.status == .completed
	assert res_a.trace == res_b.trace
	assert a.shared.events == b.shared.events
	assert a.shared.value == b.shared.value
}

fn test_replay_explicit_choices() {
	res, replayed := replay(make_counter_wrapper, [1, 0, 1, 0], Config{ max_steps: 50 })
	assert res.status == .completed, res.message
	assert res.trace == [1, 0, 1, 0]
	assert res.names == ['dec', 'inc', 'dec', 'inc']
	assert replayed.shared.events == ['b0', 'a0', 'b1', 'a1']
}

fn make_counter_wrapper() Model[Counter] {
	mut m := new_model(Counter{}, Config{ seed: 7, max_steps: 50 })
	m.go('inc', yield_three('a'))
	m.go('dec', yield_three('b'))
	return m
}

fn test_explore_finds_shortest_violation() {
	make := fn () Model[Counter] {
		mut m := new_model(Counter{}, Config{ max_steps: 20 })
		m.go('inc', inc_once)
		m.go('dec', dec_once)
		m.check_with(fn (mut ctx Context[Counter]) bool {
			return ctx.shared.value >= 0
		})
		return m
	}
	res := explore(make, ExploreConfig{ max_steps: 20, max_schedules: 100 })
	assert res.status == .invariant_failed, res.message
	assert res.steps == 1
	assert res.names == ['dec']
	_, bad := replay(make, res.trace, Config{ max_steps: 20 })
	assert bad.shared.value == -1
}

fn test_explore_reports_explicit_choice_trace() {
	make := fn () Model[Counter] {
		mut m := new_model(Counter{}, Config{ seed: 4, max_steps: 20 })
		m.go('inc', inc_once)
		m.go('dec', dec_once)
		m.check_with(fn (mut ctx Context[Counter]) bool {
			return ctx.shared.value >= 0
		})
		return m
	}
	res := explore(make, ExploreConfig{ seed: 4, max_steps: 20, max_schedules: 100 })
	assert res.status == .invariant_failed, res.message
	assert res.steps == 1
	assert res.trace == [1]
	assert res.names == ['dec']
	_, bad := replay(make, res.trace, Config{ seed: 4, max_steps: 20 })
	assert bad.shared.value == -1
}

fn test_explore_clean_model() {
	make := fn () Model[Counter] {
		mut m := new_model(Counter{}, Config{ max_steps: 20 })
		m.go('inc', inc_once)
		m.go('inc_again', inc_once)
		m.check_with(fn (mut ctx Context[Counter]) bool {
			return ctx.shared.value >= 0
		})
		return m
	}
	res := explore(make, ExploreConfig{ max_steps: 20, max_schedules: 100 })
	assert res.status == .completed, res.message
}

fn test_step_limit_on_non_terminating_task() {
	mut m := new_model(Counter{}, Config{ max_steps: 12 })
	m.go('spin', fn (mut ctx Context[Counter]) Step {
		return step_yield()
	})
	res := m.run()
	assert res.status == .step_limit
	assert res.steps == 12
	assert res.trace.len == 12
}

fn test_replay_uses_requested_seed_and_respects_step_limit() {
	first, _ := replay(make_counter_wrapper, [], Config{ seed: 1, max_steps: 1 })
	second, _ := replay(make_counter_wrapper, [], Config{ seed: 7, max_steps: 1 })
	assert first.status == .step_limit
	assert second.status == .step_limit
	assert first.trace == [1]
	assert second.trace == [0]
	explicit, _ := replay(make_counter_wrapper, [1, 0], Config{ max_steps: 2 })
	assert explicit.status == .step_limit
	assert explicit.trace == [1, 0]
}

fn test_explore_keeps_explicit_prefixes_at_the_bound() {
	make := fn () Model[Counter] {
		mut m := make_counter()
		m.go('slow', inc_once)
		m.go('fail', dec_once)
		m.check_with(fn (mut ctx Context[Counter]) bool {
			return ctx.task_id != 1
		})
		return m
	}
	shortest := explore(make, ExploreConfig{ max_steps: 2, max_schedules: 3 })
	assert shortest.status == .invariant_failed
	assert shortest.trace == [1]
	assert shortest.names == ['fail']
	assert shortest.steps == 1
	capped := explore(make, ExploreConfig{ max_steps: 2, max_schedules: 2 })
	assert capped.status == .schedule_limit
	assert capped.schedules == 2
	limited := explore(make_counter_wrapper, ExploreConfig{ max_steps: 1 })
	assert limited.status == .step_limit
	assert limited.steps == 1
	assert limited.schedules == 3
}
