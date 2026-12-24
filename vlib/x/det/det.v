// Module det provides deterministic concurrency tests without OS threads or
// real time. A test defines cooperative tasks as pure step functions driven by
// a virtual clock; the scheduler controls which ready task runs next, so a
// failing interleaving can be replayed from its seed or its trace.
//
// This is a test/verification aid, not a production concurrency runtime. Tasks
// must only use the scheduler's virtual clock and their shared model state;
// calling spawn, time.sleep, or foreign blocking code from a step function
// breaks the determinism contract.
module det

import time

pub enum Status {
	completed
	deadlock
	invariant_failed
	step_limit
	schedule_limit
}

pub enum Action {
	yield_now
	sleep
	finish
}

// Step is the result of one atomic task step. Yielding keeps the task ready;
// sleeping parks it until the virtual clock reaches now + duration; finishing
// removes it from the schedule permanently.
pub struct Step {
	pub     action   Action = .yield_now
	pub     duration time.Duration
}

// step_yield keeps the task ready so the scheduler may pick another one.
pub fn step_yield() Step {
	return Step{ action: .yield_now }
}

// step_sleep parks the task until the virtual clock reaches now + d.
// Negative durations are clamped to zero.
pub fn step_sleep(d time.Duration) Step {
	return Step{
		action:   .sleep
		duration: if d > 0 { d } else { 0 }
	}
}

// step_finish marks the task as done and removes it from the schedule.
pub fn step_finish() Step {
	return Step{ action: .finish }
}

pub struct Config {
	pub     seed      i64 = 1
	pub     start     time.Duration
	pub     max_steps int = 10000
}

pub struct ExploreConfig {
	pub     seed           i64  = 1
	pub     max_steps      int  = 100
	pub     max_schedules  int  = 2000
	pub     check_deadlock bool = true
}

// Context is the view a step function gets of the virtual world.
pub struct Context[T] {
pub mut:
	shared     &T
	now        time.Duration
	task_id    int
	task_name  string
	steps      int // global step count
	task_steps int // steps taken by this task so far
}

struct Task[T] {
	name    string
	step_fn fn (mut Context[T]) Step @[required]
	done    bool
	waiting bool
	wake_at time.Duration
}

// Model owns a scheduler and the shared state its tasks operate on.
// Tasks access the shared state through ctx.shared, which keeps their
// step functions pure with respect to hidden captured mutable variables.
pub struct Model[T] {
pub mut:
	shared    T
	scheduler Scheduler[T]
}

pub struct RunResult {
	pub     status     Status
	pub     final_time time.Duration
	pub     steps      int
	pub     trace      []int
	pub     names      []string
	pub     message    string
}

pub struct ExploreResult {
	pub     status    Status
	pub     steps     int
	pub     schedules int
	pub     trace     []int
	pub     names     []string
	pub     message   string
}

// Scheduler drives tasks in virtual time using a seeded, reproducible order.
pub struct Scheduler[T] {
mut:
	tasks      []Task[T]
	task_steps []int
	now        time.Duration
	rng        u64
	steps      int
	max_steps  int
	trace      []int
	invariant  fn (mut Context[T]) bool = nil
}

// new_model creates a model with the given shared state and scheduler config.
pub fn new_model[T](shared T, cfg Config) Model[T] {
	seed := if cfg.seed == 0 { i64(1) } else { cfg.seed }
	mut s := Scheduler[T]{
		now:       cfg.start
		rng:       u64(seed) | 1
		max_steps: if cfg.max_steps > 0 { cfg.max_steps } else { 10000 }
	}
	return Model[T]{
		shared:    shared
		scheduler: s
	}
}

// go registers a named cooperative task. The returned id is its stable index
// in the ready list and in traces.
pub fn (mut s Scheduler[T]) go(name string, step_fn fn (mut Context[T]) Step) int {
	id := s.tasks.len
	s.tasks << Task[T]{
		name:    name
		step_fn: step_fn
	}
	s.task_steps << 0
	return id
}

// go registers a named task on the model's scheduler.
pub fn (mut m Model[T]) go(name string, step_fn fn (mut Context[T]) Step) int {
	return m.scheduler.go(name, step_fn)
}

// check_with installs an invariant evaluated after every step.
pub fn (mut s Scheduler[T]) check_with(invariant fn (mut Context[T]) bool) {
	s.invariant = invariant
}

// check_with installs an invariant evaluated after every step.
pub fn (mut m Model[T]) check_with(invariant fn (mut Context[T]) bool) {
	m.scheduler.check_with(invariant)
}

// now returns the current virtual time.
pub fn (s &Scheduler[T]) now() time.Duration {
	return s.now
}

// steps returns the number of steps executed so far.
pub fn (s &Scheduler[T]) steps() int {
	return s.steps
}

// trace returns the task ids executed so far, in order.
pub fn (s &Scheduler[T]) trace() []int {
	return s.trace.clone()
}

// trace_names returns the names of the tasks executed so far, in order.
pub fn (s &Scheduler[T]) trace_names() []string {
	mut names := []string{cap: s.trace.len}
	for id in s.trace {
		if id >= 0 && id < s.tasks.len {
			names << s.tasks[id].name
		}
	}
	return names
}

// ready returns task indices that can run at the current virtual time.
pub fn (s &Scheduler[T]) ready() []int {
	mut ids := []int{}
	for i, task in s.tasks {
		if !task.done && !task.waiting {
			ids << i
		}
	}
	return ids
}

// all_done reports whether every registered task has finished.
pub fn (s &Scheduler[T]) all_done() bool {
	for task in s.tasks {
		if !task.done {
			return false
		}
	}
	return true
}

// next_index selects one ready task using a deterministic xorshift64* stream.
fn (mut s Scheduler[T]) next_index(ready []int) int {
	if ready.len == 1 {
		return ready[0]
	}
	s.rng ^= s.rng >> 12
	s.rng ^= s.rng << 25
	s.rng ^= s.rng >> 27
	hash := s.rng * 2685821657736338717
	return ready[int(hash % u64(ready.len))]
}

// advance_time jumps the clock to the earliest pending wake-up and wakes all
// tasks due by then. It returns false when tasks remain but none can ever wake.
pub fn (mut s Scheduler[T]) advance_time() bool {
	mut earliest := time.Duration(-1)
	mut has_waiting := false
	for task in s.tasks {
		if task.done || !task.waiting {
			continue
		}
		has_waiting = true
		if earliest < 0 || task.wake_at < earliest {
			earliest = task.wake_at
		}
	}
	if !has_waiting || earliest < 0 {
		return false
	}
	s.now = earliest
	for i in 0 .. s.tasks.len {
		if s.tasks[i].waiting && s.tasks[i].wake_at <= s.now {
			s.tasks[i].waiting = false
		}
	}
	return true
}

// step runs exactly one chosen ready task and evaluates the invariant.
// The returned bool reports whether the run reached a terminal state.
// choice >= 0 selects an index into ready(); choice < 0 uses the seeded order.
fn (mut m Model[T]) step(choice int) (bool, Status, string) {
	mut s := &m.scheduler
	mut ready := s.ready()
	if ready.len == 0 {
		if s.all_done() {
			return true, .completed, ''
		}
		if !s.advance_time() {
			return true, .deadlock, 'deadlock at ${s.now}: no ready or pending tasks'
		}
		ready = s.ready()
	}
	idx := if choice >= 0 && choice < ready.len { ready[choice] } else { s.next_index(ready) }
	if choice >= 0 && (choice >= ready.len || ready[choice] != idx) {
		return true, .step_limit, 'invalid choice ${choice}'
	}
	if s.steps >= s.max_steps {
		return true, .step_limit, 'step limit ${s.max_steps} reached'
	}
	mut ctx := Context[T]{
		shared:     &m.shared
		now:        s.now
		task_id:    idx
		task_name:  s.tasks[idx].name
		steps:      s.steps
		task_steps: s.task_steps[idx]
	}
	next := s.tasks[idx].step_fn(mut ctx)
	s.steps++
	s.task_steps[idx]++
	s.trace << idx
	match next.action {
		.finish {
			s.tasks[idx].done = true
		}
		.sleep {
			s.tasks[idx].waiting = true
			s.tasks[idx].wake_at = s.now + next.duration
		}
		.yield_now {}
	}
	if s.invariant != nil {
		mut check_ctx := Context[T]{
			shared:     &m.shared
			now:        s.now
			task_id:    idx
			task_name:  s.tasks[idx].name
			steps:      s.steps
			task_steps: s.task_steps[idx]
		}
		if !s.invariant(mut check_ctx) {
			return true, .invariant_failed, 'invariant failed after step ${s.steps} (task `${s.tasks[idx].name}`) at ${s.now}'
		}
	}
	return s.all_done(), .completed, ''
}

// run drives the model to completion using its seeded order.
pub fn (mut m Model[T]) run() RunResult {
	mut status := Status.completed
	mut message := ''
	for {
		terminal, st, msg := m.step(-1)
		if !terminal {
			continue
		}
		status, message = st, msg
		break
	}
	return RunResult{
		status:     status
		final_time: m.scheduler.now()
		steps:      m.scheduler.steps
		trace:      m.scheduler.trace.clone()
		names:      m.scheduler.trace_names()
		message:    message
	}
}

// replay runs the model following an explicit list of ready-list choices.
// It returns the model so callers can inspect the final shared state.
pub fn replay[T](make fn () Model[T], choices []int, cfg Config) (RunResult, Model[T]) {
	mut m := make()
	if cfg.max_steps > 0 {
		m.scheduler.max_steps = cfg.max_steps
	}
	max_steps := m.scheduler.max_steps
	mut status := Status.completed
	mut message := ''
	for i := 0; i < max_steps; i++ {
		choice := if i < choices.len { choices[i] } else { -1 }
		terminal, st, msg := m.step(choice)
		if !terminal {
			continue
		}
		status, message = st, msg
		break
	}
	return RunResult{
		status:     status
		final_time: m.scheduler.now()
		steps:      m.scheduler.steps
		trace:      m.scheduler.trace.clone()
		names:      m.scheduler.trace_names()
		message:    message
	}, m
}

// shrink minimizes a failing choice trace by repeatedly removing choices
// while the same failure (`.invariant_failed` or `.deadlock`) still reproduces.
// It returns the final run result, the shortest trace found, and the model.
pub fn shrink[T](make fn () Model[T], failing []int, cfg Config) (RunResult, []int, Model[T]) {
	initial, initial_model := replay(make, failing, cfg)
	if initial.status != .invariant_failed && initial.status != .deadlock {
		return initial, failing, initial_model
	}
	target := initial.status
	mut current := failing.clone()
	mut current_res := initial
	mut current_model := initial_model
	mut changed := true
	for changed {
		changed = false
		for i := 0; i < current.len; i++ {
			mut candidate := current.clone()
			candidate.delete(i)
			res, candidate_model := replay(make, candidate, cfg)
			if res.status == target {
				current = candidate
				current_res = res
				current_model = candidate_model
				changed = true
				break
			}
		}
	}
	return current_res, current, current_model
}

// branch_point returns the ready list immediately after a choice prefix.
// It is used by explore to enumerate the alternatives at that decision point.
fn branch_point[T](make fn () Model[T], choices []int, cfg Config) []int {
	mut m := make()
	m.scheduler.max_steps = cfg.max_steps
	for choice in choices {
		terminal, st, _ := m.step(choice)
		if terminal || st != .completed {
			return []int{}
		}
	}
	mut ready := m.scheduler.ready()
	if ready.len == 0 && !m.scheduler.all_done() && m.scheduler.advance_time() {
		ready = m.scheduler.ready()
	}
	return ready
}

// explore searches bounded task interleavings breadth-first and returns the
// shortest trace that violates the model's invariant (or deadlocks).
// Each trace step is an index into the ready list in registration order.
pub fn explore[T](make fn () Model[T], cfg ExploreConfig) ExploreResult {
	max_steps := if cfg.max_steps > 0 { cfg.max_steps } else { 100 }
	max_schedules := if cfg.max_schedules > 0 { cfg.max_schedules } else { 2000 }
	base_cfg := Config{ seed: cfg.seed, max_steps: max_steps }
	mut frontier := [[]int{}]
	mut schedules := 0
	for frontier.len > 0 {
		mut next_frontier := [][]int{}
		for choices in frontier {
			if schedules >= max_schedules {
				return ExploreResult{
					status:    .schedule_limit
					steps:     max_steps
					schedules: schedules
					message:   'schedule limit ${max_schedules} reached'
				}
			}
			schedules++
			res, _ := replay(make, choices, base_cfg)
			if res.status == .invariant_failed || (cfg.check_deadlock && res.status == .deadlock) {
				return ExploreResult{
					status:    res.status
					steps:     res.steps
					schedules: schedules
					trace:     choices.clone()
					names:     res.names
					message:   res.message
				}
			}
			ready := branch_point(make, choices, base_cfg)
			for i in 0 .. ready.len {
				mut candidate := choices.clone()
				candidate << i
				next_frontier << candidate
			}
		}
		frontier = next_frontier
	}
	return ExploreResult{
		status:    .completed
		steps:     0
		schedules: schedules
		message:   'no violating interleaving found'
	}
}
