// Virtual-time bubbles for deterministic tests, inspired by Go's
// testing/synctest package (Go 1.24 experimental, 1.25 GA).
//
// This package implements an explicit, cooperative virtual clock. It does not
// modify the V runtime, so time.sleep, time.now, time.new_timer, spawn, and
// raw channels are NOT virtualized automatically. See README.md for the exact
// boundary between what is virtual and what remains real.
@[has_globals]
module synctest

import sync
import sync.stdatomic
import time

// epoch_ns is the fixed UTC start time of every new bubble:
// 2000-01-01 00:00:00 UTC, matching Go's testing/synctest.
// Using a fixed epoch keeps tests independent of the host wall clock.
pub const epoch_ns = i64(946684800000000000)

// current_bubble is the bubble active on the calling thread's call stack.
// It is process-global: do not run independent bubbles concurrently on
// multiple OS threads.
__global current_bubble &Bubble = unsafe { nil }

__global bubble_id_gen u64

// Bubble owns a virtual clock, a set of virtual timers, and a count of
// tracked bubble work. Create one with new_bubble and enter it with run.
pub struct Bubble {
pub:
	id u64
mut:
	state &BubbleState
}

// BubbleState holds all mutable bubble state behind a pointer, so every
// Bubble method can take an immutable `&Bubble` receiver and share the
// same state with spawned goroutines.
struct BubbleState {
mut:
	mu          &sync.Mutex
	now_ns      i64
	active      int
	idle_ch     chan bool
	idle_closed bool
	timers      []&Timer
}

// Timer is a bubble-scoped virtual timer. Receiving from c yields the
// virtual time at which the timer fired. The channel is never closed.
pub struct Timer {
pub:
	c chan time.Time
mut:
	state    &BubbleState = unsafe { nil }
	deadline i64
	fired    bool
	stopped  bool
}

fn next_bubble_id() u64 {
	return stdatomic.fetch_add_u64(&bubble_id_gen, 1)
}

// lock_state locks the bubble state and returns it for the caller to mutate.
// Pair it with unlock_state.
fn (b &Bubble) lock_state() &BubbleState {
	mut s := b.state
	mut mu := s.mu
	mu.lock()
	return s
}

fn unlock_state(s &BubbleState) {
	mut mu := s.mu
	mu.unlock()
}

// deadline_for returns the virtual deadline for a duration from the current
// virtual time, saturating at time.infinite instead of overflowing.
// The caller must hold the bubble lock.
fn deadline_for(s &BubbleState, d time.Duration) i64 {
	if d <= 0 {
		return s.now_ns
	}
	if d > time.infinite - s.now_ns {
		return time.infinite
	}
	return s.now_ns + d
}

// new_bubble creates a bubble with a virtual clock at epoch_ns and no timers.
pub fn new_bubble() &Bubble {
	mut mu := sync.new_mutex()
	return &Bubble{
		id:    next_bubble_id()
		state: &BubbleState{
			mu:      mu
			now_ns:  epoch_ns
			idle_ch: chan bool{}
		}
	}
}

// run enters the bubble for the duration of f, then restores the previously
// active bubble. Nested bubbles have independent clocks and timers.
// f receives a mutable handle to the same bubble.
pub fn (b &Bubble) run(f fn (mut Bubble)) {
	if f == nil {
		panic('synctest: nil bubble body')
	}
	previous := current_bubble
	current_bubble = b
	defer {
		current_bubble = previous
	}
	// The callback receives a mutable handle to the same shared heap bubble.
	mut target := unsafe { b }
	f(mut target)
}

// bubble creates a new bubble and runs f inside it.
pub fn bubble(f fn (mut Bubble)) {
	mut b := new_bubble()
	b.run(f)
}

// run is an alias for bubble, mirroring Go's synctest.Run.
pub fn run(f fn (mut Bubble)) {
	bubble(f)
}

// current returns the bubble currently active on this call stack.
// It panics when called outside a bubble.
pub fn current() &Bubble {
	b := current_bubble
	if b == unsafe { nil } {
		panic('synctest: no active bubble')
	}
	return b
}

// now returns the bubble's virtual current time.
pub fn (b &Bubble) now() time.Time {
	mut s := b.lock_state()
	defer { unlock_state(s) }
	return time.unix_nano(s.now_ns)
}

// elapsed returns the virtual duration since the bubble started.
pub fn (b &Bubble) elapsed() time.Duration {
	mut s := b.lock_state()
	defer { unlock_state(s) }
	return time.Duration(s.now_ns - epoch_ns)
}

// sleep advances the virtual clock by d without a real-time delay, firing
// every pending timer due at or before the new virtual time. Nonpositive
// durations return immediately. sleep does not preempt tracked goroutines;
// call wait first when deterministic ordering with spawned work matters.
pub fn (b &Bubble) sleep(d time.Duration) {
	if d <= 0 {
		return
	}
	mut s := b.lock_state()
	target := deadline_for(s, d)
	unlock_state(s)
	b.advance_to(target)
}

// advance moves the virtual clock to the earliest pending timer, firing all
// timers due at that instant. It returns false if no pending timer exists.
pub fn (b &Bubble) advance() bool {
	mut s := b.lock_state()
	mut earliest := i64(0)
	mut has := false
	for t in s.timers {
		if t.fired || t.stopped {
			continue
		}
		if !has || t.deadline < earliest {
			earliest = t.deadline
			has = true
		}
	}
	unlock_state(s)
	if !has {
		return false
	}
	b.advance_to(earliest)
	return true
}

// wait waits until all tracked bubble work is quiescent, then advances the
// virtual clock once to the earliest pending timer (if any).
// Call wait from the bubble's run body, not from a tracked spawned goroutine.
pub fn (b &Bubble) wait() {
	b.wait_quiescent()
	b.advance()
}

// new_timer creates a virtual timer that fires after d of virtual time.
// Call stop when abandoning a timer to discard a pending value.
pub fn (b &Bubble) new_timer(d time.Duration) &Timer {
	mut s := b.lock_state()
	defer { unlock_state(s) }
	mut timer := &Timer{
		c:        chan time.Time{cap: 1}
		state:    s
		deadline: deadline_for(s, d)
	}
	s.timers << timer
	return timer
}

// after returns the channel of a virtual timer that fires after d.
// Unlike time.after in V's time package, this timer uses bubble time.
pub fn (b &Bubble) after(d time.Duration) chan time.Time {
	return b.new_timer(d).c
}

// spawn runs f in a V goroutine tracked by the bubble. wait blocks until
// every tracked goroutine has returned or called block.
pub fn (b &Bubble) spawn(f fn (mut Bubble)) {
	if f == nil {
		panic('synctest: nil spawn body')
	}
	b.begin_work()
	target := b
	spawn fn (bubble &Bubble, body fn (mut Bubble)) {
		// The worker shares the same heap bubble; defer keeps work accounted for.
		mut worker := unsafe { bubble }
		defer {
			worker.end_work()
		}
		body(mut worker)
	}(target, f)
}

// block marks the calling tracked goroutine as durably blocked so that wait
// can reach quiescence. Pair every block with exactly one unblock.
// Raw channel operations are not detected automatically.
pub fn (b &Bubble) block() {
	b.end_work()
}

// unblock marks the calling tracked goroutine as running again after block.
pub fn (b &Bubble) unblock() {
	b.begin_work()
}

// stop cancels the timer and discards any pending value without closing c.
// It returns true if the timer was still active.
pub fn (mut t Timer) stop() bool {
	mut s := t.state
	mut mu := s.mu
	mu.lock()
	was_active := !t.fired && !t.stopped
	t.stopped = true
	ch := t.c
	mu.unlock()
	select {
		_ := <-ch {
		}
		else {
		}
	}
	return was_active
}

// reset cancels the timer and schedules it to fire after d more virtual
// time. It discards any pending value and returns whether the old timer
// was active.
pub fn (mut t Timer) reset(d time.Duration) bool {
	mut s := t.state
	mut mu := s.mu
	mu.lock()
	was_active := !t.fired && !t.stopped
	ch := t.c
	select {
		_ := <-ch {
		}
		else {
		}
	}
	t.fired = false
	t.stopped = false
	t.deadline = deadline_for(s, d)
	mu.unlock()
	return was_active
}

// wait_quiescent blocks until no tracked work is running.
fn (b &Bubble) wait_quiescent() {
	for {
		mut s := b.lock_state()
		if s.active == 0 {
			unlock_state(s)
			return
		}
		ch := s.idle_ch
		unlock_state(s)
		_ := <-ch
	}
}

// begin_work records one more active bubble work item.
fn (b &Bubble) begin_work() {
	mut s := b.lock_state()
	defer { unlock_state(s) }
	if s.active == 0 {
		s.idle_ch = chan bool{}
		s.idle_closed = false
	}
	s.active++
}

// end_work records that one bubble work item stopped running.
fn (b &Bubble) end_work() {
	mut s := b.lock_state()
	defer { unlock_state(s) }
	if s.active <= 0 {
		panic('synctest: unbalanced block/unblock')
	}
	s.active--
	if s.active == 0 && !s.idle_closed {
		s.idle_ch.close()
		s.idle_closed = true
	}
}

// advance_to moves virtual time forward to target, firing due timers in
// chronological order. It never moves virtual time backwards.
fn (b &Bubble) advance_to(target i64) {
	for {
		mut s := b.lock_state()
		if target < s.now_ns {
			unlock_state(s)
			return
		}
		mut earliest := i64(0)
		mut has := false
		for t in s.timers {
			if t.fired || t.stopped {
				continue
			}
			if t.deadline <= target && (!has || t.deadline < earliest) {
				earliest = t.deadline
				has = true
			}
		}
		if has && earliest > s.now_ns {
			s.now_ns = earliest
		}
		mut due := []&Timer{}
		for t in s.timers {
			// Timers are shared heap objects mutated under the bubble lock.
			mut timer := unsafe { t }
			if !timer.fired && !timer.stopped && timer.deadline <= s.now_ns {
				timer.fired = true
				due << timer
			}
		}
		done := !has || s.now_ns >= target
		if done && s.now_ns < target {
			s.now_ns = target
		}
		instant := time.unix_nano(s.now_ns)
		unlock_state(s)
		for timer in due {
			ch := timer.c
			select {
				ch <- instant {
				}
				else {
				}
			}
		}
		if done {
			return
		}
	}
}

// now returns the current bubble's virtual time.
pub fn now() time.Time {
	mut b := current()
	return b.now()
}

// elapsed returns the virtual duration since the current bubble started.
pub fn elapsed() time.Duration {
	mut b := current()
	return b.elapsed()
}

// sleep advances the current bubble's clock by d without a real-time delay.
pub fn sleep(d time.Duration) {
	mut b := current()
	b.sleep(d)
}

// wait waits for quiescence in the current bubble, then advances once to
// the next scheduled timer.
pub fn wait() {
	mut b := current()
	b.wait()
}

// new_timer creates a virtual timer in the current bubble.
pub fn new_timer(d time.Duration) &Timer {
	mut b := current()
	return b.new_timer(d)
}

// after returns a channel that receives the current bubble's virtual time
// after d.
pub fn after(d time.Duration) chan time.Time {
	mut b := current()
	return b.after(d)
}
