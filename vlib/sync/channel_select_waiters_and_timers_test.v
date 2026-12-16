module sync

import time

// Leave enough headroom for heavily loaded CI runners to schedule both sides of
// the channel handoff before the timer expires.
const timer_test_timeout = 5 * time.second

fn test_timer_fires_once() {
	timer := new_timer(time.millisecond)
	select {
		fired_at := <-timer.c {
			assert fired_at.unix() > 0
		}
		timer_test_timeout {
			assert false, 'timer did not fire'
		}
	}
	assert !timer.stop()
}

fn test_timer_stop_prevents_firing() {
	timer := new_timer(timer_test_timeout)
	assert timer.stop()
	assert !timer.stop()
	// The second stop observes worker completion, so no later send is possible.
	assert timer.done.closed
	select {
		_ := <-timer.c {
			assert false, 'stopped timer fired'
		}
		else {
		}
	}
}

fn wait_select_once(ch &Channel, done chan string, label string) {
	mut channels := [ch]
	directions := [Direction.pop]
	mut value := 0
	mut objs := [voidptr(&value)]
	idx := channel_select(mut channels, directions, mut objs, infinite_timeout)
	match idx {
		0 {
			done <- '${label}:${value}'
		}
		-2 {
			done <- '${label}:closed'
		}
		else {
			done <- '${label}:idx=${idx}'
		}
	}
}

fn pop_subscriber_count(ch &Channel) int {
	ch.read_sub_mtx.lock()
	defer {
		ch.read_sub_mtx.unlock()
	}
	mut count := 0
	mut node := ch.read_subscriber
	for unsafe { node != 0 } {
		count++
		node = node.nxt
	}
	return count
}

fn wait_for_pop_subscribers(ch &Channel, want int) {
	for _ in 0 .. 200 {
		if pop_subscriber_count(ch) == want {
			return
		}
		sync_sleep_nanoseconds(5_000_000)
	}
	assert false, 'timed out waiting for ${want} read select subscriber(s)'
}

fn test_select_waiters_are_fifo() {
	mut ch := new_channel[int](0)
	done := chan string{cap: 2}
	spawn wait_select_once(ch, done, 'first')
	wait_for_pop_subscribers(ch, 1)
	spawn wait_select_once(ch, done, 'second')
	wait_for_pop_subscribers(ch, 2)
	// Let both goroutines settle into sem.wait() inside channel_select.
	// Subscriber registration happens before the first non-blocking try,
	// so there is a small window where the second goroutine is still in
	// its initial try_pop before blocking.
	sync_sleep_nanoseconds(50_000_000)
	value := 999
	ch.push(&value)
	assert <-done == 'first:999'
	ch.close()
	assert <-done == 'second:closed'
}

const select_handoff_pairs = 64
// Allow for heavily loaded CI runners; a missed handoff still reaches this finite timeout.
const select_handoff_timeout = i64(5_000_000_000)

fn select_send_after_start(ch &Channel, start chan bool, results chan bool, value int) {
	_ := <-start
	mut channels := [ch]
	directions := [Direction.push]
	mut sent := value
	mut objects := [voidptr(&sent)]
	idx := channel_select(mut channels, directions, mut objects, select_handoff_timeout)
	results <- (idx == 0)
}

fn select_receive_after_start(ch &Channel, start chan bool, results chan bool, expected int) {
	_ := <-start
	mut channels := [ch]
	directions := [Direction.pop]
	mut received := 0
	mut objects := [voidptr(&received)]
	idx := channel_select(mut channels, directions, mut objects, select_handoff_timeout)
	results <- (idx == 0 && received == expected)
}

fn test_opposing_unbuffered_selects_do_not_miss_waiting_transition() {
	start := chan bool{cap: select_handoff_pairs * 2}
	results := chan bool{cap: select_handoff_pairs * 2}
	for i in 0 .. select_handoff_pairs {
		ch := new_channel[int](0)
		spawn select_send_after_start(ch, start, results, i + 1)
		spawn select_receive_after_start(ch, start, results, i + 1)
	}
	for _ in 0 .. select_handoff_pairs * 2 {
		start <- true
	}
	for _ in 0 .. select_handoff_pairs * 2 {
		assert <-results
	}
}

struct ChanStruct {
	workers []chan bool
}

fn test_chan_mod_sync() {
	_ := chan bool{cap: 1}
	assert true
}
