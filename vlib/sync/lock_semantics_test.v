module sync

import sync.stdatomic

fn test_mutex_serializes_counter_increments() {
	mut mx := new_mutex()
	mut counter := 0
	threads := 8
	iterations := 10_000
	mut wg := new_waitgroup()
	wg.add(threads)
	for _ in 0 .. threads {
		spawn fn (mut mx Mutex, counter_ref &int, iterations int, mut wg WaitGroup) {
			for _ in 0 .. iterations {
				mx.lock()
				unsafe {
					// The lock protects the shared counter.
					*counter_ref = *counter_ref + 1
				}
				mx.unlock()
			}
			wg.done()
		}(mut mx, &counter, iterations, mut wg)
	}
	wg.wait()
	mx.destroy()
	assert counter == threads * iterations, 'locked increments must not be lost'
}

fn test_rwmutex_allows_concurrent_readers() {
	mut rw := new_rwmutex()
	readers := 4
	inside := chan bool{cap: readers}
	release := chan bool{cap: readers}
	mut threads := []thread{cap: readers}
	for _ in 0 .. readers {
		threads << spawn fn (mut rw RwMutex, inside chan bool, release chan bool) {
			rw.rlock()
			inside <- true
			_ := <-release
			rw.runlock()
		}(mut rw, inside, release)
	}
	for _ in 0 .. readers {
		_ := <-inside
	}
	for _ in 0 .. readers {
		release <- true
	}
	threads.wait()
	rw.destroy()
}

fn test_waitgroup_zero_value_init() {
	mut wg := WaitGroup{}
	wg.init()
	wg.add(2)
	wg.done()
	wg.done()
	wg.wait()
	assert true, 'an initialized zero value waitgroup must return after its tasks'
}

fn test_once_zero_value_runs_once() {
	mut once := Once{}
	mut calls := stdatomic.new_atomic(0)
	once.do(fn [mut calls] () {
		calls.add(1)
	})
	once.do(fn [mut calls] () {
		calls.add(1)
	})
	assert calls.load() == 1
}

fn test_many_times_zero_value_defaults_to_once() {
	mut many := ManyTimes{}
	mut calls := stdatomic.new_atomic(0)
	many.do(fn [mut calls] () {
		calls.add(1)
	})
	many.do(fn [mut calls] () {
		calls.add(1)
	})
	assert calls.load() == 1
}

fn test_many_times_runs_up_to_times() {
	mut many := new_many_times(2)
	mut calls := stdatomic.new_atomic(0)
	for _ in 0 .. 5 {
		many.do(fn [mut calls] () {
			calls.add(1)
		})
	}
	assert calls.load() == 2, 'do must stop running after times calls'
}
