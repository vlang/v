import sync
import time

struct Counter {
pub mut:
	i int
}

fn write_10000(mut co Counter, mut mx sync.Mutex) {
	mx.lock()
	co.i = 10000
	mx.unlock()
}

fn test_mutex() {
	mut co := &Counter{10086}
	mut mx := sync.new_mutex()
	mx.lock()
	co.i = 888
	th := spawn write_10000(mut co, mut mx)
	mx.unlock() // after mx unlock, thread write_10000 can continue
	th.wait()
	mx.destroy()
	assert co.i == 10000
}

fn test_try_lock_mutex() {
	// In Windows, try_lock only avalible after Windows 7
	$if windows {
		$if !windows_7 ? {
			return
		}
	}
	mut mx := sync.new_mutex()
	mx.lock()
	try_fail := mx.try_lock()
	assert try_fail == false
	mx.unlock()
	try_success := mx.try_lock()
	assert try_success == true
	mx.unlock() // you must unlock it, after try_lock success
	mx.destroy()
}

fn test_spinlock() {
	mut counter := 0
	mut s := sync.new_spin_lock()
	defer {
		s.destroy()
	}
	num_threads := 10
	iterations := 10
	mut wg := sync.new_waitgroup()
	wg.add(num_threads)
	attempts := chan bool{cap: num_threads}

	s.lock()
	for _ in 0 .. num_threads {
		spawn fn (mut wg sync.WaitGroup, s &sync.SpinLock, counter_ref &int, iterations int, attempts chan bool) {
			acquired := s.try_lock()
			if acquired {
				s.unlock()
			}
			attempts <- acquired
			for _ in 0 .. iterations {
				s.lock()
				unsafe {
					// The lock protects the shared counter.
					(*counter_ref) = *counter_ref + 1
				}
				s.unlock()
			}
			wg.done()
		}(mut wg, s, &counter, iterations, attempts)
	}
	mut all_blocked := true
	for _ in 0 .. num_threads {
		acquired := <-attempts
		all_blocked = all_blocked && !acquired
	}
	s.unlock()
	wg.wait()
	assert all_blocked
	assert counter == num_threads * iterations

	s.lock()
	acquired_while_locked := s.try_lock()
	s.unlock()
	assert !acquired_while_locked
	acquired := s.try_lock()
	assert acquired
	acquired_again := s.try_lock()
	s.unlock()
	assert !acquired_again
}

fn write_10000_rw(mut co Counter, mut mx sync.RwMutex) {
	mx.lock()
	co.i = 10000
	mx.unlock()
}

fn test_rwmutex() {
	mut co := &Counter{10086}
	mut mx := sync.new_rwmutex()
	mx.lock()
	co.i = 888
	th1 := spawn write_10000_rw(mut co, mut mx)
	mx.unlock() // after mx unlock, thread write_10000_rw can continue
	th1.wait()
	assert co.i == 10000

	mx.rlock()
	th2 := spawn write_10000_rw(mut co, mut mx) // write_10000_rw will be blocked
	co.i = 999 // for demo purpose, don't modify data in rlock!
	time.sleep(1 * time.millisecond)
	assert co.i == 999
	mx.runlock() // after rlock released, write_10000_rw can continue
	th2.wait()
	assert co.i == 10000
	mx.destroy()
}

fn test_try_lock_rwmutex() {
	// In Windows, try_lock only avalible after Windows 7
	$if windows {
		$if !windows_7 ? {
			return
		}
	}
	mut mx := sync.new_rwmutex()

	// try_rlock will always fail when mx locked
	mx.lock()
	try_fail_reading1 := mx.try_rlock()
	try_fail_writing1 := mx.try_wlock()
	assert try_fail_reading1 == false
	assert try_fail_writing1 == false

	mx.unlock()

	// try_rlock will always succeed when mx unlocked,
	// multiple try_rlock can apply to the same mx
	try_success_reading2 := mx.try_rlock()
	try_success_reading3 := mx.try_rlock()
	assert try_success_reading2 == true
	assert try_success_reading3 == true

	// if mx is rlocked, then the try_wlock will fail
	try_fail_writing2 := mx.try_wlock()
	assert try_fail_writing2 == false

	mx.runlock()
	mx.runlock() // you must release rlock multiple times, as it was rlocked multiple times

	// after mx release all rlock, try_wlock will succeed
	try_success_writing3 := mx.try_wlock()
	assert try_success_writing3 == true

	mx.unlock() // you must unlock it, after try_wlock success
	mx.destroy()
}

struct ZeroRwHolder {
mut:
	rw sync.RwMutex
}

fn test_try_lock_zero_value_rwmutex() {
	$if windows {
		$if !windows_7 ? {
			return
		}
	}
	// try_rlock/try_wlock must work on a zero-value RwMutex like lock/rlock
	// do: all four go through lazy_init(), which also installs the
	// writer-preference kind instead of the libc default.
	// See https://github.com/vlang/v/issues/30146
	mut h := &ZeroRwHolder{}
	assert h.rw.try_wlock() == true
	h.rw.unlock()
	assert h.rw.try_rlock() == true
	h.rw.runlock()
	h.rw.destroy()
}

fn try_zero_rw_read(mut holder ZeroRwHolder, ready chan bool, start chan bool) bool {
	ready <- true
	_ := <-start
	locked := holder.rw.try_rlock()
	if locked {
		holder.rw.runlock()
	}
	return locked
}

fn test_concurrent_try_read_lock_on_zero_value() {
	$if windows {
		return
	}
	for _ in 0 .. 20 {
		mut holder := &ZeroRwHolder{}
		ready := chan bool{cap: 8}
		start := chan bool{cap: 8}
		mut readers := []thread bool{cap: 8}
		for _ in 0 .. 8 {
			readers << spawn try_zero_rw_read(mut holder, ready, start)
		}
		for _ in 0 .. 8 { _ := <-ready }
		for _ in 0 .. 8 { start <- true }
		for reader in readers {
			saw_consistent_value := reader.wait()
			assert saw_consistent_value
		}
		holder.rw.destroy()
	}
}

fn test_shared_modification() {
	shared foo := &[2, 0, 5]
	lock foo {
		unsafe {
			foo[1] = 3
			foo[0] *= 7
			foo[1]--
			foo[2] -= 2
		}
	}
	rlock foo {
		unsafe {
			assert foo[0] == 14
			assert foo[1] == 2
			assert foo[2] == 3
		}
	}
}

@[direct_array_access]
fn test_shared_direct_modification() {
	shared foo := &[2, 0, 5]
	lock foo {
		unsafe {
			foo[1] = 3
			foo[0] *= 7
			foo[1]--
			foo[2] -= 2
		}
	}
	rlock foo {
		unsafe {
			assert foo[0] == 14
			assert foo[1] == 2
			assert foo[2] == 3
		}
	}
}
