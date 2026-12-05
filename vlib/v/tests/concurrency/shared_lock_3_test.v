import time

struct St {
mut:
	a int
}

const reads_per_write = 6
const read_threads = 10
const writes = 5

struct ReadGate {
	start     chan bool
	waiting   chan bool
	entered   chan bool
	release   chan bool
	last_read chan bool
}

fn wait_for_signal(signal chan bool, message string) {
	select {
		_ := <-signal {
		}
		5 * time.second {
			panic(message)
		}
	}
}

fn read_as_argument(shared x St, shared z St, gate ReadGate) {
	for _ in 0 .. writes {
		wait_for_signal(gate.start, 'writer did not start the read phase')
		gate.waiting <- true
		rlock x {
			gate.entered <- true
			wait_for_signal(gate.release, 'reader was not released')
			assert x.a == 7 || x.a == 5
		}
		for read in 1 .. reads_per_write {
			rlock x {
				value := x.a
				assert value == 7 || value == 5
				if read == reads_per_write - 1 {
					gate.last_read <- true
					assert x.a == value
				}
			}
		}
	}
	lock z {
		z.a--
	}
}

fn (shared x St) read_as_receiver(shared z St, gate ReadGate) {
	for _ in 0 .. writes {
		wait_for_signal(gate.start, 'writer did not start the read phase')
		gate.waiting <- true
		rlock x {
			gate.entered <- true
			wait_for_signal(gate.release, 'reader was not released')
			assert x.a == 7 || x.a == 5
		}
		for read in 1 .. reads_per_write {
			rlock x {
				value := x.a
				assert value == 7 || value == 5
				if read == reads_per_write - 1 {
					gate.last_read <- true
					assert x.a == value
				}
			}
		}
	}
	lock z {
		z.a--
	}
}

fn check_shared_read_lock(use_receiver bool) {
	shared x := &St{
		a: 5
	}
	shared z := &St{
		a: read_threads
	}
	gate := ReadGate{
		start:     chan bool{cap: read_threads}
		waiting:   chan bool{cap: read_threads}
		entered:   chan bool{cap: read_threads}
		release:   chan bool{cap: read_threads}
		last_read: chan bool{cap: read_threads}
	}
	mut readers := []thread{cap: read_threads}
	for _ in 0 .. read_threads {
		if use_receiver {
			readers << spawn x.read_as_receiver(shared z, gate)
		} else {
			readers << spawn read_as_argument(shared x, shared z, gate)
		}
	}
	for i in 0 .. writes {
		lock x {
			x.a = 17
			for _ in 0 .. read_threads {
				gate.start <- true
			}
			for _ in 0 .. read_threads {
				wait_for_signal(gate.waiting, 'reader did not attempt a read lock')
			}
			// Give the waiting readers a chance to acquire a lock while x is write-locked.
			select {
				_ := <-gate.entered {
					panic('reader acquired a lock during a write')
				}
				2 * time.millisecond {
				}
			}
			x.a = if (i & 1) == 0 { 7 } else { 5 }
		}
		// All readers must hold their read locks together before any can proceed.
		for _ in 0 .. read_threads {
			wait_for_signal(gate.entered, 'readers could not hold read locks concurrently')
		}
		for _ in 0 .. read_threads {
			gate.release <- true
		}
		// Readers signal while they still hold their last read lock for this round.
		for _ in 0 .. read_threads {
			wait_for_signal(gate.last_read, 'reader did not reach its last read lock')
		}
	}
	readers.wait()
	rlock z {
		assert z.a == 0
	}
}

fn test_shared_argument_read_lock() {
	check_shared_read_lock(false)
}

fn test_shared_receiver_read_lock() {
	check_shared_read_lock(true)
}
