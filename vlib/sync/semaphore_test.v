module sync

fn test_semaphore_init_post_and_try_wait() {
	mut sem := new_semaphore_init(2)
	assert sem.try_wait()
	assert sem.try_wait()
	assert !sem.try_wait(), 'an exhausted semaphore must not be acquirable'
	sem.post()
	assert sem.try_wait(), 'post must make one token available'
	assert !sem.try_wait()
	sem.destroy()
}

// A wait with no post must expire and report false instead of blocking.
fn test_semaphore_timed_wait_reports_timeout() {
	mut sem := new_semaphore()
	assert !sem.timed_wait(1_000_000), 'timed_wait must report the timeout'
	sem.destroy()
}

fn test_semaphore_timed_wait_acquires_a_post() {
	mut sem := new_semaphore()
	started := chan bool{cap: 1}
	worker := spawn fn (mut sem Semaphore, started chan bool) {
		started <- true
		sem.post()
	}(mut sem, started)
	_ := <-started
	// The post may still be in flight, so timed_wait waits for it.
	assert sem.timed_wait(5_000_000_000), 'timed_wait must acquire a posted token'
	worker.wait()
	sem.destroy()
}

fn test_semaphore_wait_blocks_until_post() {
	mut sem := new_semaphore()
	done := chan bool{cap: 1}
	worker := spawn fn (mut sem Semaphore, done chan bool) {
		sem.wait()
		done <- true
	}(mut sem, done)
	// The only token is posted below, so wait cannot return before that.
	select {
		_ := <-done {
			assert false, 'wait returned without a post'
		}
		20_000_000 {
		}
	}
	sem.post()
	select {
		_ := <-done {
		}
		5_000_000_000 {
			assert false, 'post did not wake wait'
		}
	}
	worker.wait()
	sem.destroy()
}
