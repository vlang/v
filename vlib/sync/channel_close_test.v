import time

fn do_rec(ch chan int, resch chan i64) {
	mut sum := i64(0)
	for {
		a := <-ch or { break }
		sum += a
	}
	assert ch.closed == true
	resch <- sum
}

fn do_send(ch chan int) {
	for i in 0 .. 8000 {
		ch <- i
	}
	assert ch.closed == false
	ch.close()
	assert ch.closed == true
}

fn test_channel_close_buffered_multi() {
	ch := chan int{cap: 10}
	resch := chan i64{}
	spawn do_rec(ch, resch)
	spawn do_rec(ch, resch)
	spawn do_rec(ch, resch)
	spawn do_rec(ch, resch)
	spawn do_send(ch)
	mut sum := i64(0)
	for _ in 0 .. 4 {
		sum += <-resch
	}
	assert sum == i64(8000) * (8000 - 1) / 2
}

fn test_channel_close_unbuffered_multi() {
	ch := chan int{}
	resch := chan i64{}
	spawn do_rec(ch, resch)
	spawn do_rec(ch, resch)
	spawn do_rec(ch, resch)
	spawn do_rec(ch, resch)
	spawn do_send(ch)
	mut sum := i64(0)
	for _ in 0 .. 4 {
		sum += <-resch
	}
	assert sum == i64(8000) * (8000 - 1) / 2
}

fn test_channel_close_buffered() {
	ch := chan int{cap: 100}
	resch := chan i64{}
	spawn do_rec(ch, resch)
	spawn do_send(ch)
	mut sum := i64(0)
	sum += <-resch
	assert sum == i64(8000) * (8000 - 1) / 2
}

fn test_channel_close_unbuffered() {
	ch := chan int{}
	resch := chan i64{cap: 100}
	spawn do_rec(ch, resch)
	spawn do_send(ch)
	mut sum := i64(0)
	sum += <-resch
	assert sum == i64(8000) * (8000 - 1) / 2
}

fn wait_for_sender(ready chan bool) {
	select {
		_ := <-ready {
		}
		5 * time.second {
			assert false, 'sender did not start'
		}
	}
	// Give the sender a chance to block after signalling readiness.
	time.sleep(time.millisecond)
}

fn test_channel_send_close_buffered() {
	ch := chan int{cap: 1}
	ready := chan bool{cap: 1}
	t := spawn fn (ch chan int, ready chan bool) {
		ch <- 31
		mut x := 45
		ready <- true
		ch <- 17 or { x = -133 }

		assert x == -133
	}(ch, ready)
	wait_for_sender(ready)
	ch.close()
	first := <-ch
	assert first == 31
	r := <-ch or { 23 }
	assert r == 23
	t.wait()
}

fn test_channel_send_close_unbuffered() {
	ch := chan int{}
	ready := chan bool{cap: 1}
	t := spawn fn (ch chan int, ready chan bool) {
		mut x := 31
		ready <- true
		ch <- 177 or { x = -71 }

		assert x == -71
	}(ch, ready)
	wait_for_sender(ready)
	ch.close()
	r := <-ch or { 238 }
	assert r == 238
	t.wait()
}
