import time
import sync

struct St {
	a int
}

fn getint() int {
	return 8
}

fn f1(ch1 chan int, ch2 chan St, ch3 chan int, ch4 chan int, ch5 chan int, mut sem sync.Semaphore) {
	defer { sem.post() }
	mut a := 5
	// Windows timers can fire up to one 15.6 ms tick early.
	timeout := $if windows { 50 * time.millisecond } $else { 15 * time.millisecond }
	tolerance := $if windows { 20 * time.millisecond } $else { 3 * time.millisecond }
	stopwatch := time.new_stopwatch()
	select {
		a = <-ch3 {
			a = 0
		}
		b := <-ch2 {
			a = b.a
		}
		ch3 <- 5 {
			a = 1
		}
		ch2 <- St{
			a: 37
		} {
			a = 2
		}
		ch4 <- (6 + 7 * 9) {
			a = 8
		}
		ch5 <- getint() {
			a = 9
		}
		timeout {
			a = 3
		}
	}
	elapsed := stopwatch.elapsed()
	assert a == 3
	assert elapsed >= timeout - tolerance, 'select returned after ${elapsed}, expected ${timeout}'
}

fn f2(ch1 chan St, ch2 chan int, mut sem sync.Semaphore) {
	defer { sem.post() }
	mut r := 23
	for i in 0 .. 2 {
		select {
			b := <-ch1 {
				r = b.a
			}
			ch2 <- r {
				r = 17
			}
		}
		if i == 0 {
			assert r == 17
		} else {
			assert r == 13
		}
	}
}

fn test_select_blocks() {
	ch1 := chan int{cap: 1}
	ch2 := chan St{}
	ch3 := chan int{}
	ch4 := chan int{}
	ch5 := chan int{}
	mut sem := sync.new_semaphore()
	mut r := false
	t := select {
		b := <-ch1 {
			println(b)
		}
		else {
			// no channel ready
			r = true
		}
	}
	assert r == true
	assert t == true
	spawn f2(ch2, ch3, mut sem)
	n := <-ch3
	ch2 <- St{
		a: 13
	}
	sem.wait()
	assert n == 23
	spawn f1(ch1, ch2, ch3, ch4, ch5, mut sem)
	sem.wait()

	ch1.close()
	ch2.close()
	mut h := 7
	mut is_open := true
	if select {
		_ := <-ch2 {
			h = 0
		}
		ch1 <- h {
			h = 1
		}
		else {
			h = 2
		}
	} {
		panic('channel is still open')
	} else {
		is_open = false
	}
	// no branch should have run
	assert h == 7
	// since all channels are closed `select` should return `false`
	assert is_open == false
}

fn test_select_closed_receive_beats_timeout() {
	ch := chan bool{}
	ch.close()
	mut got := true
	mut timed_out := false
	select {
		got = <-ch {
			assert got == false
		}
		10 * time.millisecond {
			timed_out = true
		}
	}
	assert got == false
	assert timed_out == false
}

fn test_select_else_skips_closed_buffered_receive() {
	ch := chan int{cap: 1}
	ch <- 1
	ch.close()
	mut received := []int{}
	mut did_else := false
	select {
		value := <-ch {
			received << value
		}
		else {
			did_else = true
		}
	}
	assert did_else
	assert received == []
	assert ch.len == 1
	remaining := <-ch
	assert remaining == 1
}

fn test_select_expr_false_on_closed_buffered_receive() {
	ch := chan int{cap: 1}
	ch <- 1
	ch.close()
	mut ran_branch := false
	mut ran_else := false
	if select {
		_ := <-ch {
			ran_branch = true
		}
		else {
			ran_else = true
		}
	} {
		assert false
	}
	assert ran_branch == false
	assert ran_else == false
	assert ch.len == 1
	remaining := <-ch
	assert remaining == 1
}

// `select` used as an expression is a `bool`: it prints and interpolates as one
fn test_select_expression_is_a_bool() {
	q := chan int{cap: 1}
	q <- 7
	open := select {
		v := <-q {
			assert v == 7
		}
		100 * time.millisecond {
		}
	}
	assert open
	assert '${open}' == 'true'
	q.close()
	closed_ok := select {
		_ := <-q {
		}
		20 * time.millisecond {
		}
	}
	assert !closed_ok
	assert closed_ok.str() == 'false'
	assert '${closed_ok}' == 'false'
}

const num_iterations = 10000

// A result keeps the error a channel was closed with; an option only reports none.
fn get_val_from_chan(ch chan i64) !i64 {
	r := <-ch!
	return r
}

fn get_opt_val_from_chan(ch chan i64) ?i64 {
	r := <-ch?
	return r
}

// this function gets an array of channels for `i64`
fn do_rec_calc_send(chs []chan i64, mut sem sync.Semaphore) {
	mut msg := ''
	for {
		mut s := get_val_from_chan(chs[0]) or {
			msg = err.msg()
			break
		}
		s++
		chs[1] <- s
	}
	assert msg == 'channel closed'
	sem.post()
}

fn test_channel_array_mut() {
	mut chs := [chan i64{}, chan i64{cap: 10}]
	mut sem := sync.new_semaphore()
	spawn do_rec_calc_send(chs, mut sem)
	mut t := i64(100)
	for _ in 0 .. num_iterations {
		chs[0] <- t
		t = <-chs[1]
	}
	chs[0].close()
	sem.wait()
	assert t == 100 + num_iterations
}

fn test_channel_close_with_error_propagates_after_buffer_drain() {
	ch := chan i64{cap: 1}
	ch <- i64(7)
	ch.close(error('async failure'))
	buffered := <-ch
	assert buffered == i64(7)
	_ := get_val_from_chan(ch) or {
		assert err.msg() == 'async failure'
		return
	}
	assert false
}

fn test_channel_close_propagates_none_through_an_option() {
	ch := chan i64{cap: 1}
	ch <- i64(7)
	ch.close(error('async failure'))
	assert get_opt_val_from_chan(ch) or { -1 } == i64(7)
	assert get_opt_val_from_chan(ch) or { -1 } == i64(-1)
}

fn do_rec(ch chan int, resch chan i64) {
	mut sum := i64(0)
	for _ in 0 .. 2000 {
		sum += <-ch
	}
	resch <- sum
}

fn do_send(ch chan int) {
	for i in 0 .. 2000 {
		ch <- i
	}
}

fn test_channel_multi_unbuffered() {
	ch := chan int{}
	resch := chan i64{}
	spawn do_rec(ch, resch)
	spawn do_rec(ch, resch)
	spawn do_rec(ch, resch)
	spawn do_rec(ch, resch)
	spawn do_send(ch)
	spawn do_send(ch)
	spawn do_send(ch)
	spawn do_send(ch)
	mut sum := i64(0)
	for _ in 0 .. 4 {
		sum += <-resch
	}
	assert sum == i64(4) * 2000 * (2000 - 1) / 2
}

fn test_channel_multi_buffered() {
	ch := chan int{cap: 100}
	resch := chan i64{}
	spawn do_rec(ch, resch)
	spawn do_rec(ch, resch)
	spawn do_rec(ch, resch)
	spawn do_rec(ch, resch)
	spawn do_send(ch)
	spawn do_send(ch)
	spawn do_send(ch)
	spawn do_send(ch)
	mut sum := i64(0)
	for _ in 0 .. 4 {
		sum += <-resch
	}
	assert sum == i64(4) * 2000 * (2000 - 1) / 2
}

fn do_rec_i64(ch chan i64, sumch chan i64) {
	mut sum := i64(0)
	for _ in 0 .. 30000 {
		sum += <-ch
	}
	sumch <- sum
}

fn do_send_int(ch chan int) {
	for i in 0 .. 30000 {
		ch <- i
	}
}

fn test_select() {
	chi := chan int{cap: 10}
	recch := chan i64{cap: 10}
	chsum := chan i64{}
	spawn do_rec_i64(recch, chsum)
	spawn do_send_int(chi)
	mut sum := i64(0)
	mut sl := i64(0)
	for _ in 0 .. 60000 + recch.cap {
		select {
			ri := <-chi {
				sum += ri
			}
			recch <- sl {
				sl++
			}
		}
	}
	// Use Gauß' formula
	expected_sum := i64(30000) * (30000 - 1) / 2
	assert sum == expected_sum

	mut sumrec := <-chsum
	// Empty receive buffer
	for _ in 0 .. recch.cap {
		sumrec += <-recch
	}
	assert sumrec == i64(30000 + recch.cap) * (30000 + recch.cap - 1) / 2
}
