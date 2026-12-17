fn do_rec_i64(ch chan i64) {
	mut sum := i64(0)
	for _ in 0 .. 300 {
		sum += <-ch
	}
	assert sum == 300 * (300 - 1) / 2
}

fn do_send_int(ch chan int) {
	for i in 0 .. 300 {
		ch <- i
	}
}

fn do_send_u8(ch chan u8) {
	for i in 0 .. 300 {
		ch <- u8(i)
	}
}

fn do_send_i64(ch chan i64) {
	for i in 0 .. 300 {
		ch <- i
	}
}

fn test_select() {
	chi := chan int{}
	chl := chan i64{cap: 1}
	chb := chan u8{cap: 10}
	recch := chan i64{cap: 0}
	receiver := spawn do_rec_i64(recch)
	spawn do_send_int(chi)
	spawn do_send_u8(chb)
	spawn do_send_i64(chl)
	mut sum := i64(0)
	mut rl := i64(0)
	mut sl := i64(0)
	for _ in 0 .. 1200 {
		select {
			ri := <-chi {
				sum += ri
			}
			recch <- sl {
				sl++
			}
			rl = <-chl {
				sum += rl
			}
			rb := <-chb {
				sum += rb
			}
		}
	}
	// Use Gauß' formula for the first 2 contributions
	// the 3rd contribution is `u8` and must be seen modulo 256
	expected_sum := 2 * (300 * (300 - 1) / 2) + 256 * (256 - 1) / 2 + 44 * (44 - 1) / 2
	assert sum == expected_sum
	receiver.wait()
}

const num_iterations = 10000

fn do_send(ch chan int) {
	for i in 0 .. num_iterations {
		ch <- i
	}
}

fn test_channel_buffered() {
	ch := chan int{cap: 1000}
	spawn do_send(ch)
	mut sum := i64(0)
	for _ in 0 .. num_iterations {
		sum += <-ch
	}
	assert sum == u64(num_iterations) * (num_iterations - 1) / 2
}

fn test_builtin_enum() {
	x := ChanState.closed
	assert x == .closed
	println(x)
}

fn test_channel_unbuffered() {
	ch := chan int{}
	spawn do_send(ch)
	mut sum := i64(0)
	for _ in 0 .. num_iterations {
		sum += <-ch
	}
	assert sum == u64(num_iterations) * (num_iterations - 1) / 2
}

fn test_channel_try_buffered() {
	ch := chan int{cap: 5}
	for z in 2 .. 13 {
		if ch.try_push(z) == .not_ready {
			assert z == 7
			break
		}
	}
	mut obj := int(0)
	for ch.try_pop(mut obj) == .success {
		println(obj)
	}
	assert obj == 6
	ch <- 17
	obj = <-ch
	assert obj == 17
}

fn test_channel_try_unbuffered() {
	ch := chan int{}
	for z in 5 .. 8 {
		if ch.try_push(z) == .not_ready {
			assert z == 5
			break
		}
		panic('push on non-ready channel not detected')
	}
	mut obj := -17
	for ch.try_pop(mut obj) == .success {
	}
	assert obj == -17
}
