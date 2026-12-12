const push_count = 1000

const push_buffer_capacity = 100

fn receive_ints_and_close(ch chan int) {
	for _ in 0 .. push_count {
		_ := <-ch
	}
	ch.close()
}

fn test_push_or_unbuffered() {
	ch := chan int{}
	spawn receive_ints_and_close(ch)
	mut j := 0
	for {
		ch <- j or { break }

		j++
	}
	assert j == push_count
}

fn test_push_or_buffered() {
	ch := chan int{cap: push_buffer_capacity}
	spawn receive_ints_and_close(ch)
	mut j := 0
	for {
		ch <- j or { break }

		j++
	}
	// we don't know how many elements are in the buffer when the channel
	// is closed, so check j against an interval
	assert j >= push_count
	assert j <= push_count + push_buffer_capacity
}

fn send_until_closed(ch chan int, res chan int) {
	mut j := 0
	for {
		ch <- j or { break }

		j++
	}
	println('done ${j}')
	res <- j
}

fn test_many_senders() {
	ch := chan int{}
	res := chan int{}
	spawn send_until_closed(ch, res)
	spawn send_until_closed(ch, res)
	spawn send_until_closed(ch, res)
	for _ in 0 .. 3 * push_count {
		_ := <-ch
	}
	ch.close()
	mut sum := <-res
	sum += <-res
	sum += <-res
	assert sum == 3 * push_count
}

fn receive_floats_and_close(ch chan f64) {
	mut s := 0.0
	for _ in 0 .. push_count {
		s += <-ch
	}
	assert s == f64(push_count * (push_count + 1) / 2)
	ch.close()
}

fn send_next_float(ch chan f64, val f64) ?f64 {
	ch <- val?
	return val + 1.0
}

fn test_push_propargate() {
	ch := chan f64{}
	spawn receive_floats_and_close(ch)
	mut s := 1.0
	for {
		s = send_next_float(ch, s) or { break }
	}
	assert s == f64(push_count + 1)
}
