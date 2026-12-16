import sync
import time

struct ReceiverResult {
	sum    i64
	closed bool
}

fn do_rec(ch chan int, resch chan ReceiverResult) {
	mut sum := i64(0)
	for {
		a := <-ch or { break }
		sum += a
	}
	resch <- ReceiverResult{ sum: sum, closed: ch.closed }
}

fn do_send(ch chan int) {
	for i in 0 .. 8000 {
		ch <- i
	}
	assert ch.closed == false
	ch.close()
	assert ch.closed == true
}

fn check_channel_close(ch chan int, receivers int, resch chan ReceiverResult) {
	for _ in 0 .. receivers {
		spawn do_rec(ch, resch)
	}
	// Run all assertions on the test thread, including each receiver's observed state.
	do_send(ch)
	mut sum := i64(0)
	for _ in 0 .. receivers {
		result := <-resch
		assert result.closed
		sum += result.sum
	}
	assert sum == i64(8000) * (8000 - 1) / 2
}

fn test_channel_close_buffered_multi() {
	check_channel_close(chan int{cap: 10}, 4, chan ReceiverResult{})
}

fn test_channel_close_unbuffered_multi() {
	check_channel_close(chan int{}, 4, chan ReceiverResult{})
}

fn test_channel_close_buffered() {
	check_channel_close(chan int{cap: 100}, 1, chan ReceiverResult{})
}

fn test_channel_close_unbuffered() {
	check_channel_close(chan int{}, 1, chan ReceiverResult{cap: 100})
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

const queue_len = 1000
const queue_fill = 763

fn send_until_queue_filled(ch chan int, mut fin sync.Semaphore) {
	for i in 0 .. queue_fill {
		ch <- i
	}
	fin.post()
}

fn test_channel_len_cap() {
	ch := chan int{cap: queue_len}
	mut sem := sync.new_semaphore()
	spawn send_until_queue_filled(ch, mut sem)
	sem.wait()
	assert ch.cap == queue_len
	assert ch.len == queue_fill
}

struct Abc {
	ch chan int
}

fn f(st Abc) {
	st.ch <- 47
}

fn test_chan_init() {
	st := Abc{}
	spawn f(st)
	i := <-st.ch
	assert i == 47
}

struct User {
}

fn test_empty_struct_chan_init() {
	user_ch := chan User{cap: 10}
	println(user_ch)
	assert true
}

const num_iterations = 10000

struct St {
mut:
	dummy  i64
	dummy2 u32
	dummy3 i64
	n      int
	dummy4 int
}

// this function gets an array of channels for `St` references
fn do_rec_calc_send(chs []chan mut St) {
	for {
		mut s := <-chs[0] or { break }
		s.n++
		chs[1] <- s
	}
}

fn test_channel_array_mut() {
	mut chs := [chan mut St{cap: 1}, chan mut St{}]
	spawn do_rec_calc_send(chs)
	mut t := &St{
		n: 100
	}
	for _ in 0 .. num_iterations {
		chs[0] <- t
		t = <-chs[1]
	}
	chs[0].close()
	assert t.n == 100 + num_iterations
}

// Channel Benchmark
//
// `nobj` integers are sent thru a channel with queue length`buflen`
// using `nsend` sender threads and `nrec` receiver threads.
//
// The receive threads add all received numbers and send them to the
// main thread where the total sum is compare to the expected value.
const nsend = 2
const nrec = 2
const buflen = 100
const nobj = 10000
const objs_per_thread = 5000

fn polling_receiver(ch chan int, resch chan i64, n int) {
	mut sum := i64(0)
	for _ in 0 .. n {
		mut r := 0
		for ch.try_pop(mut r) != .success {
		}
		sum += r
	}
	resch <- sum
}

fn polling_sender(ch chan int, start int, end int) {
	for i in start .. end {
		for ch.try_push(i) != .success {
		}
	}
}

fn test_channel_polling() {
	ch := chan int{cap: buflen}
	resch := chan i64{}
	for _ in 0 .. nrec {
		spawn polling_receiver(ch, resch, objs_per_thread)
	}
	mut n := nobj
	for _ in 0 .. nsend {
		end := n
		n -= objs_per_thread
		spawn polling_sender(ch, n, end)
	}
	mut sum := i64(0)
	for _ in 0 .. nrec {
		sum += <-resch
	}
	// use sum formula by Gauß to calculate the expected result
	expected_sum := i64(nobj) * (nobj - 1) / 2
	assert sum == expected_sum
}

fn do_rec_i64(ch chan i64, sumch chan i64) {
	mut sum := i64(0)
	for _ in 0 .. 10000 {
		sum += <-ch
	}
	sumch <- sum
}

fn do_send_int(ch chan int) {
	for i in 0 .. 10000 {
		ch <- i
	}
}

fn do_send_int2(ch chan int) {
	for i in 10000 .. 20000 {
		ch <- i
	}
}

fn do_send_int3(ch chan int) {
	for i in 20000 .. 30000 {
		ch <- i
	}
}

fn test_select() {
	chi := chan int{cap: 10}
	recch := chan i64{cap: 10}
	chsum := chan i64{}
	spawn do_rec_i64(recch, chsum)
	spawn do_rec_i64(recch, chsum)
	spawn do_rec_i64(recch, chsum)
	spawn do_send_int(chi)
	spawn do_send_int2(chi)
	spawn do_send_int3(chi)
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
	sumrec += <-chsum
	sumrec += <-chsum
	// Empty receive buffer
	for _ in 0 .. recch.cap {
		sumrec += <-recch
	}
	assert sumrec == i64(30000 + recch.cap) * (30000 + recch.cap - 1) / 2
}
