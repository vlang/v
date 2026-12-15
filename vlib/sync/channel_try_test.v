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
