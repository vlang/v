fn test_receive_closed_channel_error() {
	ch := chan int{}
	ch.close()
	value := <-ch or {
		assert err !is none
		assert err.msg() == 'channel closed'
		-1
	}
	assert value == -1
}

fn test_receive_channel_custom_error() {
	ch := chan int{}
	ch.close(error('worker stopped'))
	value := <-ch or {
		assert err.msg() == 'worker stopped'
		-1
	}
	assert value == -1
}

fn test_channel_receive_guard_close_error() {
	ch := chan int{}
	ch.close()
	if value := <-ch {
		assert false, 'unexpected value ${value}'
	} else {
		assert err.msg() == 'channel closed'
	}
}

fn test_channel_receive_guard_custom_error_after_buffer_drains() {
	ch := chan int{cap: 1}
	ch <- 42
	ch.close(error('worker stopped'))
	if value := <-ch {
		assert value == 42
	} else {
		assert false, err.msg()
	}
	message := if _ := <-ch { 'unexpected value' } else { err.msg() }
	assert message == 'worker stopped'
}
