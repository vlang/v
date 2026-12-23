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
