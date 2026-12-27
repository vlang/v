module goroutines

// try_chan_send and try_chan_recv never park; they share chan_send/chan_recv
// with block = false.

fn test_try_chan_send_recv_buffered() {
	c := chan_make(int(sizeof(int)), 1)
	mut first := 7
	mut second := 9
	assert try_chan_send(c, voidptr(&first))
	// The buffer is full, so a non-blocking send must not park.
	assert !try_chan_send(c, voidptr(&second))
	assert chan_len(c) == 1

	mut got := 0
	mut received, mut ok := try_chan_recv(c, voidptr(&got))
	assert received && ok
	assert got == 7
	assert chan_len(c) == 0

	// The channel is empty, so a non-blocking receive must not park.
	received, ok = try_chan_recv(c, voidptr(&got))
	assert !received && !ok
	assert try_chan_send(c, voidptr(&second))
	chan_close(c)

	// Buffered values remain available after close.
	received, ok = try_chan_recv(c, voidptr(&got))
	assert received && ok
	assert got == 9
}

fn test_try_chan_unbuffered_and_closed() {
	c := chan_make(int(sizeof(int)), 0)
	mut val := 3
	assert !try_chan_send(c, voidptr(&val))
	mut got := 0
	mut received, mut ok := try_chan_recv(c, voidptr(&got))
	assert !received && !ok
	chan_close(c)
	received, ok = try_chan_recv(c, voidptr(&got))
	assert received && !ok
}

fn test_try_chan_nil() {
	assert !try_chan_send(unsafe { nil }, voidptr(0))
	received, ok := try_chan_recv(unsafe { nil }, voidptr(0))
	assert !received && !ok
}
