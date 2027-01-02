module sync

fn test_channel_try_push_respects_capacity() {
	mut ch := new_channel[int](2)
	items := [1, 2, 3]!
	assert ch.try_push(&items[0]) == .success
	assert ch.try_push(&items[1]) == .success
	assert ch.try_push(&items[2]) == .not_ready, 'a full channel must not accept more'
	assert ch.len() == 2
	mut got := 0
	assert ch.try_pop(&got) == .success
	assert got == 1
	assert ch.try_push(&items[2]) == .success
	ch.close()
}

fn test_channel_try_operations_on_closed_channel() {
	mut ch := new_channel[int](1)
	mut value := 42
	ch.push(&value)
	ch.close()
	assert ch.closed()
	assert ch.len() == 1, 'closing must keep buffered values'
	mut got := 0
	assert ch.try_pop(&got) == .success, 'buffered values must drain after close'
	assert got == 42
	assert ch.try_pop(&got) == .closed
	assert ch.try_push(&value) == .closed, 'push on a closed channel must report closed'
}

fn test_channel_len_tracks_buffered_items() {
	mut ch := new_channel[int](4)
	assert ch.len() == 0
	for i in 0 .. 4 {
		ch.try_push(&i)
	}
	assert ch.len() == 4
	mut value := 0
	ch.try_pop(&value)
	assert ch.len() == 3
	ch.close()
	assert ch.len() == 3, 'closing must not drop buffered items'
	for _ in 0 .. 3 {
		ch.try_pop(&value)
	}
	assert ch.len() == 0
}

fn test_channel_close_is_idempotent() {
	mut ch := new_channel[int](0)
	ch.close()
	ch.close()
	ch.close()
	assert ch.closed()
}

fn test_channel_concurrent_close_is_idempotent() {
	mut ch := new_channel[int](0)
	start := chan bool{cap: 2}
	done := chan bool{cap: 2}
	for _ in 0 .. 2 {
		spawn fn (mut ch Channel, start chan bool, done chan bool) {
			_ := <-start
			ch.close()
			done <- true
		}(mut ch, start, done)
	}
	start <- true
	start <- true
	for _ in 0 .. 2 {
		select {
			_ := <-done {
			}
			5_000_000_000 {
				assert false, 'concurrent close did not return'
			}
		}
	}
	assert ch.closed()
}
