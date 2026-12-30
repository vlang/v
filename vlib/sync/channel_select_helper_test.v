module sync

fn test_channel_select_without_ready_channels_and_zero_timeout_returns_timeout() {
	mut ch := new_channel[int](1)
	mut channels := [ch]
	directions := [Direction.pop]
	mut value := 0
	mut objects := [voidptr(&value)]
	assert channel_select(mut channels, directions, mut objects, 0) == -1
	ch.close()
}

fn test_channel_select_reports_all_closed() {
	mut ch := new_channel[int](0)
	ch.close()
	mut channels := [ch]
	directions := [Direction.pop]
	mut value := 0
	mut objects := [voidptr(&value)]
	assert channel_select(mut channels, directions, mut objects, infinite_timeout) == -2
}

fn test_channel_select_pops_a_ready_buffered_value() {
	mut ch := new_channel[int](1)
	value := 7
	ch.push(&value)
	mut channels := [ch]
	directions := [Direction.pop]
	mut received := 0
	mut objects := [voidptr(&received)]
	assert channel_select(mut channels, directions, mut objects, 0) == 0
	assert received == 7
	ch.close()
}

// A positive timeout with nothing to select must expire and report -1.
fn test_channel_select_reports_timeout() {
	mut ch := new_channel[int](1)
	mut channels := [ch]
	directions := [Direction.pop]
	mut value := 0
	mut objects := [voidptr(&value)]
	assert channel_select(mut channels, directions, mut objects, 10_000_000) == -1
	ch.close()
}

// channel_select_lang uses the `select ... else` mode for a negative timeout,
// where closed receive cases are skipped instead of being selected.
fn test_channel_select_lang_skips_closed_receive() {
	mut ch := new_channel[int](0)
	ch.close()
	mut channels := [ch]
	directions := [Direction.pop]
	mut value := 3
	mut objects := [voidptr(&value)]
	assert channel_select_lang(mut channels, directions, mut objects, -1) == -2
	assert value == 3, 'a skipped closed receive must not write its object'
}

fn select_with_expired_timeout(ch &Channel, closed &Channel) int {
	mut channels := [ch, closed]
	directions := [Direction.pop, .pop]
	mut received := 0
	mut ignored := 0
	mut objects := [voidptr(&received), voidptr(&ignored)]
	index := channel_select(mut channels, directions, mut objects, 1)
	assert received == 42
	return index
}

fn test_channel_select_honors_claim_before_timeout() {
	mut ch := new_channel[int](0)
	mut closed := new_channel[int](0)
	closed.close()
	// The initial scan skips the closed channel. Hold the recheck until
	// the sender has claimed the waiting select and delivered its value.
	closed.write_sub_mtx.lock()
	receiver := spawn select_with_expired_timeout(ch, closed)
	value := 42
	deadline := sync_mono_now() + 5_000_000_000
	for sync_mono_now() < deadline && ch.try_push(&value) == .not_ready {
	}
	closed.write_sub_mtx.unlock()
	assert receiver.wait() == 0
	ch.close()
}
