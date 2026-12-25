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
