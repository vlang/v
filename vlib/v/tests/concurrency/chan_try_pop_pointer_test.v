struct ChannelPointerItem {
	x int
}

struct ChannelPointerHolder {
mut:
	value &ChannelPointerItem
}

fn pop_pointer_item(ch chan &ChannelPointerItem, mut value &ChannelPointerItem) bool {
	return ch.try_pop(mut value) == .success
}

fn test_channel_try_pop_pointer_states() {
	ch := chan &ChannelPointerItem{cap: 1}
	first := &ChannelPointerItem{ x: 7 }
	second := &ChannelPointerItem{ x: 9 }
	// The receive must write the pointer slot, without dereferencing this nil value.
	mut received := &ChannelPointerItem(unsafe { nil })
	assert ch.try_pop(mut received) == .not_ready
	assert isnil(received)
	ch <- first
	assert ch.try_push(second) == .not_ready
	assert ch.try_pop(mut received) == .success
	assert voidptr(received) == voidptr(first)
	assert received.x == 7
	assert ch.try_pop(mut received) == .not_ready
	assert voidptr(received) == voidptr(first)
	ch <- second
	ch.close()
	assert ch.try_pop(mut received) == .success
	assert voidptr(received) == voidptr(second)
	assert first.x == 7
	assert ch.try_pop(mut received) == .closed
	assert voidptr(received) == voidptr(second)
}

fn test_channel_try_pop_pointer_fields_and_indexes() {
	ch := chan &ChannelPointerItem{cap: 1}
	first := &ChannelPointerItem{ x: 7 }
	second := &ChannelPointerItem{ x: 9 }
	mut holder := ChannelPointerHolder{ value: first }
	ch <- second
	assert ch.try_pop(mut holder.value) == .success
	assert voidptr(holder.value) == voidptr(second)
	mut values := [first]
	ch <- second
	assert ch.try_pop(mut values[0]) == .success
	assert voidptr(values[0]) == voidptr(second)
	assert first.x == 7
}

fn test_channel_try_pop_pointer_forwarding() {
	ch := chan &ChannelPointerItem{cap: 1}
	first := &ChannelPointerItem{ x: 7 }
	second := &ChannelPointerItem{ x: 9 }
	// A forwarded mutable pointer also starts without a pointee.
	mut received := &ChannelPointerItem(unsafe { nil })
	ch <- first
	assert pop_pointer_item(ch, mut received)
	assert voidptr(received) == voidptr(first)
	ch <- second
	assert pop_pointer_item(ch, mut received)
	assert voidptr(received) == voidptr(second)
	assert first.x == 7
}

fn test_channel_try_pop_addressed_storage_and_pointer_depth() {
	numbers := chan int{cap: 1}
	mut value := 0
	mut storage := &value
	numbers <- 23
	assert numbers.try_pop(mut storage) == .success
	assert value == 23
	numbers <- 24
	assert numbers.try_pop(mut &value) == .success
	assert value == 24
	pointers := chan &&int{cap: 1}
	mut pointer := &value
	pointers <- &pointer
	// The pointer depth of the payload must also be preserved for a nil destination.
	mut received := &&int(unsafe { nil })
	assert pointers.try_pop(mut received) == .success
	assert voidptr(received) == voidptr(&pointer)
	assert **received == 24
}

fn test_channel_try_pop_void_pointer_storage() {
	ch := chan voidptr{cap: 1}
	value := 31
	sent := voidptr(&value)
	// Every receive starts with nil so it must write the pointer slot itself.
	mut received := voidptr(unsafe { nil })
	ch <- sent
	assert ch.try_pop(mut received) == .success
	assert received == sent
	received = unsafe { nil }
	mut storage := &received
	ch <- sent
	assert ch.try_pop(mut storage) == .success
	assert received == sent
	received = unsafe { nil }
	ch <- sent
	assert ch.try_pop(mut (&received)) == .success
	assert received == sent
}
