@[has_globals]
module builtin

// Channels of every element type. An element takes one 64-bit word: its value, or the
// address of a heap block. One lock protects all channels, and is never held while an
// operation waits. A waiting operation has its own semaphore and is in the queue of each
// of its channels. The thread that completes it passes the result and wakes it up.
fn C.os_unfair_lock_lock(lock voidptr)
fn C.os_unfair_lock_unlock(lock voidptr)
fn C.dispatch_semaphore_create(value i64) voidptr
fn C.dispatch_semaphore_wait(semaphore voidptr, deadline u64) i64
fn C.dispatch_semaphore_signal(semaphore voidptr) i64
fn C.dispatch_release(semaphore voidptr)
fn C.dispatch_time(start u64, delta i64) u64

__global vgpu_channel_lock [1]u64
__global vgpu_channel_turn int

const vgpu_forever = i64(9223372036854775807)
// Values of VgpuWait.index that are not the number of a case.
const vgpu_timed_out = -1
const vgpu_all_closed = -2
const vgpu_waiting = -3
const vgpu_send_closed = -4

// Compiled code reads the first three words.
struct VgpuWait {
mut:
	index     int
	value     i64
	open      bool
	semaphore voidptr
}

struct VgpuWaiter {
mut:
	wait  &VgpuWait
	index int
	value i64
	next  &VgpuWaiter = unsafe { nil }
}

// The buffer is a ring of these.
struct VgpuItem {
mut:
	value i64
	next  &VgpuItem = unsafe { nil }
}

struct VgpuChannel {
mut:
	cap       int
	count     int
	closed    bool
	error     IError
	read      &VgpuItem   = unsafe { nil }
	write     &VgpuItem   = unsafe { nil }
	receivers &VgpuWaiter = unsafe { nil }
	senders   &VgpuWaiter = unsafe { nil }
}

fn vgpu_channel_new(cap int) voidptr {
	mut first := &VgpuItem(unsafe { nil })
	if cap > 0 {
		mut last := &VgpuItem{}
		first = last
		for _ in 1 .. cap {
			first = &VgpuItem{
				next: first
			}
		}
		last.link(first)
	}
	c := &VgpuChannel{
		cap:   cap
		error: error('channel closed')
		read:  first
		write: first
	}
	return voidptr(c)
}

fn vgpu_lock_channels() {
	C.os_unfair_lock_lock(unsafe { voidptr(&vgpu_channel_lock[0]) })
}

fn vgpu_unlock_channels() {
	C.os_unfair_lock_unlock(unsafe { voidptr(&vgpu_channel_lock[0]) })
}

fn (mut i VgpuItem) link(next &VgpuItem) {
	i.next = next
}

fn (mut i VgpuItem) set(value i64) {
	i.value = value
}

fn (mut w VgpuWaiter) link(next &VgpuWaiter) {
	w.next = next
}

fn (mut w VgpuWait) finish(index int, value i64, open bool) {
	w.index = index
	w.value = value
	w.open = open
}

// The methods of VgpuChannel run under the lock.

fn (c &VgpuChannel) queue(sends bool) &VgpuWaiter {
	return if sends { c.senders } else { c.receivers }
}

fn (mut c VgpuChannel) set_queue(sends bool, first &VgpuWaiter) {
	if sends {
		c.senders = first
	} else {
		c.receivers = first
	}
}

fn (mut c VgpuChannel) enqueue(sends bool, waiter &VgpuWaiter) {
	mut last := c.queue(sends)
	if isnil(last) {
		c.set_queue(sends, waiter)
		return
	}
	for !isnil(last.next) {
		last = last.next
	}
	last.link(waiter)
}

// Remove the waiters of an operation that does not wait any longer.
fn (mut c VgpuChannel) remove(sends bool, wait &VgpuWait) {
	mut previous := &VgpuWaiter(unsafe { nil })
	mut at := c.queue(sends)
	for !isnil(at) {
		next := at.next
		if voidptr(at.wait) != voidptr(wait) {
			previous = at
		} else if isnil(previous) {
			c.set_queue(sends, next)
		} else {
			previous.link(next)
		}
		at = next
	}
}

// Take the oldest waiter whose operation is not complete.
fn (mut c VgpuChannel) waiter(sends bool) &VgpuWaiter {
	mut at := c.queue(sends)
	for !isnil(at) {
		c.set_queue(sends, at.next)
		if at.wait.index == vgpu_waiting {
			break
		}
		at = at.next
	}
	return at
}

fn (mut c VgpuChannel) store(value i64) {
	mut item := c.write
	item.set(value)
	c.write = item.next
	c.count++
}

fn (mut c VgpuChannel) put(value i64) ChanState {
	if c.closed {
		return .closed
	}
	receiver := c.waiter(false)
	if !isnil(receiver) {
		vgpu_channel_wake(receiver, receiver.index, value, true)
		return .success
	}
	if c.count == c.cap {
		return .not_ready
	}
	c.store(value)
	return .success
}

fn (mut c VgpuChannel) take() (ChanState, i64) {
	mut value := i64(0)
	buffered := c.count > 0
	if buffered {
		value = c.read.value
		c.read = c.read.next
		c.count--
	}
	sender := c.waiter(true)
	if !isnil(sender) {
		if buffered {
			c.store(sender.value)
		} else {
			value = sender.value
		}
		vgpu_channel_wake(sender, sender.index, 0, true)
		return ChanState.success, value
	}
	if buffered {
		return ChanState.success, value
	}
	return if c.closed { ChanState.closed } else { ChanState.not_ready }, value
}

fn (mut c VgpuChannel) close(errs []IError) {
	if c.closed {
		return
	}
	if errs.len > 0 {
		c.error = errs[0]
	}
	c.closed = true
	for {
		receiver := c.waiter(false)
		if isnil(receiver) {
			break
		}
		vgpu_channel_wake(receiver, receiver.index, 0, false)
	}
	for {
		sender := c.waiter(true)
		if isnil(sender) {
			break
		}
		vgpu_channel_wake(sender, vgpu_send_closed, 0, false)
	}
}

// Wait for a single operation. This releases the lock.
fn (mut c VgpuChannel) wait(sends bool, value i64) &VgpuWait {
	wait := &VgpuWait{
		index:     vgpu_waiting
		semaphore: C.dispatch_semaphore_create(0)
	}
	c.enqueue(sends, &VgpuWaiter{ wait: wait, value: value })
	vgpu_unlock_channels()
	C.dispatch_semaphore_wait(wait.semaphore, ~u64(0))
	C.dispatch_release(wait.semaphore)
	return wait
}

fn vgpu_channel_wake(waiter &VgpuWaiter, index int, value i64, open bool) {
	mut wait := waiter.wait
	semaphore := wait.semaphore
	wait.finish(index, value, open)
	C.dispatch_semaphore_signal(semaphore)
}

fn vgpu_channel_send(channel voidptr, value i64) {
	mut c := unsafe { &VgpuChannel(channel) }
	vgpu_lock_channels()
	state := c.put(value)
	if state == .not_ready {
		wait := c.wait(true, value)
		if wait.open {
			return
		}
	} else {
		vgpu_unlock_channels()
		if state == .success {
			return
		}
	}
	panic('push on closed channel')
}

fn vgpu_channel_receive(channel voidptr) !i64 {
	mut c := unsafe { &VgpuChannel(channel) }
	vgpu_lock_channels()
	state, value := c.take()
	if state == .not_ready {
		wait := c.wait(false, 0)
		if wait.open {
			return wait.value
		}
	} else {
		vgpu_unlock_channels()
		if state == .success {
			return value
		}
	}
	return c.error
}

fn vgpu_channel_try_push(channel voidptr, value i64) ChanState {
	mut c := unsafe { &VgpuChannel(channel) }
	vgpu_lock_channels()
	state := c.put(value)
	vgpu_unlock_channels()
	return state
}

fn vgpu_channel_try_pop(channel voidptr) (ChanState, i64) {
	mut c := unsafe { &VgpuChannel(channel) }
	vgpu_lock_channels()
	state, value := c.take()
	vgpu_unlock_channels()
	return state, value
}

fn vgpu_channel_close(channel voidptr, errs ...IError) {
	mut c := unsafe { &VgpuChannel(channel) }
	vgpu_lock_channels()
	c.close(errs)
	vgpu_unlock_channels()
}

fn vgpu_channel_len(channel voidptr) int {
	c := unsafe { &VgpuChannel(channel) }
	vgpu_lock_channels()
	count := c.count
	vgpu_unlock_channels()
	return count
}

fn vgpu_channel_cap(channel voidptr) int {
	c := unsafe { &VgpuChannel(channel) }
	return c.cap
}

fn vgpu_channel_closed(channel voidptr) bool {
	c := unsafe { &VgpuChannel(channel) }
	vgpu_lock_channels()
	closed := c.closed
	vgpu_unlock_channels()
	return closed
}

// The words are the values to send, the channels of all the cases and the time to wait in
// nanoseconds. Bit i of sends tells that case i sends. A negative time does not wait and
// skips closed channels, like `else`.
fn vgpu_channel_select(words []i64, sends int) &VgpuWait {
	mut wait := &VgpuWait{
		index:     vgpu_timed_out
		semaphore: C.dispatch_semaphore_create(0)
	}
	timeout := words[words.len - 1]
	mut values := []i64{}
	mut first := 0
	for i := 0; first + i < words.len - 1; i++ {
		if (sends >> i) & 1 == 1 {
			values << words[first]
			first++
		} else {
			values << 0
		}
	}
	count := words.len - 1 - first
	deadline := if timeout == vgpu_forever || timeout <= 0 {
		~u64(0)
	} else {
		C.dispatch_time(0, timeout)
	}
	for !vgpu_channel_select_now(words, first, sends, values, wait) {
		// The cases are in the queues and the operation is waiting.
		late := C.dispatch_semaphore_wait(wait.semaphore, deadline) != 0
		vgpu_lock_channels()
		for i in 0 .. count {
			mut c := unsafe { &VgpuChannel(voidptr(words[first + i])) }
			c.remove((sends >> i) & 1 == 1, wait)
		}
		vgpu_unlock_channels()
		if wait.index >= 0 {
			break
		}
		wait.finish(vgpu_timed_out, 0, false)
		if late {
			break
		}
	}
	C.dispatch_release(wait.semaphore)
	return wait
}

// Complete a select without waiting, or add its cases to the queues of their channels.
fn vgpu_channel_select_now(words []i64, first int, sends int, values []i64, operation &VgpuWait) bool {
	mut wait := unsafe { operation }
	timeout := words[words.len - 1]
	count := words.len - 1 - first
	mut closed := 0
	mut ready := -1
	vgpu_lock_channels()
	turn := vgpu_channel_turn
	vgpu_channel_turn = (turn + 1) & 0xffff
	for j in 0 .. count {
		i := (turn + j) % count
		mut c := unsafe { &VgpuChannel(voidptr(words[first + i])) }
		receives := (sends >> i) & 1 == 0
		mut state := ChanState.closed
		mut value := i64(0)
		if receives && timeout < 0 && c.closed {
			// A select with else skips a closed channel, even with values in its buffer.
		} else if receives {
			new_state, received := c.take()
			state = new_state
			value = received
		} else {
			state = c.put(values[i])
		}
		if state == .success {
			vgpu_unlock_channels()
			wait.finish(i, value, true)
			return true
		}
		if state == .closed {
			closed++
			if receives && ready < 0 && timeout >= 0 {
				ready = i
			}
		}
	}
	all := count > 0 && closed == count
	if ready >= 0 || all || timeout <= 0 {
		vgpu_unlock_channels()
		wait.finish(if ready >= 0 {
			ready
		} else if all {
			vgpu_all_closed
		} else {
			vgpu_timed_out
		},
			0, false)
		return true
	}
	wait.finish(vgpu_waiting, 0, false)
	for i in 0 .. count {
		mut c := unsafe { &VgpuChannel(voidptr(words[first + i])) }
		c.enqueue((sends >> i) & 1 == 1, &VgpuWaiter{
			wait:  wait
			index: i
			value: values[i]
		})
	}
	vgpu_unlock_channels()
	return false
}
