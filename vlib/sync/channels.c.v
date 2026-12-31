module sync

const infinite_timeout = i64(9223372036854775807)
const select_state_scanning = u32(4294967295)
const select_state_waiting = u32(4294967294)
const select_state_claimed = u32(4294967293)

// how often to try to get data without blocking before to wait for semaphore
const spinloops = u32(750)
const spinloops_sem = u32(4000)

enum BufferElemStat {
	unused = 0
	writing
	written
	reading
}

struct Subscription {
mut:
	sem    &Semaphore = nil
	state  &u32       = nil
	objref voidptr
	index  u32
	prev   voidptr       = nil
	nxt    &Subscription = nil
}

// append_subscription keeps select waiters in FIFO order, so the oldest waiter
// is woken first when a channel becomes ready.
fn append_subscription(head &&Subscription, sub &Subscription) {
	unsafe {
		mut link := head
		for *link != 0 {
			link = &(*link).nxt
		}
		sub.prev = voidptr(link)
		sub.nxt = nil
		*link = sub
	}
}

pub enum Direction {
	pop
	push
}

@[typedef]
pub struct C.atomic_uintptr_t {}

// Channel is a typed, thread-safe queue: writers push objects and readers
// pop them, in FIFO order. Create one with `new_channel[T](capacity)`.
pub struct Channel {
	ringbuf   &u8 = nil // queue for buffered channels
	statusbuf &u8 = nil // flags to synchronize write/read in ringbuf
	objsize   u32
mut:
	// atomic
	writesem           Semaphore // to wake thread that wanted to write, but buffer was full
	readsem            Semaphore // to wake thread that wanted to read, but buffer was empty
	writesem_im        Semaphore
	readsem_im         Semaphore
	write_adr          C.atomic_uintptr_t // if != NULL the next obj can be written here without wait
	read_adr           C.atomic_uintptr_t // if != NULL an obj can be read from here without wait
	adr_read           C.atomic_uintptr_t // used to identify origin of writesem
	adr_written        C.atomic_uintptr_t // used to identify origin of readsem
	write_free         u32                // for queue state
	read_avail         u32
	buf_elem_write_idx u32
	buf_elem_read_idx  u32
	// for select
	write_subscriber &Subscription = nil
	read_subscriber  &Subscription = nil
	write_sub_mtx    &SpinLock
	read_sub_mtx     &SpinLock
	closed           u16
	close_claimed    u16 // set by the close() that closes the channel, before `closed`
	close_err        IError = none
pub:
	cap u32 // queue length in #objects
}

pub fn new_channel[T](n u32) &Channel {
	st := if sizeof(T) > 0 { sizeof(T) } else { 1 }
	if isreftype(T) {
		return new_channel_st(n, st)
	} else {
		return new_channel_st_noscan(n, st)
	}
}

// channel_buffer_sizes computes the ring and status buffer sizes in u64 so that
// `cap * objsize` and `cap * 2` cannot wrap in u32 before allocation.
fn channel_buffer_sizes(n u32, st u32) (int, int) {
	ring_bytes := u64(n) * u64(st)
	status_bytes := u64(n) * 2
	// Both sizes are later narrowed to int, and channel fields use u32.
	if ring_bytes > u64(max_u32) || status_bytes > u64(max_u32)
		|| ring_bytes > u64(max_int) || status_bytes > u64(max_int) {
		panic('sync: channel buffer size overflow (cap=${n}, objsize=${st})')
	}
	return int(ring_bytes), int(status_bytes)
}

fn new_channel_st(n u32, st u32) &Channel {
	wsem := if n > 0 { n } else { 1 }
	rsem := if n > 0 { u32(0) } else { 1 }
	ring_bytes, status_bytes := channel_buffer_sizes(n, st)
	rbuf := if n > 0 { unsafe { malloc(ring_bytes) } } else { &u8(nil) }
	sbuf := if n > 0 { vcalloc_noscan(status_bytes) } else { &u8(nil) }
	mut ch := Channel{
		objsize:          st
		cap:              n
		write_free:       n
		read_avail:       0
		ringbuf:          rbuf
		statusbuf:        sbuf
		write_subscriber: nil
		read_subscriber:  nil
		write_sub_mtx:    new_spin_lock()
		read_sub_mtx:     new_spin_lock()
	}
	ch.writesem.init(wsem)
	ch.readsem.init(rsem)
	ch.writesem_im.init(0)
	ch.readsem_im.init(0)
	return &ch
}

fn new_channel_st_noscan(n u32, st u32) &Channel {
	$if gcboehm_opt ? {
		wsem := if n > 0 { n } else { 1 }
		rsem := if n > 0 { u32(0) } else { 1 }
		ring_bytes, status_bytes := channel_buffer_sizes(n, st)
		rbuf := if n > 0 { unsafe { malloc_noscan(ring_bytes) } } else { &u8(nil) }
		sbuf := if n > 0 { vcalloc_noscan(status_bytes) } else { &u8(nil) }
		mut ch := Channel{
			objsize:          st
			cap:              n
			write_free:       n
			read_avail:       0
			ringbuf:          rbuf
			statusbuf:        sbuf
			write_subscriber: nil
			read_subscriber:  nil
			write_sub_mtx:    new_spin_lock()
			read_sub_mtx:     new_spin_lock()
		}
		ch.writesem.init(wsem)
		ch.readsem.init(rsem)
		ch.writesem_im.init(0)
		ch.readsem_im.init(0)
		return &ch
	} $else {
		return new_channel_st(n, st)
	}
}

// close closes the channel and optionally stores an error that will be
// returned by receive operations that use `or {}` or `?` after the
// buffered values have been drained.
pub fn (mut ch Channel) close(errs ...IError) {
	$if race ? {
		racedisable()
	}
	// Claim the close, store its error, and only then set `closed`: a receiver or sender
	// that finds the channel closed must also find the error.
	unclaimed := u16(0)
	if !C.atomic_compare_exchange_strong_u16(&ch.close_claimed, &unclaimed, 1) {
		// Another close() closes the channel; it is closed when this one returns too.
		for C.atomic_load_u16(&ch.closed) == 0 {
			C.cpu_relax()
		}
		$if race ? {
			raceenable()
		}
		return
	}
	$if race ? {
		raceenable()
	}
	if errs.len > 0 {
		ch.close_err = errs[0]
	}
	$if race ? {
		// Like Go: close is a write of the channel that races with unsynchronized sends,
		// and it happens before a receive that returns because the channel is closed. The
		// release covers `close_err`, and comes before `closed` is set, which a receiver can
		// see right away.
		racewrite(ch.race_addr())
		racerelease(ch.race_addr())
		racedisable()
	}
	$if vrace ? {
		vrace_release(ch.race_addr())
	}
	C.atomic_store_u16(&ch.closed, 1)
	mut nulladr := unsafe { nil }
	for !C.atomic_compare_exchange_weak_ptr(voidptr(&ch.adr_written), voidptr(&nulladr), int(-1)) {
		nulladr = nil
	}
	ch.readsem_im.post()
	ch.readsem.post()
	ch.read_sub_mtx.lock()
	if ch.read_subscriber != nil {
		ch.read_subscriber.sem.post()
	}
	ch.read_sub_mtx.unlock()
	ch.write_sub_mtx.lock()
	if ch.write_subscriber != nil {
		ch.write_subscriber.sem.post()
	}
	ch.write_sub_mtx.unlock()
	ch.writesem.post()
	if ch.cap == 0 {
		C.atomic_store_ptr(&voidptr(&ch.read_adr), nil)
	}
	ch.writesem_im.post()
	$if race ? {
		raceenable()
	}

	// Do not destroy `read_sub_mtx` and `write_sub_mtx` here,
	// because we can read from a closed channel later.
}

@[inline]
fn (ch &Channel) closed_error() IError {
	if ch.close_err !is none {
		return ch.close_err
	}
	return error('channel closed')
}

// len returns the number of objects available to pop from the channel.
@[inline]
pub fn (mut ch Channel) len() int {
	$if race ? {
		// Like Go's len(c), this does not synchronize.
		racedisable()
		n := int(C.atomic_load_u32(&ch.read_avail))
		raceenable()
		return n
	}
	return int(C.atomic_load_u32(&ch.read_avail))
}

// channel_str formats a channel for native backends, including nil channels.
fn channel_str(ch &Channel, elem string) string {
	if isnil(ch) {
		return 'chan ${elem}(nil)'
	}
	closed := C.atomic_load_u16(&ch.closed) != 0
	return 'chan ${elem}{\n    cap: ${ch.cap}, closed: ${closed}\n}'
}

// closed reports whether the channel has been closed.
@[inline]
pub fn (mut ch Channel) closed() bool {
	$if race ? {
		racedisable()
		closed := C.atomic_load_u16(&ch.closed) != 0
		raceenable()
		return closed
	}
	return C.atomic_load_u16(&ch.closed) != 0
}

// race_addr is the address that stands for the channel itself in the race detector, like
// `c.raceaddr()` in Go's runtime: sends read it, close writes it.
@[inline]
fn (ch &Channel) race_addr() voidptr {
	return voidptr(&ch.ringbuf)
}

// With `-race`, the channel implementation is invisible to the race detector, like Go's
// runtime: its atomics, semaphores and spin locks would order far more than the memory
// model guarantees. The functions below state the happens-before edges of Go's memory
// model instead, at the points where a send and a receive are matched, as Go's runtime
// does with racenotify and racesync. They run with the detector enabled for a moment.

// race_sync_on synchronizes both ways with the other side of a transfer through `addr`: a
// buffer slot (the k-th receive happens after the k-th send, and before the send k+cap
// completes), or the object of an unbuffered handoff.
@[if race ? || vrace ?]
fn race_sync_on(addr voidptr) {
	$if race ? {
		raceenable()
		raceacquire(addr)
		racerelease(addr)
		racedisable()
	}
	$if vrace ? {
		vrace_acquire(addr)
		vrace_release(addr)
	}
}

// race_release_on publishes the state of a thread that offers `addr` for a handoff.
@[if race ? || vrace ?]
fn race_release_on(addr voidptr) {
	$if race ? {
		raceenable()
		racerelease(addr)
		racedisable()
	}
	$if vrace ? {
		vrace_release(addr)
	}
}

// race_acquire_on completes a handoff of `addr` that another thread performed.
@[if race ? || vrace ?]
fn race_acquire_on(addr voidptr) {
	$if race ? {
		raceenable()
		raceacquire(addr)
		racedisable()
	}
	$if vrace ? {
		vrace_acquire(addr)
	}
}

// push pushes the object at `src` into the channel, blocking until there is
// room. It panics if the channel is closed.
@[inline]
pub fn (mut ch Channel) push(src voidptr) {
	if ch.try_push_priv(src, false) == .closed {
		panic('push on closed channel')
	}
}

// try_push tries to push the object at `src` into the channel without
// blocking. It returns `.success`, `.not_ready` when there is no room, or
// `.closed` when the channel is closed.
@[inline]
pub fn (mut ch Channel) try_push(src voidptr) ChanState {
	return ch.try_push_priv(src, true)
}

fn (mut ch Channel) try_push_to_select(src voidptr) bool {
	ch.read_sub_mtx.lock()
	defer {
		ch.read_sub_mtx.unlock()
	}
	mut sub := ch.read_subscriber
	for sub != nil {
		mut expected := select_state_waiting
		if C.atomic_compare_exchange_strong_u32(sub.state, &expected, select_state_claimed) {
			race_sync_on(sub.objref)
			unsafe {
				C.memcpy(sub.objref, src, ch.objsize)
			}
			C.atomic_store_u32(sub.state, sub.index)
			sub.sem.post()
			return true
		}
		sub = sub.nxt
	}
	return false
}

fn (mut ch Channel) try_push_priv(src voidptr, no_block bool) ChanState {
	$if race ? {
		// Like Go: a send is a read of the channel, which races with an unsynchronized close.
		raceread(ch.race_addr())
		if src != nil {
			// The implementation is hidden, but the sent value is the caller's memory. Like Go,
			// read it before the send, which the receive happens after.
			racereadrange(src, int(ch.objsize))
		}
		racedisable()
		res := ch.try_push_impl(src, no_block)
		raceenable()
		if res == .closed {
			// A send that finds the channel closed happens after the close, whose error it
			// can read, like a receive does.
			raceacquire(ch.race_addr())
		}
		return res
	}
	$if vrace ? {
		res := ch.try_push_impl(src, no_block)
		if res == .closed {
			vrace_acquire(ch.race_addr())
		}
		return res
	}
	return ch.try_push_impl(src, no_block)
}

fn (mut ch Channel) try_push_impl(src voidptr, no_block bool) ChanState {
	if C.atomic_load_u16(&ch.closed) != 0 {
		return .closed
	}
	spinloops_sem_, spinloops_ := if no_block { u32(1), u32(1) } else { spinloops, spinloops_sem }
	mut have_swapped := false
	for {
		mut got_sem := false
		mut wradr := C.atomic_load_ptr(&voidptr(&ch.write_adr))
		for wradr != nil {
			if C.atomic_compare_exchange_strong_ptr(voidptr(&ch.write_adr), voidptr(&wradr),
				int(0))
			{
				// there is a reader waiting for us
				race_sync_on(wradr)
				unsafe { C.memcpy(wradr, src, ch.objsize) }
				mut nulladr := unsafe { nil }
				for !C.atomic_compare_exchange_weak_ptr(voidptr(&ch.adr_written),
					voidptr(&nulladr), int(wradr)) {
					nulladr = nil
				}
				ch.readsem_im.post()
				return .success
			}
		}
		if no_block && ch.cap == 0 {
			if ch.try_push_to_select(src) {
				return .success
			}
			return .not_ready
		}
		// get token to read
		for _ in 0 .. spinloops_sem_ {
			if got_sem {
				break
			}
			got_sem = ch.writesem.try_wait()
		}
		if !got_sem {
			if no_block {
				return .not_ready
			}
			ch.writesem.wait()
		}
		if C.atomic_load_u16(&ch.closed) != 0 {
			ch.writesem.post()
			return .closed
		}
		if ch.cap == 0 {
			// try to advertise current object as readable
			mut read_in_progress := false
			race_release_on(src)
			C.atomic_store_ptr(&voidptr(&ch.read_adr), src)
			wradr = C.atomic_load_ptr(&voidptr(&ch.write_adr))
			if wradr != nil {
				mut src2 := src
				if C.atomic_compare_exchange_strong_ptr(voidptr(&ch.read_adr), voidptr(&src2),
					int(0))
				{
					ch.writesem.post()
					continue
				} else {
					read_in_progress = true
				}
			}
			if !read_in_progress {
				ch.read_sub_mtx.lock()
				if ch.read_subscriber != nil {
					ch.read_subscriber.sem.post()
				}
				ch.read_sub_mtx.unlock()
			}
			mut src2 := src
			for sp := u32(0); sp < spinloops_ || read_in_progress; sp++ {
				if C.atomic_compare_exchange_strong_ptr(voidptr(&ch.adr_read), voidptr(&src2),
					int(0))
				{
					have_swapped = true
					read_in_progress = true
					break
				}
				src2 = src
			}
			mut got_im_sem := false
			for sp := u32(0); sp < spinloops_sem_ || read_in_progress; sp++ {
				got_im_sem = ch.writesem_im.try_wait()
				if got_im_sem {
					break
				}
			}
			for {
				if got_im_sem {
					got_im_sem = false
				} else {
					ch.writesem_im.wait()
				}
				if C.atomic_load_u16(&ch.closed) != 0 {
					if have_swapped
						|| C.atomic_compare_exchange_strong_ptr(voidptr(&ch.adr_read), voidptr(&src2), int(0)) {
						ch.writesem.post()
						race_acquire_on(src)
						return .success
					} else {
						return .closed
					}
				}
				if have_swapped
					|| C.atomic_compare_exchange_strong_ptr(voidptr(&ch.adr_read), voidptr(&src2), int(0)) {
					ch.writesem.post()
					break
				} else {
					// this semaphore was not for us - repost in
					ch.writesem_im.post()
					if src2 == voidptr(-1) {
						ch.readsem.post()
						return .closed
					}
					src2 = src
				}
			}
			race_acquire_on(src)
			return .success
		} else {
			// buffered channel
			mut space_in_queue := false
			mut wr_free := C.atomic_load_u32(&ch.write_free)
			for wr_free > 0 {
				space_in_queue = C.atomic_compare_exchange_weak_u32(&ch.write_free, &wr_free,
					wr_free - 1)
				if space_in_queue {
					break
				}
			}
			if space_in_queue {
				mut wr_idx := C.atomic_load_u32(&ch.buf_elem_write_idx)
				for {
					mut new_wr_idx := wr_idx + 1
					for new_wr_idx >= ch.cap {
						new_wr_idx -= ch.cap
					}
					if C.atomic_compare_exchange_strong_u32(&ch.buf_elem_write_idx, &wr_idx,
						new_wr_idx)
					{
						break
					}
				}
				mut wr_ptr := ch.ringbuf
				mut status_adr := ch.statusbuf
				unsafe {
					wr_ptr += (wr_idx * ch.objsize)
					status_adr += wr_idx * sizeof(u16)
				}
				mut expected_status := u16(BufferElemStat.unused)
				for !C.atomic_compare_exchange_weak_u16(status_adr, &expected_status,
					u16(BufferElemStat.writing)) {
					expected_status = u16(BufferElemStat.unused)
				}
				race_sync_on(wr_ptr)
				unsafe {
					C.memcpy(wr_ptr, src, ch.objsize)
				}
				C.atomic_store_u16(&u16(status_adr), u16(BufferElemStat.written))
				C.atomic_fetch_add_u32(voidptr(&ch.read_avail), 1)
				ch.readsem.post()
				ch.read_sub_mtx.lock()
				if ch.read_subscriber != nil {
					ch.read_subscriber.sem.post()
				}
				ch.read_sub_mtx.unlock()
				return .success
			} else {
				if no_block {
					return .not_ready
				}
				ch.writesem.post()
			}
		}
	}
	// we should not get here but the V compiler want's to see a return statement
	panic('unknown `try_push_priv` state')
}

// pop pops an object from the channel into `dest`, blocking until one is
// available. It returns false when the channel is closed and empty.
@[inline]
pub fn (mut ch Channel) pop(dest voidptr) bool {
	return ch.try_pop_priv(dest, false) == .success
}

// try_pop returns `.success` if an object is popped without blocking.
// Pass the destination as `mut`: `ch.try_pop(mut value)`, not `ch.try_pop(&value)`.
@[inline]
pub fn (mut ch Channel) try_pop(dest voidptr) ChanState {
	return ch.try_pop_priv(dest, true)
}

fn (mut ch Channel) try_pop_from_select(dest voidptr) bool {
	ch.write_sub_mtx.lock()
	defer {
		ch.write_sub_mtx.unlock()
	}
	mut sub := ch.write_subscriber
	for sub != nil {
		mut expected := select_state_waiting
		if C.atomic_compare_exchange_strong_u32(sub.state, &expected, select_state_claimed) {
			race_sync_on(sub.objref)
			unsafe {
				C.memcpy(dest, sub.objref, ch.objsize)
			}
			C.atomic_store_u32(sub.state, sub.index)
			sub.sem.post()
			return true
		}
		sub = sub.nxt
	}
	return false
}

// try_pop_select_priv treats already closed channels as unavailable for non-blocking `select ... else`.
@[inline]
fn (mut ch Channel) try_pop_select_priv(dest voidptr) ChanState {
	if C.atomic_load_u16(&ch.closed) != 0 {
		return .closed
	}
	return ch.try_pop_impl(dest, true)
}

fn (mut ch Channel) try_pop_priv(dest voidptr, no_block bool) ChanState {
	$if race ? {
		racedisable()
		res := ch.try_pop_impl(dest, no_block)
		raceenable()
		if res == .success && dest != nil {
			// The implementation is hidden, but the destination is the caller's memory.
			racewriterange(dest, int(ch.objsize))
		}
		if res == .closed {
			// Like Go: a receive that returns because the channel is closed happens after
			// the close.
			raceacquire(ch.race_addr())
		}
		return res
	}
	$if vrace ? {
		res := ch.try_pop_impl(dest, no_block)
		if res == .closed {
			vrace_acquire(ch.race_addr())
		}
		return res
	}
	return ch.try_pop_impl(dest, no_block)
}

fn (mut ch Channel) try_pop_impl(dest voidptr, no_block bool) ChanState {
	spinloops_sem_, spinloops_ := if no_block { u32(1), u32(1) } else { spinloops, spinloops_sem }
	mut have_swapped := false
	mut write_in_progress := false
	for {
		mut got_sem := false
		if ch.cap == 0 {
			// unbuffered channel - first see if a `push()` has adversized
			mut rdadr := C.atomic_load_ptr(&voidptr(&ch.read_adr))
			for rdadr != nil {
				if C.atomic_compare_exchange_strong_ptr(voidptr(&ch.read_adr), voidptr(&rdadr),
					int(0))
				{
					// there is a writer waiting for us
					race_sync_on(rdadr)
					unsafe { C.memcpy(dest, rdadr, ch.objsize) }
					mut nulladr := unsafe { nil }
					for !C.atomic_compare_exchange_weak_ptr(voidptr(&ch.adr_read),
						voidptr(&nulladr), int(rdadr)) {
						nulladr = nil
					}
					ch.writesem_im.post()
					return .success
				}
			}
			if no_block {
				if C.atomic_load_u16(&ch.closed) == 0 {
					if ch.try_pop_from_select(dest) {
						return .success
					}
					return .not_ready
				} else {
					return .closed
				}
			}
		}
		// get token to read
		for _ in 0 .. spinloops_sem_ {
			if got_sem {
				break
			}
			got_sem = ch.readsem.try_wait()
		}
		if !got_sem {
			if no_block {
				if C.atomic_load_u16(&ch.closed) == 0 {
					return .not_ready
				} else {
					return .closed
				}
			}
			ch.readsem.wait()
		}
		if ch.cap > 0 {
			// try to get buffer token
			mut obj_in_queue := false
			mut rd_avail := C.atomic_load_u32(&ch.read_avail)
			for rd_avail > 0 {
				obj_in_queue = C.atomic_compare_exchange_weak_u32(&ch.read_avail, &rd_avail,
					rd_avail - 1)
				if obj_in_queue {
					break
				}
			}
			if obj_in_queue {
				mut rd_idx := C.atomic_load_u32(&ch.buf_elem_read_idx)
				for {
					mut new_rd_idx := rd_idx + 1
					for new_rd_idx >= ch.cap {
						new_rd_idx -= ch.cap
					}
					if C.atomic_compare_exchange_weak_u32(&ch.buf_elem_read_idx, &rd_idx,
						new_rd_idx)
					{
						break
					}
				}
				mut rd_ptr := ch.ringbuf
				mut status_adr := ch.statusbuf
				unsafe {
					rd_ptr += rd_idx * ch.objsize
					status_adr += rd_idx * sizeof(u16)
				}
				mut expected_status := u16(BufferElemStat.written)
				for !C.atomic_compare_exchange_weak_u16(status_adr, &expected_status,
					u16(BufferElemStat.reading)) {
					expected_status = u16(BufferElemStat.written)
				}
				race_sync_on(rd_ptr)
				unsafe {
					C.memcpy(dest, rd_ptr, ch.objsize)
				}
				C.atomic_store_u16(&u16(status_adr), u16(BufferElemStat.unused))
				C.atomic_fetch_add_u32(voidptr(&ch.write_free), 1)
				ch.writesem.post()
				ch.write_sub_mtx.lock()
				if ch.write_subscriber != nil {
					ch.write_subscriber.sem.post()
				}
				ch.write_sub_mtx.unlock()
				return .success
			}
		}
		// try to advertise `dest` as writable
		race_release_on(dest)
		C.atomic_store_ptr(&voidptr(&ch.write_adr), dest)
		if ch.cap == 0 {
			mut rdadr := C.atomic_load_ptr(&voidptr(&ch.read_adr))
			if rdadr != nil {
				mut dest2 := dest
				if C.atomic_compare_exchange_strong_ptr(voidptr(&ch.write_adr), voidptr(&dest2),
					int(0))
				{
					ch.readsem.post()
					continue
				} else {
					write_in_progress = true
				}
			}
		}
		if ch.cap == 0 && !write_in_progress {
			ch.write_sub_mtx.lock()
			if ch.write_subscriber != nil {
				ch.write_subscriber.sem.post()
			}
			ch.write_sub_mtx.unlock()
		}
		mut dest2 := dest
		for sp := u32(0); sp < spinloops_ || write_in_progress; sp++ {
			if C.atomic_compare_exchange_strong_ptr(voidptr(&ch.adr_written), voidptr(&dest2),
				int(0))
			{
				have_swapped = true
				break
			} else if dest2 == voidptr(-1) {
				ch.readsem.post()
				return .closed
			}
			dest2 = dest
		}
		mut got_im_sem := false
		for sp := u32(0); sp < spinloops_sem_ || write_in_progress; sp++ {
			got_im_sem = ch.readsem_im.try_wait()
			if got_im_sem {
				break
			}
		}
		for {
			if got_im_sem {
				got_im_sem = false
			} else {
				ch.readsem_im.wait()
			}
			if have_swapped
				|| C.atomic_compare_exchange_strong_ptr(voidptr(&ch.adr_written), voidptr(&dest2), int(0)) {
				ch.readsem.post()
				race_acquire_on(dest)
				break
			} else {
				// this semaphore was not for us - repost in
				ch.readsem_im.post()
				if dest2 == voidptr(-1) {
					ch.readsem.post()
					return .closed
				}
				dest2 = dest
			}
		}
		break
	}
	return .success
}

// select_recheck_after_waiting coordinates opposing unbuffered selects that
// both missed each other while their state was still `select_state_scanning`.
// The select with the lowest state address rescans; later selects wake it and
// remain in the claimable waiting state.
fn select_recheck_after_waiting(mut channels []&Channel, dir []Direction, state &u32) bool {
	mut found_later_waiter := false
	for i, mut ch in channels {
		if ch.cap != 0 {
			continue
		}
		sub_mtx := if dir[i] == .push {
			ch.read_sub_mtx
		} else {
			ch.write_sub_mtx
		}
		sub_mtx.lock()
		mut sub := if dir[i] == .push {
			ch.read_subscriber
		} else {
			ch.write_subscriber
		}
		for sub != nil {
			if sub.state != state && C.atomic_load_u32(sub.state) == select_state_waiting {
				if uint(sub.state) < uint(state) {
					sub.sem.post()
					sub_mtx.unlock()
					return false
				}
				found_later_waiter = true
			}
			sub = sub.nxt
		}
		sub_mtx.unlock()
	}
	if found_later_waiter {
		mut expected := select_state_waiting
		return C.atomic_compare_exchange_strong_u32(state, &expected, select_state_scanning)
	}
	return false
}

// channel_select waits `timeout` on any of `channels[i]` until one of them can
// push (`dir[i] == .push`) or pop (`dir[i] == .pop`) the object referenced by
// `objrefs[i]`. `timeout = i64 max` means wait unlimited time.
// `timeout <= 0` means return immediately if no transaction can be performed
// without waiting. It returns the selected channel index, `-1` on timeout, and
// `-2` when all channels are closed.
pub fn channel_select(mut channels []&Channel, dir []Direction, mut objrefs []voidptr, timeout i64) int {
	skip_closed_pop := timeout < 0
	actual_timeout := if skip_closed_pop { i64(0) } else { timeout }
	closed_pop_mode := if skip_closed_pop {
		SelectClosedPopMode.skip
	} else {
		SelectClosedPopMode.closed
	}
	return channel_select_priv(mut channels, dir, mut objrefs, actual_timeout, closed_pop_mode)
}

enum SelectClosedPopMode {
	closed
	ready
	skip
}

// channel_select_lang is used by the language `select` implementation.
// Closed receive cases stay selectable for blocking/timed selects to match
// plain `<-ch` semantics, while `select ... else` still skips them.
fn channel_select_lang(mut channels []&Channel, dir []Direction, mut objrefs []voidptr, timeout i64) int {
	skip_closed_pop := timeout < 0
	actual_timeout := if skip_closed_pop { i64(0) } else { timeout }
	closed_pop_mode := if skip_closed_pop {
		SelectClosedPopMode.skip
	} else {
		SelectClosedPopMode.ready
	}
	return channel_select_priv(mut channels, dir, mut objrefs, actual_timeout, closed_pop_mode)
}

struct SelectWaiter {
mut:
	sem   Semaphore
	state u32 = select_state_scanning
}

@[manualfree]
fn channel_select_priv(mut channels []&Channel, dir []Direction, mut objrefs []voidptr, timeout i64, closed_pop_mode SelectClosedPopMode) int {
	$if debug_channels ? {
		assert channels.len == dir.len
		assert dir.len == objrefs.len
	}
	$if race ? {
		// Like Go's select, which evaluates the values to send before it selects a case.
		for i, ch in channels {
			if dir[i] == .push && objrefs[i] != nil {
				racereadrange(objrefs[i], int(ch.objsize))
			}
		}
		racedisable()
	}
	mut subscr := []Subscription{len: channels.len}
	mut waiter := &SelectWaiter{}
	waiter.sem.init(0)
	for i, ch in channels {
		subscr[i].sem = &waiter.sem
		subscr[i].state = &waiter.state
		subscr[i].objref = objrefs[i]
		subscr[i].index = u32(i)
		// Another thread can complete this case while the select waits.
		race_release_on(objrefs[i])
		sub_mtx, subscriber := if dir[i] == .push {
			ch.write_sub_mtx, &ch.write_subscriber
		} else {
			ch.read_sub_mtx, &ch.read_subscriber
		}
		sub_mtx.lock()
		unsafe {
			append_subscription(subscriber, &subscr[i])
		}
		sub_mtx.unlock()
	}
	start := if timeout == infinite_timeout || timeout <= 0 { i64(0) } else { sync_mono_now() }
	mut event_idx := -1 // negative index means `timed out`
	mut select_start_idx := if channels.len == 0 {
		0
	} else {
		int(sync_mono_now() % channels.len)
	}

	outer: for {
		rnd := select_start_idx
		if channels.len > 0 {
			select_start_idx = (select_start_idx + 1) % channels.len
		}
		mut num_closed := 0
		mut ready_closed_idx := -1
		for j, _ in channels {
			mut i := j + rnd
			if i >= channels.len {
				i -= channels.len
			}
			$if race ? {
				if dir[i] == .push {
					raceenable()
					raceread(channels[i].race_addr())
					racedisable()
				}
			}
			stat := if dir[i] == .push {
				channels[i].try_push_impl(objrefs[i], true)
			} else if closed_pop_mode == .skip {
				channels[i].try_pop_select_priv(objrefs[i])
			} else {
				channels[i].try_pop_impl(objrefs[i], true)
			}
			if stat == .success {
				event_idx = i
				break outer
			} else if stat == .closed && dir[i] == .pop && closed_pop_mode == .ready {
				unsafe {
					C.memset(objrefs[i], 0, channels[i].objsize)
				}
				if ready_closed_idx == -1 {
					ready_closed_idx = i
				}
				num_closed++
			} else if stat == .closed {
				num_closed++
			}
		}
		if ready_closed_idx >= 0 {
			event_idx = ready_closed_idx
			$if race ? {
				raceenable()
				raceacquire(channels[event_idx].race_addr())
				racedisable()
			}
			break outer
		}
		if num_closed == channels.len {
			event_idx = -2
			$if race ? {
				// Like a receive from a closed channel, finding the receive channels closed
				// happens after their close.
				raceenable()
				for i, ch in channels {
					if dir[i] == .pop {
						raceacquire(ch.race_addr())
					}
				}
				racedisable()
			}
			break outer
		}
		if timeout <= 0 {
			break outer
		}
		C.atomic_store_u32(&waiter.state, select_state_waiting)
		if select_recheck_after_waiting(mut channels, dir, &waiter.state) {
			continue
		}
		mut timed_out := false
		if timeout != infinite_timeout {
			remaining := timeout - (sync_mono_now() - start)
			// Even an expired deadline must compete with a sender or receiver
			// that claimed the select during the recheck.
			timed_out = remaining <= 0 || !waiter.sem.timed_wait(remaining)
		} else {
			waiter.sem.wait()
		}
		mut expected := select_state_waiting
		if !C.atomic_compare_exchange_strong_u32(&waiter.state, &expected, select_state_scanning) {
			for C.atomic_load_u32(&waiter.state) == select_state_claimed {
				waiter.sem.wait()
			}
			event_idx = int(C.atomic_load_u32(&waiter.state))
			race_acquire_on(objrefs[event_idx])
			break outer
		}
		if timed_out {
			break outer
		}
	}
	// reset subscribers
	for i, ch in channels {
		sub_mtx := if dir[i] == .push {
			ch.write_sub_mtx
		} else {
			ch.read_sub_mtx
		}
		sub_mtx.lock()
		unsafe {
			mut prev := &&Subscription(subscr[i].prev)
			*prev = subscr[i].nxt
		}
		if subscr[i].nxt != 0 {
			subscr[i].nxt.prev = subscr[i].prev
			subscr[i].nxt.sem.post()
		}
		sub_mtx.unlock()
	}
	waiter.sem.destroy()
	// All subscriptions are unlinked under their locks, so no other thread
	// can access the waiter or the subscription storage.
	unsafe {
		subscr.free()
		free(waiter)
	}
	$if race ? {
		raceenable()
		if event_idx >= 0 && dir[event_idx] == .pop && objrefs[event_idx] != nil {
			// Like Go's select: the selected receive writes its variable (also with the zero
			// value of a closed channel).
			racewriterange(objrefs[event_idx], int(channels[event_idx].objsize))
		}
	}
	return event_idx
}
