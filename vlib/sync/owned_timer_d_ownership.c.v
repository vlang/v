module sync

import time

// OwnedTimer stops and joins its worker at scope exit. Finish all uses of
// the borrowed timer and its channel before dropping the owner.
@[noinit]
pub struct OwnedTimer implements Drop {
mut:
	inner  &Timer
	worker thread
}

// new_owned_timer creates a scope-owned alternative to new_timer.
pub fn new_owned_timer(duration time.Duration) OwnedTimer {
	timer := new_timer_channels()
	worker := spawn run_timer(duration, timer.c, timer.stop, timer.done)
	return OwnedTimer{
		inner:  timer
		worker: worker
	}
}

// get borrows the timer for the lifetime of this owner.
pub fn (owner &'a OwnedTimer) get['a]() &'a Timer {
	assert !isnil(owner.inner)
	return owner.inner
}

// drop stops the timer and waits for the worker to finish closing done
// before releasing any of its channels.
pub fn (mut owner OwnedTimer) drop() {
	if isnil(owner.inner) {
		return
	}
	owner.inner.stop()
	owner.worker.wait()
	// All three unbuffered channels are now exclusively owned by the timer.
	unsafe {
		dispose_timer_channel(&Channel(voidptr(owner.inner.c)))
		dispose_timer_channel(&Channel(voidptr(owner.inner.stop)))
		dispose_timer_channel(&Channel(voidptr(owner.inner.done)))
		free(owner.inner)
	}
	owner.inner = unsafe { nil }
}

fn dispose_timer_channel(ch &Channel) {
	ch.close()
	ch.writesem.destroy()
	ch.readsem.destroy()
	ch.writesem_im.destroy()
	ch.readsem_im.destroy()
	ch.write_sub_mtx.destroy()
	ch.read_sub_mtx.destroy()
	// Unbuffered channels have no ring or status buffers.
	unsafe {
		free(ch.write_sub_mtx)
		free(ch.read_sub_mtx)
		free(ch)
	}
}
