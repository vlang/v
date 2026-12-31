module sync

// OwnedTaskGroup keeps a TaskGroup at a stable address until scope exit.
// Join all users before releasing it.
@[noinit]
pub struct OwnedTaskGroup[T] implements Drop {
mut:
	inner &TaskGroup[T]
}

// new_owned_task_group creates a scope-owned alternative to new_task_group.
pub fn new_owned_task_group[T]() OwnedTaskGroup[T] {
	return OwnedTaskGroup[T]{ inner: new_task_group[T]() }
}

// get borrows the TaskGroup for the lifetime of the owner.
pub fn (owner &'a OwnedTaskGroup[T]) get['a]() &'a TaskGroup[T] {
	assert !isnil(owner.inner)
	return owner.inner
}

// drop releases the TaskGroup and its synchronization resources.
pub fn (mut owner OwnedTaskGroup[T]) drop() {
	if isnil(owner.inner) { return }
	mut group := owner.inner
	if !group.closed {
		group.cancel()
		// A child can be blocked sending to the capacity-one channel. Drain
		// all outcomes before waiting, even when the caller skipped wait().
		group.closed = true
		for _ in 0 .. group.count {
			outcome := <-group.outcomes
			if outcome.err is none {
				drop_owned(outcome.value)
			} else {
				drop_owned(outcome.err)
			}
		}
		group.wg.wait()
	}
	// Synchronize with the last worker leaving done().
	group.mu.lock()
	group.mu.unlock()
	group.wg.sem.destroy()
	dispose_mutex(group.mu)
	dispose_mutex(group.state.mu)
	// No channel users remain after join. Typed channels use sync.Channel.
	mut ch := unsafe { &Channel(voidptr(group.outcomes)) }
	ch.writesem.destroy()
	ch.readsem.destroy()
	ch.writesem_im.destroy()
	ch.readsem_im.destroy()
	ch.write_sub_mtx.destroy()
	ch.read_sub_mtx.destroy()
	// These allocations belong exclusively to this group and its private channel.
	unsafe {
		free(ch.write_sub_mtx)
		free(ch.read_sub_mtx)
		free(ch.ringbuf)
		free(ch.statusbuf)
		free(ch)
		free(group.wg)
		free(group.state)
	}
	// Only this owner retains the heap allocation after all users have joined.
	unsafe { free(owner.inner) }
	owner.inner = unsafe { nil }
}
