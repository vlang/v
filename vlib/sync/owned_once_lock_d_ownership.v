module sync

// OwnedOnceLock holds a OnceLock at a stable address and releases its stored
// value and mutex at scope exit. Join all workers before dropping the owner.
@[noinit]
pub struct OwnedOnceLock[T] implements Drop {
mut:
	inner &OnceLock[T]
}

// new_owned_once_lock creates an empty OnceLock managed by ownership mode.
pub fn new_owned_once_lock[T]() OwnedOnceLock[T] {
	return OwnedOnceLock[T]{
		inner: new_once_lock[T]()
	}
}

// get borrows the cell. References into the stored value must not outlive the owner.
pub fn (owner &'a OwnedOnceLock[T]) get['a]() &'a OnceLock[T] {
	assert !isnil(owner.inner)
	return owner.inner
}

fn dispose_once_lock[T](cell &OnceLock[T]) {
	if cell.done {
		drop_owned(cell.value)
	}
	dispose_mutex(cell.mutex)
	// The owner has exclusive access to the heap allocation during teardown.
	unsafe { free(cell) }
}

// drop releases the cell and its resources if still owned.
pub fn (mut owner OwnedOnceLock[T]) drop() {
	if isnil(owner.inner) {
		return
	}
	dispose_once_lock(owner.inner)
	owner.inner = unsafe { nil }
}
