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

// is_initialized reports whether a value has been stored. It waits for an active
// initializer, and once it returns true, get is valid for the lifetime of the cell.
pub fn (owner &OwnedOnceLock[T]) is_initialized() bool {
	assert !isnil(owner.inner)
	owner.inner.mutex.lock()
	defer {
		owner.inner.mutex.unlock()
	}
	return owner.inner.done
}

// get borrows the stored value. It panics if the cell is empty.
// Check is_initialized first or use get_or_init to provide a default.
pub fn (owner &'a OwnedOnceLock[T]) get['a]() &'a T {
	if !owner.is_initialized() {
		panic('sync.OwnedOnceLock.get: empty cell')
	}
	return &owner.inner.value
}

// set runs f and stores its result only if the cell is empty. It returns
// whether this call initialized the cell. The initializer runs under the lock
// and must not recursively access this cell.
pub fn (owner &OwnedOnceLock[T]) set(f fn () T) bool {
	assert !isnil(owner.inner)
	// The cell's mutex serializes the only write to the payload.
	mut cell := unsafe { owner.inner }
	cell.mutex.lock()
	defer {
		cell.mutex.unlock()
	}
	if cell.done {
		return false
	}
	cell.value = f()
	cell.done = true
	return true
}

// get_or_init runs f at most once and lends the stored value to the caller.
// The initializer must not recursively access this cell.
pub fn (owner &'a OwnedOnceLock[T]) get_or_init['a](f fn () T) &'a T {
	owner.set(f)
	return &owner.inner.value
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
