module sync

// OwnedLazyLock holds a lazily initialized value at a stable address.
// The initializer is an owned value with an initialize() T method. Its fields
// hold any captured state, so even an unused initializer can be dropped.
// Join all workers borrowing the lock before releasing it.
@[noinit]
pub struct OwnedLazyLock[T, I] implements Drop {
mut:
	cell        &OnceLock[T]
	initializer I
}

// new_owned_lazy_lock calls make_initializer once to build the owned state.
// It borrows the factory only during construction. Its result must implement
// initialize() T, which produces an independent value on the first get.
// The initializer must not recursively call get on this lock.
pub fn new_owned_lazy_lock[T, I](make_initializer fn () I) OwnedLazyLock[T, I] {
	return OwnedLazyLock[T, I]{
		cell:        new_once_lock[T]()
		initializer: make_initializer()
	}
}

// get runs the initializer once, then lends the stored value to the caller.
pub fn (owner &'a OwnedLazyLock[T, I]) get['a]() &'a T {
	assert !isnil(owner.cell)
	// The cell is private. Its mutex serializes the only write to the payload.
	mut cell := unsafe { owner.cell }
	cell.mutex.lock()
	defer {
		cell.mutex.unlock()
	}
	if !cell.done {
		cell.value = owner.initializer.initialize()
		cell.done = true
	}
	return &owner.cell.value
}

// drop releases the initialized value, cell, mutex and initializer state.
pub fn (mut owner OwnedLazyLock[T, I]) drop() {
	if isnil(owner.cell) {
		return
	}
	dispose_once_lock(owner.cell)
	owner.cell = unsafe { nil }
	drop_owned(owner.initializer)
}
