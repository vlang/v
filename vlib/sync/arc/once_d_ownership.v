module arc

import sync

// Once owns a value that is initialized at most once. Its clones share the cell.
@[noinit]
pub struct Once[T] implements IClone, Drop {
mut:
	inner Arc[OnceValue[T]]
}

struct OncePayload[T] {
	item T
}

struct OnceValue[T] implements Drop {
mut:
	mutex   &sync.Mutex
	payload ?OncePayload[T]
}

fn (mut cell OnceValue[T]) drop() {
	drop_owned(cell.payload)
	cell.mutex.destroy()
	// The last owner releases the allocation created by sync.new_mutex.
	unsafe { free(cell.mutex) }
}

// new_once returns an empty once-initialized cell.
pub fn new_once[T]() Once[T] {
	return Once[T]{
		inner: new(OnceValue[T]{ mutex: sync.new_mutex() })
	}
}

// new_once_with returns a cell that owns the supplied value.
pub fn new_once_with[T](value T) Once[T] {
	return Once[T]{
		inner: new(OnceValue[T]{
			mutex:   sync.new_mutex()
			payload: OncePayload[T]{ item: value }
		})
	}
}

// clone returns another owner of the same cell.
pub fn (cell &Once[T]) clone() Once[T] {
	return Once[T]{ inner: cell.inner.clone() }
}

// get returns a shared borrow once another caller has initialized the cell.
pub fn (cell &^a Once[T]) get[^a]() ?&^a T {
	data := cell.inner.get()
	data.mutex.lock()
	defer { data.mutex.unlock() }
	if cell.inner.inner.value.payload != none {
		ref := &cell.inner.inner.value.payload.item
		return ref
	}
	return none
}

// get_or_init returns a shared borrow, running initialize once while holding the lock.
// The initializer must finish before calling methods on the same cell.
pub fn (cell &^a Once[T]) get_or_init[^a](initialize fn () T) &^a T {
	// The mutex protects publication. After initialization the value stays in place.
	mut data := unsafe { cell.inner.get() }
	data.mutex.lock()
	defer { data.mutex.unlock() }
	if data.payload == none {
		data.payload = OncePayload[T]{ item: initialize() }
	}
	if cell.inner.inner.value.payload != none {
		ref := &cell.inner.inner.value.payload.item
		return ref
	}
	panic('arc.Once initialization failed')
}

// drop releases one owner of the cell.
pub fn (mut cell Once[T]) drop() {
	cell.inner.drop()
}
