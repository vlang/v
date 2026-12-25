module syncview

$compile_error('sync.syncview requires ownership mode (`-d ownership`) so access to the payload is exclusively checked at compile time')

// SyncView wraps a value of type T so the wrapper can be shared across threads
// even when T is not Sync.
pub struct SyncView[T] {
mut:
	value T
}

// new moves `value` into a new SyncView.
pub fn new[T](value T) SyncView[T] {
	return SyncView[T]{ value: value }
}

// as_mut returns a mutable borrow of the inner value.
pub fn as_mut[T](mut view SyncView[T]) &T {
	return &view.value
}
