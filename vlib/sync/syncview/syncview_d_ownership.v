module syncview

// SyncView wraps a value of type T so the wrapper can be shared across threads
// even when T is not Sync. Its payload is never exposed through a shared view;
// it is reached only through an exclusively owned `mut` view via `as_mut`.
// No mutex or atomic is involved: thread safety is enforced at compile time.
pub struct SyncView[T] {
mut:
	value T
}

// new moves `value` into a new SyncView.
pub fn new[T](value T) SyncView[T] {
	return SyncView[T]{ value: value }
}

// as_mut returns a mutable borrow of the inner value. It takes an exclusively
// owned `mut` view by value, so a shared or immutable &SyncView cannot expose T.
// The returned borrow cannot outlive `view`.
pub fn as_mut[T](mut view SyncView[T]) &T {
	return &view.value
}
