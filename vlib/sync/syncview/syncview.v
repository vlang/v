// Module syncview provides a compile-time sharing wrapper.
// SyncView[T] can cross thread boundaries even when T is not Sync, because T is
// reachable only through an exclusively owned `mut` view via `as_mut`.
module syncview
