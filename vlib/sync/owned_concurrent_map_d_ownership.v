module sync

// OwnedConcurrentMap keeps a ConcurrentMap at a stable address until scope exit.
// Join all users before releasing it.
@[noinit]
pub struct OwnedConcurrentMap[K, V] implements Drop {
mut:
	inner &ConcurrentMap[K, V]
}

// new_owned_concurrent_map creates a scope-owned alternative to new_concurrent_map.
pub fn new_owned_concurrent_map[K, V]() OwnedConcurrentMap[K, V] {
	return OwnedConcurrentMap[K, V]{ inner: new_concurrent_map[K, V]() }
}

// get borrows the ConcurrentMap for the lifetime of the owner.
pub fn (owner &'a OwnedConcurrentMap[K, V]) get['a]() &'a ConcurrentMap[K, V] {
	assert !isnil(owner.inner)
	return owner.inner
}

// drop releases the ConcurrentMap and its synchronization resources.
@[manualfree]
pub fn (mut owner OwnedConcurrentMap[K, V]) drop() {
	if isnil(owner.inner) { return }
	for shard in owner.inner.shards {
		dispose_mutex(shard.mutex)
		// manualfree prevents autofree from replacing the map just before freeing the shard.
		// The map releases its keys and storage. Values can be shared with callers.
		unsafe {
			shard.items.free()
			free(shard)
		}
	}
	// All shard pointers have been released.
	unsafe { owner.inner.shards.free() }
	// Only this owner retains the heap allocation after all users have joined.
	unsafe { free(owner.inner) }
	owner.inner = unsafe { nil }
}
