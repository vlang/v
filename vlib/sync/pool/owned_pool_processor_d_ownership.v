module pool

// OwnedPoolProcessor releases its processor at scope exit. Finish all work
// and stop using borrowed pointers before releasing the owner.
@[noinit]
pub struct OwnedPoolProcessor implements Drop {
mut:
	inner &PoolProcessor
}

// new_owned_pool_processor creates a scope-owned alternative to new_pool_processor.
pub fn new_owned_pool_processor(config PoolProcessorConfig) OwnedPoolProcessor {
	return OwnedPoolProcessor{
		inner: new_pool_processor(config)
	}
}

// get borrows the processor for the lifetime of this owner.
pub fn (owner &'a OwnedPoolProcessor) get['a]() &'a PoolProcessor {
	assert !isnil(owner.inner)
	return owner.inner
}

// drop releases the processor's storage, leaving the pointed-to data to the caller.
pub fn (mut owner OwnedPoolProcessor) drop() {
	if isnil(owner.inner) {
		return
	}
	owner.inner.waitgroup.destroy()
	owner.inner.free_buffers()
	// Only this owner holds the allocation returned by new_pool_processor.
	unsafe { free(owner.inner) }
	owner.inner = unsafe { nil }
}
