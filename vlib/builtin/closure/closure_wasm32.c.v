@[has_globals]
module closure

// wasm32 can not execute memory written at run time, and its function pointers
// are indexes into a table of functions fixed when the module is linked, so the
// machine-code thunks of the other targets can not exist there. Instead, for
// every function type a program makes closures of, the C backend emits a pool:
// `closure_pool_size` (default 256, `-d closure_pool_size=<n>`) data slots and as
// many trampolines, the trampoline `k` storing the data of slot `k` in
// `g_closure_wasm_data` and calling the slot's function with its own arguments.
// A closure is a free trampoline of its type's pool, so it is an ordinary
// function pointer, callable from C too. The lifted function reads the data back
// through `closure_get_data`, as on the other targets.

// The current closure's data; thread-local (see `global_is_thread_local` in the C
// backend), so closures can be called on several threads at once.
__global g_closure_wasm_data voidptr

// ClosureWasmSlot is one data slot of a pool. `data` and `func` come first, in the
// order of the metadata words of the other targets' closure slots (see
// `closure_slot_meta`).
struct ClosureWasmSlot {
mut:
	data      voidptr
	func      voidptr
	pool      &ClosureWasmPool = unsafe { nil }
	index     int
	next_free int
}

// ClosureWasmPool is the pool of one function type, emitted by the C backend
// (INTERNAL COMPILER USE ONLY).
struct ClosureWasmPool {
mut:
	slots       &ClosureWasmSlot = unsafe { nil }
	trampolines &voidptr         = unsafe { nil }
	cap         int
	used        int
	free_head   int   = -1
	signature   &char = unsafe { nil }
}

fn closure_wasm_get_data() voidptr {
	return g_closure_wasm_data
}

// closure_create_in_pool creates a closure as a trampoline of `pool` on wasm32
// (INTERNAL COMPILER USE ONLY).
@[direct_array_access]
fn closure_create_in_pool(pool &ClosureWasmPool, func voidptr, data voidptr, owns_data bool, drop_data voidptr) voidptr {
	closure_ensure_initialized()
	closure_mtx_lock_platform()
	mut p := unsafe { pool }
	mut k := p.free_head
	if k >= 0 {
		p.free_head = unsafe { p.slots[k].next_free }
	} else if p.used < p.cap {
		k = p.used
		p.used++
	} else {
		closure_mtx_unlock_platform()
		panic('closure: all ${p.cap} closures of type `${unsafe { cstring_to_vstring(p.signature) }}` are in use; free some, or build with a larger `-d closure_pool_size=<n>`')
	}
	mut slot := unsafe { &p.slots[k] }
	slot.data = data
	slot.func = func
	slot.pool = p
	slot.index = k
	slot.next_free = -1
	exec_ptr := unsafe { p.trampolines[k] }
	// The slot registry outlives the caller's arena.
	previous_allocator := closure_allocator_begin()
	g_closure.wasm_slots[exec_ptr] = voidptr(slot)
	closure_allocator_end(previous_allocator)
	closure_live_set(exec_ptr, data, owns_data, drop_data)
	closure_lifetime_track_no_lock(exec_ptr)
	closure_mtx_unlock_platform()
	return exec_ptr
}

// closure_wasm_release_slot returns the slot of a released closure to its pool.
@[direct_array_access]
fn closure_wasm_release_slot(exec_ptr voidptr) {
	slot_ptr := g_closure.wasm_slots[exec_ptr] or { return }
	previous_allocator := closure_allocator_begin()
	g_closure.wasm_slots.delete(exec_ptr)
	closure_allocator_end(previous_allocator)
	if isnil(slot_ptr) {
		return
	}
	mut slot := unsafe { &ClosureWasmSlot(slot_ptr) }
	mut p := slot.pool
	slot.data = unsafe { nil }
	slot.func = unsafe { nil }
	slot.next_free = p.free_head
	p.free_head = slot.index
}
