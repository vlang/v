@[has_globals]
module builtin

// ContextAllocator identifies the allocator selected by the enclosing `with`
// block. Allocation goes through V's ordinary allocation path, which already
// routes to the selected arena while a selection is active; `handle` names the
// selection for observation and comparison.
pub struct ContextAllocator {
pub:
	handle     voidptr
	alloc_fn   fn (ctx voidptr, size int) &u8                  = default_context_alloc
	free_fn    fn (ctx voidptr, ptr voidptr)                   = default_context_free
	realloc_fn fn (ctx voidptr, ptr voidptr, new_size int) &u8 = default_context_realloc
}

// alloc allocates `size` zeroed bytes with the selected allocator.
pub fn (a ContextAllocator) alloc(size int) &u8 {
	return a.alloc_fn(a.handle, size)
}

// free releases a block allocated by `alloc`.
pub fn (a ContextAllocator) free(ptr voidptr) {
	a.free_fn(a.handle, ptr)
}

// realloc resizes a block allocated by `alloc`.
pub fn (a ContextAllocator) realloc(ptr voidptr, new_size int) &u8 {
	return a.realloc_fn(a.handle, ptr, new_size)
}

fn default_context_alloc(ctx voidptr, size int) &u8 {
	return unsafe { vcalloc(size) }
}

fn default_context_free(ctx voidptr, ptr voidptr) {
	unsafe { free(ptr) }
}

fn default_context_realloc(ctx voidptr, ptr voidptr, new_size int) &u8 {
	return unsafe { v_realloc(&u8(ptr), new_size) }
}

// ContextLogger is the logging slot of ImplicitContext.
pub struct ContextLogger {
pub:
	print_fn fn (msg string) = default_context_log
}

// log writes `msg` with the selected logger.
pub fn (l ContextLogger) log(msg string) {
	l.print_fn(msg)
}

fn default_context_log(msg string) {
	eprintln(msg)
}

// ImplicitContext is the value implicitly available to V code. `with` blocks
// override its fields for their region and restore the enclosing value on exit.
pub struct ImplicitContext {
pub mut:
	allocator      ContextAllocator = ContextAllocator{}
	temp_allocator ContextAllocator = ContextAllocator{}
	logger         ContextLogger    = ContextLogger{}
}

pub const default_context = ImplicitContext{}

// __v_context is the thread-local context. The bare name `context` is resolved
// to it by the checker, so ordinary locals named `context` keep working.
@[thread_local]
pub __global __v_context = default_context

// __v_context_snapshot returns a copy of the current context.
pub fn __v_context_snapshot() ImplicitContext {
	return __v_context
}

// __v_context_restore replaces the current context.
pub fn __v_context_restore(c ImplicitContext) {
	__v_context = c
}

// __v_context_set_allocator publishes `a` as the current allocator.
pub fn __v_context_set_allocator(a ContextAllocator) {
	__v_context.allocator = a
}

// __v_context_reset restores the default context. It is the entry boundary of
// `@[contextless]` functions.
pub fn __v_context_reset() {
	__v_context = default_context
}

// SpawnContextArgs carries the parent context to a spawned thread. The C
// generator packs it for every thread spawn, so a spawned function starts with
// the context of the spawn, not a later override.
pub struct SpawnContextArgs {
pub:
	entry fn (voidptr) voidptr
	arg   voidptr
	ctx   ImplicitContext
}

// __v_spawn_context_entry is the thread entry used by generated spawn code. It
// installs the copied context, runs the real wrapper, and restores the previous
// context (relevant when a coroutine shares the thread).
@[markused]
pub fn __v_spawn_context_entry(packed voidptr) voidptr {
	unsafe {
		p := &SpawnContextArgs(packed)
		saved := __v_context
		__v_context = p.ctx
		result := p.entry(p.arg)
		__v_context = saved
		return result
	}
}
