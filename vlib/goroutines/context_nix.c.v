// Copyright (c) 2019-2024 Alexander Medvednikov. All rights reserved.
// Use of this source code is governed by an MIT license
// that can be found in the LICENSE file.
//
// Platform-specific context switching using ucontext (Linux, macOS, BSDs).
// This provides the low-level mechanism for goroutine context switches,
// analogous to Go's gogo/gosave assembly routines.
module goroutines

#flag -D_XOPEN_SOURCE=700
#flag darwin -D_DARWIN_C_SOURCE
#include "@VMODROOT/vlib/goroutines/context_nix.h"
#include "@VMODROOT/vlib/goroutines/stack_guard.h"

fn C.goroutines_context_alloc() voidptr
fn C.goroutines_context_free(p voidptr)
fn C.goroutines_context_can_reuse() i32
fn C.goroutines_run_with_scheduler_context(run voidptr, arg voidptr)
fn C.goroutines_context_init(ctx voidptr, stack voidptr, stack_size int, entry_fn voidptr, arg voidptr)
fn C.goroutines_context_switch(from voidptr, to voidptr)
fn C.goroutines_context_set(to voidptr)
fn C.v_goroutines_guarded_stack_alloc(size uint) voidptr

// guarded_stack_alloc returns a stack of `size` bytes whose lowest page is
// inaccessible, so an overflow faults instead of corrupting neighbouring
// memory. It returns nil when the mapping fails, and the caller falls back to
// an ordinary allocation.
fn guarded_stack_alloc(size int) voidptr {
	return C.v_goroutines_guarded_stack_alloc(uint(size))
}

// Context wraps ucontext_t for goroutine context switching.
// C owns the storage: user contexts are heap-allocated and the worker's
// scheduler context lives in the enclosing native stack frame.
pub struct Context {
pub mut:
	uctx voidptr // native context storage
}

// context_init initializes a context for a new goroutine.
// Sets up the context to run `entry_fn` with `arg` on the given stack.
@[unsafe]
pub fn context_init(mut ctx Context, stack voidptr, stack_size int, entry_fn fn (voidptr), arg voidptr) {
	if ctx.uctx == unsafe { nil } {
		ctx.uctx = C.goroutines_context_alloc()
	}
	C.goroutines_context_init(ctx.uctx, stack, stack_size, voidptr(entry_fn), arg)
}

// context_switch saves the current context into `from` and switches to `to`.
@[unsafe]
pub fn context_switch(mut from Context, to &Context) {
	if from.uctx == unsafe { nil } {
		from.uctx = C.goroutines_context_alloc()
	}
	C.goroutines_context_switch(from.uctx, to.uctx)
}

// context_set switches to the given context without saving.
pub fn context_set(to &Context) {
	C.goroutines_context_set(to.uctx)
}

// context_detach_dead hands the exiting context to the scheduler, which releases
// it only after switching back to g0.
@[unsafe]
fn context_detach_dead(mut ctx Context) voidptr {
	// The small register context can be initialized again when its G is reused.
	if C.goroutines_context_can_reuse() != 0 {
		return unsafe { nil }
	}
	buffer := ctx.uctx
	ctx.uctx = unsafe { nil }
	return buffer
}

// context_release_dead releases the detached context after the switch.
fn context_release_dead(handle voidptr) {
	if handle != unsafe { nil } {
		C.goroutines_context_free(handle)
	}
}

// run_with_scheduler_context keeps g0 storage alive for the native worker loop.
fn run_with_scheduler_context(mut mp Machine) {
	C.goroutines_run_with_scheduler_context(voidptr(scheduler_context_callback), voidptr(mp))
}

fn scheduler_context_callback(arg voidptr, buffer voidptr) {
	// The C caller owns buffer until schedule_loop returns.
	mut mp := unsafe { &Machine(arg) }
	mp.g0.context.uctx = buffer
	schedule_loop(mut mp)
	mp.g0.context.uctx = unsafe { nil }
}
