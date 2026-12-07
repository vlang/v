// Copyright (c) 2019-2024 Alexander Medvednikov. All rights reserved.
// Use of this source code is governed by an MIT license
// that can be found in the LICENSE file.
//
// Platform-specific context switching using Windows Fibers.
module goroutines

#include <windows.h>

fn C.CreateFiber(dwStackSize uint, lpStartAddress voidptr, lpParameter voidptr) voidptr
fn C.ConvertThreadToFiber(lpParameter voidptr) voidptr
fn C.SwitchToFiber(lpFiber voidptr)
fn C.DeleteFiber(lpFiber voidptr)
fn C.ConvertFiberToThread() i32
fn C.GetCurrentFiber() voidptr
fn C.GetLastError() u32
fn C.GetCurrentThreadId() u32
fn C.GetModuleHandleA(name &char) voidptr
fn C.GetProcAddress(handle voidptr, name &u8) voidptr
fn C.YieldProcessor()

type ConvertFiberToThreadFn = fn () i32

@[inline]
fn yield_processor() {
	C.YieldProcessor()
}

// GetLastError value of ConvertThreadToFiber on a thread that is already a fiber
const error_already_fiber = u32(1280)

pub struct Context {
pub mut:
	uctx            voidptr // fiber handle on Windows
	is_thread_fiber bool    // true if this was created via ConvertThreadToFiber
	owner_thread    u32     // thread that created the fiber, for diagnostics
}

// convert_fiber_to_thread_dynamic resolves ConvertFiberToThread at runtime.
// The bundled Windows TinyCC import library predates that symbol, while the
// other Windows compilers link it directly. Resolving by name keeps one code
// path and avoids shipping a native helper object just for one Win32 call.
fn convert_fiber_to_thread_dynamic() i32 {
	kernel32 := C.GetModuleHandleA(c'kernel32.dll')
	if kernel32 == unsafe { nil } {
		return 0
	}
	address := C.GetProcAddress(kernel32, c'ConvertFiberToThread')
	if address == unsafe { nil } {
		return 0
	}
	convert := ConvertFiberToThreadFn(address)
	return convert()
}

// context_init creates a new fiber that runs `entry_fn` with `arg`.
// A reused dead goroutine has no fiber any more: goexit0 gave it to the scheduler,
// which deleted it (see context_detach_dead).
pub fn context_init(mut ctx Context, stack voidptr, stack_size int, entry_fn fn (voidptr), arg voidptr) {
	// Windows fibers manage their own stack, so we ignore the stack param
	ctx.uctx = C.CreateFiber(uint(stack_size), voidptr(entry_fn), arg)
	if ctx.uctx == unsafe { nil } {
		panic('goroutines: CreateFiber failed, error code ${C.GetLastError()}')
	}
	ctx.owner_thread = C.GetCurrentThreadId()
}

// enter_fiber pauses automatic GC before a goroutine starts running on its
// fiber. Boehm records the OS thread's stack base, so a collection while the
// stack pointer is inside a fiber stack would scan the wrong range.
fn enter_fiber() {
	$if gcboehm ? {
		depth := C.goroutines_atomic_fetch_add_i32(&gsched.gc_fiber_depth, 1)
		if depth == 0 {
			gsched.gc_was_enabled = gc_is_enabled()
			if gsched.gc_was_enabled {
				gc_disable()
			}
		}
	}
}

// leave_fiber restores the caller's GC setting once no goroutine is on a fiber.
fn leave_fiber() {
	$if gcboehm ? {
		depth := C.goroutines_atomic_fetch_add_i32(&gsched.gc_fiber_depth, -1)
		if depth == 1 && gsched.gc_was_enabled {
			gc_enable()
		}
	}
}

pub fn context_switch(mut from Context, to &Context) {
	if to.uctx == unsafe { nil } {
		panic('goroutines: context_switch to a nil fiber')
	}
	if to.is_thread_fiber {
		C.SwitchToFiber(to.uctx)
		leave_fiber()
	} else {
		enter_fiber()
		C.SwitchToFiber(to.uctx)
	}
}

pub fn context_set(to &Context) {
	if to.uctx == unsafe { nil } {
		panic('goroutines: context_set to a nil fiber')
	}
	C.SwitchToFiber(to.uctx)
	leave_fiber()
}

// context_detach_dead takes the fiber out of the context of a goroutine that is exiting.
// That fiber is still running, so it cannot be deleted yet: the scheduler passes the
// returned handle to context_release_dead after it has switched back to g0.
fn context_detach_dead(mut ctx Context) voidptr {
	fiber := ctx.uctx
	ctx.uctx = unsafe { nil }
	return fiber
}

// context_release_dead deletes a fiber returned by context_detach_dead.
fn context_release_dead(fiber voidptr) {
	if fiber != unsafe { nil } {
		C.DeleteFiber(fiber)
	}
}

// current_fiber returns the fiber the calling thread is currently executing on.
pub fn current_fiber() voidptr {
	return C.GetCurrentFiber()
}

// context_destroy deletes an inactive native fiber owned by ctx, if any.
// The currently running fiber and converted thread fibers must not be destroyed.
pub fn context_destroy(mut ctx Context) {
	if ctx.uctx != unsafe { nil } && !ctx.is_thread_fiber {
		C.DeleteFiber(ctx.uctx)
		ctx.uctx = unsafe { nil }
	}
}

// convert_thread_to_fiber must be called once per OS thread before using fibers.
// If other code already made the thread a fiber, it returns that fiber, with
// `is_thread_fiber` false, since the thread is not ours to convert back.
pub fn convert_thread_to_fiber() Context {
	fiber := C.ConvertThreadToFiber(unsafe { nil })
	if fiber != unsafe { nil } {
		return Context{
			uctx:            fiber
			is_thread_fiber: true
			owner_thread:    C.GetCurrentThreadId()
		}
	}
	err := C.GetLastError()
	if err != error_already_fiber {
		panic('goroutines: ConvertThreadToFiber failed, error code ${err}')
	}
	// GetCurrentFiber is only valid on a thread that is a fiber, which is the case here.
	return Context{
		uctx:         C.GetCurrentFiber()
		owner_thread: C.GetCurrentThreadId()
	}
}

// convert_fiber_to_thread undoes convert_thread_to_fiber when the scheduler of this
// thread stops. It does nothing for a thread that was already a fiber.
fn convert_fiber_to_thread(ctx Context) {
	if ctx.is_thread_fiber && convert_fiber_to_thread_dynamic() == 0 {
		panic('goroutines: ConvertFiberToThread failed, error code ${C.GetLastError()}')
	}
}
