// This module defines the Context type, which carries deadlines, cancellation signals,
// and other request-scoped values across API boundaries and between processes.
// Based on:   https://github.com/golang/go/tree/master/src/context
// Last commit: https://github.com/golang/go/commit/52bf14e0e8bdcd73f1ddfb0c4a1d0200097d3ba2
module context

import rand
import time

// cause_context_key is the value-context key used to store the cause in a CauseContext.
const cause_context_key = Key('context.CauseContext')

// CancelCauseFunc is a cancel function that accepts an optional cause error.
// Calling it with a non-none cause records that cause; calling it with none
// is equivalent to calling a plain CancelFn.
pub type CancelCauseFunc = fn (cause IError)

// A CauseContext wraps a CancelContext and records a cause error set via
// CancelCauseFunc. It implements the Context interface by delegating to the
// embedded CancelContext.
@[heap]
struct CauseContext {
	id       string
	deadline time.Time
mut:
	cancel_ctx CancelContext
}

// with_cancel_cause behaves like with_cancel but returns a CancelCauseFunc
// instead of a CancelFn. Calling the returned function with a non-none error
// records that error as the cause, retrievable via cause(ctx). Calling it with
// none is identical to a plain cancel. Cancel does not wait for propagation
// workers; wait on done() with `select` to observe cancellation.
//
// For example:
// ```v ignore
// mut bg := context.background()
// mut ctx, cancel := context.with_cancel_cause(mut bg)
// defer { cancel(none) }
// cancel(my_err)
// assert context.cause(ctx).str() == my_err.str()
// ```
pub fn with_cancel_cause(mut parent Context) (Context, CancelCauseFunc) {
	id := rand.uuid_v4()
	inner := new_cancel_context(parent)
	mut ctx := &CauseContext{
		id:         id
		cancel_ctx: inner
	}
	propagate_cancel(mut parent, mut ctx)
	cancel_fn := fn [mut ctx] (cause IError) {
		ctx.cancel_with_cause(true, canceled, cause)
	}
	return Context(ctx), CancelCauseFunc(cancel_fn)
}

// with_deadline_cause behaves like with_deadline but accepts a cause error that
// is recorded when the deadline fires (instead of the generic deadline_exceeded).
// If cancel is called before the deadline, that cancellation takes effect instead.
// Creation does not wait for the deadline; bound waits using done() and `select`.
pub fn with_deadline_cause(mut parent Context, d time.Time, deadline_cause IError) (Context, CancelFn) {
	if cur := parent.deadline() {
		if cur < d {
			return with_cancel(mut parent)
		}
	}
	inner := new_cancel_context(parent)
	id := rand.uuid_v4()
	mut ctx := &CauseContext{
		id:         id
		cancel_ctx: inner
		deadline:   d
	}
	propagate_cancel(mut parent, mut ctx)
	dur := d - time.now()
	if dur.nanoseconds() <= 0 {
		// deadline already passed
		ctx.cancel_with_cause(true, deadline_exceeded, deadline_cause)
		cancel_fn := fn [mut ctx] () {
			ctx.cancel_with_cause(true, canceled, canceled)
		}
		return Context(ctx), CancelFn(cancel_fn)
	}
	if ctx.err() is none {
		start_deadline_wait(ctx, dur, deadline_cause)
	}
	cancel_fn := fn [mut ctx] () {
		ctx.cancel_with_cause(true, canceled, canceled)
	}
	return Context(ctx), CancelFn(cancel_fn)
}

// with_timeout_cause is a convenience wrapper around with_deadline_cause using
// a relative duration instead of an absolute time. It does not sleep; waits on
// done() can be bounded to `timeout` with `select`.
pub fn with_timeout_cause(mut parent Context, timeout time.Duration, deadline_cause IError) (Context, CancelFn) {
	return with_deadline_cause(mut parent, time.now().add(timeout), deadline_cause)
}

// cause returns the cause of the context's cancellation.
// The first cancellation determines the cause. Children inherit a parent's
// cause unless they were canceled first. Canceling without an explicit cause
// records canceled or deadline_exceeded. A context not yet canceled returns none.
pub fn cause(ctx Context) IError {
	mut mctx := ctx
	if val := mctx.value(cancel_context_key) {
		match val {
			CancelContext {
				val.mutex.lock()
				c := val.cause
				val.mutex.unlock()
				return c
			}
			else {}
		}
	}
	return mctx.err()
}

// --- CauseContext implements Context and Canceler ---

// deadline returns the deadline for the context, or none if no deadline is set.
pub fn (ctx &CauseContext) deadline() ?time.Time {
	if ctx.deadline != time.Time{} {
		return ctx.deadline
	}
	return none
}

// done returns a channel that is closed when the context is canceled.
// Receiving from it blocks until cancellation or the deadline expires.
pub fn (mut ctx CauseContext) done() chan int {
	return ctx.cancel_ctx.done()
}

// err returns the error that canceled the context, or none if not canceled.
pub fn (mut ctx CauseContext) err() IError {
	return ctx.cancel_ctx.err()
}

// value returns the cause context itself when the key matches cause_context_key,
// otherwise delegates to the embedded cancel context.
pub fn (ctx &CauseContext) value(key Key) ?Any {
	if key == cause_context_key {
		return ctx
	}
	return ctx.cancel_ctx.value(key)
}

// str returns a string representation of the context (e.g. 'EmptyContext.with_cancel_cause').
pub fn (ctx &CauseContext) str() string {
	return context_name(ctx.cancel_ctx.context) + '.with_cancel_cause'
}

// cancel cancels the context. If remove_from_parent is true, it also removes
// this context from its parent's children list. The err is recorded as the cause.
pub fn (mut ctx CauseContext) cancel(remove_from_parent bool, err IError) {
	ctx.cancel_with_cause(remove_from_parent, err, err)
}

fn (mut ctx CauseContext) cancel_with_cause(remove_from_parent bool, err IError, cancellation_cause IError) {
	ctx.cancel_ctx.cancel_with_cause(false, err, cancellation_cause)
	if remove_from_parent {
		mut cc := &ctx.cancel_ctx.context
		remove_child(mut cc, ctx)
	}
}
