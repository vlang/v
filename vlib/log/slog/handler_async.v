// AsyncHandler moves formatting and I/O to a worker thread.
//
// Records, together with the context they were logged with, are queued and
// written by a single worker, so the caller never blocks on the underlying
// handler. Handlers derived with with_attrs/with_group share the worker and
// its queue with the handler they were derived from: closing any of them
// flushes every queued record and stops the shared worker. This makes records
// lossy on abrupt process exit: call close() to flush the queue before
// shutting down.
module slog

import context
import sync

// AsyncItem pairs a queued record with the handler that must receive it and
// the context it was logged with. Derived handlers share one queue, so the
// worker dispatches each record through the handler it was logged on.
struct AsyncItem {
	handler &HandlerRef
	ctx     context.Context
	record  Record
}

// AsyncShared is the worker and queue state shared by an AsyncHandler and
// every handler derived from it.
@[heap]
struct AsyncShared {
	queue chan AsyncItem
	stop  chan int
mut:
	mu      &sync.Mutex = sync.new_mutex()
	wg      &sync.WaitGroup
	pending &sync.WaitGroup
	closed  bool
}

// AsyncHandler queues records for a background writer.
pub struct AsyncHandler {
	// inner is held behind a pointer (see HandlerRef), so queued items share it
	// instead of copying an interface value, which -autofree cannot clone.
	inner  &HandlerRef
	shared &AsyncShared
}

// new_async_handler starts a worker that writes to `inner`.
pub fn new_async_handler(inner Handler, capacity int) &AsyncHandler {
	shared := &AsyncShared{
		queue:   chan AsyncItem{cap: capacity}
		stop:    chan int{}
		wg:      sync.new_waitgroup()
		pending: sync.new_waitgroup()
	}
	h := &AsyncHandler{
		inner:  &HandlerRef{
			handler: inner
		}
		shared: shared
	}
	shared.wg.add(1)
	spawn async_worker(h)
	return h
}

fn async_worker(h &AsyncHandler) {
	defer {
		h.shared.wg.done()
	}
	for {
		select {
			item := <-h.shared.queue {
				item.handler.handler.handle(item.ctx, item.record) or {}
			}
			_ := <-h.shared.stop {
				for {
					select {
						last := <-h.shared.queue {
							last.handler.handler.handle(last.ctx, last.record) or {}
						}
						else {
							return
						}
					}
				}
			}
		}
	}
}

pub fn (h &AsyncHandler) enabled(level Level) bool {
	return h.inner.handler.enabled(level)
}

pub fn (h &AsyncHandler) handle(ctx context.Context, r Record) ! {
	mut shared := unsafe { h.shared }
	shared.mu.lock()
	if shared.closed {
		shared.mu.unlock()
		return
	}
	// Admit this producer before releasing the mutex: close() waits for every
	// admitted producer, so the worker cannot exit while this send is still
	// outstanding.
	shared.pending.add(1)
	shared.mu.unlock()
	h.shared.queue <- AsyncItem{
		handler: h.inner
		ctx:     ctx
		record:  r
	}
	shared.pending.done()
}

// close stops the worker after draining the queue. It is safe to call more
// than once. The worker, the queue, and the closed flag are shared with every
// handler derived from this one, so closing any of them flushes all of their
// records.
pub fn (h &AsyncHandler) close() {
	mut shared := unsafe { h.shared }
	shared.mu.lock()
	if shared.closed {
		shared.mu.unlock()
		return
	}
	shared.closed = true
	shared.mu.unlock()
	// Wait for admitted producers to finish their send before stopping the
	// worker: every admitted record is then either already queued or about to
	// complete a rendezvous with the still-running worker, and the drain below
	// delivers all of them.
	shared.pending.wait()
	h.shared.stop <- 1
	shared.wg.wait()
}

pub fn (h &AsyncHandler) with_attrs(attrs []Attr) Handler {
	return &AsyncHandler{
		inner:  &HandlerRef{
			handler: h.inner.handler.with_attrs(attrs)
		}
		shared: h.shared
	}
}

pub fn (h &AsyncHandler) with_group(name string) Handler {
	return &AsyncHandler{
		inner:  &HandlerRef{
			handler: h.inner.handler.with_group(name)
		}
		shared: h.shared
	}
}

pub fn (h &AsyncHandler) set_level(level Level) {
	h.inner.handler.set_level(level)
}
