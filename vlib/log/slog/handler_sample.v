// SampledHandler drops records according to a sampling policy.
module slog

import context
import rand
import sync

// SampledHandler forwards only a fraction of records to its inner handler.
// Sampling is deterministic by default: one record in every `every` records is
// emitted. Set `random` to use a probabilistic decision instead.
pub struct SampledHandler {
	// inner is held behind a pointer (see HandlerRef), so it is shared instead
	// of copying an interface value, which -autofree cannot clone.
	inner &HandlerRef
mut:
	mu      &sync.Mutex = sync.new_mutex()
	counter int
	every   int
	random  bool
}

// new_sampled_handler returns a handler that logs one record in every `every`.
pub fn new_sampled_handler(inner Handler, every int) &SampledHandler {
	if every < 1 {
		return &SampledHandler{
			inner: &HandlerRef{
				handler: inner
			}
			every: 1
		}
	}
	return &SampledHandler{
		inner: &HandlerRef{
			handler: inner
		}
		every: every
	}
}

// new_random_sampled_handler returns a handler that logs each record with
// probability `1 / every`.
pub fn new_random_sampled_handler(inner Handler, every int) &SampledHandler {
	mut h := new_sampled_handler(inner, every)
	h.random = true
	return h
}

pub fn (h &SampledHandler) enabled(level Level) bool {
	return h.inner.handler.enabled(level)
}

pub fn (h &SampledHandler) handle(ctx context.Context, r Record) ! {
	mut self := unsafe { h }
	self.mu.lock()
	mut keep := false
	if self.random {
		keep = (rand.intn(self.every) or { 0 }) == 0
	} else {
		self.counter++
		keep = self.counter % self.every == 0
	}
	// Decide while holding the mutex, then release it before invoking the
	// inner handler: user callbacks such as ReplaceAttr may log re-entrantly
	// through this same handler, which would deadlock on a held mutex.
	inner := h.inner
	self.mu.unlock()
	if keep {
		inner.handler.handle(ctx, r) or {}
	}
}

pub fn (h &SampledHandler) with_attrs(attrs []Attr) Handler {
	return &SampledHandler{
		inner:  &HandlerRef{
			handler: h.inner.handler.with_attrs(attrs)
		}
		every:  h.every
		random: h.random
	}
}

pub fn (h &SampledHandler) with_group(name string) Handler {
	return &SampledHandler{
		inner:  &HandlerRef{
			handler: h.inner.handler.with_group(name)
		}
		every:  h.every
		random: h.random
	}
}

pub fn (h &SampledHandler) set_level(level Level) {
	h.inner.handler.set_level(level)
}
