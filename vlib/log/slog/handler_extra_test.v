module slog

import context
import io
import time

struct ExtraCapture {
mut:
	buf []u8
}

fn (mut c ExtraCapture) write(data []u8) !int {
	c.buf << data
	return data.len
}

fn iattr(k string, v i64) Attr {
	return Attr{ key: k, value: v }
}

fn test_sampled_handler_every_third() {
	mut cap := &ExtraCapture{}
	inner := new_text_handler(io.Writer(cap), HandlerOptions{ color: false })
	sampled := new_sampled_handler(inner, 3)
	l := new_logger(sampled)
	for i in 0 .. 9 {
		l.info('tick')
	}
	assert cap.buf.bytestr().trim_space().count('\n') + 1 == 3
}

fn test_async_handler_flushes_on_close() {
	mut cap := &ExtraCapture{}
	inner := new_text_handler(io.Writer(cap), HandlerOptions{ color: false })
	async_h := new_async_handler(inner, 50)
	l := new_logger(async_h)
	for i in 0 .. 50 {
		l.info('async', iattr('i', i))
	}
	async_h.close()
	assert cap.buf.bytestr().trim_space().count('\n') + 1 == 50
	// close is idempotent
	async_h.close()
}

fn test_async_handler_close_is_quick() {
	mut cap := &ExtraCapture{}
	async_h := new_async_handler(new_discard_handler(), 8)
	l := new_logger(async_h)
	for i in 0 .. 20 {
		l.info('x')
	}
	watch := time.new_stopwatch()
	async_h.close()
	assert watch.elapsed() < 2 * time.second
	assert cap.buf.len == 0
}

// CtxCapture records the value it sees under the `trace` context key.
struct CtxCapture {
mut:
	seen []string
}

fn (h &CtxCapture) enabled(_ Level) bool {
	return true
}

fn (h &CtxCapture) handle(ctx context.Context, _ Record) ! {
	mut self := unsafe { h }
	if v := ctx.value('trace') {
		if v is string {
			self.seen << v
		} else {
			self.seen << '<non-string>'
		}
	} else {
		self.seen << '<missing>'
	}
}

fn (h &CtxCapture) with_attrs(_ []Attr) Handler {
	return h
}

fn (h &CtxCapture) with_group(_ string) Handler {
	return h
}

fn (h &CtxCapture) set_level(_ Level) {}

fn test_async_handler_preserves_context() {
	mut cap := &CtxCapture{ seen: []string{cap: 2} }
	async_h := new_async_handler(cap, 2)
	l := new_logger(async_h)
	ctx := context.with_value(context.background(), 'trace', 'abc')
	l.info_context(ctx, 'with ctx')
	l.with_context(context.with_value(context.background(), 'trace', 'xyz')).info('via logger')
	async_h.close()
	assert cap.seen == ['abc', 'xyz']
}

fn test_async_handler_derived_shares_worker() {
	mut cap := &ExtraCapture{}
	inner := new_text_handler(io.Writer(cap), HandlerOptions{ color: false })
	async_h := new_async_handler(inner, 3)
	l := new_logger(async_h)
	rl := l.with(iattr('req', 1))
	gl := l.with_group('g')
	rl.info('derived')
	gl.info('grouped')
	l.info('root')
	// Closing only the root handler must flush the derived loggers' records
	// too: they share one worker and queue.
	async_h.close()
	out := cap.buf.bytestr().trim_space()
	assert out.count('\n') + 1 == 3
	assert out.contains('derived')
	assert out.contains('req')
	assert out.contains('grouped')
	assert out.contains('root')
	// The closed state is shared as well: records logged after close are
	// dropped, and closing again is a no-op.
	rl.info('late')
	async_h.close()
	assert cap.buf.bytestr().trim_space() == out
}

struct AdmittedCapture {
	ready chan bool
mut:
	buf []u8
}

fn (mut c AdmittedCapture) write(data []u8) !int {
	c.ready <- true
	c.buf << data
	return data.len
}

fn test_async_handler_close_waits_for_admitted() {
	mut cap := &AdmittedCapture{ ready: chan bool{cap: 1} }
	inner := new_text_handler(io.Writer(cap), HandlerOptions{ color: false })
	async_h := new_async_handler(inner, 0)
	producer := spawn async_h.handle(context.background(), Record{
		level: .info
		msg:   'admitted'
	})
	// The worker entering write proves it received the unbuffered send.
	select {
		_ := <-cap.ready {
		}
		2 * time.second {
			panic('worker did not receive the admitted record')
		}
	}
	async_h.close()
	producer.wait()!
	assert cap.buf.bytestr().contains('admitted')
}

// ReentrantInner calls back into the sampled handler under test, mirroring
// what a ReplaceAttr callback that logs through the same logger does: the
// inner handler runs while the sampler decides, and re-enters the sampler.
struct ReentrantInner {
mut:
	outer Handler
	seen  []string
}

fn (h &ReentrantInner) enabled(_ Level) bool {
	return true
}

fn (h &ReentrantInner) handle(ctx context.Context, r Record) ! {
	mut self := unsafe { h }
	self.seen << r.msg
	if self.seen.len == 1 {
		h.outer.handle(ctx, r) or {}
	}
}

fn (h &ReentrantInner) with_attrs(_ []Attr) Handler {
	return h
}

fn (h &ReentrantInner) with_group(_ string) Handler {
	return h
}

fn (h &ReentrantInner) set_level(_ Level) {}

fn test_sampled_handler_reentrant_inner_handle() {
	mut inner := &ReentrantInner{
		outer: new_discard_handler()
		seen:  []string{cap: 2}
	}
	sampled := new_sampled_handler(inner, 1)
	inner.outer = sampled
	l := new_logger(sampled)
	l.info('outer')
	assert inner.seen == ['outer', 'outer']
}
