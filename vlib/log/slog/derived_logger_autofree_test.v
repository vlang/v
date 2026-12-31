// vtest build: !sanitize-memory-gcc && !sanitize-address-gcc && !sanitize-address-clang
// vtest vflags: -autofree
module slog

import context
import io

struct AutofreeCapture {
mut:
	buf []u8
}

fn (mut c AutofreeCapture) write(data []u8) !int {
	c.buf << data
	return data.len
}

// Derived loggers share the handler and context of their parent instead of
// copying the interface values, which -autofree cannot clone.
fn test_derived_loggers_compile_and_log_with_autofree() {
	mut cap := &AutofreeCapture{}
	l := new_logger(new_json_handler(io.Writer(cap), HandlerOptions{}))
	l.with(str_attr('req', 'r1')).with_group('sub').warn('w', float_attr('f', 1.5))
	l.with_attrs([int_attr('n', 1)]).with_context(context.background()).warn('c')
	l.with_group('g').warn_context(context.background(), 'd', bool_attr('ok', true))
	out := cap.buf.bytestr()
	assert out.contains('"msg":"w","req":"r1","sub":{"f":1.5}}'), out
	assert out.contains('"msg":"c","n":1}'), out
	assert out.contains('"msg":"d","g":{"ok":true}}'), out
}

// SampledHandler and AsyncHandler keep their inner handler behind a pointer,
// so wrapping and deriving them compiles and works with -autofree too.
fn test_wrapping_handlers_compile_and_log_with_autofree() {
	mut cap := &AutofreeCapture{}
	jh := new_json_handler(io.Writer(cap), HandlerOptions{})
	async_h := new_async_handler(new_sampled_handler(jh, 2), 8)
	l := new_logger(async_h)
	l.warn('skipped')
	l.warn('kept')
	// a derived handler samples with its own counter
	req := l.with(str_attr('req', 'r1')).with_group('g')
	req.warn('skipped2', int_attr('n', 1))
	req.warn('kept2', int_attr('n', 2))
	async_h.close()
	out := cap.buf.bytestr()
	assert out.contains('"msg":"kept"}'), out
	assert out.contains('"msg":"kept2","req":"r1","g":{"n":2}}'), out
	assert !out.contains('skipped'), out
}

fn test_reusing_inherited_attributes_with_autofree() {
	mut cap := &AutofreeCapture{}
	l := new_logger(new_json_handler(io.Writer(cap), HandlerOptions{}))
	child := l.with(str_attr('req', 'r1')).with_group('sub').with(int_attr('n', 2))
	child.warn('first')
	child.warn('second')
	out := cap.buf.bytestr()
	assert out.count('"req":"r1","sub":{"n":2}') == 2, out
}
