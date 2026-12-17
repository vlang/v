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
