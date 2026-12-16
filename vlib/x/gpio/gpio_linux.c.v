module gpio

import os
import time

#include <linux/gpio.h>
#include <errno.h>
#include <fcntl.h>
#include <poll.h>
#include <unistd.h>

// The C declarations below mirror the GPIO v2 ABI in <linux/gpio.h>. V uses
// them to type check field access; the C compiler sees the kernel header's own
// definitions, so this module only relies on the fields it touches.

const gpio_max_name_size = 32
const gpio_v2_lines_max = 64
const gpio_v2_line_num_attrs_max = 10

struct C.gpio_v2_line_values {
	bits u64
	mask u64
}

struct C.gpio_v2_line_attribute {
	id      u32
	padding u32
	// values is the kernel union { flags; values; debounce_period_us }. Only
	// the 64 bit values member is used here.
	values u64
}

struct C.gpio_v2_line_config_attribute {
	attr C.gpio_v2_line_attribute
	mask u64
}

struct C.gpio_v2_line_config {
mut:
	flags     u64
	num_attrs u32
	padding   [5]u32
	attrs     [gpio_v2_line_num_attrs_max]C.gpio_v2_line_config_attribute
}

struct C.gpio_v2_line_request {
mut:
	offsets           [gpio_v2_lines_max]u32
	consumer          [gpio_max_name_size]u8
	config            C.gpio_v2_line_config
	num_lines         u32
	event_buffer_size u32
	padding           [5]u32
	fd                i32
}

struct C.gpio_v2_line_event {
	timestamp_ns u64
	id           u32
	offset       u32
	seqno        u32
	line_seqno   u32
	padding      [6]u32
}

struct C.pollfd {
	fd      i32
	events  i16
	revents i16
}

fn C.ioctl(fd i32, request u64, args ...voidptr) i32
fn C.open(path &char, flags i32, mode ...int) i32
fn C.close(fd i32) i32
fn C.read(fd i32, buf voidptr, count uint) int
fn C.poll(fds &C.pollfd, nfds u64, timeout i32) i32

// open_chip opens the GPIO character device at `path`, for example
// '/dev/gpiochip0'.
pub fn open_chip(path string) !&Chip {
	fd := C.open(&char(path.str), C.O_RDWR | C.O_CLOEXEC)
	if fd < 0 {
		return error('gpio: cannot open ${path}: ${os.posix_get_error_msg(C.errno)}')
	}
	return &Chip{
		fd:   fd
		path: path
	}
}

// request_line requests one line from the chip, configured as described by
// `config`.
pub fn (mut c Chip) request_line(config LineConfig) !&Line {
	if c.fd < 0 {
		return error('gpio: chip is closed')
	}
	config.validate()!
	mut request := C.gpio_v2_line_request{}
	request.offsets[0] = config.offset
	request.config.flags = config.flags()
	request.num_lines = 1
	if config.edge != .none {
		// Enough events that a short scheduling delay does not overflow the
		// kernel buffer.
		request.event_buffer_size = 16
	}
	if config.direction == .output {
		request.config.num_attrs = 1
		request.config.attrs[0].mask = 1
		request.config.attrs[0].attr.id = u32(C.GPIO_V2_LINE_ATTR_ID_OUTPUT_VALUES)
		request.config.attrs[0].attr.values = if config.initial_value {
			u64(1)
		} else {
			u64(0)
		}
	}
	consumer := 'v-gpio'
	for i in 0 .. consumer.len {
		request.consumer[i] = consumer[i]
	}
	if C.ioctl(c.fd, u64(C.GPIO_V2_GET_LINE_IOCTL), voidptr(&request)) < 0 {
		return error('gpio: cannot request line ${config.offset} from ${c.path}: ${os.posix_get_error_msg(C.errno)}')
	}
	if request.fd < 0 {
		return error('gpio: the kernel returned an invalid line file descriptor')
	}
	return &Line{
		fd:     int(request.fd)
		offset: config.offset
	}
}

// get returns the current logical value of the requested line.
pub fn (mut l Line) get() ![]bool {
	if l.fd < 0 {
		return error('gpio: line is closed')
	}
	values := C.gpio_v2_line_values{
		mask: 1
	}
	if C.ioctl(l.fd, u64(C.GPIO_V2_LINE_GET_VALUES_IOCTL), voidptr(&values)) < 0 {
		return error('gpio: cannot read line ${l.offset}: ${os.posix_get_error_msg(C.errno)}')
	}
	return [(values.bits & 1) == 1]
}

// set drives the requested output line. Exactly one value is expected, since
// request_line requests one line.
pub fn (mut l Line) set(values []bool) ! {
	if l.fd < 0 {
		return error('gpio: line is closed')
	}
	if values.len != 1 {
		return error('gpio: expected exactly one value for the requested line, got ${values.len}')
	}
	line_values := C.gpio_v2_line_values{
		bits: if values[0] { u64(1) } else { u64(0) }
		mask: 1
	}
	if C.ioctl(l.fd, u64(C.GPIO_V2_LINE_SET_VALUES_IOCTL), voidptr(&line_values)) < 0 {
		return error('gpio: cannot set line ${l.offset}: ${os.posix_get_error_msg(C.errno)}')
	}
}

struct LinePoller {
	fd int
}

fn (p LinePoller) poll_once(timeout_ms int) !bool {
	mut pfd := C.pollfd{
		fd:     p.fd
		events: i16(C.POLLIN)
	}
	rc := C.poll(&pfd, 1, timeout_ms)
	if rc < 0 {
		code := C.errno
		if code == C.EINTR {
			return false
		}
		return error('gpio: poll failed: ${os.posix_get_error_msg(code)}')
	}
	if rc == 0 {
		return error('gpio: timed out waiting for a line event')
	}
	if pfd.revents & i16(C.POLLIN) != 0 {
		return true
	}
	if pfd.revents & i16(C.POLLHUP) != 0 {
		return error('gpio: line disconnected')
	}
	return error('gpio: poll returned no readable event (revents=${pfd.revents})')
}

// wait_event waits up to `timeout` for an edge event on the line. A negative
// timeout waits indefinitely.
pub fn (mut l Line) wait_event(timeout time.Duration) !LineEvent {
	if l.fd < 0 {
		return error('gpio: line is closed')
	}
	mut poller := LinePoller{ fd: l.fd }
	wait_for_readable(mut poller, timeout)!
	mut event := C.gpio_v2_line_event{}
	n := C.read(l.fd, voidptr(&event), uint(sizeof(C.gpio_v2_line_event)))
	if n < 0 {
		return error('gpio: cannot read line event: ${os.posix_get_error_msg(C.errno)}')
	}
	if n != sizeof(C.gpio_v2_line_event) {
		return error('gpio: short read of a line event (${n} bytes)')
	}
	return LineEvent{
		offset:       event.offset
		timestamp_ns: event.timestamp_ns
		edge:         edge_from_event_id(event.id)!
	}
}

// close releases the requested line.
pub fn (mut l Line) close() ! {
	if l.fd < 0 {
		return error('gpio: line is already closed')
	}
	fd := l.fd
	l.fd = -1
	if C.close(fd) < 0 {
		return error('gpio: cannot close line: ${os.posix_get_error_msg(C.errno)}')
	}
}

// close releases the chip.
pub fn (mut c Chip) close() ! {
	if c.fd < 0 {
		return error('gpio: chip is already closed')
	}
	fd := c.fd
	c.fd = -1
	if C.close(fd) < 0 {
		return error('gpio: cannot close chip: ${os.posix_get_error_msg(C.errno)}')
	}
}
