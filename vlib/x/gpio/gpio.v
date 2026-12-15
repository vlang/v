module gpio

import time

// gpio gives access to GPIO lines through the Linux GPIO character device
// (/dev/gpiochipN). Only Linux is implemented; on other platforms every
// operation returns an error.

// Direction is the direction of a GPIO line.
pub enum Direction {
	input
	output
}

// Edge selects which transitions of a line are reported as events.
pub enum Edge {
	none
	rising
	falling
	both
}

// Bias is the internal pull resistor setting of a line.
pub enum Bias {
	as_is
	pull_up
	pull_down
}

// LineConfig describes the line to request and how it should behave.
@[params]
pub struct LineConfig {
pub:
	// offset is the line offset on the chip, as numbered by /dev/gpiochipN.
	offset u32
	// direction is the requested direction of the line.
	direction Direction = .input
	// edge selects the transitions reported by `Line.wait_event`; it requires
	// an input line.
	edge Edge = .none
	// bias is the requested pull resistor setting.
	bias Bias = .as_is
	// active_low inverts the logical value of the line.
	active_low bool
	// initial_value is the logical value driven on an output line when it is
	// requested.
	initial_value bool
}

// LineEvent is an edge transition reported by `Line.wait_event`.
pub struct LineEvent {
pub:
	// offset is the line offset on the chip.
	offset u32
	// timestamp_ns is the kernel timestamp of the event, in nanoseconds.
	timestamp_ns u64
	// edge is the transition that happened.
	edge Edge
}

// Chip is an open GPIO character device.
pub struct Chip {
pub mut:
	fd   int = -1
	path string
}

// Line is a line requested from a Chip. The kernel gives it its own file
// descriptor, so it stays valid after the chip is closed.
pub struct Line {
pub mut:
	fd     int = -1
	offset u32
}

const err_unsupported = 'gpio: only the Linux GPIO character device is supported'

// Linux GPIO v2 line flag bits, mirrored from <linux/gpio.h> so the encoding
// stays testable on every platform.
const flag_active_low = u64(1) << 1
const flag_input = u64(1) << 2
const flag_output = u64(1) << 3
const flag_edge_rising = u64(1) << 4
const flag_edge_falling = u64(1) << 5
const flag_bias_pull_up = u64(1) << 8
const flag_bias_pull_down = u64(1) << 9

// flags encodes the configuration as Linux GPIO v2 line flags.
fn (c LineConfig) flags() u64 {
	mut flags := if c.direction == .output { flag_output } else { flag_input }
	if c.active_low {
		flags |= flag_active_low
	}
	match c.edge {
		.rising {
			flags |= flag_edge_rising
		}
		.falling {
			flags |= flag_edge_falling
		}
		.both {
			flags |= flag_edge_rising | flag_edge_falling
		}
		.none {}
	}
	match c.bias {
		.pull_up {
			flags |= flag_bias_pull_up
		}
		.pull_down {
			flags |= flag_bias_pull_down
		}
		.as_is {}
	}
	return flags
}

// validate reports configurations that the kernel cannot accept.
fn (c LineConfig) validate() ! {
	if c.edge != .none && c.direction != .input {
		return error('gpio: edge detection requires an input line')
	}
}

// edge_from_event_id maps a Linux GPIO v2 line event id to an Edge.
fn edge_from_event_id(id u32) !Edge {
	if id == 1 {
		return .rising
	}
	if id == 2 {
		return .falling
	}
	return error('gpio: unknown line event id ${id}')
}

// poll_timeout_ms converts a wait timeout to poll(2) milliseconds. A negative
// timeout means wait forever, and positive sub-millisecond timeouts round up
// so they do not turn into a busy poll.
fn poll_timeout_ms(timeout time.Duration) int {
	if timeout < 0 {
		return -1
	}
	mut ms := timeout.milliseconds()
	if ms == 0 && timeout > 0 {
		ms = 1
	}
	if ms > 2147483647 {
		ms = 2147483647
	}
	return int(ms)
}

fn remaining_poll_ms(timeout time.Duration, elapsed time.Duration) int {
	if timeout < 0 { return -1 }
	if elapsed >= timeout { return 0 }
	return poll_timeout_ms(timeout - elapsed)
}

// A poller returns false only for EINTR. Use one clock for all retries.
fn wait_for_readable[T](mut poller T, timeout time.Duration) ! {
	started := time.new_stopwatch()
	mut timeout_ms := poll_timeout_ms(timeout)
	for {
		if poller.poll_once(timeout_ms)! {
			return
		}
		timeout_ms = remaining_poll_ms(timeout, started.elapsed())
		if timeout_ms == 0 {
			return error('gpio: timed out waiting for a line event')
		}
	}
}
