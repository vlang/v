module gpio

import time

fn test_enum_values() {
	assert int(Direction.input) == 0
	assert int(Direction.output) == 1
	assert int(Edge.none) == 0
	assert int(Edge.rising) == 1
	assert int(Edge.falling) == 2
	assert int(Edge.both) == 3
	assert int(Bias.as_is) == 0
	assert int(Bias.pull_up) == 1
	assert int(Bias.pull_down) == 2
}

fn test_line_config_defaults() {
	c := LineConfig{}
	assert c.offset == 0
	assert c.direction == .input
	assert c.edge == .none
	assert c.bias == .as_is
	assert !c.active_low
	assert !c.initial_value
}

fn test_line_config_flags() {
	assert LineConfig{}.flags() == flag_input
	assert LineConfig{ direction: .output }.flags() == flag_output
	assert LineConfig{ active_low: true }.flags() == flag_input | flag_active_low
	assert LineConfig{ edge: .rising }.flags() == flag_input | flag_edge_rising
	assert LineConfig{ edge: .falling }.flags() == flag_input | flag_edge_falling
	assert LineConfig{ edge: .both }.flags() == flag_input | flag_edge_rising | flag_edge_falling
	assert LineConfig{ bias: .pull_up }.flags() == flag_input | flag_bias_pull_up
	assert LineConfig{ bias: .pull_down }.flags() == flag_input | flag_bias_pull_down
}

fn test_line_config_validate() {
	LineConfig{}.validate() or { assert false, err.msg() }
	LineConfig{ edge: .rising }.validate() or { assert false, err.msg() }
	LineConfig{ direction: .output, initial_value: true }.validate() or { assert false, err.msg() }

	mut msg := ''
	LineConfig{ direction: .output, edge: .both }.validate() or { msg = err.msg() }
	assert msg == 'gpio: edge detection requires an input line'
}

fn test_edge_from_event_id() {
	assert (edge_from_event_id(1) or { panic(err) }) == .rising
	assert (edge_from_event_id(2) or { panic(err) }) == .falling

	mut msg := ''
	edge_from_event_id(3) or { msg = err.msg() }
	assert msg == 'gpio: unknown line event id 3'
}

fn test_poll_timeout_ms() {
	assert poll_timeout_ms(-time.second) == -1
	assert poll_timeout_ms(0) == 0
	assert poll_timeout_ms(500 * time.microsecond) == 1
	assert poll_timeout_ms(1500 * time.microsecond) == 1
	assert poll_timeout_ms(2 * time.second) == 2000
	assert poll_timeout_ms(time.Duration(9223372036854775807)) == 2147483647
}

fn test_open_chip_error() {
	open_chip('/dev/gpiochip-does-not-exist') or {
		$if linux {
			assert err.msg().starts_with('gpio: cannot open')
		} $else {
			assert err.msg() == err_unsupported
		}
		return
	}
	assert false, 'open_chip must fail for a missing device'
}

fn test_default_platform_errors() {
	$if !linux {
		mut chip := Chip{}
		mut line := Line{}
		mut msg := ''
		chip.request_line(LineConfig{}) or { msg = err.msg() }
		assert msg == err_unsupported, msg
		msg = ''
		line.get() or { msg = err.msg() }
		assert msg == err_unsupported, msg
		msg = ''
		line.set([true]) or { msg = err.msg() }
		assert msg == err_unsupported, msg
		msg = ''
		line.wait_event(time.Duration(0)) or { msg = err.msg() }
		assert msg == err_unsupported, msg
		msg = ''
		line.close() or { msg = err.msg() }
		assert msg == err_unsupported, msg
		msg = ''
		chip.close() or { msg = err.msg() }
		assert msg == err_unsupported, msg
	}
}

fn test_interrupted_poll_remaining_time() {
	assert remaining_poll_ms(-time.second, time.second) == -1
	assert remaining_poll_ms(time.second, 400 * time.millisecond) == 600
	assert remaining_poll_ms(time.second, 2 * time.second) == 0
}

struct InterruptedPoller {
mut:
	timeouts []int
}

fn (mut p InterruptedPoller) poll_once(timeout_ms int) !bool {
	p.timeouts << timeout_ms
	return p.timeouts.len == 3
}

fn test_interrupted_poll_retries_until_readable() ! {
	mut poller := InterruptedPoller{}
	wait_for_readable(mut poller, time.minute)!
	assert poller.timeouts.len == 3
	assert poller.timeouts[0] == 60000
	assert poller.timeouts[1] <= poller.timeouts[0]
	assert poller.timeouts[2] <= poller.timeouts[1]
	assert poller.timeouts[2] > 0
	mut indefinite := InterruptedPoller{}
	wait_for_readable(mut indefinite, -time.second)!
	assert indefinite.timeouts == [-1, -1, -1]
}

fn test_interrupted_zero_timeout_poll_does_not_retry() {
	mut poller := InterruptedPoller{}
	wait_for_readable(mut poller, 0) or {
		assert err.msg().contains('timed out')
		assert poller.timeouts == [0]
		return
	}
	assert false
}
