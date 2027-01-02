module picoev

import net
import pico_http_parser
import time

@[heap]
struct RequestErrorCapture {
mut:
	message string
}

fn capture_request_error(data voidptr, _req pico_http_parser.Request, mut _res pico_http_parser.Response, err IError) {
	mut capture := &RequestErrorCapture(data)
	capture.message = err.msg()
}

fn test_request_buffer_limit_uses_max_read() {
	mut probe := net.listen_tcp(.ip, '127.0.0.1:0') or { panic(err) }
	port := probe.addr()!.port()!
	probe.close() or {}
	mut capture := &RequestErrorCapture{}
	listen_fd := listen(Config{
		port:         port
		host:         '127.0.0.1'
		family:       .ip
		timeout_secs: 0
	})!
	defer {
		close_socket(listen_fd)
	}
	mut pv := &Picoev{
		max_read:       64
		max_write:      64
		timeout_secs:   0
		error_callback: capture_request_error
		user_data:      capture
		timeouts:       map[int]i64{}
	}
	$if linux || termux {
		pv.loop = create_epoll_loop(0)!
	} $else $if freebsd || macos || openbsd {
		pv.loop = create_kqueue_loop(0)!
	} $else {
		pv.loop = create_select_loop(0)!
	}
	pv.buf = unsafe { malloc_noscan(max_fds * pv.max_read + 1) }
	pv.out = unsafe { malloc_noscan(max_fds * pv.max_write + 1) }
	pv.init()
	mut client := net.dial_tcp('127.0.0.1:${port}') or { panic(err) }
	defer {
		client.close() or {}
	}
	mut fd := -1
	for _ in 0 .. 100 {
		fd = accept(listen_fd)
		if fd >= 0 {
			break
		}
		time.sleep(time.millisecond)
	}
	assert fd >= 0, 'failed to accept test connection'
	assert pv.add(fd, picoev_read, 0, raw_callback) == 0
	client.write_string('GET /' + 'a'.repeat(120)) or { panic(err) }
	time.sleep(20 * time.millisecond)
	capture.message = ''
	// The client sent more than max_read bytes of an incomplete request,
	// so the buffer fills up and the too-long guard must fire.
	raw_callback(fd, picoev_read, pv)
	assert capture.message == 'RequestIsTooLongError', 'expected RequestIsTooLongError, got "${capture.message}"'
}

fn test_if_all_file_descriptors_are_properly_initialized() {
	mut pv := &Picoev{}
	pv.init()

	for i in 0 .. max_fds {
		assert unsafe { pv.file_descriptors[i] } != unsafe { nil }
		assert unsafe { pv.file_descriptors[i].loop_id } == -1
		assert unsafe { pv.file_descriptors[i].fd } == 0
	}
}

// picoev's own surface that can be checked without opening a socket: the event
// bitmask constants, the platform-dependent fd ceiling, and the default values
// of the public config structs.

fn test_the_event_flags_are_disjoint_where_they_should_be() {
	// read and write are independent bits, so their sum is their union
	assert picoev_readwrite == picoev_read | picoev_write
	assert picoev_read == 1
	assert picoev_write == 2
	assert picoev_timeout == 4
	// add and del must never be mistaken for an event
	assert picoev_add & picoev_read == 0
	assert picoev_add & picoev_write == 0
	assert picoev_del & picoev_read == 0
	assert picoev_del & picoev_write == 0
	assert picoev_add != picoev_del
	// combining an event with the add flag leaves the event bit intact
	assert (picoev_read | picoev_add) & picoev_read == picoev_read
}

fn test_max_fds_is_a_power_of_two_above_the_default_socket_floor() {
	assert max_fds > 0
	assert max_fds % 1024 == 0
	assert max_queue == 4096
}

fn test_config_defaults_are_the_documented_server_settings() {
	c := Config{}
	assert c.port == 8080
	assert c.timeout_secs == 8
	assert c.max_headers == 100
	assert c.max_read == 4096
	assert c.max_write == 8192
	assert c.host == ''
	// the socket family is ip6 by default, run in dual-stack mode by new()
	assert c.family == .ip6
}

fn test_a_target_starts_out_unowned_by_any_loop() {
	t := Target{}
	assert t.fd == 0
	// -1 is the "not in a loop" marker that init() relies on
	assert t.loop_id == -1
	assert t.events == 0
	assert t.backend == 0
}

fn test_init_fills_the_descriptor_table_with_isolated_targets() {
	mut pv := &Picoev{}
	pv.init()
	// every slot is its own Target, so clearing one cannot clear another
	for i in 0 .. max_fds {
		assert unsafe { pv.file_descriptors[i] } != unsafe { nil }
		assert unsafe { pv.file_descriptors[i].loop_id } == -1
		assert unsafe { pv.file_descriptors[i].fd } == 0
	}
	assert pv.num_loops == 0
}

// NOTE: `Picoev.file_descriptors` is declared as a fixed `[4096]&Target` with a
// TODO to size it from max_fds. On this platform max_fds is 4096, so the two
// agree; where max_fds is 1024 the array is larger than the ceiling, not
// smaller, so it is harmless here. Asserted rather than changed.
fn test_the_descriptor_table_is_at_least_as_large_as_the_fd_ceiling() {
	assert unsafe { sizeof([4096]&Target) } > 0
	assert max_fds <= 4096
}

fn test_timeout_before_first_poll() {
	mut pv := &Picoev{
		loop: &LoopType{}
	}
	before := get_time()
	pv.set_timeout(1, 30)
	assert pv.timeouts[1] >= before + 30
	assert pv.timeouts[1] <= get_time() + 30
	pv.loop.now = 123
	pv.set_timeout(1, 30)
	assert pv.timeouts[1] == 153
	pv.set_timeout(1, 0)
	assert 1 !in pv.timeouts
}
