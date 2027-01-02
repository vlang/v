import os
import time
import net
import net.unix

const unix_test_timeout = $if windows { 25 * time.millisecond } $else { 8 * time.millisecond }
const unix_deadline_fallback_timeout = $if windows { 20 * time.millisecond } $else { 8 * time.millisecond }
const unix_deadline_probe_delay = 2 * unix_deadline_fallback_timeout

fn testsuite_begin() {
	// Relative socket names stay within sun_path even when the CI scratch path is long.
	os.chdir(os.vtmp_dir()) or { panic(err) }
}

fn unblock_accept_if_stuck(path string, done chan bool) {
	// Release accept if it ignored the configured timeout or deadline.
	select {
		_ := <-done {
			return
		}
		3 * time.second {
		}
	}
	mut client := unix.connect_stream(path) or { return }
	client.close() or {}
}

fn test_accept_honours_the_accept_timeout() ! {
	check_accept_timeout(false)!
}

fn test_accept_honours_the_accept_deadline() ! {
	check_accept_timeout(true)!
}

fn check_accept_timeout(use_deadline bool) ! {
	path := 'v_unix_accept_${use_deadline}_${os.getpid()}.sock'
	mut l := unix.listen_stream(path)!
	defer {
		l.close() or {}
		os.rm(path) or {}
	}
	done := chan bool{cap: 1}
	watchdog := spawn unblock_accept_if_stuck(path, done)
	timeout := unix_test_timeout
	sw := time.new_stopwatch()
	if use_deadline {
		l.set_accept_deadline(time.now().add(timeout))
	} else {
		l.set_accept_timeout(timeout)
	}
	timed_out := if mut conn := l.accept() {
		conn.close() or {}
		false
	} else {
		err.code() == net.err_timed_out_code
	}
	elapsed := sw.elapsed()
	done <- true
	watchdog.wait()
	assert timed_out, 'expected accept() to time out'
	// Windows timers tick about every 15.6 ms, so a wait may end up to one tick early
	// (a 25 ms timeout returned after 18 ms on CI).
	min_elapsed := $if windows { timeout - 16 * time.millisecond } $else { timeout * 4 / 5 }
	assert elapsed >= min_elapsed && elapsed < 2 * time.second, 'accept() returned after ${elapsed}, expected about ${timeout}'
}

// unblock_read_if_stuck writes to the peer of a read that ignored its timeout or deadline.
fn unblock_read_if_stuck(mut client unix.StreamConn, done chan bool) {
	select {
		_ := <-done {
			return
		}
		3 * time.second {
		}
	}
	client.write_string('late') or {}
}

fn check_read_timeout(use_deadline bool) ! {
	path := 'v_unix_read_${use_deadline}_${os.getpid()}.sock'
	mut l := unix.listen_stream(path)!
	defer {
		l.close() or {}
		os.rm(path) or {}
	}
	mut client := unix.connect_stream(path)!
	defer {
		client.close() or {}
	}
	mut server := l.accept()!
	defer {
		server.close() or {}
	}
	done := chan bool{cap: 1}
	watchdog := spawn unblock_read_if_stuck(mut client, done)
	timeout := unix_test_timeout
	if use_deadline {
		server.set_read_deadline(time.now().add(timeout))
	} else {
		server.set_read_timeout(timeout)
	}
	sw := time.new_stopwatch()
	mut buf := [8]u8{}
	timed_out := if _ := server.read(mut buf) {
		false
	} else {
		err.code() == net.err_timed_out_code
	}
	elapsed := sw.elapsed()
	done <- true
	watchdog.wait()
	assert timed_out, 'expected read() to time out'
	assert elapsed < 2 * time.second, 'read() returned after ${elapsed}, expected about ${timeout}'
}

// A read of a blocking socket whose peer sends nothing returns when its timeout expires.
fn test_read_honours_the_read_timeout() ! {
	check_read_timeout(false)!
}

// A read of a blocking socket whose peer sends nothing returns when its deadline expires.
fn test_read_honours_the_read_deadline() ! {
	check_read_timeout(true)!
}

// A read deadline takes precedence over the connection timeout.
fn test_a_read_deadline_wins_over_the_timeout() ! {
	path := 'v_unix_deadline_${os.getpid()}.sock'
	mut l := unix.listen_stream(path)!
	defer {
		l.close() or {}
		os.rm(path) or {}
	}
	mut c := unix.connect_stream(path)!
	defer {
		c.close() or {}
	}
	mut server := l.accept()!
	defer {
		server.close() or {}
	}
	timeout := unix_deadline_fallback_timeout / 2
	server.set_read_timeout(timeout)
	sw := time.new_stopwatch()
	server.set_read_deadline(time.now().add(6 * timeout))
	mut timed_out := false
	server.wait_for_read() or { timed_out = err.code() == net.err_timed_out_code }
	assert timed_out, 'expected the read deadline to expire'
	assert sw.elapsed() >= 4 * timeout, 'returned after ${sw.elapsed()}'
}

fn unix_connect_after_deadline_delay(path string) {
	time.sleep(unix_deadline_fallback_timeout)
	mut client := unix.connect_stream(path) or { panic(err) }
	client.close() or { panic(err) }
}

fn test_epoch_subsecond_accept_deadlines_are_due() ! {
	for nanosecond in [1, 999999999] {
		path := 'v_unix_epoch_${os.getpid()}_${nanosecond}.sock'
		mut listener := unix.listen_stream(path)!
		defer {
			listener.close() or {}
			os.rm(path) or {}
		}
		listener.set_accept_deadline(time.unix_nanosecond(0, nanosecond))
		// Queue a connection so an incorrectly infinite wait returns immediately.
		mut client := unix.connect_stream(path)!
		defer {
			client.close() or {}
		}
		mut timed_out := false
		listener.wait_for_accept() or {
			assert err.code() == net.err_timed_out.code()
			timed_out = true
		}
		assert timed_out, 'expired deadline waited for a connection'
	}
}

fn check_unset_accept_deadline(i int, deadline time.Time) ! {
	path := 'v_unix_unset_${os.getpid()}_${i}.sock'
	mut listener := unix.listen_stream(path)!
	defer {
		listener.close() or {}
		os.rm(path) or {}
	}
	listener.set_accept_timeout(net.no_timeout)
	listener.set_accept_deadline(deadline)
	connector := spawn unix_connect_after_deadline_delay(path)
	listener.wait_for_accept()!
	connector.wait()
}

fn test_unset_accept_deadlines_allow_waiting_without_a_timeout() ! {
	mut checks := []thread !{cap: 2}
	for i, deadline in [time.Time{}, time.unix(0)] {
		checks << spawn check_unset_accept_deadline(i, deadline)
	}
	checks.wait()!
}

fn unix_write_after_deadline_delay(path string, read_ready chan bool) ! {
	time.sleep(unix_deadline_probe_delay)
	mut client := unix.connect_stream(path)!
	defer {
		client.close() or {}
	}
	select {
		_ := <-read_ready {
		}
		2 * time.second {
			return error('Unix stream reader did not become ready')
		}
	}
	time.sleep(unix_deadline_probe_delay)
	client.write_string('future')!
}

fn test_far_future_unix_deadlines_allow_delayed_readiness() ! {
	deadline := time.parse_iso8601('9999-12-31T23:59:59Z')!
	path := 'v_unix_future_${os.getpid()}.sock'
	mut listener := unix.listen_stream(path)!
	defer {
		listener.close() or {}
		os.rm(path) or {}
	}
	listener.set_accept_timeout(unix_deadline_fallback_timeout)
	listener.set_accept_deadline(deadline)
	read_ready := chan bool{cap: 1}
	writer := spawn unix_write_after_deadline_delay(path, read_ready)
	listener.wait_for_accept()!
	mut server := listener.accept()!
	defer {
		server.close() or {}
	}
	server.set_read_timeout(unix_deadline_fallback_timeout)
	server.set_read_deadline(deadline)
	read_ready <- true
	server.wait_for_read()!
	mut buf := [16]u8{}
	read := server.read(mut buf)!
	writer.wait()!
	assert buf[..read].bytestr() == 'future'
	assert listener.accept_deadline()! == deadline
	assert server.read_deadline()! == deadline
}

// Close the peer after the test or if a blocking send ignores its timeout.
fn unblock_write_if_stuck(mut server unix.StreamConn, done chan bool) {
	select {
		_ := <-done {
		}
		3 * time.second {
		}
	}
	server.close() or {}
}

fn check_write_timeout(use_deadline bool) ! {
	path := 'v_unix_write_${use_deadline}_${os.getpid()}.sock'
	mut listener := unix.listen_stream(path)!
	defer {
		listener.close() or {}
		os.rm(path) or {}
	}
	mut client := unix.connect_stream(path)!
	defer {
		client.close() or {}
	}
	$if !windows {
		client.sock.set_option_int(.send_buf_size, 4096)!
	}
	mut server := listener.accept()!
	done := chan bool{cap: 1}
	watchdog := spawn unblock_write_if_stuck(mut server, done)
	data := []u8{len: 2 * 1024 * 1024}
	if use_deadline {
		client.set_write_deadline(time.now().add(unix_test_timeout))
	} else {
		client.set_write_timeout(unix_test_timeout)
	}
	mut sw := time.new_stopwatch()
	mut timed_out := false
	mut elapsed := time.Duration(0)
	// Windows takes a whole write of any size while the send buffer has room left.
	for _ in 0 .. 8 {
		sw.restart()
		client.write(data) or {
			elapsed = sw.elapsed()
			timed_out = err.code() == net.err_timed_out_code
			break
		}
	}
	done <- true
	watchdog.wait()
	assert timed_out, 'expected write() to time out'
	assert elapsed < 2 * time.second, 'write() returned after ${elapsed}'
}

fn test_write_honours_the_write_timeout() ! {
	check_write_timeout(false)!
}

fn test_write_honours_the_write_deadline() ! {
	check_write_timeout(true)!
}
