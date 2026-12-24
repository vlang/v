module unix

import os
import time

fn testsuite_begin() {
	// Relative socket names stay within sun_path even when the CI scratch path is long.
	os.chdir(os.vtmp_dir()) or { panic(err) }
}

fn test_deadline_getters_agree_with_wait_state() ! {
	mut conn := StreamConn{}
	mut listener := StreamListener{}
	for i, deadline in [time.Time{}, time.unix(0), time.unix(-1), time.unix_nanosecond(0, 1),
		time.now().add(time.second)] {
		conn.set_read_deadline(deadline)
		conn.set_write_deadline(deadline)
		listener.set_accept_deadline(deadline)
		if i < 2 {
			if actual := conn.read_deadline() {
				assert false, 'unset read deadline returned ${actual}'
			}
			if actual := conn.write_deadline() {
				assert false, 'unset write deadline returned ${actual}'
			}
			if actual := listener.accept_deadline() {
				assert false, 'unset accept deadline returned ${actual}'
			}
		} else {
			assert conn.read_deadline()! == deadline
			assert conn.write_deadline()! == deadline
			assert listener.accept_deadline()! == deadline
		}
	}
}

fn connect_deadline_probe(path string, delay time.Duration) {
	if delay > 0 {
		time.sleep(delay)
	}
	mut client := connect_stream(path) or { panic(err) }
	client.close() or { panic(err) }
}

fn test_select_deadline_retries_chunks_and_preserves_unset_sentinels() ! {
	chunk := $if windows { 5 * time.millisecond } $else { time.millisecond }
	future := time.parse_iso8601('9999-12-31T23:59:59Z')!
	for i, deadline in [time.Time{}, time.unix(0), future] {
		path := 'v_unix_chunk_${os.getpid()}_${i}.sock'
		os.rm(path) or {}
		mut listener := listen_stream(path)!
		defer {
			listener.close() or {}
			os.rm(path) or {}
		}
		delay := if deadline == future { 10 * chunk } else { time.Duration(0) }
		connector := spawn connect_deadline_probe(path, delay)
		ready := select_deadline_chunked(listener.sock.handle, .read, deadline, chunk)!
		connector.wait()
		assert ready
	}
}

// A timeout of more than a second is split into seconds and microseconds for C.select.
fn test_select_waits_for_both_parts_of_a_timeout_over_a_second() ! {
	path := 'v_unix_over_a_second_${os.getpid()}.sock'
	os.rm(path) or {}
	mut listener := listen_stream(path)!
	defer {
		listener.close() or {}
		os.rm(path) or {}
	}
	sw := time.new_stopwatch()
	assert !select(listener.sock.handle, .read, 1200 * time.millisecond)!
	elapsed := sw.elapsed()
	// Losing the seconds waits 0.2 s, losing the microseconds 1 s; 1.1 s is above both.
	assert elapsed >= 1100 * time.millisecond, 'select returned after ${elapsed}'
}

fn test_select_timeval_is_none_only_for_an_infinite_timeout() {
	// select passes a null pointer for none, which tells C.select to wait without a limit.
	if tv := select_timeval(infinite_timeout) {
		assert false, 'an infinite timeout became ${tv.tv_sec} s'
	}
	tv := select_timeval(1500 * time.millisecond) or {
		assert false, 'a timeout of 1.5 s became none'
		return
	}
	assert tv.tv_sec == 1
	assert tv.tv_usec == 500_000
}
