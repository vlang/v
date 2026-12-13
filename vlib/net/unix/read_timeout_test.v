import os
import time
import net
import net.unix

fn testsuite_begin() {
	// Relative socket names stay within sun_path even when the CI scratch path is long.
	os.chdir(os.vtmp_dir()) or { panic(err) }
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
	os.rm(path) or {}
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
	timeout := 25 * time.millisecond
	if use_deadline {
		server.set_read_deadline(time.now().add(timeout))
	} else {
		server.set_read_timeout(timeout)
	}
	sw := time.new_stopwatch()
	mut buf := []u8{len: 8}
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
