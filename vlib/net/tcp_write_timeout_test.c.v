module net

import time

const tcp_write_test_timeout = 100 * time.millisecond

// Close the peer after the test or if a blocking send ignores its timeout.
fn tcp_unblock_write_if_stuck(mut server TcpConn, done chan bool) {
	select {
		_ := <-done {
		}
		3 * time.second {
		}
	}
	server.close() or {}
}

fn check_tcp_write_timeout(use_deadline bool) ! {
	$if windows {
		return
	}
	mut listener := listen_tcp(.ip, '127.0.0.1:0')!
	defer { listener.close() or {} }
	mut client := dial_tcp(listener.addr()!.str())!
	defer { client.close() or {} }
	client.sock.set_option_int(.send_buf_size, 4096)!
	mut server := listener.accept()!
	done := chan bool{cap: 1}
	watchdog := spawn tcp_unblock_write_if_stuck(mut server, done)
	data := []u8{len: 2 * 1024 * 1024}
	if use_deadline {
		client.set_write_deadline(time.now().add(tcp_write_test_timeout))
	} else {
		client.set_write_timeout(tcp_write_test_timeout)
	}
	sw := time.new_stopwatch()
	timed_out := if _ := client.write(data) {
		false
	} else {
		err.code() == err_timed_out.code()
	}
	elapsed := sw.elapsed()
	done <- true
	watchdog.wait()
	server.close() or {}
	assert timed_out, 'expected write() to time out'
	assert elapsed < 2 * time.second, 'write() returned after ${elapsed}'
}

fn test_tcp_write_honours_the_write_timeout() ! {
	check_tcp_write_timeout(false)!
}

fn test_tcp_write_honours_the_write_deadline() ! {
	check_tcp_write_timeout(true)!
}

fn test_tcp_write_with_a_past_deadline_times_out() ! {
	mut listener := listen_tcp(.ip, '127.0.0.1:0')!
	defer { listener.close() or {} }
	mut client := dial_tcp(listener.addr()!.str())!
	defer { client.close() or {} }
	mut server := listener.accept()!
	defer { server.close() or {} }
	client.set_write_deadline(time.now().add(-time.second))
	client.write_string('hello') or {
		assert err.code() == err_timed_out.code(), 'past deadline write: ${err}'
		// Clearing the deadline lets a later write through.
		client.set_write_deadline(time.unix(0))
		client.write_string('hello')!
		mut buf := [16]u8{}
		assert server.read(mut buf)! == 5
		assert buf[..5].bytestr() == 'hello'
		return
	}
	assert false, 'write with a past deadline must time out'
}
