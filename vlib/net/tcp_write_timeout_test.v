module net

import io
import time

fn tcp_write_watchdog(done chan bool) {
	select {
		_ := <-done {
		}
		5 * time.second {
			panic('stalled TCP write test exceeded five seconds')
		}
	}
}

fn test_tcp_write_timeout_with_a_stalled_reader() ! {
	mut listener := listen_tcp(.ip, '127.0.0.1:0')!
	defer { listener.close() or {} }
	mut client := dial_tcp(listener.addr()!.str())!
	defer { client.close() or {} }
	mut server := listener.accept()!
	defer { server.close() or {} }
	client.sock.set_option_int(.send_buf_size, 8192)!
	client.set_write_timeout(150 * time.millisecond)
	data := []u8{len: 8 * 1024 * 1024, init: u8(index % 251)}
	done := chan bool{cap: 1}
	watchdog := spawn tcp_write_watchdog(done)
	defer {
		done <- true
		watchdog.wait()
	}
	sw := time.new_stopwatch()
	client.write(data) or {
		assert err.code() == err_timed_out_code
		assert sw.elapsed() >= 75 * time.millisecond
		assert sw.elapsed() < 3 * time.second
		assert client.last_write_sent > 0
		assert client.last_write_sent < data.len
		assert shutdown(client.sock.handle, how: .write) == 0
		received := io.read_all(reader: server)!
		assert received.len == client.last_write_sent
		assert received == data[..client.last_write_sent]
		return
	}
	assert false, 'a stalled reader should cause a write timeout'
}

fn test_tcp_expired_write_deadline_prevents_send() ! {
	mut listener := listen_tcp(.ip, '127.0.0.1:0')!
	defer { listener.close() or {} }
	mut client := dial_tcp(listener.addr()!.str())!
	defer { client.close() or {} }
	mut server := listener.accept()!
	defer { server.close() or {} }
	client.set_write_timeout(infinite_timeout)
	client.set_write_deadline(time.now().add(-time.second))
	client.write_string('x') or {
		assert err.code() == err_timed_out_code
		assert client.last_write_sent == 0
		client.set_write_deadline(time.Time{})
		assert client.write_string('y')! == 1
		mut buf := []u8{len: 1}
		assert server.read(mut buf)! == 1
		assert buf[0] == `y`
		return
	}
	assert false, 'an expired deadline must prevent writing'
}
