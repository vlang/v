module main

import io
import net
import net.ssl
import time

fn duplex_client(port int) !&ssl.SSLConn {
	mut c := ssl.new_ssl_conn()!
	c.dial('127.0.0.1', port)!
	c.set_read_timeout(2 * time.second)
	return c
}

fn duplex_listener() !(&ssl.SSLListener, int) {
	mut probe := net.listen_tcp(.ip, '127.0.0.1:0')!
	port := probe.addr()!.port()!
	probe.close()!
	mut listener := ssl.new_ssl_listener('127.0.0.1:${port}', ssl.SSLConnectConfig{
		cert:                   $embed_file('../testdata/localhost_test_cert.pem').to_string()
		cert_key:               $embed_file('../testdata/localhost_test_key.pem').to_string()
		in_memory_verification: true
	})!
	return listener, port
}

fn duplex_pair() !(&ssl.SSLListener, &ssl.SSLConn, &ssl.SSLConn) {
	mut listener, port := duplex_listener()!
	client := spawn duplex_client(port)
	mut server := listener.accept()!
	server.set_read_timeout(2 * time.second)
	return listener, client.wait()!, server
}

fn duplex_read(mut d ssl.DuplexConn, started chan bool) !string {
	mut buf := []u8{len: 1}
	started <- true
	n := d.read(mut buf)!
	return buf[..n].bytestr()
}

fn test_duplex_idle_reader_allows_write_and_drains_buffered_data() ! {
	mut listener, mut client, mut server := duplex_pair()!
	defer { listener.shutdown() or {} }
	mut a := ssl.new_duplex_conn(mut client)!
	mut b := ssl.new_duplex_conn(mut server)!
	defer {
		a.close() or {}
		b.close() or {}
	}
	started := chan bool{}
	reader := spawn duplex_read(mut b, started)
	_ := <-started
	time.sleep(30 * time.millisecond)
	sent := b.write('hello'.bytes())!
	assert sent == 5
	mut buf := []u8{len: 1}
	for ch in 'hello'.bytes() {
		n := a.read(mut buf)!
		assert n == 1
		assert buf[0] == ch
	}
	reply := a.write('x'.bytes())!
	assert reply == 1
	response := reader.wait()!
	assert response == 'x'
	a.close()!
	b.read(mut buf) or {
		assert err is io.Eof
		return
	}
	assert false
}

fn test_duplex_close_cancels_reader() ! {
	mut listener, mut client, mut server := duplex_pair()!
	defer { listener.shutdown() or {} }
	mut a := ssl.new_duplex_conn(mut client)!
	mut b := ssl.new_duplex_conn(mut server)!
	defer { b.close() or {} }
	started := chan bool{}
	reader := spawn duplex_read(mut a, started)
	_ := <-started
	time.sleep(30 * time.millisecond)
	a.close()!
	a.close()!
	reader.wait() or {
		assert err.msg().contains('closed')
		return
	}
	assert false
}

fn test_duplex_write_timeout_is_terminal() ! {
	mut listener, mut client, mut server := duplex_pair()!
	defer { listener.shutdown() or {} }
	client.set_write_timeout(100 * time.millisecond)
	mut a := ssl.new_duplex_conn(mut client)!
	mut b := ssl.new_duplex_conn(mut server)!
	defer {
		a.close() or {}
		b.close() or {}
	}
	data := []u8{len: 16 * 1024 * 1024}
	a.write(data) or {
		assert err.code() == net.err_timed_out_code
		assert err.msg().contains('delivery uncertain')
		mut buf := []u8{len: 1}
		a.read(mut buf) or {
			assert err.msg().contains('failed')
			return
		}
	}
	assert false
}

fn test_duplex_truncated_stream() ! {
	mut listener, mut client, mut server := duplex_pair()!
	defer { listener.shutdown() or {} }
	mut a := ssl.new_duplex_conn(mut client)!
	defer { a.close() or {} }
	net.shutdown(server.handle)
	server.close()!
	mut buf := []u8{len: 1}
	a.read(mut buf) or {
		assert err.msg().contains('without close_notify')
		return
	}
	assert false
}

fn test_duplex_requires_handshake() ! {
	mut c := ssl.new_ssl_conn()!
	defer { c.close() or {} }
	ssl.new_duplex_conn(mut c) or {
		assert err.msg().contains('handshake')
		return
	}
	assert false
}

fn duplex_stalled_write(mut d ssl.DuplexConn, data []u8) string {
	d.write(data) or { return err.msg() }
	return 'unexpected success'
}

fn test_duplex_close_cancels_both_directions() ! {
	mut listener, mut client, mut server := duplex_pair()!
	defer { listener.shutdown() or {} }
	mut a := ssl.new_duplex_conn(mut client)!
	mut b := ssl.new_duplex_conn(mut server)!
	defer { b.close() or {} }
	data := []u8{len: 16 * 1024 * 1024}
	writer := spawn duplex_stalled_write(mut a, data)
	mut buf := []u8{len: 1}
	n := b.read(mut buf)!
	assert n == 1
	started := chan bool{}
	reader := spawn duplex_read(mut a, started)
	_ := <-started
	time.sleep(50 * time.millisecond)
	a.close()!
	failure := writer.wait()
	assert failure.contains('delivery uncertain')
	reader.wait() or {
		assert err.msg().contains('closed')
		return
	}
	assert false
}

fn test_duplex_idle_timeout_allows_later_io() ! {
	mut listener, mut client, mut server := duplex_pair()!
	defer { listener.shutdown() or {} }
	client.set_read_timeout(100 * time.millisecond)
	mut a := ssl.new_duplex_conn(mut client)!
	mut b := ssl.new_duplex_conn(mut server)!
	defer {
		a.close() or {}
		b.close() or {}
	}
	mut buf := []u8{len: 1}
	a.read(mut buf) or {
		assert err.code() == net.err_timed_out_code
		b.write('z'.bytes())!
		n := a.read(mut buf)!
		assert n == 1 && buf[0] == `z`
		return
	}
	assert false
}

fn duplex_accept(mut listener ssl.SSLListener) !&ssl.SSLConn {
	return listener.accept()!
}

fn test_duplex_close_leaves_borrowed_socket_open() ! {
	mut listener, port := duplex_listener()!
	defer { listener.shutdown() or {} }
	peer := spawn duplex_accept(mut listener)
	mut tcp := net.dial_tcp('127.0.0.1:${port}')!
	defer { tcp.close() or {} }
	mut client := ssl.new_ssl_conn()!
	client.connect(mut tcp, 'localhost')!
	mut server := peer.wait()!
	defer { server.close() or {} }
	mut d := ssl.new_duplex_conn(mut client)!
	d.close()!
	d.close()!
	addr := tcp.peer_addr()!
	assert addr.port()! == port
}

fn test_duplex_rejects_unfinished_write() ! {
	mut listener, mut client, mut server := duplex_pair()!
	defer {
		client.close() or {}
		server.close() or {}
		listener.shutdown() or {}
	}
	// Leave the peer idle until the raw TLS write stalls mid-record.
	client.set_write_timeout(time.second)
	data := []u8{len: 16 * 1024 * 1024}
	for _ in 0 .. 30 {
		client.write(data) or {
			assert err.code() == net.err_timed_out_code
			if client.last_write_sent >= 0 {
				// A slow machine can time out between records, before the socket is full.
				continue
			}
			ssl.new_duplex_conn(mut client) or {
				assert err.msg().contains('write')
				return
			}
			assert false, 'accepted an unfinished TLS write'
		}
	}
	assert false, 'expected a write timeout in the middle of a record'
}

fn test_duplex_accepts_completed_write() ! {
	mut listener, mut client, mut server := duplex_pair()!
	defer { listener.shutdown() or {} }
	defer { server.close() or {} }
	client.write('x'.bytes())!
	mut d := ssl.new_duplex_conn(mut client)!
	defer { d.close() or {} }
	mut buf := []u8{len: 1}
	assert server.read(mut buf)! == 1
	assert buf[0] == `x`
}

fn duplex_backpressure_write(mut d ssl.DuplexConn, data []u8, results chan string) {
	n := d.write(data) or {
		results <- err.msg()
		return
	}
	results <- if n == data.len { 'ok' } else { 'short write' }
}

fn duplex_backpressure_read(mut d ssl.DuplexConn, expected []u8, results chan string) {
	mut buf := []u8{len: 16384}
	mut received := 0
	for received < expected.len {
		n := d.read(mut buf) or {
			results <- err.msg()
			return
		}
		if n <= 0 || buf[..n] != expected[received..received + n] {
			results <- 'invalid data'
			return
		}
		received += n
	}
	results <- 'ok'
}

fn test_duplex_bidirectional_backpressure_without_socket_timeouts() ! {
	mut listener, mut client, mut server := duplex_pair()!
	defer { listener.shutdown() or {} }
	client.set_read_timeout(net.infinite_timeout)
	client.set_write_timeout(net.infinite_timeout)
	server.set_read_timeout(net.no_timeout)
	server.set_write_timeout(net.no_timeout)
	mut a := ssl.new_duplex_conn(mut client)!
	mut b := ssl.new_duplex_conn(mut server)!
	defer {
		a.close() or {}
		b.close() or {}
	}
	left := []u8{len: 16 * 1024 * 1024, init: u8(index)}
	right := []u8{len: left.len, init: u8(index + 1)}
	results := chan string{cap: 4}
	wa := spawn duplex_backpressure_write(mut a, left, results)
	wb := spawn duplex_backpressure_write(mut b, right, results)
	// Let both send buffers fill before either reader starts draining.
	time.sleep(150 * time.millisecond)
	ra := spawn duplex_backpressure_read(mut a, right, results)
	rb := spawn duplex_backpressure_read(mut b, left, results)
	mut outcomes := []string{}
	for _ in 0 .. 4 {
		select {
			result := <-results {
				outcomes << result
			}
			30 * time.second {
				break
			}
		}
	}
	a.close()!
	b.close()!
	wa.wait()
	wb.wait()
	ra.wait()
	rb.wait()
	assert outcomes.len == 4, 'stalled duplex operations: ${outcomes}'
	assert outcomes.all(it == 'ok'), outcomes.str()
}

fn test_duplex_survives_a_peer_that_pauses_reading() ! {
	mut listener, mut client, mut server := duplex_pair()!
	defer { listener.shutdown() or {} }
	client.set_read_timeout(net.infinite_timeout)
	client.set_write_timeout(net.infinite_timeout)
	server.set_read_timeout(net.infinite_timeout)
	mut a := ssl.new_duplex_conn(mut client)!
	mut b := ssl.new_duplex_conn(mut server)!
	defer {
		a.close() or {}
		b.close() or {}
	}
	data := []u8{len: 16 * 1024 * 1024, init: u8(index)}
	results := chan string{cap: 2}
	started := chan bool{}
	reader := spawn duplex_read(mut a, started)
	_ := <-started
	writer := spawn duplex_backpressure_write(mut a, data, results)
	// The peer is busy, but data it sends must still arrive before it reads.
	time.sleep(2 * time.second)
	b.write('p'.bytes())!
	early := reader.wait()!
	assert early == 'p'
	assert results.len == 0, 'the write did not stall'
	duplex_backpressure_read(mut b, data, results)
	outcomes := [<-results, <-results]
	writer.wait()
	assert outcomes == ['ok', 'ok']
	b.write('q'.bytes())!
	mut buf := []u8{len: 1}
	assert a.read(mut buf)! == 1
	assert buf[0] == `q`
}

fn test_duplex_idle_read_timeout_during_stalled_write_is_recoverable() ! {
	mut listener, mut client, mut server := duplex_pair()!
	defer { listener.shutdown() or {} }
	client.set_read_timeout(100 * time.millisecond)
	client.set_write_timeout(net.infinite_timeout)
	server.set_read_timeout(net.infinite_timeout)
	mut a := ssl.new_duplex_conn(mut client)!
	mut b := ssl.new_duplex_conn(mut server)!
	defer {
		a.close() or {}
		b.close() or {}
	}
	data := []u8{len: 16 * 1024 * 1024, init: u8(index)}
	results := chan string{cap: 2}
	writer := spawn duplex_backpressure_write(mut a, data, results)
	time.sleep(150 * time.millisecond)
	mut buf := []u8{len: 1}
	for _ in 0 .. 3 {
		mut code := 0
		a.read(mut buf) or { code = err.code() }
		assert code == net.err_timed_out_code
	}
	assert results.len == 0, 'the write did not stall'
	b.write('r'.bytes())!
	assert a.read(mut buf)! == 1
	assert buf[0] == `r`
	duplex_backpressure_read(mut b, data, results)
	outcomes := [<-results, <-results]
	writer.wait()
	assert outcomes == ['ok', 'ok']
}
