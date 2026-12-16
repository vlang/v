import net
import time

// One thread reading a TcpConn while another one writes to it must not be a data race
// (read_ptr/read used to take the connection by value, copying it while write_ptr updated it).
// Run with `v -race test` to check for it.

const msg_count = 200

fn drain_conn(mut c net.TcpConn) {
	mut buf := []u8{len: 256}
	for {
		c.read(mut buf) or { break }
	}
}

fn serve_slowly(mut l net.TcpListener) {
	mut c := l.accept() or { return }
	drainer := spawn drain_conn(mut c)
	for _ in 0 .. msg_count {
		c.write_string('x') or { break }
		time.sleep(time.millisecond)
	}
	// the client closes its side when it is done, which ends the drainer
	drainer.wait()
	c.close() or {}
}

fn read_all(mut c net.TcpConn, done chan int) {
	mut got := 0
	mut buf := []u8{len: 1}
	for got < msg_count {
		n := c.read(mut buf) or { break }
		got += n
	}
	done <- got
}

fn test_read_while_writing_from_another_thread() {
	mut l := net.listen_tcp(.ip, '127.0.0.1:0')!
	addr := l.addr()!
	server := spawn serve_slowly(mut l)
	mut c := net.dial_tcp(addr.str())!
	c.set_read_timeout(10 * time.second)
	done := chan int{cap: 1}
	reader := spawn read_all(mut c, done)
	for _ in 0 .. msg_count {
		c.write_string('y')!
		time.sleep(time.millisecond)
	}
	got := <-done
	reader.wait()
	assert got == msg_count
	c.close() or {}
	l.close() or {}
	server.wait()
}

// last_write_sent must reflect the bytes the most recent write managed to send,
// both on success and (crucially) when the write fails, so a caller can tell a
// zero-byte failure from a partial write. See vlang/v#27459.

fn drain_one_conn(mut l net.TcpListener) {
	mut c := l.accept() or { return }
	for {
		mut buf := []u8{len: 4096}
		c.read(mut buf) or { break }
	}
	c.close() or {}
}

fn test_last_write_sent_on_success() {
	mut l := net.listen_tcp(.ip, '127.0.0.1:0')!
	addr := l.addr()!
	th := spawn drain_one_conn(mut l)
	mut c := net.dial_tcp(addr.str())!
	payload := 'hello world'.bytes()
	n := c.write(payload)!
	assert n == payload.len
	assert c.last_write_sent == payload.len
	c.close() or {}
	l.close() or {}
	th.wait()
}

fn test_last_write_sent_is_zero_on_failed_write_to_closed_conn() {
	mut l := net.listen_tcp(.ip, '127.0.0.1:0')!
	addr := l.addr()!
	th := spawn drain_one_conn(mut l)
	mut c := net.dial_tcp(addr.str())!
	// Close our side, then attempt a write: it must fail and report zero bytes
	// sent, so a retry layer can treat it as safe to replay.
	c.close() or {}
	time.sleep(5 * time.millisecond)
	c.write('data'.bytes()) or {
		assert c.last_write_sent == 0, 'a failed write before any byte left must report 0'
		l.close() or {}
		th.wait()
		return
	}
	l.close() or {}
	th.wait()
	assert false, 'write to a closed connection unexpectedly succeeded'
}
