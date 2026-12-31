module ssl

import io
import math
import net
import sync
import time

$if use_openssl ? {
	fn C.SSL_is_init_finished(voidptr) int
	fn C.v_net_openssl_unexpected_eof() int
} $else {
	fn C.mbedtls_ssl_is_handshake_over(voidptr) int
	fn C.mbedtls_ssl_close_notify(voidptr) int
	fn C.mbedtls_ssl_get_max_out_record_payload(voidptr) int
	fn C.v_mbedtls_ssl_out_left(ssl &C.mbedtls_ssl_context) int
}

// DuplexConn allows one reader and one writer to share an established TLS connection.
// Keep the returned pointer and close it when done. Do not copy or use the underlying SSLConn.
@[heap]
pub struct DuplexConn {
mut:
	conn     &SSLConn
	mu       &sync.Mutex     = sync.new_mutex()
	waiters  &sync.WaitGroup = sync.new_waitgroup()
	closed   bool
	failed   bool
	eof      bool
	retry    DuplexRetry
	released chan bool
	// queued is the plaintext size of a record that Mbed TLS has accepted
	// from write but not reported as sent yet.
	queued int
}

// DuplexRetry is the TLS call that must be repeated before other writes.
enum DuplexRetry {
	none
	read
	write
}

// new_duplex_conn takes exclusive access to conn on success, after the TLS handshake.
// All prior writes must have completed successfully. Close conn after a failed write.
// Configure timeouts before wrapping. A borrowed TCP socket and listener must outlive the wrapper.
pub fn new_duplex_conn(mut conn SSLConn) !&DuplexConn {
	if conn.last_write_sent < 0 {
		return error('cannot wrap TLS connection after an unfinished write')
	}
	$if use_openssl ? {
		if conn.ssl == nil || C.SSL_is_init_finished(conn.ssl) != 1 {
			return error('TLS handshake incomplete')
		}
	} $else {
		if !conn.opened || C.mbedtls_ssl_is_handshake_over(&conn.ssl) != 1 {
			return error('TLS handshake incomplete')
		}
		C.v_mbedtls_ssl_set_bio_nonblocking(&conn.ssl, &conn.server_fd)
	}
	return &DuplexConn{ conn: &conn }
}

// read returns application bytes, io.Eof on close_notify, or an error on truncation.
pub fn (mut d DuplexConn) read(mut buf []u8) !int {
	return d.transfer(buf.data, buf.len, false)
}

// write sends the entire buffer. On error delivery may be partial. Never replay automatically.
pub fn (mut d DuplexConn) write(buf []u8) !int {
	return d.transfer(buf.data, buf.len, true) or {
		return error_with_code('TLS write failed (delivery uncertain): ${err}', err.code())
	}
}

enum DuplexStep {
	done
	read
	write
	ticket
	eof
}

// step runs under mu, including error classification on the calling thread.
fn (mut d DuplexConn) step(buf &u8, len int, writing bool) !(DuplexStep, int) {
	$if use_openssl ? {
		ssl := d.conn.ssl
		C.ERR_clear_error()
		n := if writing { C.SSL_write(ssl, buf, len) } else { C.SSL_read(ssl, buf, len) }
		if n > 0 {
			return .done, n
		}
		code := C.SSL_get_error(ssl, n)
		match code {
			C.SSL_ERROR_WANT_READ { return .read, 0 }
			C.SSL_ERROR_WANT_WRITE { return .write, 0 }
			C.SSL_ERROR_ZERO_RETURN { return .eof, 0 }
			else {
				if (code == C.SSL_ERROR_SYSCALL && n == 0) || C.v_net_openssl_unexpected_eof() != 0 {
					return error('TLS unexpected EOF without close_notify')
				}
				return error_with_code('OpenSSL I/O failed (${code})', code)
			}
		}
	} $else {
		ssl := &d.conn.ssl
		n := if writing {
			d.mbedtls_write(buf, len)
		} else {
			C.mbedtls_ssl_read(ssl, buf, len)
		}
		if n > 0 {
			return .done, n
		}
		match n {
			C.MBEDTLS_ERR_SSL_WANT_READ { return .read, 0 }
			C.MBEDTLS_ERR_SSL_WANT_WRITE { return .write, 0 }
			C.MBEDTLS_ERR_SSL_RECEIVED_NEW_SESSION_TICKET { return .ticket, 0 }
			C.MBEDTLS_ERR_SSL_PEER_CLOSE_NOTIFY { return .eof, 0 }
			0 { return error('TLS unexpected EOF without close_notify') }
			else { return error_with_code('Mbed TLS I/O failed (${n})', n) }
		}
	}
}

$if !use_openssl ? {
	// mbedtls_write is mbedtls_ssl_write, made safe for reads between retries.
	// A read can flush the output buffer: refusing a TLS 1.2 renegotiation sends an
	// alert through it. mbedtls_ssl_write only sees whether that buffer is empty.
	// It would encrypt a flushed record again, or take an unsent alert for its own record.
	fn (mut d DuplexConn) mbedtls_write(buf &u8, len int) int {
		ssl := &d.conn.ssl
		if d.queued == 0 {
			if C.v_mbedtls_ssl_out_left(ssl) > 0 {
				// With output pending, an empty write only flushes.
				n := C.mbedtls_ssl_write(ssl, buf, 0)
				if n < 0 {
					return n
				}
			}
			n := C.mbedtls_ssl_write(ssl, buf, len)
			if n <= 0 && C.v_mbedtls_ssl_out_left(ssl) > 0 {
				d.queued = math.min(len, C.mbedtls_ssl_get_max_out_record_payload(ssl))
			}
			return n
		}
		if C.v_mbedtls_ssl_out_left(ssl) > 0 {
			n := C.mbedtls_ssl_write(ssl, buf, len)
			if n <= 0 && (C.v_mbedtls_ssl_out_left(ssl) > 0
				|| n !in [C.MBEDTLS_ERR_SSL_WANT_READ, C.MBEDTLS_ERR_SSL_WANT_WRITE,
					C.MBEDTLS_ERR_SSL_RECEIVED_NEW_SESSION_TICKET]) {
				return n
			}
		}
		n := d.queued
		d.queued = 0
		return n
	}
}

// Bound socket waits so close can drain even borrowed sockets, and a reader
// rechecks TLS buffers if a writer consumed incoming protocol records.
const duplex_poll = 20 * time.millisecond

fn (mut d DuplexConn) transfer(buf &u8, len int, writing bool) !int {
	sw := time.new_stopwatch()
	d.mu.lock()
	mut reserved := false
	defer {
		if reserved {
			d.retry = .none
			d.released.close()
		}
		d.mu.unlock()
	}
	if d.closed {
		return error('TLS connection closed')
	}
	timeout := if writing { d.conn.write_timeout() } else { d.conn.read_timeout() }
	mut sent := 0
	for {
		if d.closed || d.failed {
			return error('TLS connection closed or failed')
		}
		if d.eof {
			return io.Eof{}
		}
		if sent == len {
			return sent
		}
		mut wait := time.Duration(duplex_poll)
		if timeout > 0 && timeout != net.infinite_timeout {
			wait = math.min(wait, timeout - sw.elapsed())
		}
		if !writing && !d.conn.read_deadline.is_zero() && d.conn.read_deadline.unix() != 0 {
			wait = math.min(wait, d.conn.read_deadline - time.now())
		}
		if wait <= 0 {
			if writing || reserved {
				d.failed = true
			}
			return error_with_code('TLS operation timed out', net.err_timed_out_code)
		}
		// A read may run between the attempts of a pending write, so that a peer
		// which does not read yet cannot stop this side from receiving.
		if !reserved && (d.retry == .read || (writing && d.retry == .write)) {
			released := d.released
			d.mu.unlock()
			select {
				_ := <-released {
				}
				wait {
				}
			}
			d.mu.lock()
			continue
		}
		// Only advance the pointer after a successful write. WANT retries must
		// use exactly the original address and length.
		ptr := unsafe { buf + sent }
		// Give the reader a turn between records even when OpenSSL would
		// otherwise require a retry of an entire large application buffer.
		size := if writing { math.min(len - sent, 16384) } else { len }
		step, n := d.step(ptr, size, writing) or {
			d.failed = true
			return err
		}
		if reserved && (step == .done || (!writing && step == .read)) {
			d.retry = .none
			reserved = false
			d.released.close()
		}
		match step {
			.done {
				if !writing {
					return n
				}
				sent += n
				if sent == len {
					return sent
				}
				d.mu.unlock()
				d.mu.lock()
				continue
			}
			.eof {
				d.eof = true
				return io.Eof{}
			}
			.ticket { continue }
			.read, .write {
				// An idle read yields to writes. A pending write, or a read
				// flushing protocol data, must finish before a new write starts.
				// During a pending write, its retry is what flushes the output.
				if (writing || step == .write) && d.retry == .none {
					d.retry = if writing { .write } else { .read }
					reserved = true
					d.released = chan bool{}
				}
				d.waiters.add(1)
				d.mu.unlock()
				d.wait_socket(step, wait) or {
					d.waiters.done()
					d.mu.lock()
					d.failed = true
					return err
				}
				d.waiters.done()
				d.mu.lock()
			}
		}
	}
	return sent
}

fn (mut d DuplexConn) wait_socket(step DuplexStep, wait time.Duration) ! {
	if step == .write {
		d.conn.wait_for_write(wait) or {
			if err.code() != net.err_timed_out_code { return err }
		}
	} else {
		d.conn.wait_for_read(wait) or {
			if err.code() != net.err_timed_out_code { return err }
		}
	}
}

// close cancels pending I/O and releases the connection once. It never waits for a peer alert.
pub fn (mut d DuplexConn) close() ! {
	d.mu.lock()
	defer { d.mu.unlock() }
	if d.closed { return }
	d.closed = true
	if !d.failed && d.retry == .none {
		$if use_openssl ? {
			C.ERR_clear_error()
			C.SSL_shutdown(d.conn.ssl)
		} $else {
			C.mbedtls_ssl_close_notify(&d.conn.ssl)
		}
	}
	if d.conn.owns_socket {
		net.shutdown(d.conn.handle)
	}
	d.waiters.wait()
	$if use_openssl ? {
		d.conn.abort()!
	} $else {
		d.conn.close()!
	}
}
