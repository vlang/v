module openssl

import io
import net
import time

$if is_coroutine ? {
	import coroutines
	import goroutines
}

// SSLConn is a TLS connection. It does not synchronize access to its TLS context.
// Calls on the same connection must be serialized, including read, write, timeout
// changes, and close/shutdown. One reader and one writer must not call it concurrently.
pub struct SSLConn {
mut:
	write_failed bool
pub:
	config SSLConnectConfig
pub mut:
	sslctx        &C.SSL_CTX = unsafe { nil }
	ssl           &C.SSL     = unsafe { nil }
	handle        int
	duration      time.Duration
	write_timeout time.Duration = net.tcp_default_write_timeout
	read_deadline time.Time

	owns_socket bool
	// last_write_sent reports the most recent write_ptr's progress for retry
	// decisions: 0 = provably nothing was sent (safe to replay), or -1 = the
	// count is indeterminate because a failed/retryable write may have already
	// flushed complete records to the peer (TLS cannot prove zero). On full
	// success it equals the bytes written.
	last_write_sent int
}

@[params]
pub struct SSLConnectConfig {
pub:
	verify   string // the path to a rootca.pem file, containing trusted CA certificate(s)
	cert     string // the path to a cert.pem file, containing client certificate(s) for the request
	cert_key string // the path to a key.pem file, containing private keys for the client certificate(s)
	validate bool   // set this to true, if you want to stop requests, when their certificates are found to be invalid

	in_memory_verification bool // if true, verify, cert, and cert_key are read from memory, not from a file

	write_timeout time.Duration = net.tcp_default_write_timeout // the SSL write timeout

	alpn_protocols []string // the list of ALPN protocols to advertise, e.g. ['h2', 'http/1.1']; empty means no ALPN extension is sent
}

// new_ssl_conn instance an new SSLCon struct
pub fn new_ssl_conn(config SSLConnectConfig) !&SSLConn {
	$if trace_ssl ? {
		eprintln(@METHOD)
	}
	mut conn := &SSLConn{
		config:        config
		write_timeout: config.write_timeout
		sslctx:        unsafe { nil }
		ssl:           unsafe { nil }
		handle:        0
	}
	conn.init() or { return err }
	return conn
}

// Select operation
enum Select {
	read
	write
	except
}

fn ssl_timeout_deadline(timeout time.Duration) time.Time {
	if timeout <= 0 || timeout == net.infinite_timeout {
		return time.unix(0)
	}
	return time.now().add(timeout)
}

fn ssl_remaining_timeout(deadline time.Time) time.Duration {
	if deadline.unix() == 0 {
		return net.infinite_timeout
	}
	remaining := deadline - time.now()
	if remaining <= 0 {
		// An elapsed deadline must read as "expired" to select(), which treats
		// a timeout <= 0 as "wait forever" (mirrors the net.mbedtls helper).
		return time.nanosecond
	}
	return remaining
}

fn ssl_read_deadline(timeout time.Duration, read_deadline time.Time) time.Time {
	mut deadline := ssl_timeout_deadline(timeout)
	if read_deadline.is_zero() || read_deadline == time.unix(0) {
		return deadline
	}
	if deadline.unix() == 0 || read_deadline < deadline {
		deadline = read_deadline
	}
	return deadline
}

// close closes the ssl connection and does cleanup
pub fn (mut s SSLConn) close() ! {
	s.shutdown()!
}

// negotiated_alpn returns the ALPN protocol selected during the TLS
// handshake (e.g. 'h2' or 'http/1.1'), or an empty string if no protocol
// was negotiated.
pub fn (s &SSLConn) negotiated_alpn() string {
	mut data := &u8(unsafe { nil })
	mut length := u32(0)
	C.v_net_openssl_get0_alpn_selected(voidptr(s.ssl), voidptr(&data), &length)
	if length == 0 || data == unsafe { nil } {
		return ''
	}
	// data points into OpenSSL-owned memory and is not NUL-terminated; copy it.
	return unsafe { data.vbytes(int(length)).bytestr() }
}

// shutdown closes the ssl connection and does cleanup
pub fn (mut s SSLConn) shutdown() ! {
	$if trace_ssl ? {
		eprintln(@METHOD)
	}

	if s.ssl != unsafe { nil } {
		deadline := ssl_timeout_deadline(s.duration)
		mut shutdown_done := false

		// A failed write can leave an incomplete TLS record. Do not spend a
		// fresh read-timeout budget trying to send close_notify after its
		// write deadline has already expired. Release the connection below.
		for !shutdown_done && !s.write_failed {
			// Clear the thread's OpenSSL error queue so ssl_error()/SSL_get_error()
			// below reflect only this call and not a stale entry from an earlier
			// operation, which could be misread as a fatal SSL_ERROR_SSL.
			C.ERR_clear_error()
			res := C.SSL_shutdown(voidptr(s.ssl))
			if res == 1 {
				shutdown_done = true
				break
			}

			// res == 0 means our close_notify was sent, but the peer's has not
			// been received yet, so another SSL_shutdown() call is needed to
			// finish the bidirectional shutdown; res < 0 signals an error or a
			// retryable condition. In both cases SSL_get_error() tells us whether
			// the socket must first become readable/writable before retrying.
			// Routing res == 0 through ssl_error() instead of looping immediately
			// avoids busy-spinning on non-blocking sockets.
			err_res := ssl_error(res, s.ssl) or { break }

			match err_res {
				.ssl_error_want_read {
					s.wait_for_read(ssl_remaining_timeout(deadline)) or { break }
				}
				.ssl_error_want_write {
					s.wait_for_write(ssl_remaining_timeout(deadline)) or { break }
				}
				else {
					break
				}
			}
		}

		// Always free SSL object first.
		if s.ssl != unsafe { nil } {
			unsafe { C.SSL_free(voidptr(s.ssl)) }
			s.ssl = unsafe { nil }
		}
	}

	if s.sslctx != unsafe { nil } {
		C.SSL_CTX_free(s.sslctx)
		s.sslctx = unsafe { nil }
	}

	if s.owns_socket {
		s.owns_socket = false
		net.shutdown(s.handle)
		net.close(s.handle)!
	}
}

fn (mut s SSLConn) init() ! {
	$if trace_ssl ? {
		eprintln(@METHOD)
	}
	if s.config.validate && C.v_net_openssl_has_x509_identity_checks() != 1 {
		return error('net.openssl SSLConn.init, certificate identity validation requires OpenSSL 1.0.2 or newer')
	}
	s.sslctx = unsafe { C.SSL_CTX_new(C.SSLv23_client_method()) }
	if s.sslctx == 0 {
		return error('net.openssl Could not get ssl context')
	}
	mut initialized := false
	defer {
		if !initialized {
			if s.ssl != unsafe { nil } {
				C.SSL_free(voidptr(s.ssl))
				s.ssl = unsafe { nil }
			}
			C.SSL_CTX_free(s.sslctx)
			s.sslctx = unsafe { nil }
		}
	}

	if s.config.validate {
		C.SSL_CTX_set_verify(s.sslctx, C.SSL_VERIFY_PEER, unsafe { nil })
		C.SSL_CTX_set_verify_depth(s.sslctx, 4)
		C.SSL_CTX_set_options(s.sslctx, C.SSL_OP_NO_COMPRESSION)
		res := if s.config.verify == '' {
			C.SSL_CTX_set_default_verify_paths(s.sslctx)
		} else if s.config.in_memory_verification {
			C.v_net_openssl_SSL_CTX_load_verify_memory(s.sslctx, s.config.verify.str,
				uint(s.config.verify.len))
		} else {
			C.SSL_CTX_load_verify_locations(s.sslctx, &char(s.config.verify.str), unsafe { nil })
		}
		if res != 1 {
			return error('net.openssl SSLConn.init, could not load root CA')
		}
	}

	// SSL_new copies the context's credentials, so configure client authentication first.
	if s.config.cert != '' || s.config.cert_key != '' {
		if s.config.cert == '' || s.config.cert_key == '' {
			return error('net.openssl SSLConn.init, client certificate and private key are both required')
		}
		certificate_result := if s.config.in_memory_verification {
			C.v_net_openssl_SSL_CTX_use_certificate_chain_memory(s.sslctx, s.config.cert.str,
				uint(s.config.cert.len))
		} else {
			C.SSL_CTX_use_certificate_chain_file(s.sslctx, &char(s.config.cert.str))
		}
		if certificate_result != 1 {
			return error('net.openssl SSLConn.init, could not load client certificate')
		}
		key_result := if s.config.in_memory_verification {
			C.v_net_openssl_SSL_CTX_use_PrivateKey_memory(s.sslctx, s.config.cert_key.str,
				uint(s.config.cert_key.len))
		} else {
			C.SSL_CTX_use_PrivateKey_file(s.sslctx, &char(s.config.cert_key.str), C.SSL_FILETYPE_PEM)
		}
		if key_result != 1 {
			return error('net.openssl SSLConn.init, could not load client private key')
		}
		if C.SSL_CTX_check_private_key(s.sslctx) != 1 {
			return error('net.openssl SSLConn.init, client certificate and private key do not match')
		}
	}

	s.ssl = unsafe { &C.SSL(C.SSL_new(s.sslctx)) }
	if s.ssl == 0 {
		return error('net.openssl Could not create OpenSSL instance')
	}

	// Advertise ALPN protocols (e.g. ['h2', 'http/1.1']) when requested.
	// OpenSSL expects the length-prefixed wire format: each protocol is a
	// single length byte followed by that many bytes of protocol name.
	if s.config.alpn_protocols.len > 0 {
		mut wire := []u8{cap: 64}
		for proto in s.config.alpn_protocols {
			if proto.len == 0 || proto.len > 255 {
				return error('net.openssl SSLConn.init, invalid ALPN protocol "${proto}"')
			}
			wire << u8(proto.len)
			wire << proto.bytes()
		}
		// Returns 0 on success (opposite of most OpenSSL calls); non-zero also
		// means ALPN is unavailable on OpenSSL versions older than 1.0.2.
		if C.v_net_openssl_set_alpn_protos(voidptr(s.ssl), wire.data, u32(wire.len)) != 0 {
			return error('net.openssl SSLConn.init, failed to set ALPN protocols (requires OpenSSL >= 1.0.2)')
		}
	}

	if s.config.validate {
		preferred_ciphers := 'HIGH:!aNULL:!kRSA:!PSK:!SRP:!MD5:!RC4'
		res := C.SSL_set_cipher_list(voidptr(s.ssl), &char(preferred_ciphers.str))
		if res != 1 {
			println('net.openssl: set cipher failed')
		}
	}
	initialized = true
}

// connect to server using OpenSSL.
// The socket of `tcp_conn` is switched to non-blocking mode and stays that way
// for the life of the SSL connection: every OpenSSL call in this backend is
// driven by a WANT_READ/WANT_WRITE retry loop that applies the configured
// timeout via wait_for_read/wait_for_write, and a blocking socket never yields
// WANT_READ — SSL_read() would sit in read() with no bound at all, ignoring
// set_read_timeout() (vlang/v#28506).
pub fn (mut s SSLConn) connect(mut tcp_conn net.TcpConn, hostname string) ! {
	$if trace_ssl ? {
		eprintln('${@METHOD} hostname: ${hostname}')
	}
	mut connected := false
	defer {
		if !connected {
			if s.ssl != 0 {
				unsafe { C.SSL_free(voidptr(s.ssl)) }
				s.ssl = unsafe { nil }
			}
			if s.sslctx != 0 {
				C.SSL_CTX_free(s.sslctx)
				s.sslctx = unsafe { nil }
			}
			s.handle = 0
		}
	}
	s.handle = tcp_conn.sock.handle
	s.duration = tcp_conn.read_timeout()
	s.write_timeout = tcp_conn.write_timeout()
	mut res := C.SSL_set_tlsext_host_name(voidptr(s.ssl), voidptr(hostname.str))
	if res != 1 {
		return error('net.openssl SSLConn.connect, could not set host name')
	}
	if C.v_net_openssl_SSL_set_fd(voidptr(s.ssl), tcp_conn.sock.handle) != 1 {
		return error('net.openssl SSLConn.connect, could not assign ssl to socket.')
	}
	net.set_blocking(tcp_conn.sock.handle, false)!
	tcp_conn.is_blocking = false
	s.complete_connect()!
	s.verify_hostname(hostname)!
	connected = true
}

fn (s &SSLConn) verify_hostname(hostname string) ! {
	if !s.config.validate {
		return
	}
	cert := C.v_net_openssl_get1_peer_certificate(s.ssl)
	if cert == unsafe { nil } {
		return error('net.openssl SSLConn.verify_hostname, the peer sent no certificate')
	}
	defer {
		C.X509_free(cert)
	}
	ip_result := C.v_net_openssl_x509_check_ip_asc(cert, &char(hostname.str), 0)
	verified := if ip_result == -2 {
		C.v_net_openssl_x509_check_host(cert, &char(hostname.str), uint(hostname.len), 0,
			unsafe { nil }) == 1
	} else {
		ip_result == 1
	}
	if !verified {
		return error('net.openssl SSLConn.verify_hostname, the certificate is not valid for `${hostname}`')
	}
}

// dial opens an ssl connection on hostname:port
pub fn (mut s SSLConn) dial(hostname string, port int) ! {
	$if trace_ssl ? {
		eprintln('${@METHOD} hostname: ${hostname} | port: ${port}')
	}
	// Note: net.dial_tcp's error is returned as is, on purpose - it carries
	// the code of the failing connect (ECONNREFUSED etc), which callers use to
	// classify the failure, just like for a plain net.dial_tcp call.
	mut tcp_conn := net.dial_tcp('${hostname}:${port}') or { return err }
	tcp_conn.set_write_timeout(s.write_timeout)
	mut connected := false
	defer {
		if !connected {
			tcp_conn.close() or {}
			if s.ssl != 0 {
				unsafe { C.SSL_free(voidptr(s.ssl)) }
				s.ssl = unsafe { nil }
			}
			if s.sslctx != 0 {
				C.SSL_CTX_free(s.sslctx)
				s.sslctx = unsafe { nil }
			}
			s.handle = 0
			s.owns_socket = false
		}
	}
	s.owns_socket = true
	s.connect(mut tcp_conn, hostname) or { return err }
	connected = true
}

fn (mut s SSLConn) complete_connect() ! {
	$if trace_ssl ? {
		eprintln(@METHOD)
	}

	deadline := ssl_timeout_deadline(s.duration)
	for {
		// Clear the error queue so SSL_get_error() reflects only this call.
		C.ERR_clear_error()
		mut res := C.SSL_connect(voidptr(s.ssl))
		if res == 1 {
			break
		}

		err_res := ssl_error(res, s.ssl)!
		if err_res == .ssl_error_want_read {
			s.wait_for_read(ssl_remaining_timeout(deadline))!
			continue
		}
		if err_res == .ssl_error_want_write {
			s.wait_for_write(ssl_remaining_timeout(deadline))!
			continue
		}
		return error('net.openssl SSLConn.complete_connect, could not connect using SSL. (${err_res}),err')
	}

	if s.config.validate {
		mut pcert := &C.X509(unsafe { nil })
		for {
			// Clear the error queue so SSL_get_error() reflects only this call.
			C.ERR_clear_error()
			mut res := C.SSL_do_handshake(voidptr(s.ssl))
			if res == 1 {
				break
			}

			err_res := ssl_error(res, s.ssl)!
			if err_res == .ssl_error_want_read {
				s.wait_for_read(ssl_remaining_timeout(deadline))!
				continue
			} else if err_res == .ssl_error_want_write {
				s.wait_for_write(ssl_remaining_timeout(deadline))!
				continue
			}
			return error('net.openssl SSLConn.complete_connect, could not validate SSL certificate. (${err_res}),err')
		}
		pcert = C.v_net_openssl_get1_peer_certificate(s.ssl)
		defer {
			if pcert != 0 {
				C.X509_free(pcert)
			}
		}
		res := C.SSL_get_verify_result(voidptr(s.ssl))
		if res != C.X509_V_OK {
			return error('net.openssl SSLConn.complete_connect, failed SSL handshake (OpenSSL SSL_get_verify_result = ${res})')
		}
	}
}

// read_timeout returns the current SSL read timeout.
pub fn (s &SSLConn) read_timeout() time.Duration {
	return s.duration
}

// set_read_timeout sets the read timeout used for subsequent SSL reads.
// A value of 0, or net.infinite_timeout means "wait forever".
pub fn (mut s SSLConn) set_read_timeout(timeout time.Duration) {
	s.duration = timeout
}

// write_timeout returns the current SSL write timeout.
pub fn (s &SSLConn) write_timeout() time.Duration {
	return s.write_timeout
}

// set_write_timeout sets the timeout for subsequent SSL writes, independently of reads.
// A value of 0, or net.infinite_timeout means "wait forever".
pub fn (mut s SSLConn) set_write_timeout(timeout time.Duration) {
	s.write_timeout = timeout
}

// set_read_deadline sets an absolute deadline for subsequent reads.
pub fn (mut s SSLConn) set_read_deadline(deadline time.Time) {
	s.read_deadline = deadline
}

// addr retrieves the local ip address and port number for this connection
pub fn (s &SSLConn) addr() !net.Addr {
	return net.addr_from_socket_handle(s.handle)
}

// peer_addr retrieves the ip address and port number used by the peer
pub fn (s &SSLConn) peer_addr() !net.Addr {
	return net.peer_addr_from_socket_handle(s.handle)
}

pub fn (mut s SSLConn) socket_read_into_ptr(buf_ptr &u8, len int) !int {
	mut res := 0
	$if trace_ssl ? {
		defer(fn) {
			if len > 0 {
				eprintln('${@METHOD} res: ${res}: buf_ptr: ${voidptr(buf_ptr):x}, len: ${len}, hex: ${unsafe { buf_ptr.vbytes(len).hex() }} data: `${unsafe { buf_ptr.vstring_with_len(len) }}`')
			}
		}
	}

	deadline := ssl_read_deadline(s.duration, s.read_deadline)
	// No readiness poll before SSL_read(): OpenSSL may hold decrypted but not
	// yet returned application data, which a socket-level select() cannot see.
	// The socket is non-blocking (see connect()), so a read with nothing
	// available returns WANT_READ and the wait below applies the deadline.
	for {
		// Clear the error queue so SSL_get_error() reflects only this call.
		C.ERR_clear_error()
		res = C.SSL_read(voidptr(s.ssl), buf_ptr, len)
		if res > 0 {
			return res
		} else if res == 0 {
			$if trace_ssl ? {
				eprintln('${@METHOD} ---> res: io.Eof')
			}
			return io.Eof{}
		} else {
			err_res := ssl_error(res, s.ssl)!
			match err_res {
				.ssl_error_want_read {
					s.wait_for_read(ssl_remaining_timeout(deadline)) or {
						$if trace_ssl ? {
							eprintln('${@METHOD} ---> res: ${err} .ssl_error_want_read')
						}
						return err
					}
				}
				.ssl_error_want_write {
					s.wait_for_write(ssl_remaining_timeout(deadline)) or {
						$if trace_ssl ? {
							eprintln('${@METHOD} ---> res: ${err} .ssl_error_want_write')
						}
						return err
					}
				}
				.ssl_error_zero_return {
					$if trace_ssl ? {
						eprintln('${@METHOD} ---> res: 0 .ssl_error_zero_return')
					}
					return 0
				}
				else {
					$if trace_ssl ? {
						eprintln('${@METHOD} ---> res: could not read, err_res: ${err_res}')
					}
					return error('net.openssl SSLConn.socket_read_into_ptr, could not read. (${err_res})')
				}
			}
		}
	}

	// Dead code, to satisfy the compiler
	return error('net.openssl SSLConn.socket_read_into_ptr, unknown error')
}

pub fn (mut s SSLConn) read(mut buffer []u8) !int {
	$if trace_ssl ? {
		eprintln('${@METHOD} buffer.len: ${buffer.len}')
	}
	return s.socket_read_into_ptr(&u8(buffer.data), buffer.len)
}

// write_ptr writes `len` bytes from `bytes` to the ssl connection
pub fn (mut s SSLConn) write_ptr(bytes &u8, len int) !int {
	mut total_sent := 0
	$if trace_ssl ? {
		defer(fn) {
			eprintln('${@METHOD} total_sent: ${total_sent}, bytes: ${voidptr(bytes):x}, len: ${len}, hex: ${unsafe { bytes.vbytes(len).hex() }}, data:-=-=-=-\n${unsafe { bytes.vstring_with_len(len) }}\n-=-=-=-')
		}
	}

	s.last_write_sent = 0
	if len <= 0 {
		return 0
	}
	s.write_failed = true
	deadline := ssl_timeout_deadline(s.write_timeout)
	unsafe {
		mut ptr_base := bytes
		for total_sent < len {
			if deadline.unix() != 0 && time.now() >= deadline {
				return error_with_code(net.err_timed_out.msg(), net.err_timed_out_code)
			}
			ptr := ptr_base + total_sent
			remaining := len - total_sent
			// Clear the error queue so SSL_get_error() reflects only this call.
			C.ERR_clear_error()
			mut sent := C.SSL_write(voidptr(s.ssl), ptr, remaining)
			if sent <= 0 {
				// SSL_write did not fully complete: OpenSSL may already have
				// flushed one or more complete records (which the peer can
				// decrypt and act on) before returning a retryable error, so the
				// sent count is no longer provable. Mark it indeterminate; a
				// later full success below resets it to the exact length.
				s.last_write_sent = -1
				err_res := ssl_error(sent, s.ssl)!
				if err_res == .ssl_error_want_read {
					s.wait_for_read(ssl_remaining_timeout(deadline))!
					continue
				} else if err_res == .ssl_error_want_write {
					s.wait_for_write(ssl_remaining_timeout(deadline))!
					continue
				} else if err_res == .ssl_error_zero_return {
					$if trace_ssl ? {
						eprintln('${@METHOD} ---> res: ssl write on closed connection .ssl_error_zero_return')
					}
					return error('net.openssl SSLConn.write_ptr, ssl write on closed connection') // TODO: error_with_code close
				}
				$if trace_ssl ? {
					eprintln('${@METHOD} ---> res: could not write SSL, err_res: ${err_res}')
				}
				return error_with_code('net.openssl SSLConn.write_ptr, could not write. (${err_res}),err',
					int(err_res))
			}
			total_sent += sent
			s.last_write_sent = total_sent
		}
	}
	s.write_failed = false
	return total_sent
}

// write writes data from `bytes` to the ssl connection
pub fn (mut s SSLConn) write(bytes []u8) !int {
	return s.write_ptr(&u8(bytes.data), bytes.len)!
}

// write_string writes a string to the ssl connection
pub fn (mut s SSLConn) write_string(str string) !int {
	$if trace_ssl ? {
		eprintln('${@METHOD} str: ${str}')
	}
	return s.write_ptr(str.str, str.len)
}

// select_once_result is the outcome of one raw C.select call.
enum select_once_result {
	ready
	not_ready
	timed_out
	interrupted
}

// select_once makes one C.select call with the given timeval: nil waits
// forever, otherwise the timeval is this call's literal timeout.
fn select_once(handle int, test Select, timeval_timeout &C.timeval) !select_once_result {
	set := C.fd_set{}

	// (Re)arm the set on every call: select() leaves its contents
	// unspecified after a failure, so a retry after EINTR must not reuse it.
	C.FD_ZERO(&set)
	C.FD_SET(handle, &set)
	// Inspect the raw result here instead of wrapping the call in
	// net.socket_error()!, which would turn EINTR (a spurious wakeup, e.g.
	// from the GC signalling another thread) into a hard error before the
	// retry in select() could ever run.
	mut res := -1
	match test {
		.read {
			res = C.select(handle + 1, &set, unsafe { nil }, unsafe { nil }, timeval_timeout)
		}
		.write {
			res = C.select(handle + 1, unsafe { nil }, &set, unsafe { nil }, timeval_timeout)
		}
		.except {
			res = C.select(handle + 1, unsafe { nil }, unsafe { nil }, &set, timeval_timeout)
		}
	}

	if res < 0 {
		if C.errno == C.EINTR {
			// errno is 4, Spurious wakeup from signal, keep waiting
			return select_once_result.interrupted
		}
		net.socket_error(res)!
		return error_with_code('net.openssl select, failed: ${res}', C.errno)
	} else if res == 0 {
		return select_once_result.timed_out
	}

	res = C.FD_ISSET(handle, &set)
	$if trace_ssl ? {
		eprintln('${@METHOD} ---> res: ${res}')
	}
	return if res != 0 { select_once_result.ready } else { select_once_result.not_ready }
}

// Select waits for an io operation (specified by parameter `test`) to be available
fn select(handle int, test Select, timeout time.Duration) !bool {
	$if trace_ssl ? {
		eprintln('${@METHOD} handle: ${handle}, timeout: ${timeout}')
	}
	$if !windows {
		if handle < 0 {
			return error_with_code('net.openssl: invalid socket handle for select', C.EINVAL)
		}
		if handle >= C.FD_SETSIZE {
			return error_with_code('net.openssl: socket handle exceeds FD_SETSIZE', C.EINVAL)
		}
	}
	is_infinite := timeout <= 0 || timeout == net.infinite_timeout
	deadline := ssl_timeout_deadline(timeout)

	$if is_coroutine ? {
		if goroutines.in_local_scheduler() {
			// Cooperative builds poll in slices so sibling coroutines run.
			mono_deadline := if is_infinite {
				u64(0)
			} else {
				time.sys_mono_now() + u64(timeout)
			}
			for {
				zero_tt := C.timeval{}
				result := select_once(handle, test, &zero_tt)!
				if result == .ready {
					return true
				}
				if result == .not_ready {
					return false
				}
				// .timed_out and .interrupted fall through to the deadline check.
				mut slice := time.millisecond
				if !is_infinite {
					now := time.sys_mono_now()
					if now >= mono_deadline {
						return error_with_code(net.err_timed_out.msg(), net.err_timed_out.code())
					}
					remaining := mono_deadline - now
					if remaining < u64(time.millisecond) {
						slice = time.Duration(remaining)
					}
				}
				coroutines.sleep(slice)
			}
		}
	}

	mut remaining_time := if is_infinite { i64(0) } else { timeout.milliseconds() }
	for is_infinite || remaining_time > 0 {
		seconds := remaining_time / 1000
		microseconds := (remaining_time % 1000) * 1000

		tt := C.timeval{
			tv_sec:  u64(seconds)
			tv_usec: u64(microseconds)
		}
		timeval_timeout := if is_infinite {
			&C.timeval(unsafe { nil })
		} else {
			&tt
		}

		result := select_once(handle, test, timeval_timeout)!
		if result == .interrupted {
			if !is_infinite {
				remaining_time = ssl_remaining_timeout(deadline).milliseconds()
			}
			continue
		} else if result == .timed_out {
			return error_with_code(net.err_timed_out.msg(), net.err_timed_out.code())
		}
		return result == .ready
	}

	return error_with_code(net.err_timed_out.msg(), net.err_timed_out.code())
}

// wait_for wraps the common wait code
fn wait_for(handle int, what Select, timeout time.Duration) ! {
	ready := select(handle, what, timeout)!
	if ready {
		return
	}

	return error_with_code(net.err_timed_out.msg(), net.err_timed_out.code())
}

// wait_for_write waits for a write io operation to be available. Pure
// raw-socket select() on s.handle — never touches the TLS context, so it is
// safe to call without holding any lock that guards concurrent access to the
// context itself (see h2_pooled_transport.v).
pub fn (mut s SSLConn) wait_for_write(timeout time.Duration) ! {
	return wait_for(s.handle, .write, timeout)
}

// wait_for_read waits for a read io operation to be available. Pure
// raw-socket select() on s.handle — never touches the TLS context, so it is
// safe to call without holding any lock that guards concurrent access to the
// context itself (see h2_pooled_transport.v).
pub fn (mut s SSLConn) wait_for_read(timeout time.Duration) ! {
	return wait_for(s.handle, .read, timeout)
}
