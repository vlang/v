module http

import net
import time

struct FailingErrorCodeConnection {
	fail_write bool
	error_code int = net.err_timed_out_code
}

fn (mut c FailingErrorCodeConnection) read(mut buf []u8) !int {
	_ = buf
	return error_with_code('read failed', c.error_code)
}

fn (mut c FailingErrorCodeConnection) write(buf []u8) !int {
	if c.fail_write {
		return error_with_code('write failed', c.error_code)
	}
	return buf.len
}

fn (mut c FailingErrorCodeConnection) close() {}

fn (mut c FailingErrorCodeConnection) set_timeouts(read_timeout time.Duration, write_timeout time.Duration) {
	_ = read_timeout
	_ = write_timeout
}

fn test_non_idempotent_transport_failure_preserves_its_cause_code() {
	// An arbitrary code proves that the no-retry marker remains independent of
	// the timeout codes that also suppress retries.
	for cause_code in [net.err_timed_out_code, 1234] {
		for write_failure in [false, true] {
			mut transport := &Transport{}
			request := Request{}
			key := transport_pool_key(&request, 'http', 'localhost', 80)
			transport.h1_idle[key] = [&H1PooledConn{
				key:        key
				vsc:        FailingErrorCodeConnection{
					fail_write: write_failure
					error_code: cause_code
				}
				idle_since: time.now()
			}]
			transport.round_trip(&request, .post, 'http', 'localhost', 80, '/', '', Header{}) or {
				assert err.code() == cause_code
				assert err.msg().contains(if write_failure { 'write failed' } else { 'read failed' })
				assert is_no_need_retry(err)
				continue
			}
			assert false, 'the failing transport must return its error'
		}
	}
}

fn test_http_refused_connection_uses_stable_error_code() ! {
	mut listener := net.listen_tcp(.ip, '127.0.0.1:0')!
	address := listener.addr()!
	listener.close()!
	for method in [Method.get, .post] {
		fetch(method: method, url: 'http://${address}/', max_retries: 1) or {
			assert err.code() == net.err_connection_refused.code()
			continue
		}
		assert false, 'dialing a closed port must fail'
	}
}

fn hold_silent_error_code_peer(mut listener net.TcpListener, release chan bool) {
	mut peer := listener.accept() or { return }
	defer { peer.close() or {} }
	_ = <-release
}

fn assert_http_read_timeout_code(method Method) ! {
	mut listener := net.listen_tcp(.ip, '127.0.0.1:0')!
	defer { listener.close() or {} }
	listener.set_accept_timeout(2 * time.second)
	address := listener.addr()!
	release := chan bool{cap: 1}
	server := spawn hold_silent_error_code_peer(mut listener, release)
	mut received_code := 0
	fetch(
		method:       method
		url:          'http://${address}/'
		read_timeout: 100 * time.millisecond
		max_retries:  1
	) or { received_code = err.code() }
	release <- true
	server.wait()
	assert received_code == net.err_timed_out_code
}

fn test_http_read_timeout_uses_same_code_for_get_and_post() ! {
	for method in [Method.get, .post] {
		assert_http_read_timeout_code(method)!
	}
}
