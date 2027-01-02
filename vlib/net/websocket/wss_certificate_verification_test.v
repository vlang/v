module websocket

import net
import net.mbedtls
import time

const wss_test_cert_dir = @VEXEROOT + '/vlib/net/websocket/tests/tls_test_certs/'

fn start_self_signed_wss_peer() !(int, chan bool) {
	mut reservation := net.listen_tcp(.ip, '127.0.0.1:0')!
	port := reservation.addr()!.port()!
	reservation.close()!
	mut listener := mbedtls.new_ssl_listener('127.0.0.1:${port}', mbedtls.SSLConnectConfig{
		cert:     wss_test_cert_dir + 'server.crt'
		cert_key: wss_test_cert_dir + 'server.key'
		validate: false
	})!
	done := chan bool{cap: 1}
	spawn fn [mut listener, done] () {
		defer {
			listener.shutdown() or {}
		}
		mut conn := listener.accept() or {
			done <- false
			return
		}
		defer {
			conn.shutdown() or {}
		}
		mut buf := []u8{len: 16}
		for {
			n := conn.read(mut buf) or { break }
			if n == 0 {
				break
			}
		}
		done <- true
	}()
	return port, done
}

fn wait_for_wss_test_peer(done chan bool) {
	select {
		_ := <-done {
		}
		5 * time.second {
			assert false, 'TLS test peer did not finish'
		}
	}
}

fn wss_client_options() ClientOpt {
	return ClientOpt{
		read_timeout:  time.second
		write_timeout: time.second
	}
}

// test_wss_rejects_untrusted_certificate_by_default proves that wss:// does not
// complete a TLS handshake with a self-signed server unless the caller opts in.
fn test_wss_rejects_untrusted_certificate_by_default() ! {
	port, peer_done := start_self_signed_wss_peer()!
	mut client := new_client('wss://127.0.0.1:${port}', wss_client_options())!
	defer { client.dispose() }
	mut tcp := net.dial_tcp('127.0.0.1:${port}')!
	if _ := client.configure_socket(mut tcp) {
		assert false, 'wss:// accepted an untrusted self-signed certificate by default'
	} else {
		$if !use_openssl ? {
			assert err.code() == net.err_tls_certificate_invalid_code, 'expected a certificate rejection, got: ${err}'
		}
	}
	wait_for_wss_test_peer(peer_done)
}

// test_wss_reset_state_keeps_certificate_verification ensures that reconnect
// contexts do not silently disable the verification policy.
fn test_wss_reset_state_keeps_certificate_verification() ! {
	port, peer_done := start_self_signed_wss_peer()!
	mut client := new_client('wss://127.0.0.1:${port}', wss_client_options())!
	defer { client.dispose() }
	client.ssl_conn.shutdown() or {}
	client.reset_state()!
	mut tcp := net.dial_tcp('127.0.0.1:${port}')!
	if _ := client.configure_socket(mut tcp) {
		assert false, 'reconnect context accepted an untrusted certificate'
	} else {
		$if !use_openssl ? {
			assert err.code() == net.err_tls_certificate_invalid_code, 'expected a certificate rejection, got: ${err}'
		}
	}
	wait_for_wss_test_peer(peer_done)
}

// test_wss_accepts_explicit_ca verifies that callers can trust a specific CA.
fn test_wss_accepts_explicit_ca() ! {
	port, peer_done := start_self_signed_wss_peer()!
	mut client := new_client('wss://127.0.0.1:${port}', ClientOpt{
		read_timeout:  time.second
		write_timeout: time.second
		verify:        wss_test_cert_dir + 'ca.crt'
	})!
	defer { client.dispose() }
	mut tcp := net.dial_tcp('127.0.0.1:${port}')!
	client.configure_socket(mut tcp)!
	assert client.ssl_conn.owns_socket
	client.ssl_conn.shutdown()!
	wait_for_wss_test_peer(peer_done)
}

// test_wss_insecure_skip_verify_allows_self_signed checks the explicit opt-out.
fn test_wss_insecure_skip_verify_allows_self_signed() ! {
	port, peer_done := start_self_signed_wss_peer()!
	mut client := new_client('wss://127.0.0.1:${port}', ClientOpt{
		read_timeout:         time.second
		write_timeout:        time.second
		insecure_skip_verify: true
	})!
	defer { client.dispose() }
	mut tcp := net.dial_tcp('127.0.0.1:${port}')!
	client.configure_socket(mut tcp)!
	assert client.ssl_conn.owns_socket
	client.ssl_conn.shutdown()!
	wait_for_wss_test_peer(peer_done)
}
