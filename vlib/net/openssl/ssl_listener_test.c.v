// vtest build: present_openssl? && !(windows && tinyc)
module openssl

import net
import os
import time

fn new_test_ssl_listener(address string, family net.AddrFamily) !&SSLListener {
	cert_path := os.join_path(@VMODROOT, 'examples', 'ssl_server', 'cert', 'server.crt')
	key_path := os.join_path(@VMODROOT, 'examples', 'ssl_server', 'cert', 'server.key')
	return new_ssl_listener(address, SSLConnectConfig{
		cert:     cert_path
		cert_key: key_path
	},
		family: family
	)
}

fn load_test_certificate_pem() !string {
	cert_path := os.join_path(@VMODROOT, 'examples', 'ssl_server', 'cert', 'server.crt')
	return os.read_file(cert_path)
}

fn load_test_private_key_pem() !string {
	key_path := os.join_path(@VMODROOT, 'examples', 'ssl_server', 'cert', 'server.key')
	return os.read_file(key_path)
}

fn accept_one_ssl_connection(mut listener SSLListener) {
	mut conn := listener.accept() or { return }
	conn.duration = 500 * time.millisecond
	mut buffer := []u8{len: 1}
	_ := conn.read(mut buffer) or { 0 }
	conn.shutdown() or { panic(err) }
	conn.shutdown() or { panic(err) }
}

fn close_tcp_connection_after(mut conn net.TcpConn, delay time.Duration) {
	time.sleep(delay)
	conn.close() or {}
}

fn test_ssl_listener_honors_ipv6_family() ! {
	$if macos || linux {
		mut listener := new_test_ssl_listener('[::1]:0', .ip6)!
		defer {
			listener.shutdown() or {}
		}
		assert listener.tcp_listener.addr()!.family() == .ip6
	}
}

fn test_ssl_listener_infers_ipv6_family_from_address() ! {
	$if macos || linux {
		mut listener := new_ssl_listener('[::1]:0', SSLConnectConfig{
			cert:     os.join_path(@VMODROOT, 'examples', 'ssl_server', 'cert', 'server.crt')
			cert_key: os.join_path(@VMODROOT, 'examples', 'ssl_server', 'cert', 'server.key')
		})!
		defer {
			listener.shutdown() or {}
		}
		assert listener.tcp_listener.addr()!.family() == .ip6
	}
}

fn test_ssl_listener_infers_ipv6_family_from_unspecified_address() ! {
	$if macos || linux {
		mut listener := new_ssl_listener(':0', SSLConnectConfig{
			cert:     os.join_path(@VMODROOT, 'examples', 'ssl_server', 'cert', 'server.crt')
			cert_key: os.join_path(@VMODROOT, 'examples', 'ssl_server', 'cert', 'server.key')
		})!
		defer {
			listener.shutdown() or {}
		}
		assert listener.tcp_listener.addr()!.family() == .ip6
	}
}

fn test_ssl_listener_infers_hostname_family() ! {
	$if macos || linux {
		addrs := net.resolve_addrs('localhost:0', .unspec, .tcp)!
		assert addrs.len > 0
		mut listener := new_ssl_listener('localhost:0', SSLConnectConfig{
			cert:     os.join_path(@VMODROOT, 'examples', 'ssl_server', 'cert', 'server.crt')
			cert_key: os.join_path(@VMODROOT, 'examples', 'ssl_server', 'cert', 'server.key')
		})!
		defer {
			listener.shutdown() or {}
		}
		family := listener.tcp_listener.addr()!.family()
		assert addrs.any(it.family() == family)
	}
}

fn test_ssl_listener_handshake_honors_timeout() ! {
	mut listener := new_test_ssl_listener('127.0.0.1:0', .ip)!
	defer {
		listener.shutdown() or {}
	}
	address := listener.tcp_listener.addr()!.str()
	mut tcp_client := net.dial_tcp(address)!
	close_thread := spawn close_tcp_connection_after(mut tcp_client, time.second)

	mut ssl_conn := listener.accept_without_handshake()!
	defer {
		ssl_conn.shutdown() or {}
	}
	ssl_conn.duration = 100 * time.millisecond
	stopwatch := time.new_stopwatch()
	ssl_conn.accept_handshake() or {
		assert stopwatch.elapsed() < 500 * time.millisecond
		close_thread.wait()
		return
	}
	close_thread.wait()
	assert false, 'TLS handshake unexpectedly succeeded without receiving client TLS data'
}

fn test_ssl_remaining_timeout_clamps_expired_finite_deadline() {
	// A finite deadline that has already expired must report an immediate
	// timeout (a minimal positive duration), not net.infinite_timeout, so that
	// select()/wait_for() return net.err_timed_out instead of blocking forever
	// after a peer stalls mid-handshake/read past the configured timeout.
	expired := time.now().add(-time.second)
	remaining := ssl_remaining_timeout(expired)
	assert remaining > 0
	assert remaining != net.infinite_timeout
	// An unset deadline still means "wait forever".
	assert ssl_remaining_timeout(time.unix(0)) == net.infinite_timeout
	// A live finite deadline returns its actual remaining time.
	live := ssl_remaining_timeout(time.now().add(5 * time.second))
	assert live > 4 * time.second
	assert live <= 5 * time.second
}

fn test_ssl_listener_loads_in_memory_credentials_without_temp_files() ! {
	start := time.now().unix()
	mut listener := new_ssl_listener('127.0.0.1:0', SSLConnectConfig{
		cert:                   load_test_certificate_pem()!
		cert_key:               load_test_private_key_pem()!
		in_memory_verification: true
	})!
	listener.shutdown()!
	finish := time.now().unix()
	for timestamp in start .. finish + 1 {
		for name in ['v_srv_cert', 'v_srv_cert_key', 'v_srv_ca'] {
			assert !os.exists(os.join_path(os.temp_dir(), name + timestamp.str()))
		}
	}
}

@[unsafe]
fn test_ssl_listener_shutdown_is_idempotent() ! {
	mut listener := new_ssl_listener('127.0.0.1:0', SSLConnectConfig{
		cert:                   load_test_certificate_pem()!
		cert_key:               load_test_private_key_pem()!
		in_memory_verification: true
	})!
	listener.shutdown()!
	listener.shutdown()!
	assert listener.tcp_listener == unsafe { nil }
	assert listener.sslctx == unsafe { nil }
}

fn test_ssl_listener_rejects_malformed_trailing_in_memory_cert_pem() ! {
	malformed_cert := load_test_certificate_pem()! + '\n-----BEGIN CERTIFICATE-----\nnot valid\n'
	if _ := new_ssl_listener('127.0.0.1:0', SSLConnectConfig{
		cert:                   malformed_cert
		cert_key:               load_test_private_key_pem()!
		in_memory_verification: true
	})
	{
		assert false, 'listener accepted a malformed trailing certificate PEM'
	}
}

fn test_ssl_listener_rejects_malformed_trailing_in_memory_ca_pem() ! {
	malformed_ca := load_test_certificate_pem()! + '\n-----BEGIN CERTIFICATE-----\nnot valid\n'
	if _ := new_ssl_listener('127.0.0.1:0', SSLConnectConfig{
		cert:                   load_test_certificate_pem()!
		cert_key:               load_test_private_key_pem()!
		verify:                 malformed_ca
		validate:               true
		in_memory_verification: true
	})
	{
		assert false, 'listener accepted a malformed trailing CA PEM'
	}
}

fn test_ssl_listener_allows_duplicate_in_memory_ca_pem() ! {
	duplicate_ca := load_test_certificate_pem()! + load_test_certificate_pem()!
	mut listener := new_ssl_listener('127.0.0.1:0', SSLConnectConfig{
		cert:                   load_test_certificate_pem()!
		cert_key:               load_test_private_key_pem()!
		verify:                 duplicate_ca
		validate:               true
		in_memory_verification: true
	})!
	listener.shutdown()!
}

fn test_ssl_listener_advertises_client_ca_names() ! {
	cert_path := os.join_path(@VMODROOT, 'examples', 'ssl_server', 'cert', 'server.crt')
	key_path := os.join_path(@VMODROOT, 'examples', 'ssl_server', 'cert', 'server.key')
	mut file_listener := new_ssl_listener('127.0.0.1:0', SSLConnectConfig{
		cert:     cert_path
		cert_key: key_path
		verify:   cert_path
		validate: true
	})!
	assert C.v_net_openssl_SSL_CTX_client_CA_names_count(file_listener.sslctx) > 0
	file_listener.shutdown()!

	cert_pem := load_test_certificate_pem()!
	mut memory_listener := new_ssl_listener('127.0.0.1:0', SSLConnectConfig{
		cert:                   cert_pem
		cert_key:               load_test_private_key_pem()!
		verify:                 cert_pem
		validate:               true
		in_memory_verification: true
	})!
	assert C.v_net_openssl_SSL_CTX_client_CA_names_count(memory_listener.sslctx) > 0
	memory_listener.shutdown()!
}

fn test_ssl_listener_file_credentials_load_full_certificate_chain() ! {
	cert_path := os.join_path(os.temp_dir(),
		'v_openssl_listener_fullchain_${time.now().unix_nano()}.pem')
	os.write_file(cert_path, load_test_certificate_pem()! + load_test_certificate_pem()!)!
	defer {
		os.rm(cert_path) or {}
	}
	mut listener := new_ssl_listener('127.0.0.1:0', SSLConnectConfig{
		cert:     cert_path
		cert_key: os.join_path(@VMODROOT, 'examples', 'ssl_server', 'cert', 'server.key')
	})!
	defer {
		listener.shutdown() or {}
	}
	assert C.v_net_openssl_SSL_CTX_extra_chain_certs_count(listener.sslctx) == 1
}

fn test_ssl_listener_negotiates_alpn() ! {
	mut listener := new_ssl_listener('127.0.0.1:0', SSLConnectConfig{
		cert:                   load_test_certificate_pem()!
		cert_key:               load_test_private_key_pem()!
		in_memory_verification: true
		alpn_protocols:         ['h2', 'http/1.1']
	})!
	defer {
		listener.shutdown() or {}
	}
	port := listener.tcp_listener.addr()!.port()!
	server_thread := spawn accept_one_ssl_connection(mut listener)
	mut client := new_ssl_conn(SSLConnectConfig{
		alpn_protocols: ['http/1.1']
	})!
	client.dial('127.0.0.1', port)!
	assert client.negotiated_alpn() == 'http/1.1'
	client.duration = 500 * time.millisecond
	client.shutdown() or {}
	server_thread.wait()
}

fn C.X509_cmp(a &C.X509, b &C.X509) int

fn dial_reload_test_client(port int) !&SSLConn {
	mut client := new_ssl_conn(SSLConnectConfig{
		alpn_protocols: ['http/1.1']
	})!
	client.set_read_timeout(2 * time.second)
	client.dial('127.0.0.1', port) or {
		client.close() or {}
		return err
	}
	return client
}

fn test_ssl_listener_reloads_certificate_without_interrupting_existing_connection() ! {
	cert_path := os.join_path(os.temp_dir(), 'v_reload_${os.getpid()}.crt')
	key_path := os.join_path(os.temp_dir(), 'v_reload_${os.getpid()}.key')
	defer {
		os.rm(cert_path) or {}
		os.rm(key_path) or {}
	}
	os.write_file(cert_path, load_test_certificate_pem()!)!
	os.write_file(key_path, load_test_private_key_pem()!)!
	mut listener := new_ssl_listener('127.0.0.1:0', SSLConnectConfig{
		cert:           cert_path
		cert_key:       key_path
		alpn_protocols: ['http/1.1']
	})!
	defer { listener.shutdown() or {} }
	port := listener.tcp_listener.addr()!.port()!

	old_dial := spawn dial_reload_test_client(port)
	mut old_server := listener.accept()!
	defer { old_server.close() or {} }
	mut old_client := old_dial.wait()!
	defer { old_client.close() or {} }
	old_cert := C.v_net_openssl_get1_peer_certificate(old_client.ssl)
	assert old_cert != unsafe { nil }
	defer { C.X509_free(old_cert) }

	next_cert := os.read_file(os.join_path(@VMODROOT, 'examples', 'grpc', 'cert', 'server.crt'))!
	next_key := os.read_file(os.join_path(@VMODROOT, 'examples', 'grpc', 'cert', 'server.key'))!
	os.write_file(cert_path, next_cert)!
	os.write_file(key_path, next_key)!
	listener.reload_certificate()!

	new_dial := spawn dial_reload_test_client(port)
	mut new_server := listener.accept()!
	defer { new_server.close() or {} }
	mut new_client := new_dial.wait()!
	defer { new_client.close() or {} }
	new_cert := C.v_net_openssl_get1_peer_certificate(new_client.ssl)
	assert new_cert != unsafe { nil }
	defer { C.X509_free(new_cert) }
	assert C.X509_cmp(old_cert, new_cert) != 0
	assert new_client.negotiated_alpn() == 'http/1.1'

	// A valid key belonging to a different certificate must not replace the live context.
	os.write_file(key_path, load_test_private_key_pem()!)!
	if _ := listener.reload_certificate() {
		assert false, 'listener accepted a mismatched private key'
	}
	rollback_dial := spawn dial_reload_test_client(port)
	mut rollback_server := listener.accept()!
	defer { rollback_server.close() or {} }
	mut rollback_client := rollback_dial.wait()!
	defer { rollback_client.close() or {} }
	rollback_cert := C.v_net_openssl_get1_peer_certificate(rollback_client.ssl)
	assert rollback_cert != unsafe { nil }
	defer { C.X509_free(rollback_cert) }
	assert C.X509_cmp(new_cert, rollback_cert) == 0

	mut buf := []u8{len: 1}
	old_server.write_string('a')!
	assert old_client.read(mut buf)! == 1
	assert buf[0] == `a`
	old_client.write_string('b')!
	assert old_server.read(mut buf)! == 1
	assert buf[0] == `b`
}
