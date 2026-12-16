module mbedtls

import net
import os

fn test_mbedtls_ssl_listener_preserves_ipv6_literal_by_default() ! {
	$if macos || linux {
		cert_path := os.join_path(@VMODROOT, 'examples', 'ssl_server', 'cert', 'server.crt')
		key_path := os.join_path(@VMODROOT, 'examples', 'ssl_server', 'cert', 'server.key')
		mut listener := new_ssl_listener('[::1]:0', SSLConnectConfig{
			cert:     cert_path
			cert_key: key_path
		})!
		listener.shutdown()!
	}
}

fn test_mbedtls_ssl_listener_preserves_unspecified_ipv6_by_default() ! {
	$if macos || linux {
		cert_path := os.join_path(@VMODROOT, 'examples', 'ssl_server', 'cert', 'server.crt')
		key_path := os.join_path(@VMODROOT, 'examples', 'ssl_server', 'cert', 'server.key')
		mut listener := new_ssl_listener(':0', SSLConnectConfig{
			cert:     cert_path
			cert_key: key_path
		})!
		listener.shutdown()!
	}
}

fn test_mbedtls_ssl_listener_infers_hostname_family() ! {
	$if macos || linux {
		addrs := net.resolve_addrs('localhost:0', .unspec, .tcp)!
		assert addrs.len > 0
		cert_path := os.join_path(@VMODROOT, 'examples', 'ssl_server', 'cert', 'server.crt')
		key_path := os.join_path(@VMODROOT, 'examples', 'ssl_server', 'cert', 'server.key')
		mut listener := new_ssl_listener('localhost:0', SSLConnectConfig{
			cert:     cert_path
			cert_key: key_path
		})!
		defer {
			listener.shutdown() or {}
		}
		family := net.addr_from_socket_handle(listener.server_fd.fd).family()
		assert addrs.any(it.family() == family)
	}
}

fn test_shutdown_releases_unconnected_client_context() ! {
	mut conn := new_ssl_conn(alpn_protocols: ['http/1.1'])!
	assert conn.alpn_list != unsafe { nil }
	conn.shutdown()!
	assert !conn.opened
	assert conn.alpn_list == unsafe { nil }
	mut rejected := false
	conn.shutdown() or {
		rejected = true
		assert err.msg().contains('connection was not open')
	}
	assert rejected
}

const test_cert_dir = os.join_path(@VMODROOT, 'examples', 'ssl_server', 'cert')

fn test_system_ca_file_prefers_ssl_cert_file() {
	ca_path := os.join_path(test_cert_dir, 'ca.crt')
	os.setenv('SSL_CERT_FILE', ca_path, true)
	defer {
		os.unsetenv('SSL_CERT_FILE')
	}
	assert system_ca_file() == ca_path
}

fn test_validate_without_verify_uses_the_system_ca_bundle() ! {
	$if macos || linux {
		os.setenv('SSL_CERT_FILE', os.join_path(test_cert_dir, 'ca.crt'), true)
		defer {
			os.unsetenv('SSL_CERT_FILE')
		}
		mut listener := new_ssl_listener('127.0.0.1:0', SSLConnectConfig{
			cert:     os.join_path(test_cert_dir, 'server.crt')
			cert_key: os.join_path(test_cert_dir, 'server.key')
		})!
		defer {
			listener.shutdown() or {}
		}
		port := net.addr_from_socket_handle(listener.server_fd.fd).port()!
		server := spawn fn [mut listener] () {
			mut conn := listener.accept() or { return }
			conn.shutdown() or {}
		}()
		mut client := new_ssl_conn(validate: true)!
		client.dial('localhost', port)!
		client.shutdown()!
		server.wait()
	}
}
