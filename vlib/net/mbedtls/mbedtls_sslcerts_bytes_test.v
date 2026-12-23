import encoding.base64
import net.mbedtls
import os

$if network ? {
	import net
	import time
}

const bytes_test_cert_pem = $embed_file('../testdata/localhost_test_cert.pem').to_bytes()
const bytes_test_key_pem = $embed_file('../testdata/localhost_test_key.pem').to_bytes()
const bytes_test_key_encrypted_pem = $embed_file('../testdata/localhost_test_key_encrypted.pem').to_bytes()
const bytes_test_key_password = 'mbedtls-test-password'

fn bytes_test_pem_to_der(pem []u8, kind string) []u8 {
	body := pem.bytestr().replace('-----BEGIN ${kind}-----', '').replace('-----END ${kind}-----',
		'').replace('\n', '').replace('\r', '').trim_space()
	return base64.decode(body)
}

fn test_new_sslcerts_from_pem_bytes() {
	mut certs := mbedtls.new_sslcerts_from_bytes(bytes_test_cert_pem, bytes_test_cert_pem,
		bytes_test_key_pem)!
	defer {
		certs.cleanup()
	}
}

fn test_new_sslcerts_from_der_bytes() {
	cert_der := bytes_test_pem_to_der(bytes_test_cert_pem, 'CERTIFICATE')
	key_der := bytes_test_pem_to_der(bytes_test_key_pem, 'RSA PRIVATE KEY')
	mut certs := mbedtls.new_sslcerts_from_bytes(cert_der, cert_der, key_der)!
	defer {
		certs.cleanup()
	}
}

fn test_new_sslcerts_from_empty_bytes() {
	mut certs := mbedtls.new_sslcerts_from_bytes([]u8{}, []u8{}, []u8{})!
	defer {
		certs.cleanup()
	}
}

fn test_new_sslcerts_from_encrypted_bytes_with_password() {
	mut certs := mbedtls.new_sslcerts_from_bytes_with_password(bytes_test_cert_pem,
		bytes_test_cert_pem, bytes_test_key_encrypted_pem, bytes_test_key_password)!
	defer {
		certs.cleanup()
	}
	mut rejected := false
	mbedtls.new_sslcerts_from_bytes_with_password(bytes_test_cert_pem, bytes_test_cert_pem,
		bytes_test_key_encrypted_pem, 'wrong-password') or { rejected = true }
	assert rejected, 'encrypted key accepted with a wrong password'
	rejected = false
	mbedtls.new_sslcerts_from_bytes(bytes_test_cert_pem, bytes_test_cert_pem,
		bytes_test_key_encrypted_pem) or { rejected = true }
	assert rejected, 'encrypted key accepted without a password'
}

fn test_new_sslcerts_encrypted_from_file_and_memory_with_password() {
	key_path := os.join_path(os.vtmp_dir(), 'localhost_test_key_encrypted_${os.getpid()}.pem')
	os.write_file_array(key_path, bytes_test_key_encrypted_pem)!
	cert_path := os.join_path(os.vtmp_dir(), 'localhost_test_cert_${os.getpid()}.pem')
	os.write_file_array(cert_path, bytes_test_cert_pem)!
	defer {
		os.rm(key_path) or {}
		os.rm(cert_path) or {}
	}
	mut by_file := mbedtls.new_sslcerts_from_file_with_password('', cert_path, key_path,
		bytes_test_key_password)!
	by_file.cleanup()
	mut by_memory := mbedtls.new_sslcerts_in_memory_with_password('',
		bytes_test_cert_pem.bytestr(), bytes_test_key_encrypted_pem.bytestr(),
		bytes_test_key_password)!
	by_memory.cleanup()
}

fn bytes_test_accept(mut srv mbedtls.SSLListener) ! {
	mut cli := srv.accept_with_timeout(5 * time.second)!
	cli.shutdown()!
}

@[if network ?]
fn test_ssl_listener_from_config_bytes_with_encrypted_key() {
	mut port_listener := net.listen_tcp(.ip, '127.0.0.1:0')!
	port := port_listener.addr()!.port()!
	port_listener.close()!
	cfg := mbedtls.SSLConnectConfig{
		cert_bytes:        bytes_test_cert_pem
		cert_key_bytes:    bytes_test_key_encrypted_pem
		cert_key_password: bytes_test_key_password
		validate:          false
	}
	mut srv := mbedtls.new_ssl_listener('127.0.0.1:${port}', cfg)!
	defer {
		srv.shutdown() or {}
	}
	mut client := mbedtls.new_ssl_conn(validate: false)!
	defer {
		client.shutdown() or {}
	}
	worker := spawn bytes_test_accept(mut srv)
	client.dial('127.0.0.1', port) or {
		worker.wait() or {}
		assert false, 'dial: ${err}'
		return
	}
	worker.wait()!
}

@[if network ?]
fn test_ssl_listener_config_bytes_precedence_and_password() {
	cfg := mbedtls.SSLConnectConfig{
		cert:           '/does/not/exist.pem'
		cert_bytes:     bytes_test_cert_pem
		cert_key_bytes: bytes_test_key_pem
		validate:       false
	}
	mut srv := mbedtls.new_ssl_listener('127.0.0.1:0', cfg)!
	srv.shutdown() or {}

	bad_cfg := mbedtls.SSLConnectConfig{
		cert_bytes:        bytes_test_cert_pem
		cert_key_bytes:    bytes_test_key_encrypted_pem
		cert_key_password: 'wrong-password'
		validate:          false
	}
	mut rejected := false
	mbedtls.new_ssl_listener('127.0.0.1:0', bad_cfg) or { rejected = true }
	assert rejected, 'listener accepted an encrypted key with a wrong password'
}

fn test_new_sslcerts_from_bytes_rejects_garbage() {
	mut rejected := false
	mbedtls.new_sslcerts_from_bytes([u8(1), 2, 3], []u8{}, []u8{}) or { rejected = true }
	assert rejected, 'garbage certificate bytes were accepted'
	rejected = false
	mbedtls.new_sslcerts_from_bytes([]u8{}, []u8{}, [u8(1), 2, 3]) or { rejected = true }
	assert rejected, 'garbage key bytes were accepted'
}
