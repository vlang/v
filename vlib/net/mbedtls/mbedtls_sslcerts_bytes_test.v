import encoding.base64
import net.mbedtls

const bytes_test_cert_pem = $embed_file('../testdata/localhost_test_cert.pem').to_bytes()
const bytes_test_key_pem = $embed_file('../testdata/localhost_test_key.pem').to_bytes()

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

fn test_new_sslcerts_from_bytes_rejects_garbage() {
	mut rejected := false
	mbedtls.new_sslcerts_from_bytes([u8(1), 2, 3], []u8{}, []u8{}) or { rejected = true }
	assert rejected, 'garbage certificate bytes were accepted'
	rejected = false
	mbedtls.new_sslcerts_from_bytes([]u8{}, []u8{}, [u8(1), 2, 3]) or { rejected = true }
	assert rejected, 'garbage key bytes were accepted'
}
