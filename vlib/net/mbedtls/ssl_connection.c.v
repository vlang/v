module mbedtls

import io
import net
import sync
import time

$if is_coroutine ? {
	import coroutines
	import goroutines
}

const mbedtls_client_read_timeout_ms = $d('mbedtls_client_read_timeout_ms', 10_000)
const mbedtls_server_read_timeout_ms = $d('mbedtls_server_read_timeout_ms', 41_000)
const default_mbedtls_client_read_timeout = mbedtls_client_read_timeout_ms * time.millisecond
const default_mbedtls_server_read_timeout = mbedtls_server_read_timeout_ms * time.millisecond

fn init_rng(mut ctr_drbg C.mbedtls_ctr_drbg_context, mut entropy C.mbedtls_entropy_context) ! {
	$if trace_ssl ? {
		eprintln(@METHOD)
	}
	C.mbedtls_ctr_drbg_init(&ctr_drbg)
	C.mbedtls_entropy_init(&entropy)
	ret := C.mbedtls_ctr_drbg_seed(&ctr_drbg, C.mbedtls_entropy_func, &entropy, 0, 0)
	if ret != 0 {
		C.mbedtls_ctr_drbg_free(&ctr_drbg)
		C.mbedtls_entropy_free(&entropy)
		return error_with_code('net.mbedtls init_rng, failed to seed ssl context: ${ret}', ret)
	}
	// C.mbedtls_debug_set_threshold(5)
}

fn free_rng(mut ctr_drbg C.mbedtls_ctr_drbg_context, mut entropy C.mbedtls_entropy_context) {
	C.mbedtls_ctr_drbg_free(&ctr_drbg)
	C.mbedtls_entropy_free(&entropy)
}

// SSLCerts represents a pair of CA and client certificates + key
pub struct SSLCerts {
pub mut:
	cacert      C.mbedtls_x509_crt
	client_cert C.mbedtls_x509_crt
	client_key  C.mbedtls_pk_context
}

// new_sslcerts initializes and returns a pair of SSL certificates and key
pub fn new_sslcerts() &SSLCerts {
	mut certs := SSLCerts{}
	C.mbedtls_x509_crt_init(&certs.cacert)
	C.mbedtls_x509_crt_init(&certs.client_cert)
	C.mbedtls_pk_init(&certs.client_key)
	return &certs
}

// pk_parse_key_with_password calls mbedtls_pk_parse_key with `password`, or
// with no password when it is empty: mbedTLS does not support an empty
// password, and a non-empty password is also accepted for unencrypted keys.
fn pk_parse_key_with_password(key_ctx &C.mbedtls_pk_context, key &u8, key_len uint, password string, rng &C.mbedtls_ctr_drbg_context) int {
	if password == '' {
		return C.mbedtls_pk_parse_key(key_ctx, key, key_len, 0, 0, C.mbedtls_ctr_drbg_random,
			rng)
	}
	return C.mbedtls_pk_parse_key(key_ctx, key, key_len, password.str, uint(password.len),
		C.mbedtls_ctr_drbg_random, rng)
}

// pk_parse_keyfile_with_password calls mbedtls_pk_parse_keyfile with
// `password`, or with no password when it is empty.
fn pk_parse_keyfile_with_password(key_ctx &C.mbedtls_pk_context, path string, password string, rng &C.mbedtls_ctr_drbg_context) int {
	if password == '' {
		return C.mbedtls_pk_parse_keyfile(key_ctx, &char(path.str), 0, C.mbedtls_ctr_drbg_random,
			rng)
	}
	return C.mbedtls_pk_parse_keyfile(key_ctx, &char(path.str), &char(password.str),
		C.mbedtls_ctr_drbg_random, rng)
}

// new_sslcerts_in_memory creates a pair of SSL certificates, given their contents (not paths).
pub fn new_sslcerts_in_memory(verify string, cert string, cert_key string) !&SSLCerts {
	mut ctr_drbg := C.mbedtls_ctr_drbg_context{}
	mut entropy := C.mbedtls_entropy_context{}
	init_rng(mut ctr_drbg, mut entropy)!
	defer {
		free_rng(mut ctr_drbg, mut entropy)
	}
	return new_sslcerts_in_memory_with_rng(verify, cert, cert_key, '', &ctr_drbg)
}

// new_sslcerts_in_memory_with_password creates a pair of SSL certificates
// from their contents, decrypting an encrypted `cert_key` with `password`.
pub fn new_sslcerts_in_memory_with_password(verify string, cert string, cert_key string, password string) !&SSLCerts {
	mut ctr_drbg := C.mbedtls_ctr_drbg_context{}
	mut entropy := C.mbedtls_entropy_context{}
	init_rng(mut ctr_drbg, mut entropy)!
	defer {
		free_rng(mut ctr_drbg, mut entropy)
	}
	return new_sslcerts_in_memory_with_rng(verify, cert, cert_key, password, &ctr_drbg)
}

fn new_sslcerts_in_memory_with_rng(verify string, cert string, cert_key string, password string, rng &C.mbedtls_ctr_drbg_context) !&SSLCerts {
	mut certs := new_sslcerts()
	if verify != '' {
		ret := C.mbedtls_x509_crt_parse(&certs.cacert, verify.str, verify.len + 1)
		if ret != 0 {
			certs.cleanup()
			return error_with_code('net.mbedtls new_sslcerts_in_memory, mbedtls_x509_crt_parse error 1 ret: ${ret}',
				ret)
		}
	}
	if cert != '' {
		ret := C.mbedtls_x509_crt_parse(&certs.client_cert, cert.str, cert.len + 1)
		if ret != 0 {
			certs.cleanup()
			return error_with_code('net.mbedtls new_sslcerts_in_memory, mbedtls_x509_crt_parse error 2 ret: ${ret}',
				ret)
		}
	}
	if cert_key != '' {
		ret := pk_parse_key_with_password(&certs.client_key, cert_key.str,
			uint(cert_key.len + 1), password, rng)
		if ret != 0 {
			certs.cleanup()
			return error_with_code('net.mbedtls new_sslcerts_in_memory, mbedtls_pk_parse_key error ret: ${ret}',
				ret)
		}
	}
	return certs
}

// new_sslcerts_from_file creates a new pair of SSL certificates, given their paths on the filesystem.
pub fn new_sslcerts_from_file(verify string, cert string, cert_key string) !&SSLCerts {
	mut ctr_drbg := C.mbedtls_ctr_drbg_context{}
	mut entropy := C.mbedtls_entropy_context{}
	init_rng(mut ctr_drbg, mut entropy)!
	defer {
		free_rng(mut ctr_drbg, mut entropy)
	}
	return new_sslcerts_from_file_with_rng(verify, cert, cert_key, '', &ctr_drbg)
}

// new_sslcerts_from_file_with_password creates a pair of SSL certificates
// from their paths, decrypting an encrypted `cert_key` file with `password`.
pub fn new_sslcerts_from_file_with_password(verify string, cert string, cert_key string, password string) !&SSLCerts {
	mut ctr_drbg := C.mbedtls_ctr_drbg_context{}
	mut entropy := C.mbedtls_entropy_context{}
	init_rng(mut ctr_drbg, mut entropy)!
	defer {
		free_rng(mut ctr_drbg, mut entropy)
	}
	return new_sslcerts_from_file_with_rng(verify, cert, cert_key, password, &ctr_drbg)
}

fn new_sslcerts_from_file_with_rng(verify string, cert string, cert_key string, password string, rng &C.mbedtls_ctr_drbg_context) !&SSLCerts {
	mut certs := new_sslcerts()
	if verify != '' {
		ret := C.mbedtls_x509_crt_parse_file(&certs.cacert, &char(verify.str))
		if ret != 0 {
			certs.cleanup()
			return error_with_code('net.mbedtls new_sslcerts_from_file, mbedtls_x509_crt_parse_file error 1 ret: ${ret}',
				ret)
		}
	}
	if cert != '' {
		ret := C.mbedtls_x509_crt_parse_file(&certs.client_cert, &char(cert.str))
		if ret != 0 {
			certs.cleanup()
			return error_with_code('net.mbedtls new_sslcerts_from_file, mbedtls_x509_crt_parse_file error 2 ret: ${ret}',
				ret)
		}
	}
	if cert_key != '' {
		ret := pk_parse_keyfile_with_password(&certs.client_key, cert_key, password, rng)
		if ret != 0 {
			certs.cleanup()
			return error_with_code('net.mbedtls new_sslcerts_from_file, mbedtls_pk_parse_keyfile error ret: ${ret}',
				ret)
		}
	}
	return certs
}

// new_sslcerts_from_bytes creates a pair of SSL certificates from their bytes
// (not paths). Each item may be PEM or DER encoded, and an empty item is
// skipped, as in new_sslcerts_in_memory. mbedTLS copies the parsed material,
// so the byte slices need not outlive this call.
pub fn new_sslcerts_from_bytes(verify []u8, cert []u8, cert_key []u8) !&SSLCerts {
	return new_sslcerts_from_bytes_with_password(verify, cert, cert_key, '')
}

// new_sslcerts_from_bytes_with_password creates a pair of SSL certificates
// from their bytes like new_sslcerts_from_bytes, decrypting an encrypted
// `cert_key` with `password`.
pub fn new_sslcerts_from_bytes_with_password(verify []u8, cert []u8, cert_key []u8, password string) !&SSLCerts {
	mut ctr_drbg := C.mbedtls_ctr_drbg_context{}
	mut entropy := C.mbedtls_entropy_context{}
	init_rng(mut ctr_drbg, mut entropy)!
	defer {
		free_rng(mut ctr_drbg, mut entropy)
	}
	return new_sslcerts_from_bytes_with_rng(verify, cert, cert_key, password, &ctr_drbg)
}

// pem_terminated_bytes returns `data` with a trailing NUL byte for mbedTLS PEM
// parsing, which requires NUL-terminated input and counts the NUL in the
// length. An existing trailing NUL is kept, so no second terminator is added.
fn pem_terminated_bytes(data []u8) []u8 {
	if data.len == 0 || data[data.len - 1] == 0 {
		return data
	}
	mut buf := data.clone()
	buf << u8(0)
	return buf
}

fn contains_bytes(data []u8, needle string) bool {
	if needle.len == 0 {
		return true
	}
	if data.len < needle.len {
		return false
	}
	for i in 0 .. data.len - needle.len + 1 {
		mut matched := true
		for j in 0 .. needle.len {
			if data[i + j] != needle[j] {
				matched = false
				break
			}
		}
		if matched {
			return true
		}
	}
	return false
}

// parse_crt_from_bytes parses PEM or DER certificate bytes into `dst`.
// PEM input must be NUL-terminated with the NUL counted in the length, while
// DER input must be passed with its exact length: appending a NUL to DER
// would make mbedTLS read one byte past the slice (see the sniff in
// mbedtls_x509_crt_parse). Detection therefore mirrors mbedTLS's own: a PEM
// header means PEM, anything else is DER.
fn parse_crt_from_bytes(dst &C.mbedtls_x509_crt, data []u8) int {
	if contains_bytes(data, '-----BEGIN CERTIFICATE-----') {
		buf := pem_terminated_bytes(data)
		return C.mbedtls_x509_crt_parse(dst, buf.data, uint(buf.len))
	}
	return C.mbedtls_x509_crt_parse(dst, data.data, uint(data.len))
}

// parse_key_from_bytes parses PEM or DER private key bytes into `dst`,
// decrypting with `password` when it is non-empty. The PEM/DER split follows
// parse_crt_from_bytes and the sniff in mbedtls_pk_parse_key.
fn parse_key_from_bytes(dst &C.mbedtls_pk_context, data []u8, password string, rng &C.mbedtls_ctr_drbg_context) int {
	if contains_bytes(data, '-----BEGIN ') {
		buf := pem_terminated_bytes(data)
		return pk_parse_key_with_password(dst, buf.data, uint(buf.len), password, rng)
	}
	return pk_parse_key_with_password(dst, data.data, uint(data.len), password, rng)
}

fn new_sslcerts_from_bytes_with_rng(verify []u8, cert []u8, cert_key []u8, password string, rng &C.mbedtls_ctr_drbg_context) !&SSLCerts {
	mut certs := new_sslcerts()
	if verify.len != 0 {
		ret := parse_crt_from_bytes(&certs.cacert, verify)
		if ret != 0 {
			certs.cleanup()
			return error_with_code('net.mbedtls new_sslcerts_from_bytes, mbedtls_x509_crt_parse error 1 ret: ${ret}',
				ret)
		}
	}
	if cert.len != 0 {
		ret := parse_crt_from_bytes(&certs.client_cert, cert)
		if ret != 0 {
			certs.cleanup()
			return error_with_code('net.mbedtls new_sslcerts_from_bytes, mbedtls_x509_crt_parse error 2 ret: ${ret}',
				ret)
		}
	}
	if cert_key.len != 0 {
		ret := parse_key_from_bytes(&certs.client_key, cert_key, password, rng)
		if ret != 0 {
			certs.cleanup()
			return error_with_code('net.mbedtls new_sslcerts_from_bytes, mbedtls_pk_parse_key error ret: ${ret}',
				ret)
		}
	}
	return certs
}

fn config_has_verify(config SSLConnectConfig) bool {
	return config.verify != '' || config.verify_bytes.len != 0
}

fn config_has_client_cert(config SSLConnectConfig) bool {
	return config.cert != '' || config.cert_key != '' || config.cert_bytes.len != 0
		|| config.cert_key_bytes.len != 0
}

fn config_has_certs(config SSLConnectConfig) bool {
	return config_has_verify(config) || config_has_client_cert(config)
}

// sslcerts_load_from_config parses the certificates and key configured in
// `config` into the already-initialised `certs`. Each field is taken from
// its `*_bytes` form when set (PEM or DER), otherwise from its string form
// (memory when in_memory_verification is set, otherwise a file path). A
// pre-loaded CA bundle in `certs.cacert` is kept: parsed certificates append
// to it, as the client default-CA load relies on.
fn sslcerts_load_from_config(certs &SSLCerts, config SSLConnectConfig, rng &C.mbedtls_ctr_drbg_context) ! {
	if config.verify_bytes.len != 0 {
		ret := parse_crt_from_bytes(&certs.cacert, config.verify_bytes)
		if ret != 0 {
			return error_with_code('net.mbedtls sslcerts_load_from_config, failed to parse the verify CA bundle, ret: ${ret}',
				ret)
		}
	} else if config.verify != '' {
		ret := if config.in_memory_verification {
			C.mbedtls_x509_crt_parse(&certs.cacert, config.verify.str, uint(config.verify.len + 1))
		} else {
			C.mbedtls_x509_crt_parse_file(&certs.cacert, &char(config.verify.str))
		}
		if ret != 0 {
			return error_with_code('net.mbedtls sslcerts_load_from_config, failed to parse the verify CA bundle, ret: ${ret}',
				ret)
		}
	}
	if config.cert_bytes.len != 0 {
		ret := parse_crt_from_bytes(&certs.client_cert, config.cert_bytes)
		if ret != 0 {
			return error_with_code('net.mbedtls sslcerts_load_from_config, failed to parse the client certificate, ret: ${ret}',
				ret)
		}
	} else if config.cert != '' {
		ret := if config.in_memory_verification {
			C.mbedtls_x509_crt_parse(&certs.client_cert, config.cert.str, uint(config.cert.len + 1))
		} else {
			C.mbedtls_x509_crt_parse_file(&certs.client_cert, &char(config.cert.str))
		}
		if ret != 0 {
			return error_with_code('net.mbedtls sslcerts_load_from_config, failed to parse the client certificate, ret: ${ret}',
				ret)
		}
	}
	if config.cert_key_bytes.len != 0 {
		ret := parse_key_from_bytes(&certs.client_key, config.cert_key_bytes, config.cert_key_password,
			rng)
		if ret != 0 {
			return error_with_code('net.mbedtls sslcerts_load_from_config, failed to parse the client key, ret: ${ret}',
				ret)
		}
	} else if config.cert_key != '' {
		ret := if config.in_memory_verification {
			pk_parse_key_with_password(&certs.client_key, config.cert_key.str,
				uint(config.cert_key.len + 1), config.cert_key_password, rng)
		} else {
			pk_parse_keyfile_with_password(&certs.client_key, config.cert_key, config.cert_key_password,
				rng)
		}
		if ret != 0 {
			return error_with_code('net.mbedtls sslcerts_load_from_config, failed to parse the client key, ret: ${ret}',
				ret)
		}
	}
}

// cleanup frees the SSL certificates
pub fn (mut c SSLCerts) cleanup() {
	C.mbedtls_x509_crt_free(&c.cacert)
	C.mbedtls_x509_crt_free(&c.client_cert)
	C.mbedtls_pk_free(&c.client_key)
}

// SSLConn is a TLS connection. It does not synchronize access to its TLS context.
// Calls on the same connection must be serialized, including read, write, timeout
// changes, and close/shutdown. One reader and one writer must not call it concurrently.
pub struct SSLConn {
mut:
	initialized bool
	// Accepted connections borrow the allocations referenced by their config copy.
	owns_config bool = true
pub:
	config SSLConnectConfig
pub mut:
	server_fd     C.mbedtls_net_context
	ssl           C.mbedtls_ssl_context
	conf          C.mbedtls_ssl_config
	certs         &SSLCerts = nil
	ctr_drbg      C.mbedtls_ctr_drbg_context
	entropy       C.mbedtls_entropy_context
	handle        int
	duration      time.Duration
	opened        bool
	ip            string
	read_timeout  time.Duration
	write_timeout time.Duration = net.tcp_default_write_timeout
	read_deadline time.Time

	owns_socket bool
	// alpn_list is a NUL-terminated C array of pointers to the protocol
	// strings in config.alpn_protocols. mbedtls stores this pointer without
	// copying, so it must outlive the SSL config; it is freed in shutdown().
	alpn_list &&char = nil
	// last_write_sent reports the most recent write_ptr's progress for retry
	// decisions: 0 = provably nothing was sent (safe to replay), or -1 = the
	// count is indeterminate because a failed/retryable write may have already
	// flushed a record to the peer (TLS cannot prove zero). On full success it
	// equals the bytes written.
	last_write_sent int
}

// SSLListener listens on a TCP port and accepts connection secured with TLS
pub struct SSLListener {
	saddr   string
	config  SSLConnectConfig
	options SSLListenerOptions
mut:
	server_fd C.mbedtls_net_context
	ssl       C.mbedtls_ssl_context
	conf      C.mbedtls_ssl_config
	certs     &SSLCerts = nil
	ctr_drbg  C.mbedtls_ctr_drbg_context
	entropy   C.mbedtls_entropy_context
	rng_mutex &sync.Mutex = sync.new_mutex()
	opened    bool
	// alpn_list is a NUL-terminated C array of pointers to the protocol
	// strings in config.alpn_protocols, advertised by accepted connections.
	// It must outlive the SSL config and is freed in shutdown().
	alpn_list &&char = nil
	// handle		int
	// duration	time.Duration
}

// SSLListenerOptions configures the TCP listener used by an SSLListener.
@[params]
pub struct SSLListenerOptions {
pub:
	family net.AddrFamily = .unspec
}

// new_ssl_listener creates a new SSLListener binding to `saddr`.
pub fn new_ssl_listener(saddr string, config SSLConnectConfig, options SSLListenerOptions) !&SSLListener {
	mut listener := &SSLListener{
		saddr:   saddr
		config:  config
		options: options
	}
	listener.init()!
	listener.opened = true
	return listener
}

// finish the listener and clean up resources
pub fn (mut l SSLListener) shutdown() ! {
	$if trace_ssl ? {
		eprintln(@METHOD)
	}
	if l.certs != nil {
		l.certs.cleanup()
	}
	C.mbedtls_ssl_free(&l.ssl)
	C.mbedtls_ssl_config_free(&l.conf)
	free_rng(mut l.ctr_drbg, mut l.entropy)
	if l.alpn_list != nil {
		C.free(l.alpn_list)
		l.alpn_list = nil
	}
	if l.opened {
		C.mbedtls_net_free(&l.server_fd)
	}
}

fn listen_ssl_tcp(saddr string, family net.AddrFamily, options net.ListenOptions) !&net.TcpListener {
	if family != .unspec {
		return net.listen_tcp(family, saddr, options)
	}
	address, _ := net.split_address(saddr)!
	if address == '' || address == '::' {
		return net.listen_tcp(.ip6, saddr, options)
	}
	addrs := net.resolve_addrs(saddr, .unspec, .tcp)!
	mut attempted := []net.AddrFamily{}
	mut errors := []IError{}
	for addr in addrs {
		candidate := addr.family()
		if candidate in attempted {
			continue
		}
		attempted << candidate
		listener := net.listen_tcp(candidate, saddr, options) or {
			errors << err
			continue
		}
		return listener
	}
	if errors.len > 0 {
		return errors[errors.len - 1]
	}
	return error('net.mbedtls SSLListener.init, no addresses resolved for ${saddr}')
}

// internal function to init and bind the listener
fn (mut l SSLListener) init() ! {
	$if trace_ssl ? {
		eprintln(@METHOD)
	}

	if (l.config.cert == '' && l.config.cert_bytes.len == 0)
		|| (l.config.cert_key == '' && l.config.cert_key_bytes.len == 0) {
		return error('net.mbedtls SSLListener.init, no certificate or key provided')
	}
	if l.config.validate && !config_has_verify(l.config) {
		return error('net.mbedtls SSLListener.init, no root CA provided')
	}
	C.mbedtls_net_init(&l.server_fd)
	C.mbedtls_ssl_init(&l.ssl)
	C.mbedtls_ssl_config_init(&l.conf)
	init_rng(mut l.ctr_drbg, mut l.entropy)!
	l.certs = new_sslcerts()

	C.mbedtls_ssl_conf_rng(&l.conf, tls_listener_rng, &l)

	mut ret := 0

	sslcerts_load_from_config(l.certs, l.config, &l.ctr_drbg) or {
		return error('net.mbedtls SSLListener.init, cert failure, err: ${err}')
	}

	if l.config.validate {
		C.mbedtls_ssl_conf_authmode(&l.conf, C.MBEDTLS_SSL_VERIFY_REQUIRED)
	}

	tcp_listener := listen_ssl_tcp(l.saddr, l.options.family, net.ListenOptions{
		backlog: C.MBEDTLS_NET_LISTEN_BACKLOG
	}) or { return error('net.mbedtls SSLListener.init, listen_tcp failed for ${l.saddr}: ${err}') }
	l.server_fd.fd = tcp_listener.sock.handle
	l.opened = true
	net.set_blocking(l.server_fd.fd, true) or {
		l.shutdown() or {}
		return error('net.mbedtls SSLListener.init, could not make listener socket blocking: ${err}')
	}

	ret = C.mbedtls_ssl_config_defaults(&l.conf, C.MBEDTLS_SSL_IS_SERVER,
		C.MBEDTLS_SSL_TRANSPORT_STREAM, C.MBEDTLS_SSL_PRESET_DEFAULT)
	if ret != 0 {
		l.shutdown() or {}
		return error_with_code("net.mbedtls SSLListener.init, mbedtls_ssl_config_defaults can't set config defaults ret: ${ret}",
			ret)
	}
	listener_read_timeout := ssl_listener_read_timeout(l.config)
	$if trace_mbedtls_timeouts ? {
		dump(listener_read_timeout)
	}
	C.mbedtls_ssl_conf_read_timeout(&l.conf, ssl_read_timeout_ms(listener_read_timeout))

	C.mbedtls_ssl_conf_ca_chain(&l.conf, &l.certs.cacert, nil)
	ret = C.mbedtls_ssl_conf_own_cert(&l.conf, &l.certs.client_cert, &l.certs.client_key)
	if ret != 0 {
		l.shutdown() or {}
		return error_with_code("net.mbedtls SSLListener.init, mbedtls_ssl_conf_own_cert can't load certificate ret: ${ret}",
			ret)
	}

	// Advertise ALPN protocols for accepted connections to select from.
	// See the matching client-side logic in SSLConn.init for lifetime notes.
	if l.config.alpn_protocols.len > 0 {
		n := l.config.alpn_protocols.len
		l.alpn_list = unsafe { &&char(C.malloc(int((n + 1) * int(sizeof(voidptr))))) }
		if l.alpn_list == nil {
			l.shutdown() or {}
			return error('net.mbedtls SSLListener.init, failed to allocate ALPN list')
		}
		unsafe {
			for i, proto in l.config.alpn_protocols {
				l.alpn_list[i] = &char(proto.str)
			}
			l.alpn_list[n] = &char(0)
		}
		ret = C.mbedtls_ssl_conf_alpn_protocols(&l.conf, voidptr(l.alpn_list))
		if ret != 0 {
			l.shutdown() or {}
			return error_with_code('net.mbedtls SSLListener.init, mbedtls_ssl_conf_alpn_protocols failed ret: ${ret}',
				ret)
		}
	}

	ret = C.mbedtls_ssl_setup(&l.ssl, &l.conf)
	if ret != 0 {
		l.shutdown() or {}
		return error_with_code("net.mbedtls SSLListener.init, mbedtls_ssl_setup can't setup ssl ret: ${ret}",
			ret)
	}

	if get_cert_callback := l.config.get_certificate {
		l.init_sni(get_cert_callback)
	}
}

fn tls_listener_rng(p_rng voidptr, output &u8, output_len uint) int {
	mut listener := &SSLListener(p_rng)
	listener.rng_mutex.lock()
	defer {
		listener.rng_mutex.unlock()
	}
	return C.mbedtls_ctr_drbg_random(&listener.ctr_drbg, output, output_len)
}

// setup SNI callback
fn (mut l SSLListener) init_sni(get_cert_callback fn (mut SSLListener, string) !&SSLCerts) {
	$if trace_ssl ? {
		eprintln(@METHOD)
	}
	C.mbedtls_ssl_conf_sni(&l.conf, fn [get_cert_callback, mut l] (p_info voidptr, ssl &C.mbedtls_ssl_context, name &u8, lng uint) int {
		host := unsafe { name.vstring_literal_with_len(int(lng)) }
		if certs := get_cert_callback(mut l, host) {
			return C.mbedtls_ssl_set_hs_own_cert(ssl, &certs.client_cert, &certs.client_key)
		} else {
			return -1
		}
	}, &l.conf)
}

// accept accepts a new connection and returns an SSLConn of the connected client.
pub fn (mut l SSLListener) accept() !&SSLConn {
	mut conn := l.accept_tcp_connection()!

	C.mbedtls_ssl_init(&conn.ssl)
	conn.conf = l.conf
	ret := C.mbedtls_ssl_setup(&conn.ssl, &conn.conf)
	if ret != 0 {
		conn.shutdown() or {}
		return error_with_code('net.mbedtls SSLListener.accept, mbedtls_ssl_setup SSL setup failed ret: ${ret}',
			ret)
	}

	C.mbedtls_ssl_set_bio(&conn.ssl, &conn.server_fd, C.v_mbedtls_net_send, C.mbedtls_net_recv,
		C.mbedtls_net_recv_timeout)
	conn.server_handshake(net.infinite_timeout)!
	net.set_blocking(conn.handle, false) or {
		conn.shutdown() or {}
		return err
	}
	return conn
}

fn (mut l SSLListener) accept_tcp_connection() !&SSLConn {
	mut conn := &SSLConn{
		config:        l.config
		owns_config:   false
		duration:      ssl_listener_read_timeout(l.config)
		read_timeout:  ssl_listener_read_timeout(l.config)
		write_timeout: l.config.write_timeout
		opened:        true
	}
	ip := [16]u8{}
	iplen := uint(0)

	ret := C.mbedtls_net_accept(&l.server_fd, &conn.server_fd, &ip, 16, &iplen)
	if ret != 0 {
		return error_with_code("net.mbedtls SSLListener.accept, mbedtls_net_accept can't accept connection ret: ${ret}",
			ret)
	}
	conn.handle = conn.server_fd.fd
	conn.owns_socket = true
	if iplen == 4 {
		conn.ip = '${ip[0]}.${ip[1]}.${ip[2]}.${ip[3]}'
	}
	return conn
}

// do_handshake_loop drives the non-blocking TLS server handshake to completion
// (or `deadline`). It never calls shutdown: on any error it just returns, leaving
// cleanup to the caller. server_handshake wraps it for the synchronous accept
// path (self-shutdown on error); the threaded server path (complete_handshake)
// lets its worker defer own the single shutdown instead.
fn (mut conn SSLConn) do_handshake_loop(deadline time.Time) ! {
	mut ret := C.mbedtls_ssl_handshake(&conn.ssl)
	for ret != 0 {
		match ret {
			C.MBEDTLS_ERR_SSL_WANT_READ {
				conn.wait_for_read(ssl_remaining_timeout(deadline))!
			}
			C.MBEDTLS_ERR_SSL_WANT_WRITE {
				conn.wait_for_write(ssl_remaining_timeout(deadline))!
			}
			else {
				return error_with_code('net.mbedtls SSLListener.accept, mbedtls_ssl_handshake failed 1; handshake ret: ${ret}',
					ret)
			}
		}

		ret = C.mbedtls_ssl_handshake(&conn.ssl)
	}
}

fn (mut conn SSLConn) server_handshake(timeout time.Duration) ! {
	deadline := ssl_timeout_deadline(timeout)
	conn.do_handshake_loop(deadline) or {
		conn.shutdown() or {
			$if trace_ssl ? {
				eprintln('${@METHOD} shutdown ---> res: ${err}')
			}
		}
		return err
	}
}

// accept_with_timeout waits up to `timeout` for a new client before accepting it.
pub fn (mut l SSLListener) accept_with_timeout(timeout time.Duration) !&SSLConn {
	return l.accept_with_timeouts(timeout, timeout)
}

// accept_raw_with_timeout waits up to `accept_timeout` for a new client, accepts
// the raw TCP connection and sets up its (non-blocking) SSL context, but does NOT
// perform the TLS handshake. The returned conn is non-blocking with a non-blocking
// bio; the caller must run conn.complete_handshake to finish negotiation. This lets
// the threaded server accept on one thread and handshake on a worker thread.
pub fn (mut l SSLListener) accept_raw_with_timeout(accept_timeout time.Duration) !&SSLConn {
	wait_for(l.server_fd.fd, .read, accept_timeout)!
	mut conn := l.accept_tcp_connection()!

	C.mbedtls_ssl_init(&conn.ssl)
	conn.conf = l.conf
	net.set_blocking(conn.handle, false) or {
		conn.shutdown() or {}
		return err
	}
	ret := C.mbedtls_ssl_setup(&conn.ssl, &conn.conf)
	if ret != 0 {
		conn.shutdown() or {}
		return error_with_code('net.mbedtls SSLListener.accept, mbedtls_ssl_setup SSL setup failed ret: ${ret}',
			ret)
	}

	C.v_mbedtls_ssl_set_bio_nonblocking(&conn.ssl, &conn.server_fd)
	return conn
}

// complete_handshake finishes the TLS server handshake on a conn returned by
// accept_raw_with_timeout, waiting up to `timeout`, then restores the timed-read
// bio while keeping the socket nonblocking for bounded writes. It never calls
// shutdown: on an error the caller owns cleanup, so the connection is closed once.
pub fn (mut conn SSLConn) complete_handshake(timeout time.Duration) ! {
	deadline := ssl_timeout_deadline(timeout)
	conn.do_handshake_loop(deadline)!
	C.mbedtls_ssl_set_bio(&conn.ssl, &conn.server_fd, C.v_mbedtls_net_send, C.mbedtls_net_recv,
		C.mbedtls_net_recv_timeout)
}

// accept_with_timeouts waits up to `accept_timeout` for a new client, then
// waits up to `handshake_timeout` for the TLS server handshake to complete.
pub fn (mut l SSLListener) accept_with_timeouts(accept_timeout time.Duration, handshake_timeout time.Duration) !&SSLConn {
	mut conn := l.accept_raw_with_timeout(accept_timeout)!
	conn.complete_handshake(handshake_timeout) or {
		conn.shutdown() or {}
		return err
	}
	return conn
}

@[params]
pub struct SSLConnectConfig {
pub:
	verify   string // the path to a rootca.pem file, containing trusted CA certificate(s)
	cert     string // the path to a cert.pem file, containing client certificate(s) for the request
	cert_key string // the path to a key.pem file, containing private keys for the client certificate(s)
	// PEM or DER forms of the three items above, already held in memory.
	// When a `*_bytes` field is set it takes precedence over its string
	// counterpart; mbedTLS only, the OpenSSL backend has no such fields.
	verify_bytes      []u8
	cert_bytes        []u8
	cert_key_bytes    []u8
	cert_key_password string // the password for an encrypted cert_key, empty for none; do not log the config
	validate          bool   // set this to true, if you want to stop requests, when their certificates are found to be invalid

	in_memory_verification bool // if true, verify, cert, and cert_key are read from memory, not from a file

	get_certificate ?fn (mut SSLListener, string) !&SSLCerts

	read_timeout  time.Duration = default_mbedtls_client_read_timeout // the SSL client read timeout
	write_timeout time.Duration = net.tcp_default_write_timeout       // the SSL write timeout

	alpn_protocols []string // the list of ALPN protocols to advertise, e.g. ['h2', 'http/1.1']; empty means no ALPN extension is sent
}

fn ssl_read_timeout_ms(timeout time.Duration) u32 {
	if timeout <= 0 || timeout == net.infinite_timeout {
		return 0
	}
	timeout_ms := timeout.milliseconds()
	if timeout_ms <= 0 {
		return 1
	}
	if timeout_ms > i64(max_u32) {
		return max_u32
	}
	return u32(timeout_ms)
}

fn ssl_listener_read_timeout(config SSLConnectConfig) time.Duration {
	if config.read_timeout == default_mbedtls_client_read_timeout {
		return default_mbedtls_server_read_timeout
	}
	return config.read_timeout
}

fn ssl_timeout_deadline(timeout time.Duration) time.Time {
	if timeout <= 0 || timeout == net.infinite_timeout {
		return time.unix(0)
	}
	return time.now().add(timeout)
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

fn ssl_remaining_timeout(deadline time.Time) time.Duration {
	if deadline.unix() == 0 {
		return net.infinite_timeout
	}
	remaining := deadline - time.now()
	if remaining <= 0 {
		return time.nanosecond
	}
	return remaining
}

// read_timeout returns the current SSL read timeout.
pub fn (s &SSLConn) read_timeout() time.Duration {
	return s.read_timeout
}

// set_read_timeout sets the SSL read timeout for subsequent operations.
pub fn (mut s SSLConn) set_read_timeout(timeout time.Duration) {
	s.read_timeout = timeout
	s.duration = timeout
	C.mbedtls_ssl_conf_read_timeout(&s.conf, ssl_read_timeout_ms(timeout))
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

// new_ssl_conn returns a new SSLConn with the given config.
pub fn new_ssl_conn(config SSLConnectConfig) !&SSLConn {
	$if trace_ssl ? {
		eprintln(@METHOD)
	}
	mut conn := &SSLConn{
		config:        config
		duration:      config.read_timeout
		read_timeout:  config.read_timeout
		write_timeout: config.write_timeout
	}
	conn.init() or {
		conn.shutdown() or {}
		return err
	}
	return conn
}

// Select operation
enum Select {
	read
	write
	except
}

// close terminates the ssl connection and does cleanup
pub fn (mut s SSLConn) close() ! {
	s.shutdown()!
}

// shutdown releases the TLS context and any owned socket, including before a connection opens.
pub fn (mut s SSLConn) shutdown() ! {
	$if trace_ssl ? {
		eprintln(@METHOD)
	}
	if !s.opened && !s.initialized {
		return error('net.mbedtls SSLConn.shutdown, connection was not open')
	}
	// Contexts also exist before a successful handshake. Mark them released before
	// freeing so sequential repeated shutdown calls cannot free them twice.
	s.opened = false
	s.initialized = false
	if s.certs != nil {
		C.mbedtls_x509_crt_free(&s.certs.cacert)
		C.mbedtls_x509_crt_free(&s.certs.client_cert)
		C.mbedtls_pk_free(&s.certs.client_key)
		s.certs = nil
	}
	C.mbedtls_ssl_free(&s.ssl)
	if s.owns_config {
		C.mbedtls_ssl_config_free(&s.conf)
	} else {
		// Only the listener releases the allocations shared by accepted configs.
		C.mbedtls_ssl_config_init(&s.conf)
	}
	free_rng(mut s.ctr_drbg, mut s.entropy)
	if s.alpn_list != nil {
		C.free(s.alpn_list)
		s.alpn_list = nil
	}
	if s.owns_socket {
		s.owns_socket = false
		net.shutdown(s.handle)
		net.close(s.handle)!
	}
}

// negotiated_alpn returns the ALPN protocol selected during the TLS
// handshake (e.g. 'h2' or 'http/1.1'), or an empty string if no protocol
// was negotiated.
pub fn (s &SSLConn) negotiated_alpn() string {
	// mbedtls_ssl_get_alpn_protocol returns a `const char *`; cast away const
	// for V, since we only read from it (and copy it below).
	p := &char(C.mbedtls_ssl_get_alpn_protocol(&s.ssl))
	if p == nil {
		return ''
	}
	return unsafe { cstring_to_vstring(p) }
}

// connect to server using mbedtls
fn (mut s SSLConn) init() ! {
	$if trace_ssl ? {
		eprintln(@METHOD)
	}
	C.mbedtls_net_init(&s.server_fd)
	C.mbedtls_ssl_init(&s.ssl)
	C.mbedtls_ssl_config_init(&s.conf)
	s.owns_config = true
	init_rng(mut s.ctr_drbg, mut s.entropy)!
	s.initialized = true
	mut ret := 0
	ret = C.mbedtls_ssl_config_defaults(&s.conf, C.MBEDTLS_SSL_IS_CLIENT,
		C.MBEDTLS_SSL_TRANSPORT_STREAM, C.MBEDTLS_SSL_PRESET_DEFAULT)
	if ret != 0 {
		return error_with_code('net.mbedtls SSLConn.init, mbedtls_ssl_config_defaults failed to set SSL configuration ret: ${ret}',
			ret)
	}
	$if trace_mbedtls_timeouts ? {
		dump(s.read_timeout)
	}
	s.set_read_timeout(s.read_timeout)

	C.mbedtls_ssl_conf_rng(&s.conf, C.mbedtls_ctr_drbg_random, &s.ctr_drbg)

	// Advertise ALPN protocols (e.g. ['h2', 'http/1.1']) when requested.
	// mbedtls expects a NUL-terminated array of NUL-terminated C strings, and
	// keeps the pointer without copying, so both the array and the backing
	// strings must outlive the config. The strings live in s.config; the array
	// is allocated here and freed in shutdown().
	if s.config.alpn_protocols.len > 0 {
		n := s.config.alpn_protocols.len
		s.alpn_list = unsafe { &&char(C.malloc(int((n + 1) * int(sizeof(voidptr))))) }
		if s.alpn_list == nil {
			return error('net.mbedtls SSLConn.init, failed to allocate ALPN list')
		}
		unsafe {
			for i, proto in s.config.alpn_protocols {
				s.alpn_list[i] = &char(proto.str)
			}
			s.alpn_list[n] = &char(0)
		}
		ret = C.mbedtls_ssl_conf_alpn_protocols(&s.conf, voidptr(s.alpn_list))
		if ret != 0 {
			return error_with_code('net.mbedtls SSLConn.init, mbedtls_ssl_conf_alpn_protocols failed ret: ${ret}',
				ret)
		}
	}
	// validate without verify uses the OS trust store; an application
	// fallback is only consulted when the OS has no store at all.
	mut default_ca_pem := ''
	if s.config.validate && !config_has_verify(s.config) {
		trust := default_ca_store()!
		default_ca_pem = trust.pem
	}
	if config_has_certs(s.config) || default_ca_pem != '' {
		s.certs = &SSLCerts{}
		C.mbedtls_x509_crt_init(&s.certs.cacert)
		C.mbedtls_x509_crt_init(&s.certs.client_cert)
		C.mbedtls_pk_init(&s.certs.client_key)
	}
	if default_ca_pem != '' {
		ret = C.mbedtls_x509_crt_parse(&s.certs.cacert, default_ca_pem.str,
			uint(default_ca_pem.len + 1))
		if ret != 0 {
			return error_with_code('net.mbedtls SSLConn.init, failed to parse the default CA bundle, ret: ${ret}',
				net.err_tls_certificate_invalid_code)
		}
	}

	if s.certs != nil {
		sslcerts_load_from_config(s.certs, s.config, &s.ctr_drbg) or {
			return error_with_code(err.msg(), net.err_tls_certificate_invalid_code)
		}
	}

	if s.certs != nil {
		C.mbedtls_ssl_conf_ca_chain(&s.conf, &s.certs.cacert, 0)
		if config_has_client_cert(s.config) {
			C.mbedtls_ssl_conf_own_cert(&s.conf, &s.certs.client_cert, &s.certs.client_key)
		}
	}

	if s.config.validate {
		C.mbedtls_ssl_conf_authmode(&s.conf, C.MBEDTLS_SSL_VERIFY_REQUIRED)
	} else {
		C.mbedtls_ssl_conf_authmode(&s.conf, C.MBEDTLS_SSL_VERIFY_OPTIONAL)
	}

	ret = C.mbedtls_ssl_setup(&s.ssl, &s.conf)
	if ret != 0 {
		return error_with_code('net.mbedtls SSLConn.init, mbedtls_ssl_setup failed to setup SSL connection ret: ${ret}',
			ret)
	}
}

// tls_handshake_error keeps the mbedTLS diagnostic in the message, while
// mapping deterministic certificate-verification failures to net's portable
// non-retryable code so HTTP retry logic stops instead of repeating them.
fn tls_handshake_error(context string, ret int) IError {
	if ret == C.MBEDTLS_ERR_X509_CERT_VERIFY_FAILED || ret == C.MBEDTLS_ERR_SSL_BAD_CERTIFICATE
		|| ret == C.MBEDTLS_ERR_SSL_CA_CHAIN_REQUIRED {
		return error_with_code('net.mbedtls ${context}, certificate validation failed; ret: ${ret}',
			net.err_tls_certificate_invalid_code)
	}
	return error_with_code('net.mbedtls ${context}, mbedtls_ssl_handshake failed; ret: ${ret}',
		ret)
}

// connect sets up an ssl connection on an existing TCP connection
pub fn (mut s SSLConn) connect(mut tcp_conn net.TcpConn, hostname string) ! {
	$if trace_ssl ? {
		eprintln('${@METHOD} hostname: ${hostname}')
	}
	if s.opened {
		return error('net.mbedtls SSLConn.connect, ssl connection was already open')
	}
	mut connected := false
	defer {
		if !connected {
			s.shutdown() or {}
			s.handle = 0
		}
	}
	s.handle = tcp_conn.sock.handle
	s.set_read_timeout(tcp_conn.read_timeout())
	s.set_write_timeout(tcp_conn.write_timeout())
	mut ret := C.mbedtls_ssl_set_hostname(&s.ssl, &char(hostname.str))
	if ret != 0 {
		return error_with_code('net.mbedtls SSLConn.connect, mbedtls_ssl_set_hostname failed to set hostname',
			ret)
	}
	s.server_fd.fd = s.handle
	// The handshake is the last blocking phase of the connection: make the fd
	// non-blocking first, so mbedtls returns WANT_READ/WANT_WRITE and the wait
	// below can park a coroutine on socket readiness.
	net.set_blocking(s.handle, false)!
	C.v_mbedtls_ssl_set_bio_nonblocking(&s.ssl, &s.server_fd)
	ret = C.mbedtls_ssl_handshake(&s.ssl)
	// WANT_READ/WANT_WRITE are not errors -- mbedtls's own docs require every
	// caller to retry the handshake call on them. With the non-blocking BIO the
	// retry waits for readiness first, which parks a coroutine instead of
	// blocking the scheduler thread; the deadline still ends a stalled peer.
	handshake_deadline := ssl_read_deadline(s.duration, s.read_deadline)
	for ret == C.MBEDTLS_ERR_SSL_WANT_READ || ret == C.MBEDTLS_ERR_SSL_WANT_WRITE {
		remaining := ssl_remaining_timeout(handshake_deadline)
		if ret == C.MBEDTLS_ERR_SSL_WANT_READ {
			s.wait_for_read(remaining) or { return err }
		} else {
			s.wait_for_write(remaining) or { return err }
		}
		ret = C.mbedtls_ssl_handshake(&s.ssl)
	}
	if ret != 0 {
		return tls_handshake_error('SSLConn.connect', ret)
	}
	tcp_conn.is_blocking = false
	s.opened = true
	connected = true
}

// net_connect does what mbedtls_net_connect does for TCP, with a socket that child processes
// do not inherit on Windows. It tries each address of `hostname`, and returns 0 with the
// connected socket in `ctx`, or an mbedtls error code with no socket left open and `ctx` as it
// was, where mbedtls_net_connect sets its socket to -1 once it has an address. A port outside
// 0 to 65535 counts as an unknown host; mbedtls_net_connect would connect to another port.
fn net_connect(mut ctx C.mbedtls_net_context, hostname string, port int) int {
	// The brackets keep the colons of a bare IPv6 address apart from the port.
	addrs := net.resolve_addrs('[${hostname}]:${port}', .unspec, .tcp) or {
		return C.MBEDTLS_ERR_NET_UNKNOWN_HOST
	}
	mut ret := int(C.MBEDTLS_ERR_NET_UNKNOWN_HOST)
	for addr in addrs {
		handle := net.new_socket_handle(addr.family(), .tcp, 0) or {
			ret = C.MBEDTLS_ERR_NET_SOCKET_FAILED
			continue
		}
		if C.connect(handle, voidptr(&addr), addr.len()) == 0 {
			ctx.fd = handle
			return 0
		}
		net.close(handle) or {}
		ret = C.MBEDTLS_ERR_NET_CONNECT_FAILED
	}
	return ret
}

// dial opens an ssl connection on hostname:port. When it fails, it closes only a socket that it
// opened itself. On Windows a port outside 0 to 65535 is an error.
pub fn (mut s SSLConn) dial(hostname string, port int) ! {
	$if trace_ssl ? {
		eprintln('${@METHOD} hostname: ${hostname} | port: ${port}')
	}
	if s.opened {
		return error('net.mbedtls SSLConn.dial, the ssl connection was already open')
	}
	// An earlier connect() or dial() can have left the number of a socket here. It is not this
	// dial's to close when it fails.
	s.server_fd.fd = -1
	mut connected := false
	defer {
		if !connected {
			C.mbedtls_net_free(&s.server_fd)
			s.owns_socket = false
			s.shutdown() or {}
			s.handle = 0
		}
	}
	s.owns_socket = true

	mut ret := C.mbedtls_ssl_set_hostname(&s.ssl, &char(hostname.str))
	if ret != 0 {
		return error_with_code('net.mbedtls SSLConn.dial, failed to set hostname', ret)
	}

	$if windows {
		// mbedtls_net_connect opens a socket that child processes inherit.
		ret = net_connect(mut s.server_fd, hostname, port)
	} $else {
		port_str := port.str()
		ret = C.mbedtls_net_connect(&s.server_fd, &char(hostname.str), &char(port_str.str),
			C.MBEDTLS_NET_PROTO_TCP)
	}
	if ret != 0 {
		return error_with_code('net.mbedtls SSLConn.dial, failed to connect to host', ret)
	}
	C.mbedtls_ssl_set_bio(&s.ssl, &s.server_fd, C.v_mbedtls_net_send, C.mbedtls_net_recv,
		C.mbedtls_net_recv_timeout)
	s.handle = s.server_fd.fd
	ret = C.mbedtls_ssl_handshake(&s.ssl)
	// See the identical retry loop in SSLConn.connect() above for why
	// WANT_READ/WANT_WRITE must be retried rather than treated as fatal.
	for ret == C.MBEDTLS_ERR_SSL_WANT_READ || ret == C.MBEDTLS_ERR_SSL_WANT_WRITE {
		ret = C.mbedtls_ssl_handshake(&s.ssl)
	}
	if ret != 0 {
		return tls_handshake_error('SSLConn.dial', ret)
	}
	net.set_blocking(s.handle, false)!
	s.opened = true
	connected = true
}

// addr retrieves the local ip address and port number for this connection
pub fn (s &SSLConn) addr() !net.Addr {
	return net.addr_from_socket_handle(s.handle)!
}

// peer_addr retrieves the ip address and port number used by the peer
pub fn (s &SSLConn) peer_addr() !net.Addr {
	return net.peer_addr_from_socket_handle(s.handle)
}

// socket_read_into_ptr reads `len` bytes into `buf`.
// A read timeout or expired deadline returns net.err_timed_out_code.
pub fn (mut s SSLConn) socket_read_into_ptr(buf_ptr &u8, len int) !int {
	mut res := 0
	$if trace_ssl ? {
		defer(fn) {
			if len > 0 {
				eprintln('${@METHOD} res: ${res}: buf_ptr: ${voidptr(buf_ptr):x}, len: ${len}, hex: ${unsafe { buf_ptr.vbytes(len) }.hex()} data: `${unsafe { buf_ptr.vstring_with_len(len) }}`')
			}
		}
	}

	deadline := ssl_read_deadline(s.duration, s.read_deadline)
	// The deadline uses the remaining time for a native read, so restore the
	// configured timeout on every exit (success, EOF, error, or timeout).
	defer {
		C.mbedtls_ssl_conf_read_timeout(&s.conf, ssl_read_timeout_ms(s.duration))
	}
	// A TLS read can need to write as well as receive. Use nonblocking
	// callbacks in both directions so a wait is retried on WANT_READ/WANT_WRITE
	// below, where the socket wait can park a coroutine, instead of blocking
	// inside mbedtls_net_recv_timeout.
	C.v_mbedtls_ssl_set_bio_nonblocking(&s.ssl, &s.server_fd)
	defer {
		C.mbedtls_ssl_set_bio(&s.ssl, &s.server_fd, C.v_mbedtls_net_send, C.mbedtls_net_recv,
			C.mbedtls_net_recv_timeout)
	}
	// s.wait_for_read(deadline - time.now())!
	for {
		if deadline.unix() != 0 {
			remaining := deadline - time.now()
			if remaining <= 0 {
				return error_with_code('net.mbedtls SSLConn.socket_read_into_ptr, read timed out: read deadline exceeded (TLS code ${int(C.MBEDTLS_ERR_SSL_TIMEOUT)})',
					net.err_timed_out_code)
			}
			C.mbedtls_ssl_conf_read_timeout(&s.conf, ssl_read_timeout_ms(remaining))
		} else {
			C.mbedtls_ssl_conf_read_timeout(&s.conf, ssl_read_timeout_ms(s.duration))
		}
		res = C.mbedtls_ssl_read(&s.ssl, buf_ptr, len)
		if res > 0 {
			return res
		} else if res == 0 {
			$if trace_ssl ? {
				eprintln('${@METHOD} ---> res: io.Eof')
			}
			return io.Eof{}
		} else {
			match res {
				C.MBEDTLS_ERR_SSL_WANT_READ {
					s.wait_for_read(ssl_remaining_timeout(deadline)) or {
						if err.code() == net.err_timed_out_code {
							// Let the deadline check above report the TLS timeout.
							continue
						}
						$if trace_ssl ? {
							eprintln('${@METHOD} ---> res: ${err}, C.MBEDTLS_ERR_SSL_WANT_READ')
						}
						return err
					}
				}
				C.MBEDTLS_ERR_SSL_WANT_WRITE {
					s.wait_for_write(ssl_remaining_timeout(deadline)) or {
						if err.code() == net.err_timed_out_code {
							// Let the deadline check above report the TLS timeout.
							continue
						}
						$if trace_ssl ? {
							eprintln('${@METHOD} ---> res: ${err}, C.MBEDTLS_ERR_SSL_WANT_WRITE')
						}
						return err
					}
				}
				C.MBEDTLS_ERR_SSL_RECEIVED_NEW_SESSION_TICKET {
					// TLS 1.3 servers can deliver tickets asynchronously while the
					// connection is otherwise healthy. Keep reading application data.
					continue
				}
				C.MBEDTLS_ERR_SSL_PEER_CLOSE_NOTIFY {
					$if trace_ssl ? {
						eprintln('${@METHOD} ---> res: 0 C.MBEDTLS_ERR_SSL_PEER_CLOSE_NOTIFY')
					}
					return 0
				}
				C.MBEDTLS_ERR_SSL_TIMEOUT {
					$if trace_ssl ? {
						eprintln('${@METHOD} ---> res: C.MBEDTLS_ERR_SSL_TIMEOUT')
					}
					return error_with_code('net.mbedtls SSLConn.socket_read_into_ptr, did not receive any data within ${s.read_timeout.milliseconds()}ms (TLS code ${res}). Use conn.set_read_timeout(...) to increase the timeout',
						net.err_timed_out_code)
				}
				else {
					$if trace_ssl ? {
						eprintln('${@METHOD} ---> res: could not read using SSL')
					}
					return error_with_code('net.mbedtls SSLConn.socket_read_into_ptr, could not read using SSL',
						res)
				}
			}
		}
	}
	// Dead code, just to satisfy the compiler:
	return error('net.mbedtls SSLConn.socket_read_into_ptr, unknown error')
}

// read reads data from the ssl connection into `buffer`
pub fn (mut s SSLConn) read(mut buffer []u8) !int {
	$if trace_ssl ? {
		eprintln('${@METHOD} buffer.len: ${buffer.len}')
	}
	ptr := &u8(buffer.data)
	return s.socket_read_into_ptr(ptr, buffer.len)
}

// write_ptr writes `len` bytes from `bytes` to the ssl connection
pub fn (mut s SSLConn) write_ptr(bytes &u8, len int) !int {
	mut total_sent := 0
	$if trace_ssl ? {
		defer(fn) {
			eprintln('${@METHOD} total_sent: ${total_sent}, bytes: ${voidptr(bytes):x}, len: ${len}, hex: ${unsafe { bytes.vbytes(len) }.hex()}, data:-=-=-=-\n${unsafe { bytes.vstring_with_len(len) }}\n-=-=-=-')
		}
	}

	s.last_write_sent = 0
	deadline := ssl_timeout_deadline(s.write_timeout)
	// A TLS write can need to read as well as send. Use nonblocking callbacks
	// in both directions so every retry uses this write's remaining budget.
	C.v_mbedtls_ssl_set_bio_nonblocking(&s.ssl, &s.server_fd)
	defer {
		C.mbedtls_ssl_set_bio(&s.ssl, &s.server_fd, C.v_mbedtls_net_send, C.mbedtls_net_recv,
			C.mbedtls_net_recv_timeout)
	}
	unsafe {
		ptr_base := bytes
		for total_sent < len {
			if deadline.unix() != 0 && time.now() >= deadline {
				return error_with_code(net.err_timed_out.msg(), net.err_timed_out_code)
			}
			ptr := ptr_base + total_sent
			remaining := len - total_sent
			mut sent := C.mbedtls_ssl_write(&s.ssl, ptr, remaining)
			if sent <= 0 {
				// The write did not fully complete; a retryable error can leave a
				// record partially flushed, so the sent count is no longer
				// provable. Mark it indeterminate (a later full success below
				// resets it to the exact length).
				s.last_write_sent = -1
				match sent {
					C.MBEDTLS_ERR_SSL_WANT_READ {
						s.wait_for_read(ssl_remaining_timeout(deadline))!
						continue
					}
					C.MBEDTLS_ERR_SSL_WANT_WRITE {
						s.wait_for_write(ssl_remaining_timeout(deadline))!
						continue
					}
					else {
						$if trace_ssl ? {
							eprintln('${@METHOD} ---> res: could not write SSL, sent: ${sent}')
						}
						return error_with_code('net.mbedtls SSLConn.write_ptr, could not write using SSL',
							sent)
					}
				}
			}
			total_sent += sent
			s.last_write_sent = total_sent
		}
	}
	return total_sent
}

// write writes data from `bytes` to the ssl connection
pub fn (mut s SSLConn) write(bytes []u8) !int {
	ptr := &u8(bytes.data)
	return s.write_ptr(ptr, bytes.len)
}

// write_string writes a string to the ssl connection
pub fn (mut s SSLConn) write_string(str string) !int {
	$if trace_ssl ? {
		eprintln('${@METHOD} str: ${str}')
	}
	return s.write_ptr(str.str, str.len)
}

// SelectOnceResult is the outcome of one raw C.select call.
enum SelectOnceResult {
	ready
	not_ready
	timed_out
	interrupted
}

// select_once makes one C.select call with the given timeval: nil waits
// forever, otherwise the timeval is this call's literal timeout.
fn select_once(handle int, test Select, timeval_timeout &C.timeval) !SelectOnceResult {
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
			return SelectOnceResult.interrupted
		}
		net.socket_error(res)!
		return error_with_code('net.mbedtls select, failed, res: ${res}', C.errno)
	} else if res == 0 {
		return SelectOnceResult.timed_out
	}

	res = C.FD_ISSET(handle, &set)
	$if trace_ssl ? {
		eprintln('${@METHOD} ---> res: ${res}')
	}
	return if res != 0 { SelectOnceResult.ready } else { SelectOnceResult.not_ready }
}

// Select waits for an io operation (specified by parameter `test`) to be available
fn select(handle int, test Select, timeout time.Duration) !bool {
	$if trace_ssl ? {
		eprintln('${@METHOD} handle: ${handle}, timeout: ${timeout}')
	}
	if handle < 0 {
		return error_with_code('net.mbedtls: invalid socket handle for select', C.EINVAL)
	}
	$if !windows {
		if handle >= C.FD_SETSIZE {
			return error_with_code('net.mbedtls: socket handle exceeds FD_SETSIZE', C.EINVAL)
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
		timeval_timeout := if is_infinite { &C.timeval(nil) } else { &tt }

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
