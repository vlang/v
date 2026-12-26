module engine

import os
import sync.stdatomic

// TLS to https upstreams (client_linux.c.v has their sockets): mbedtls in client mode, its
// records too. The event loop calls this through ClientTls' pointers, as it calls the
// listeners' TLS through TlsOps: an app that declares no upstream does not link mbedtls.

fn C.viltrum_tls_client_conf(conf &C.mbedtls_ssl_config, ca &C.mbedtls_x509_crt, drbg &C.mbedtls_ctr_drbg_context) i32
fn C.viltrum_tls_why(ssl &C.mbedtls_ssl_context, ret i32, buf &u8, n u64) i64
fn C.mbedtls_ssl_get_verify_result(ssl &C.mbedtls_ssl_context) u32

// Where the system keeps its CA certificates in one PEM file: Debian, Ubuntu, Arch and
// Alpine; Fedora and RHEL (two names); openSUSE; Alpine without ca-certificates.
const ca_files = ['/etc/ssl/certs/ca-certificates.crt', '/etc/pki/tls/certs/ca-bundle.crt',
	'/etc/pki/ca-trust/extracted/pem/tls-ca-bundle.pem', '/etc/ssl/ca-bundle.pem', '/etc/ssl/cert.pem']

// ClientTls is what the connections to one https upstream have in common. Every worker uses
// the same one: mbedtls only reads it, but for the random generator, which has its own lock.
@[heap]
struct ClientTls {
	name      string // the host alone: sent as SNI, and what the certificate must name
	start     PeerTlsStartFn = unsafe { nil }
	handshake PeerTlsStepFn  = unsafe { nil }
	read      PeerTlsIoFn    = unsafe { nil }
	write     PeerTlsIoFn    = unsafe { nil }
	close     PeerTlsCloseFn = unsafe { nil }
	rekey_at  u64            = tls13_rekey_at // records one connection seals at most (PeerTls.worn)
mut:
	conf    C.mbedtls_ssl_config
	ca      C.mbedtls_x509_crt
	entropy C.mbedtls_entropy_context
	drbg    C.mbedtls_ctr_drbg_context
	failing i64 // why the last handshake failed (viltrum_tls_why); 0 after one that did not
}

// Named for the reason TlsOps' are.
type PeerTlsStartFn = fn (mut peer Peer, ct &ClientTls) bool

type PeerTlsStepFn = fn (mut peer Peer) int

type PeerTlsIoFn = fn (mut peer Peer, buf &u8, n int) int

type PeerTlsCloseFn = fn (mut peer Peer)

// new_client_tls loads the CA certificates (the system's unless ca_file names others) for
// an upstream called name. cold: startup.
fn new_client_tls(name string, ca_file string) !&ClientTls {
	tls_init()!
	mut ct := &ClientTls{
		name:      name
		start:     peer_tls_start
		handshake: peer_tls_handshake
		read:      peer_tls_read
		write:     peer_tls_write
		close:     peer_tls_close
		rekey_at:  rekey_at()
	}
	C.mbedtls_ssl_config_init(&ct.conf)
	C.mbedtls_x509_crt_init(&ct.ca)
	C.mbedtls_entropy_init(&ct.entropy)
	C.mbedtls_ctr_drbg_init(&ct.drbg)
	ct.setup(ca_file) or {
		C.mbedtls_ssl_config_free(&ct.conf)
		C.mbedtls_x509_crt_free(&ct.ca)
		C.mbedtls_ctr_drbg_free(&ct.drbg)
		C.mbedtls_entropy_free(&ct.entropy)
		return err
	}
	return ct
}

fn (mut ct ClientTls) setup(ca_file string) ! {
	if C.viltrum_tls_seed(&ct.drbg, &ct.entropy) != 0 {
		return error('viltrum: TLS random generator failed to seed')
	}
	ct.load_ca(ca_file)!
	ret := C.viltrum_tls_client_conf(&ct.conf, &ct.ca, &ct.drbg)
	if ret != 0 {
		return error('viltrum: TLS config failed (${ret})') // cold: startup
	}
}

// load_ca reads the CA certificates. A file named by ca_file or SSL_CERT_FILE is the only
// one tried: whoever names one means to trust nothing else. mbedtls counts the certificates
// of a file it cannot use; those are trusted by nobody then, and the others work.
fn (mut ct ClientTls) load_ca(ca_file string) ! {
	named := if ca_file != '' { ca_file } else { os.getenv('SSL_CERT_FILE') }
	files := if named != '' { [named] } else { ca_files }
	for f in files {
		if C.mbedtls_x509_crt_parse_file(&ct.ca, &char(f.str)) >= 0 {
			return
		}
	}
	if named != '' {
		return error('viltrum: cannot load CA certificates from ${named}') // cold: startup
	}
	return error('viltrum: https://${ct.name}: no CA certificates on this system: install its ca-certificates package, or set UpstreamOptions.ca_file') // cold: startup
}

// PeerTls is one connection's TLS session. It lives as long as the connection.
@[heap]
struct PeerTls {
mut:
	ct      &ClientTls = unsafe { nil }
	ssl     C.mbedtls_ssl_context
	bio     C.viltrum_bio
	inbuf   []u8 // the bio's read-ahead
	wlen    int  // length of a record mbedtls holds half written
	records u64  // sealed so far
}

// worn is whether the session has sealed as many records as one key should: mbedtls does
// not change keys on its own, so the next request gets a new connection.
fn (t &PeerTls) worn() bool {
	return t.records >= t.ct.rekey_at
}

// peer_tls_start begins a session on peer's connected socket; false when mbedtls has no
// memory for one.
fn peer_tls_start(mut peer Peer, ct &ClientTls) bool {
	mut t := &PeerTls{ // cold: once per connection
		ct:    ct
		inbuf: []u8{len: tls_read_ahead}
	}
	C.mbedtls_ssl_init(&t.ssl)
	if C.mbedtls_ssl_setup(&t.ssl, &ct.conf) != 0
		|| C.mbedtls_ssl_set_hostname(&t.ssl, &char(ct.name.str)) != 0 {
		C.mbedtls_ssl_free(&t.ssl)
		return false
	}
	// voidptr, not &int: V master hands C a temporary copy for an &int argument
	C.viltrum_tls_bio_init(&t.bio, voidptr(&peer.fd), int(sizeof(peer.fd)), t.inbuf.data,
		u64(t.inbuf.len))
	t.bio.exact = 0 // mbedtls keeps the records: reading ahead is safe from the start
	C.viltrum_tls_bind_bio(&t.ssl, &t.bio)
	peer.tls = t
	return true
}

// peer_tls_handshake advances the handshake: hs_done, hs_want_read, hs_want_write or
// hs_failed. It is done only when the certificate chains to a CA of ours, is valid today
// and names the host; mbedtls checks that before it sends its Finished.
fn peer_tls_handshake(mut peer Peer) int {
	mut t := peer.tls
	mut ct := t.ct
	t.bio.drained = 0
	ret := C.mbedtls_ssl_handshake(&t.ssl)
	if ret == C.MBEDTLS_ERR_SSL_WANT_READ {
		return hs_want_read
	}
	if ret == C.MBEDTLS_ERR_SSL_WANT_WRITE {
		return hs_want_write
	}
	if ret == 0 && C.mbedtls_ssl_get_verify_result(&t.ssl) == 0 {
		t.bio.drained = 0 // the first read asks the socket
		if stdatomic.load_i64(&ct.failing) != 0 {
			stdatomic.store_i64(&ct.failing, 0)
		}
		return hs_done
	}
	// the callback learns .tls; the reason, which has no other way out, goes to stderr, once
	// until it changes: an upstream that fails fails every fetch
	mut why := [256]u8{}
	code := C.viltrum_tls_why(&t.ssl, ret, &why[0], 256)
	if stdatomic.load_i64(&ct.failing) != code {
		stdatomic.store_i64(&ct.failing, code)
		eprintln('[viltrum] TLS to ${ct.name} failed: ${unsafe { cstring_to_vstring(&char(&why[0])) }}') // cold: a failed handshake
	}
	return hs_failed
}

// peer_tls_read reads at most one record (Loop.peer_recv). mbedtls answers 0 when the
// connection ended without close_notify.
fn peer_tls_read(mut peer Peer, buf &u8, n int) int {
	mut t := peer.tls
	ret := int(C.mbedtls_ssl_read(&t.ssl, buf, u64(n)))
	if ret > 0 {
		return ret
	}
	if ret == C.MBEDTLS_ERR_SSL_WANT_READ || ret == C.MBEDTLS_ERR_SSL_WANT_WRITE {
		t.bio.drained = 0 // this read is over: the next one asks the socket again
		return -1
	}
	return if ret == C.MBEDTLS_ERR_SSL_PEER_CLOSE_NOTIFY { 0 } else { -2 }
}

fn peer_tls_write(mut peer Peer, buf &u8, n int) int {
	mut t := peer.tls
	r := mbed_write(&t.ssl, buf, n, mut &t.wlen)
	if r > 0 {
		t.records++
	}
	return r
}

// peer_tls_close sends close_notify (one attempt, once a session is up) and frees mbedtls'
// side of the session.
fn peer_tls_close(mut peer Peer) {
	mut t := peer.tls
	C.mbedtls_ssl_close_notify(&t.ssl)
	C.mbedtls_ssl_free(&t.ssl)
}
