module engine

import net.mbedtls
import os

#include "@VMODROOT/engine/tls_linux.h"

fn C.psa_crypto_init() i32
fn C.mbedtls_ssl_close_notify(ssl &C.mbedtls_ssl_context) i32
fn C.mbedtls_ssl_check_pending(ssl &C.mbedtls_ssl_context) i32
fn C.mbedtls_ssl_set_user_data_p(ssl &C.mbedtls_ssl_context, p voidptr)
fn C.mbedtls_ssl_get_user_data_p(ssl &C.mbedtls_ssl_context) voidptr
fn C.viltrum_tls_conf(conf &C.mbedtls_ssl_config, cert_cb fn (&C.mbedtls_ssl_context) int, drbg &C.mbedtls_ctr_drbg_context, h2 int) i32
fn C.viltrum_tls_fresh(ssl &C.mbedtls_ssl_context) int
fn C.viltrum_tls_bio_init(b &C.viltrum_bio, fd voidptr, fd_size int, buf &u8, cap u64)
fn C.viltrum_tls_bind_bio(ssl &C.mbedtls_ssl_context, b &C.viltrum_bio)
fn C.viltrum_tls_check_pair(crt &C.mbedtls_x509_crt, key &C.mbedtls_pk_context, drbg &C.mbedtls_ctr_drbg_context) i32
fn C.viltrum_tls_load_key(key &C.mbedtls_pk_context, path &char, drbg &C.mbedtls_ctr_drbg_context) i32
fn C.viltrum_tls_seed(drbg &C.mbedtls_ctr_drbg_context, entropy &C.mbedtls_entropy_context) i32
fn C.viltrum_tls_file_id(path &char, out &C.viltrum_file_id) i32
fn C.viltrum_ktls_ulp(fd int) int
fn C.viltrum_ktls_keys(fd int, suite int, s &C.viltrum_tls_secrets, tx &u8, rx &u8) int
fn C.viltrum_ktls_install(fd int, ssl &C.mbedtls_ssl_context, s &C.viltrum_tls_secrets) int
fn C.viltrum_ktls_recv(fd int, buf &u8, n u64) int
fn C.viltrum_ktls_fits(fd int) int
fn C.viltrum_ktls_send(fd int, buf &u8, n u64, batch int) int
fn C.viltrum_ktls_close_notify(fd int)

@[typedef]
struct C.viltrum_bio {
mut:
	off     u64
	len     u64
	drained int
	exact   int
}

@[typedef]
struct C.viltrum_file_id {
mut:
	dev        u64
	ino        u64
	size       i64
	mtime_sec  i64
	mtime_nsec i64
}

@[typedef]
struct C.viltrum_tls_secrets {
mut:
	client [48]u8
	server [48]u8
	len    u64
	have   int
	suite  int
}

fn C.viltrum_ktls_control(fd int, buf &u8, n u64, typ &int) int
fn C.viltrum_ktls_rekey(fd int, s &C.viltrum_tls_secrets, dir int) int
fn C.viltrum_ktls_key_update(fd int) int

fn C.viltrum_tls_set_export(ssl &C.mbedtls_ssl_context, s &C.viltrum_tls_secrets)
fn C.viltrum_tls_wipe(p voidptr, n u64)

// largest plaintext handed to one mbedtls_ssl_write: one TLS record
const tls_record_max = 16384
// Records a kTLS session seals under one key before it moves to the next (KeyUpdate):
// AES-GCM keeps its margin for 2^24.5 full records (RFC 8446 5.5), and the nonce must
// never repeat.
const tls13_rekey_at = u64(1) << 24
// KeyUpdates a client may send on one connection: each costs us two key derivations
// and two setsockopt calls
const tls13_updates_max = 1024
// read-ahead under a TLS session: a full record and the start of the next
const tls_read_ahead = 16 * 1024

// handshake results
pub const hs_done = 1
pub const hs_want_read = 0
pub const hs_want_write = 2
pub const hs_failed = -1

// tls_init runs psa_crypto_init, which mbedtls 3.6 needs before a TLS 1.3 handshake;
// it is idempotent. Naming a net.mbedtls type keeps that module (its objects and its
// thread-safety setup) in the build. cold: startup.
fn tls_init() ! {
	_ = mbedtls.SSLConnectConfig{}
	if C.psa_crypto_init() != 0 {
		return error('viltrum: psa_crypto_init failed')
	}
}

// CertPair is a loaded certificate chain and its private key.
@[heap]
struct CertPair {
mut:
	crt      C.mbedtls_x509_crt
	key      C.mbedtls_pk_context
	refs     int           // handshakes in progress that picked this pair
	own      bool          // hs13 can serve handshakes with it (hs13_load)
	rsa      C.viltrum_rsa // the key in hs13's signing form
	cert_msg []u8          // the TLS 1.3 Certificate message for the chain
}

fn (mut p CertPair) free() {
	C.mbedtls_x509_crt_free(&p.crt)
	C.mbedtls_pk_free(&p.key)
	C.viltrum_hs13_wipe(&p.rsa, sizeof(C.viltrum_rsa))
}

// TlsServer is one worker's state for one TLS listener. Nothing in it is shared
// with another thread, so the record path takes no lock.
@[heap]
struct TlsServer {
mut:
	conf      C.mbedtls_ssl_config
	entropy   C.mbedtls_entropy_context
	drbg      C.mbedtls_ctr_drbg_context
	cert_file string
	key_file  string
	pair      &CertPair = unsafe { nil }
	old       []&CertPair // replaced, freed once no handshake references them
	cert_id   C.viltrum_file_id
	key_id    C.viltrum_file_id
	bad_cert  C.viltrum_file_id // the last pair that failed to load, not retried until a file changes
	bad_key   C.viltrum_file_id
	logs      bool     // one worker reports reload failures, not all of them
	h2        bool     // ALPN offers h2 before http/1.1
	no_ktls   bool     // the kernel has no kTLS (or VILTRUM_NO_KTLS is set): records stay on mbedtls
	flight    []u8     // hs13 builds each server flight here; it goes out from here (hs13_step)
	hs_free   []&TlsHs // handshake states given back (hs_take)
	rekey_at  u64 = tls13_rekey_at // records a kTLS key seals before ours updates (spend)
	own       bool     // TlsOptions.own_stack: hs13 and tls13 serve the sessions they can
	gcm       GcmCache // tls13 sessions' expanded keys
}

// no_ktls_env is VILTRUM_NO_KTLS set to anything but '' or '0'.
fn no_ktls_env() bool {
	v := os.getenv('VILTRUM_NO_KTLS')
	return v != '' && v != '0'
}

// rekey_at is tls13_rekey_at. A test build reads VILTRUM_TEST_REKEY_AT instead, so a
// test's body can cross the limit; a release build has no such knob.
fn rekey_at() u64 {
	$if test {
		if n := os.getenv_opt('VILTRUM_TEST_REKEY_AT') {
			return n.u64()
		}
	}
	return tls13_rekey_at
}

// new_tls_server sets up a worker's TLS state and loads the pair. cold: startup.
fn new_tls_server(o TlsOptions, logs bool, h2 bool) !&TlsServer {
	mut s := &TlsServer{
		cert_file: o.cert_file
		key_file:  o.key_file
		logs:      logs
		h2:        h2
		no_ktls:   no_ktls_env()
		rekey_at:  rekey_at()
		own:       o.own_stack
	}
	C.mbedtls_entropy_init(&s.entropy)
	C.mbedtls_ctr_drbg_init(&s.drbg)
	C.mbedtls_ssl_config_init(&s.conf)
	defer {
		// The pair is installed only after all startup steps succeed.
		if isnil(s.pair) {
			s.free()
		}
	}
	if C.viltrum_tls_seed(&s.drbg, &s.entropy) != 0 {
		return error('viltrum: TLS random generator failed to seed')
	}
	ret := C.viltrum_tls_conf(&s.conf, tls_pick_cert, &s.drbg, if h2 { 1 } else { 0 })
	if ret != 0 {
		return error('viltrum: TLS config failed (${ret})') // cold: startup
	}
	s.cert_id = file_id(s.cert_file)!
	s.key_id = file_id(s.key_file)!
	s.pair = s.load_pair()!
	return s
}

// free releases the listener after all of its connections have closed.
fn (mut s TlsServer) free() {
	s.gcm.release()
	for mut p in s.old {
		p.free()
	}
	if !isnil(s.pair) {
		s.pair.free()
	}
	C.mbedtls_ssl_config_free(&s.conf)
	C.mbedtls_ctr_drbg_free(&s.drbg)
	C.mbedtls_entropy_free(&s.entropy)
}

fn file_id(path string) !C.viltrum_file_id {
	mut id := C.viltrum_file_id{}
	if C.viltrum_tls_file_id(&char(path.str), &id) != 0 {
		return error('viltrum: cannot stat ${path}') // cold: startup and reload
	}
	return id
}

fn same_file(a C.viltrum_file_id, b C.viltrum_file_id) bool {
	return a.dev == b.dev && a.ino == b.ino && a.size == b.size && a.mtime_sec == b.mtime_sec
		&& a.mtime_nsec == b.mtime_nsec
}

// load_pair reads both files and checks that the key belongs to the certificate.
// cold: startup and reload.
fn (mut s TlsServer) load_pair() !&CertPair {
	mut p := &CertPair{}
	C.mbedtls_x509_crt_init(&p.crt)
	C.mbedtls_pk_init(&p.key)
	if C.mbedtls_x509_crt_parse_file(&p.crt, &char(s.cert_file.str)) != 0 {
		p.free()
		return error('viltrum: cannot load certificate ${s.cert_file}') // cold: startup and reload
	}
	if C.viltrum_tls_load_key(&p.key, &char(s.key_file.str), &s.drbg) != 0 {
		p.free()
		return error('viltrum: cannot load key ${s.key_file}') // cold: startup and reload
	}
	if C.viltrum_tls_check_pair(&p.crt, &p.key, &s.drbg) != 0 {
		p.free()
		return error('viltrum: ${s.key_file} is not the key of ${s.cert_file}') // cold: startup and reload
	}
	p.hs13_load(mut s)
	return p
}

// reload swaps in the files when either changed on disk since they were loaded. A
// pair that fails (missing, half written, or cert and key from different swaps)
// leaves the current one serving and is retried when the files change again.
// cold: once a second per worker, from sweep.
fn (mut s TlsServer) reload() {
	for i := s.old.len - 1; i >= 0; i-- {
		if s.old[i].refs == 0 {
			mut p := s.old[i]
			p.free()
			s.old.delete(i)
		}
	}
	cid := file_id(s.cert_file) or { return }
	kid := file_id(s.key_file) or { return }
	if (same_file(cid, s.cert_id) && same_file(kid, s.key_id))
		|| (same_file(cid, s.bad_cert) && same_file(kid, s.bad_key)) {
		return
	}
	p := s.load_pair() or {
		if s.logs {
			eprintln('[viltrum] TLS reload skipped, keeping the current certificate: ${err.msg()}') // cold: startup and reload
		}
		s.bad_cert = cid
		s.bad_key = kid
		return
	}
	s.old << s.pair
	s.pair = p
	s.cert_id = cid
	s.key_id = kid
}

// TlsConn is the TLS session of one Conn. It is created the first time a pooled
// Conn serves TLS and kept with it. Its buffers are the worker's, lent while it uses
// them, and so is its handshake state (TlsHs), mbedtls' context included: hs13 serves
// most handshakes and tls13 their records, so an open session usually holds neither.
@[heap]
struct TlsConn {
mut:
	hs          &TlsHs = unsafe { nil } // lent from srv while the handshake or an mbedtls session needs it
	mbed        bool // hs.ssl is set up, with the buffers that takes
	bio         C.viltrum_bio
	inbuf       []u8 // bio read-ahead, lent for the handshake (and an mbedtls session)
	srv         &TlsServer = unsafe { nil }
	pair        &CertPair  = unsafe { nil } // picked for the handshake in progress
	handshaking bool
	wlen        int // length of a record mbedtls holds half written; the retry must pass it again
	fd          &int = unsafe { nil } // the Conn's fd
	fast        bool // records are done by tls13 (TLS 1.3 with AES-GCM), not mbedtls
	ktls        bool // records are done by the kernel: the socket reads and writes plaintext
	batch       bool // a packet of this kTLS session holds more than a record (viltrum_ktls_fits)
	tx_records  u64  // records a kTLS session has sealed under its current key (spend)
	tx_update   bool // our KeyUpdate goes before the next byte we send (send_key_update)
	updates     int  // KeyUpdates the client has sent (control)
	r13         Tls13
	hs13        int  // hs13_hello, hs13_flight, hs13_finished, or hs13_off once mbedtls has it
	hs_out      []u8 // hs13's server flight: TlsServer.flight, or what a slow client left of it
	hs_off      int  // bytes of it sent
	h2          bool // ALPN chose h2: the connection speaks HTTP/2 once the handshake is done
	// TLS 1.3 traffic secrets, as mbedtls' handshake exports them; a kTLS session keeps
	// them to derive its next keys, a session left on mbedtls wipes them
	secrets C.viltrum_tls_secrets
}

// TlsHs is what a session needs only while it shakes hands, or while mbedtls has it.
// Kept out of TlsConn, which every open connection holds: with it inside, a TlsConn
// took a 2 KiB GC block instead of about 450 bytes.
@[heap]
struct TlsHs {
mut:
	ssl   C.mbedtls_ssl_context
	hello C.viltrum_hs13_hello
	keys  C.viltrum_hs13_keys
}

// hs_take lends a handshake state; hs_give takes it back. Each worker keeps the ones
// it gets back, about as many as it has handshakes in flight at once.
fn (mut s TlsServer) hs_take() &TlsHs {
	if s.hs_free.len > 0 {
		return s.hs_free.pop()
	}
	mut h := &TlsHs{} // cold: grows to the handshakes in flight at once
	C.mbedtls_ssl_init(&h.ssl)
	return h
}

// hs_give returns t's handshake state, mbedtls' context freed, once the session no
// longer needs it: hs13 has finished, tls13 has the records, or it is closing.
fn (mut t TlsConn) hs_give() {
	if isnil(t.hs) {
		return
	}
	t.mbed_end()
	mut h := t.hs
	mut s := t.srv
	s.hs_free << h
	t.hs = unsafe { nil }
}

// tls_pick_cert is mbedtls' certificate callback, run on every handshake: the
// worker's current pair, so a reloaded certificate applies to the next handshake.
fn tls_pick_cert(ssl &C.mbedtls_ssl_context) int {
	mut t := unsafe { &TlsConn(C.mbedtls_ssl_get_user_data_p(ssl)) }
	t.release()
	mut p := t.srv.pair
	p.refs++
	t.pair = p
	return int(C.mbedtls_ssl_set_hs_own_cert(ssl, &p.crt, &p.key))
}

fn (mut t TlsConn) release() {
	if !isnil(t.pair) {
		t.pair.refs--
		t.pair = unsafe { nil }
	}
}

// tls_start attaches a TLS session for srv to c and begins the handshake, with a
// read-ahead from w (Worker.tls_settle takes it back).
fn (mut c Conn) tls_start(srv &TlsServer, mut w Worker) bool {
	if isnil(c.tls_keep) {
		c.tls_keep = &TlsConn{} // cold: once per pooled Conn
	}
	mut t := c.tls_keep
	t.srv = srv
	t.r13.cache = unsafe { &srv.gcm }
	if isnil(t.hs) {
		mut s := t.srv
		t.hs = s.hs_take()
	}
	if t.inbuf.cap == 0 {
		t.inbuf = w.tls_inbuf()
	}
	// voidptr, not &int: V master hands C a temporary copy for an &int argument
	C.viltrum_tls_bio_init(&t.bio, voidptr(&c.fd), int(sizeof(c.fd)), t.inbuf.data,
		u64(t.inbuf.len))
	t.fd = &c.fd
	t.fast = false
	t.ktls = false
	t.tx_records = 0
	t.tx_update = false
	t.updates = 0
	t.h2 = false
	t.hs.hello.h2 = if srv.h2 { 1 } else { 0 }
	t.handshaking = true
	t.wlen = 0
	// mbedtls does every handshake unless the listener asked for viltrum's own stack
	t.hs13 = if srv.own && hs13_supported { hs13_hello } else { hs13_off }
	t.hs_off = 0
	unsafe {
		t.hs_out.len = 0
	}
	// without hs13, mbedtls has the session from the start
	if t.hs13 == hs13_off && !t.mbed_start() {
		t.hs_give()
		return false
	}
	c.tls = t
	return true
}

// mbed_start hands the session to mbedtls: its context is set up now, with the record
// buffers and handshake state that takes, and freed once the session no longer needs
// it (mbed_end). The bio keeps what it has read ahead.
fn (mut t TlsConn) mbed_start() bool {
	mut h := t.hs
	ret := C.mbedtls_ssl_setup(&h.ssl, &t.srv.conf)
	if ret != 0 {
		$if viltrum_debug ? {
			eprintln('[viltrum] TLS setup failed: -0x${-ret:04x}') // cold: debug builds only
		}
		C.mbedtls_ssl_free(&h.ssl)
		C.mbedtls_ssl_init(&h.ssl)
		return false
	}
	t.mbed = true
	C.mbedtls_ssl_set_user_data_p(&h.ssl, t)
	C.viltrum_tls_bind_bio(&h.ssl, &t.bio)
	C.viltrum_tls_set_export(&h.ssl, &t.secrets)
	return true
}

// mbed_end frees mbedtls' context, if it has one.
fn (mut t TlsConn) mbed_end() {
	if t.mbed {
		mut h := t.hs
		C.mbedtls_ssl_free(&h.ssl)
		C.mbedtls_ssl_init(&h.ssl)
		t.mbed = false
	}
}

// handshake advances the handshake: hs_done, hs_want_read, hs_want_write or hs_failed.
// hs13 tries first; a ClientHello it does not serve goes to mbedtls as it arrived.
fn (mut t TlsConn) handshake() int {
	if t.hs13 != hs13_off {
		r := t.hs13_step()
		$if viltrum_debug ? {
			what := if r == hs_done {
				'done'
			} else if r == hs13_defer {
				'to mbedtls'
			} else if r == hs_failed {
				'failed'
			} else {
				''
			}
			if what != '' {
				eprintln('[viltrum] hs13: ' + what) // cold: debug builds only
			}
		}
		if r != hs13_defer {
			return r
		}
		t.hs13 = hs13_off
		if !t.mbed_start() {
			return hs_failed
		}
	}
	ret := C.mbedtls_ssl_handshake(&t.hs.ssl)
	if ret == 0 {
		t.handshaking = false
		p := &u8(C.mbedtls_ssl_get_alpn_protocol(&t.hs.ssl))
		t.h2 = !isnil(p) && unsafe { p[0] == `h` && p[1] == `2` && p[2] == 0 }
		t.release()
		if t.srv.own {
			t.go_fast()
		}
		if !t.fast && !t.go_ktls() {
			return hs_failed
		}
		if t.fast || t.ktls {
			t.hs_give() // tls13 or the kernel has the records; a session left on mbedtls keeps its context
		}
		return hs_done
	}
	if ret == C.MBEDTLS_ERR_SSL_WANT_READ {
		return hs_want_read
	}
	if ret == C.MBEDTLS_ERR_SSL_WANT_WRITE {
		return hs_want_write
	}
	$if viltrum_debug ? {
		eprintln('[viltrum] TLS handshake failed: -0x${-ret:04x}') // cold: debug builds only
	}
	t.release()
	return hs_failed
}

// read is recv for a TLS connection: bytes read, 0 at the peer's close, -1 when
// nothing is available now, -2 on error.
fn (mut t TlsConn) read(buf &u8, n int) int {
	if t.ktls {
		for {
			r := C.viltrum_ktls_recv(*t.fd, buf, u64(n))
			if r != -3 {
				return r
			}
			// a record that is not application data: a KeyUpdate goes on, the rest ends
			k := t.control()
			if k != 1 {
				return k
			}
		}
	}
	if t.fast {
		return t.read13(*t.fd, buf, n)
	}
	ret := int(C.mbedtls_ssl_read(&t.hs.ssl, buf, u64(n)))
	if ret > 0 {
		return ret
	}
	if ret == 0 || ret == C.MBEDTLS_ERR_SSL_PEER_CLOSE_NOTIFY {
		return 0
	}
	if ret == C.MBEDTLS_ERR_SSL_WANT_READ || ret == C.MBEDTLS_ERR_SSL_WANT_WRITE {
		return -1
	}
	return -2
}

// write is send for a TLS connection: bytes taken, -1 when the socket is full (call
// again from the same offset once it is writable), -2 on error. On mbedtls one call
// writes at most one record; a fast session takes what it seals (write13).
fn (mut t TlsConn) write(buf &u8, n int) int {
	if t.ktls {
		if t.tx_update {
			u := t.send_key_update()
			if u < 0 {
				return u
			}
		}
		r := C.viltrum_ktls_send(*t.fd, buf, u64(n), if t.batch { 1 } else { 0 })
		if r > 0 {
			t.spend(r)
		}
		return r
	}
	if t.fast {
		return t.write13(*t.fd, buf, n)
	}
	return mbed_write(&t.hs.ssl, buf, n, mut &t.wlen)
}

// mbed_write writes at most one record through mbedtls: bytes taken, -1 when the socket is
// full, -2 on error. wlen keeps the length of a record left half written.
fn mbed_write(ssl &C.mbedtls_ssl_context, buf &u8, n int, mut wlen &int) int {
	len := if *wlen > 0 {
		*wlen
	} else if n > tls_record_max {
		tls_record_max
	} else {
		n
	}
	ret := int(C.mbedtls_ssl_write(ssl, buf, u64(len)))
	if ret > 0 {
		unsafe {
			*wlen = 0
		}
		return ret
	}
	if ret == C.MBEDTLS_ERR_SSL_WANT_WRITE || ret == C.MBEDTLS_ERR_SSL_WANT_READ {
		unsafe {
			*wlen = len
		}
		return -1
	}
	return -2
}

// ktls_tx_spend counts the records a send of n bytes makes, at least one and one per
// 16 KiB, onto records.
fn ktls_tx_spend(records u64, n int) u64 {
	k := if n <= 0 { u64(1) } else { u64(n + tls_record_max - 1) / tls_record_max }
	return records + k
}

// spend counts what the kernel took from a kTLS session, by send, sendfile or io_uring;
// at the server's rekey_at records our KeyUpdate goes before the next send.
fn (mut t TlsConn) spend(n int) {
	t.tx_records = ktls_tx_spend(t.tx_records, n)
	if t.tx_records >= t.srv.rekey_at {
		t.tx_update = true // cold: once per 2^24 records
	}
}

// send_key_update sends our KeyUpdate under the keys it retires, then gives the kernel
// the next ones: 0 done, -1 the socket is full (call again once it is writable), -2 an
// error, a kernel before 6.14 among them: it takes no second key, so the session ends.
fn (mut t TlsConn) send_key_update() int {
	r := C.viltrum_ktls_key_update(*t.fd)
	if r != 0 {
		return r
	}
	if C.viltrum_ktls_rekey(*t.fd, &t.secrets, C.TLS_TX) != 0 {
		return -2
	}
	t.tx_records = 0
	t.tx_update = false
	return 0
}

// control reads the record a kTLS recv stopped at: 1 a KeyUpdate, taken (read on), 0
// the peer's close_notify, -1 nothing yet, -2 anything else, or a KeyUpdate a kernel
// before 6.14 cannot take.
fn (mut t TlsConn) control() int {
	mut b := [64]u8{}
	mut typ := 0
	n := C.viltrum_ktls_control(*t.fd, &b[0], 64, &typ)
	if n <= 0 {
		return n
	}
	if typ == 21 {
		return if n == 2 && b[1] == 0 { 0 } else { -2 } // close_notify, or an error alert
	}
	// a KeyUpdate ends its record (RFC 8446 5.1): exactly its 5 bytes
	if typ != 22 || n != 5 || b[0] != 24 || b[1] != 0 || b[2] != 0 || b[3] != 1 || b[4] > 1 {
		return -2
	}
	t.updates++
	if t.updates > tls13_updates_max {
		return -2
	}
	if C.viltrum_ktls_rekey(*t.fd, &t.secrets, C.TLS_RX) != 0 {
		return -2
	}
	if b[4] == 1 {
		t.tx_update = true // update_requested: ours goes before the next byte we send
	}
	return 1
}

// go_ktls hands a finished TLS 1.3 session's records to the kernel. A session the
// kernel cannot take stays on mbedtls, with the read-ahead back on. False only when the
// kernel took one direction's keys but not the other's: that connection cannot go on.
fn (mut t TlsConn) go_ktls() bool {
	mut h := t.hs
	mut s := t.srv
	if !s.no_ktls && C.mbedtls_ssl_check_pending(&h.ssl) == 0 && t.bio.off == t.bio.len {
		r := C.viltrum_ktls_install(*t.fd, &h.ssl, &t.secrets)
		if r == 0 {
			t.ktls = true
			t.batch = C.viltrum_ktls_fits(*t.fd) != 0
			return true
		}
		if r == -2 {
			return false
		}
		if r == -3 {
			s.no_ktls = true // cold: once per listener and worker on a host without kTLS
			if s.logs {
				// a container cannot load the module itself: the host has to (modprobe tls)
				eprintln('[viltrum] kTLS unavailable (no tls kernel module): TLS records stay on mbedtls') // cold: once
			}
		}
	}
	C.viltrum_tls_wipe(&t.secrets, sizeof(C.viltrum_tls_secrets)) // mbedtls keeps its own
	t.bio.exact = 0
	return true
}

// fresh reports a handshake that has not processed a ClientHello yet. Its next step
// is the expensive one: the key exchange and the certificate signature, together
// milliseconds of CPU with an RSA key.
fn (t &TlsConn) fresh() bool {
	if t.hs13 == hs13_flight || t.hs13 == hs13_finished {
		return false
	}
	if !t.mbed {
		return true // hs13 has not read the hello yet
	}
	return C.viltrum_tls_fresh(&t.hs.ssl) != 0
}

// out_pending is whether records a fast session sealed, and counted as taken, still
// wait for the socket.
fn (t &TlsConn) out_pending() bool {
	return t.fast && t.r13.out_off < t.r13.out.len
}

// push sends what out_pending reports: 1 when it is all out, -1 when the socket is
// full, -2 on error.
fn (mut t TlsConn) push() int {
	return t.r13.send(*t.fd)
}

// pending reports input that epoll cannot see: in mbedtls or in the read-ahead.
fn (t &TlsConn) pending() bool {
	if t.ktls {
		return false
	}
	if t.fast {
		return t.pending13()
	}
	return t.bio.off < t.bio.len || (t.mbed && C.mbedtls_ssl_check_pending(&t.hs.ssl) != 0)
}

// readable notes that epoll reported the socket readable, so the read-ahead may
// call recv again.
fn (mut t TlsConn) readable() {
	t.bio.drained = 0
	t.r13.drained = false
}

// close sends close_notify (one non-blocking attempt) and drops the pair reference.
fn (mut t TlsConn) close() {
	if t.ktls {
		C.viltrum_ktls_close_notify(*t.fd)
		t.ktls = false
	} else if t.fast {
		t.close13(*t.fd)
	} else if !t.handshaking && t.mbed {
		C.mbedtls_ssl_close_notify(&t.hs.ssl)
	}
	t.release()
	t.handshaking = false
	if t.hs13 != hs13_off {
		// a handshake hs13 did not finish: its keys are still in the record state
		C.viltrum_hs13_wipe(&t.hs.keys, sizeof(C.viltrum_hs13_keys))
		C.viltrum_tls_wipe(&t.r13.tx_iv[0], 12)
		t.hs13 = hs13_off
	}
	t.r13.drop() // raw keys and the expanded pair, whichever way the session ends
	t.hs_give() // mbedtls' context, if any, is freed here
	C.viltrum_tls_wipe(&t.secrets, sizeof(C.viltrum_tls_secrets))
}
