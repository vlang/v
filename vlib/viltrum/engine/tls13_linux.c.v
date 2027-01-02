module engine

// The TLS 1.3 record layer for AES-GCM sessions, taken over from mbedtls once the
// handshake is done (TlsConn.go_fast). mbedtls sealed and opened records 16 bytes at
// a time through its cipher layer: two thirds of the CPU of a 10 KB TLS echo.
// Records here go through aesgcm.h in one call each, read ahead into one buffer and
// opened in place. The handshake, TLS 1.2 and ChaCha20 sessions stay on mbedtls.
//
// RFC 8446 section 5: a record is a 5-byte header (type 23, legacy version 0x0303,
// length) and AEAD ciphertext of the content, its real type and zero padding. The
// nonce is the write IV XOR the record's sequence number; the header is the AAD.
// After the handshake only application data, alerts and KeyUpdate may arrive.

fn C.viltrum_tls_is13(ssl &C.mbedtls_ssl_context) int
fn C.viltrum_tls13_expand(sha384 int, secret &u8, secret_len u64, label &char, out &u8, out_len u64) int
fn C.mbedtls_ssl_get_ciphersuite_id_from_ssl(ssl &C.mbedtls_ssl_context) int

const tls13_aes128 = 0x1301 // TLS_AES_128_GCM_SHA256
const tls13_aes256 = 0x1302 // TLS_AES_256_GCM_SHA384
const tls13_max_plain = 16384 // RFC 8446 5.1
const tls13_max_record = 16384 + 256 // ciphertext limit, 5.2
const tls13_in_cap = 2 * (5 + tls13_max_record) // a full record and most of the next
const tls13_record_cap = 5 + tls13_max_plain + 1 + 16
// Records sealed into out before one send: a send per 16 KiB record cost more system
// time than the encryption. Room is left for a KeyUpdate in front.
const tls13_out_records = 4
const tls13_out_cap = tls13_out_records * tls13_record_cap + 32

const ct_alert = u8(21)
const ct_handshake = u8(22)
const ct_app = u8(23)

// Expanded key pairs a worker keeps for each TLS listener (GcmCache). A worker with
// fewer sessions than this keeps every session's keys expanded.
const gcm_cache_max = 1024

// Tls13 is the state of a session whose records tls13 does.
struct Tls13 {
mut:
	cache   &GcmCache = unsafe { nil } // the worker's expanded keys (TlsServer.gcm)
	keys    &GcmKeys  = unsafe { nil } // the pair last held: this session's while keys.kid == kid
	kid     u64
	rx_key  [32]u8 // the client's write key, which we open with, and ours: kept raw to expand
	tx_key  [32]u8 // again once a busier session has taken the pair (GcmCache.take)
	rx_iv   [12]u8
	tx_iv   [12]u8
	rx_seq  u64
	tx_seq  u64
	rx_sec  [48]u8 // traffic secrets, kept for KeyUpdate
	tx_sec  [48]u8
	sec_len int
	sha384  bool
	inb     []u8 // ciphertext read ahead; records are opened in place
	in_off  int  // next unread record
	pt_off  int  // the opened record's content not yet handed out runs from pt_off to pt_end
	pt_end  int
	out     []u8 // sealed records on their way out
	out_off int  // bytes of out already sent
	drained bool // the last recv came back short: the socket is empty until epoll says
	old     bool // read_ahead was asked about the last recv's bytes before
	ku_owed bool // the peer asked for a KeyUpdate; ours goes before the next record
	ku_seen int  // KeyUpdates the peer sent: each costs a key schedule, so capped
}

// GcmKeys is a session's AES-GCM keys, expanded for both directions: AES round keys
// and GHASH powers, a kilobyte in all. Expanding a pair costs about what sealing a
// small record does, so instead of one pair per open connection (a gigabyte at a
// million held connections) a worker keeps up to gcm_cache_max and lends them.
@[heap]
struct GcmKeys {
mut:
	rx     &C.viltrum_gcm = unsafe { nil }
	tx     &C.viltrum_gcm = unsafe { nil }
	kid    u64  // the session holding the pair (Tls13.kid); 0 when it is free
	pinned bool // holds a handshake's keys, which no raw copy can bring back
}

// GcmCache lends a worker's expanded key pairs to its sessions.
@[heap]
struct GcmCache {
mut:
	all  []&GcmKeys
	free []&GcmKeys // given back by closed sessions
	hand int        // next pair to take from a session when none is free
	next u64        // the last session id handed out
}

// release runs after the last session. The free list only borrows entries from all.
fn (mut c GcmCache) release() {
	for k in c.all {
		release_gcm(k.rx)
		release_gcm(k.tx)
	}
	c.all.clear()
	c.free.clear()
	c.hand = 0
}

// take is a pair for a session: a free one, a new one while there are fewer than
// gcm_cache_max, else the next unpinned one in turn, whose session expands its keys
// again when it next needs them.
fn (mut c GcmCache) take() &GcmKeys {
	if c.free.len > 0 {
		return c.free.pop()
	}
	if c.all.len < gcm_cache_max {
		return c.grow()
	}
	for _ in 0 .. c.all.len {
		k := c.all[c.hand]
		c.hand++
		if c.hand == c.all.len {
			c.hand = 0
		}
		if !k.pinned {
			return k
		}
	}
	return c.grow() // every pair holds a handshake in flight
}

fn (mut c GcmCache) grow() &GcmKeys {
	k := &GcmKeys{ // cold: up to gcm_cache_max per worker and listener
		rx: C.viltrum_gcm_new()
		tx: C.viltrum_gcm_new()
	}
	c.all << k // cold: as above
	return k
}

// gcm makes r's expanded keys ready in r.keys: the pair it holds, or a pair taken
// now and expanded from the raw keys.
@[inline]
fn (mut r Tls13) gcm() bool {
	if !isnil(r.keys) && r.keys.kid == r.kid {
		return true
	}
	return r.gcm_load()
}

fn (mut r Tls13) gcm_load() bool {
	if !r.hold() {
		return false
	}
	klen := if r.sha384 { 32 } else { 16 }
	return C.viltrum_gcm_init(r.keys.rx, &r.rx_key[0], klen) == 0
		&& C.viltrum_gcm_init(r.keys.tx, &r.tx_key[0], klen) == 0
}

// hold takes a pair for r, its contents not yet r's keys.
fn (mut r Tls13) hold() bool {
	mut c := r.cache
	if isnil(c) {
		return false
	}
	mut k := c.take()
	if isnil(k.rx) || isnil(k.tx) {
		return false
	}
	c.next++
	r.kid = c.next
	k.kid = r.kid
	r.keys = k
	return true
}

// pin holds a pair for a handshake, whose keys hs13 expands into it directly: it stays
// with r until the application keys replace them (unpin).
fn (mut r Tls13) pin() bool {
	if !r.hold() {
		return false
	}
	mut k := r.keys
	k.pinned = true
	return true
}

fn (mut r Tls13) unpin() {
	if !isnil(r.keys) && r.keys.kid == r.kid {
		mut k := r.keys
		k.pinned = false
	}
}

// drop wipes r's keys and gives its pair back, if it still holds it.
fn (mut r Tls13) drop() {
	if !isnil(r.keys) && r.keys.kid == r.kid {
		mut k := r.keys
		C.viltrum_gcm_wipe(k.rx)
		C.viltrum_gcm_wipe(k.tx)
		k.kid = 0
		k.pinned = false
		mut c := r.cache
		c.free << k // cold: grows once, to the pairs the worker has
	}
	r.keys = unsafe { nil }
	r.kid = 0
	C.viltrum_tls_wipe(&r.rx_key[0], 32)
	C.viltrum_tls_wipe(&r.tx_key[0], 32)
}

// go_fast moves a finished TLS 1.3 AES-GCM handshake's records here; anything else,
// or a CPU without AES-NI and PCLMUL, stays on mbedtls.
fn (mut t TlsConn) go_fast() {
	t.fast = false
	mut h := t.hs
	if !aesgcm_supported || C.viltrum_tls_is13(&h.ssl) == 0 {
		return
	}
	suite := C.mbedtls_ssl_get_ciphersuite_id_from_ssl(&h.ssl)
	if suite != tls13_aes128 && suite != tls13_aes256 {
		return
	}
	sha384 := suite == tls13_aes256
	want := if sha384 { 48 } else { 32 }
	// mbedtls has handed nothing on yet; anything it held would be lost
	if t.secrets.have != 3 || int(t.secrets.len) != want || C.mbedtls_ssl_check_pending(&h.ssl) != 0 {
		return
	}
	mut r := &t.r13
	if !r.alloc() {
		return
	}
	r.sha384 = sha384
	r.sec_len = want
	unsafe {
		vmemcpy(&r.rx_sec[0], &t.secrets.client[0], want)
		vmemcpy(&r.tx_sec[0], &t.secrets.server[0], want)
	}
	C.viltrum_tls_wipe(&t.secrets, sizeof(C.viltrum_tls_secrets))
	if !r.derive(true) || !r.derive(false) {
		return
	}
	r.start()
	// whatever the read-ahead holds past the handshake is the first records
	if t.bio.off < t.bio.len {
		n := int(t.bio.len - t.bio.off)
		unsafe {
			vmemcpy(r.inb.data, &u8(t.inbuf.data) + t.bio.off, n)
			r.inb.len = n
		}
		t.bio.off = t.bio.len
	}
	t.fast = true
	t.mbed_end() // the records are tls13's from here
}

// alloc reports whether r can take records: its keys come from the worker's cache and
// its buffers are the worker's, lent while the connection uses them (Worker.tls_lend).
fn (r &Tls13) alloc() bool {
	return !isnil(r.cache) && r.inb.cap > 0 && r.out.cap > 0
}

// tls_lend lends t's record buffers, as Worker.lend does rbuf and wbuf: one for the
// ciphertext read ahead, one for a sealed record on its way out.
fn (mut w Worker) tls_lend(mut t TlsConn) {
	// mbedtls and the kernel keep their own records; hs13 needs these for its flight
	if !t.fast && (isnil(t.srv) || !t.srv.own) {
		return
	}
	mut r := &t.r13
	if r.inb.cap == 0 {
		r.inb = w.tin_pool.take(tls13_in_cap)
	}
	if r.out.cap == 0 {
		r.out = w.tout_pool.take(tls13_out_cap)
	}
}

// tls_settle takes back t's record buffers that are empty: everything read ahead
// opened and handed out, no record half sent. With all set the connection is
// closing, and they go back whatever they hold.
fn (mut w Worker) tls_settle(mut t TlsConn, all bool) {
	mut r := &t.r13
	if r.inb.cap > 0 && (all || (r.in_off == r.inb.len && r.pt_off >= r.pt_end)) {
		unsafe {
			r.inb.len = 0
		}
		r.in_off = 0
		r.pt_off = 0
		r.pt_end = 0
		w.tin_pool.put(r.inb)
		r.inb = unsafe { w.tin_pool.empty }
	}
	if r.out.cap > 0 && (all || r.out.len == 0) {
		unsafe {
			r.out.len = 0
		}
		r.out_off = 0
		w.tout_pool.put(r.out)
		r.out = unsafe { w.tout_pool.empty }
	}
	// the handshake's read-ahead, once a session no longer needs it: tls13 reads its
	// own records, and a closing one needs nothing
	if t.inbuf.cap > 0 && (all || ((t.fast || t.ktls) && !t.handshaking)) {
		unsafe {
			t.inbuf.len = 0
		}
		w.wpool.put(t.inbuf)
		t.inbuf = unsafe { w.wpool.empty }
	}
}

// tls_inbuf is a read-ahead for a handshake, from the write pool: its buffers are at
// least as large.
fn (mut w Worker) tls_inbuf() []u8 {
	if w.wpool.n == 0 {
		w.spare_buffers()
	}
	mut b := w.wpool.take(write_buf_size)
	unsafe {
		b.len = tls_read_ahead
	}
	return b
}

// start resets the record state for a session's first records.
fn (mut r Tls13) start() {
	r.rx_seq = 0
	r.tx_seq = 0
	unsafe {
		r.inb.len = 0
		r.out.len = 0
	}
	r.in_off = 0
	r.pt_off = 0
	r.pt_end = 0
	r.out_off = 0
	r.drained = false
	r.old = false
	r.ku_owed = false
	r.ku_seen = 0
}

// derive sets the key and IV of one direction from its traffic secret. The key is
// expanded now if r holds a pair, else when r next needs it (gcm).
fn (mut r Tls13) derive(rx bool) bool {
	klen := if r.sha384 { 32 } else { 16 }
	sec := if rx { &r.rx_sec[0] } else { &r.tx_sec[0] }
	iv := if rx { &r.rx_iv[0] } else { &r.tx_iv[0] }
	tkey := if rx { &r.rx_key[0] } else { &r.tx_key[0] } // not `key`: ws_test.v has a const of that name
	mut ok := C.viltrum_tls13_expand(int(r.sha384), sec, u64(r.sec_len), c'key', tkey, u64(klen)) == 0
	ok = ok && C.viltrum_tls13_expand(int(r.sha384), sec, u64(r.sec_len), c'iv', iv, 12) == 0
	if ok && !isnil(r.keys) && r.keys.kid == r.kid {
		ok = C.viltrum_gcm_init(if rx { r.keys.rx } else { r.keys.tx }, tkey, klen) == 0
	}
	return ok
}

// update moves one direction to its next traffic secret (KeyUpdate, RFC 8446 7.2).
fn (mut r Tls13) update(rx bool) bool {
	mut next := [48]u8{}
	sec := if rx { &r.rx_sec[0] } else { &r.tx_sec[0] }
	if C.viltrum_tls13_expand(int(r.sha384), sec, u64(r.sec_len), c'traffic upd', &next[0],
		u64(r.sec_len)) != 0 {
		return false
	}
	unsafe { vmemcpy(sec, &next[0], r.sec_len) }
	C.viltrum_tls_wipe(&next[0], 48)
	if rx {
		r.rx_seq = 0
	} else {
		r.tx_seq = 0
	}
	return r.derive(rx)
}

// nonce is iv XOR the sequence number, right-aligned (RFC 8446 5.3).
@[direct_array_access]
fn nonce(iv &u8, seq u64, mut out [12]u8) {
	for i in 0 .. 12 {
		out[i] = unsafe { iv[i] }
	}
	for i in 0 .. 8 {
		out[11 - i] ^= u8(seq >> (8 * i))
	}
}

// read13 is TlsConn.read for a fast session: content bytes read, 0 at the peer's
// close_notify or end of stream, -1 when nothing is available now, -2 on error.
fn (mut t TlsConn) read13(fd int, buf &u8, n int) int {
	mut r := &t.r13
	for {
		if r.pt_off < r.pt_end {
			k := if n < r.pt_end - r.pt_off { n } else { r.pt_end - r.pt_off }
			unsafe { vmemcpy(buf, &u8(r.inb.data) + r.pt_off, k) }
			r.pt_off += k
			return k
		}
		got := r.open_next()
		if got == 1 {
			continue
		}
		if got == -3 {
			return 0
		}
		if got < 0 {
			return -2
		}
		if r.drained {
			return -1
		}
		// the content of every opened record is out, so the rest can move down
		rest := r.inb.len - r.in_off
		if r.in_off > 0 {
			if rest > 0 {
				unsafe { C.memmove(r.inb.data, &u8(r.inb.data) + r.in_off, rest) }
			}
			unsafe {
				r.inb.len = rest
			}
			r.in_off = 0
			r.pt_off = 0
			r.pt_end = 0
		}
		room := r.inb.cap - r.inb.len
		if room == 0 {
			return -2 // cannot happen: a record is shorter than half the buffer
		}
		m := int(C.recv(fd, unsafe { &u8(r.inb.data) + r.inb.len }, room, 0))
		if m == 0 {
			return 0
		}
		if m < 0 {
			if C.errno == C.EAGAIN || C.errno == C.EWOULDBLOCK || C.errno == C.EINTR {
				r.drained = true
				return -1
			}
			return -2
		}
		r.drained = m < room
		r.old = false
		unsafe {
			r.inb.len += m
		}
	}
	return -2
}

// read_ahead reports whether what read just returned had come in with a recv that some
// earlier read made; only a fast session knows. Asked once after each read.
fn (mut t TlsConn) read_ahead() bool {
	old := t.fast && !t.ktls && t.r13.old
	t.r13.old = true
	return old
}

// open_next opens the next whole record in inb: 1 when it was handled (content now
// in pt_off..pt_end, or an alert or KeyUpdate taken care of), 0 when it has not all
// arrived, -3 at close_notify, -2 on anything the protocol forbids.
@[direct_array_access]
fn (mut r Tls13) open_next() int {
	avail := r.inb.len - r.in_off
	if avail < 5 {
		return 0
	}
	p := unsafe { &u8(r.inb.data) + r.in_off }
	length := int(u16(unsafe { p[3] }) << 8 | u16(unsafe { p[4] }))
	// only protected records after the handshake; past the limit is record_overflow
	if unsafe { p[0] } != ct_app || length > tls13_max_record || length < 17 {
		return -2
	}
	if avail < 5 + length {
		return 0
	}
	if !r.gcm() {
		return -2
	}
	mut iv := [12]u8{}
	nonce(&r.rx_iv[0], r.rx_seq, mut iv)
	body := unsafe { p + 5 }
	clen := length - 16
	if C.viltrum_gcm_open(r.keys.rx, &iv[0], p, 5, body, body, u64(clen), unsafe { body + clen }) != 0 {
		return -2 // bad_record_mac
	}
	r.rx_seq++
	start := r.in_off + 5
	r.in_off += 5 + length
	// the real type is the last non-zero byte; zeros after it are padding
	mut e := clen
	for e > 0 && unsafe { body[e - 1] } == 0 {
		e--
	}
	if e == 0 || e - 1 > tls13_max_plain {
		return -2
	}
	typ := unsafe { body[e - 1] }
	e--
	if typ == ct_app {
		r.pt_off = start
		r.pt_end = start + e
		return 1
	}
	if typ == ct_alert {
		// close_notify ends the stream; every other alert in TLS 1.3 is fatal
		return if e == 2 && unsafe { body[1] } == 0 { -3 } else { -2 }
	}
	if typ == ct_handshake {
		// KeyUpdate (type 24, one byte: update_requested) is the only handshake
		// message a client may send now
		if e != 5 || unsafe { body[0] } != 24 || unsafe { body[1] } != 0 || unsafe { body[2] } != 0
			|| unsafe { body[3] } != 1 || unsafe { body[4] } > 1 {
			return -2
		}
		// A peer rekeys once in 2^24 records; one that rekeys per record is making
		// this worker derive keys (HKDF, AES key expansion, GHASH powers) at 27
		// bytes a time, so it is cut off.
		r.ku_seen++
		if r.ku_seen > tls13_updates_max {
			return -2
		}
		if unsafe { body[4] } == 1 {
			r.ku_owed = true
		}
		return if r.update(true) { 1 } else { -2 }
	}
	return -2
}

// pending13 reports input epoll cannot see: content not yet handed out, or a whole
// record waiting in the read-ahead.
fn (t &TlsConn) pending13() bool {
	r := &t.r13
	if r.pt_off < r.pt_end {
		return true
	}
	avail := r.inb.len - r.in_off
	if avail < 5 {
		return false
	}
	p := unsafe { &u8(r.inb.data) + r.in_off }
	return avail >= 5 + int(u16(unsafe { p[3] }) << 8 | u16(unsafe { p[4] }))
}

// write13 is TlsConn.write for a fast session: content bytes taken, -1 when the
// socket is full, -2 on error. One call seals up to tls13_out_records records and
// sends them together. Sealed bytes count as taken even when the socket takes only part
// of the records: the rest waits in out (out_pending, push), so the caller's buffer
// need not.
fn (mut t TlsConn) write13(fd int, buf &u8, n int) int {
	mut r := &t.r13
	if r.out_off < r.out.len {
		s := r.send(fd)
		if s != 1 {
			return s
		}
	}
	if !r.gcm() {
		return -2
	}
	mut k := 0
	for {
		if r.ku_owed || r.tx_seq >= tls13_rekey_at {
			if r.out.cap - r.out.len < tls13_record_cap + 32 {
				break
			}
			// our KeyUpdate (update_not_requested), under the old key, then the new one
			ku := [u8(24), 0, 0, 1, 0]!
			r.seal(&ku[0], 5, ct_handshake)
			r.ku_owed = false
			if !r.update(false) {
				return -2
			}
		}
		m := if n - k > tls13_max_plain { tls13_max_plain } else { n - k }
		if r.out.cap - r.out.len < 5 + m + 1 + 16 {
			break
		}
		r.seal(unsafe { buf + k }, m, ct_app)
		k += m
		if k == n {
			break
		}
	}
	if r.send(fd) == -2 {
		return -2
	}
	return k
}

// seal appends to out one record of n content bytes of type typ. Callers that must
// know it was sealed check gcm first (write13); it fails only when no memory is left.
fn (mut r Tls13) seal(src &u8, n int, typ u8) {
	if !r.gcm() {
		return
	}
	length := n + 1 + 16
	unsafe {
		mut p := &u8(r.out.data) + r.out.len
		p[0] = ct_app
		p[1] = 3
		p[2] = 3
		p[3] = u8(length >> 8)
		p[4] = u8(length)
		mut iv := [12]u8{}
		nonce(&r.tx_iv[0], r.tx_seq, mut iv)
		C.viltrum_gcm_seal_record(r.keys.tx, &iv[0], p, 5, src, u64(n), typ, p + 5, p + 5 + n + 1)
		r.out.len += 5 + length
	}
	r.tx_seq++
}

// send pushes out what is left of the sealed record: 1 when all of it is sent, -1
// when the socket is full, -2 on error.
fn (mut r Tls13) send(fd int) int {
	for r.out_off < r.out.len {
		m := int(C.send(fd, unsafe { &u8(r.out.data) + r.out_off }, r.out.len - r.out_off,
			C.MSG_NOSIGNAL))
		if m < 0 {
			if C.errno == C.EAGAIN || C.errno == C.EWOULDBLOCK || C.errno == C.EINTR {
				return -1
			}
			return -2
		}
		r.out_off += m
	}
	unsafe {
		r.out.len = 0
	}
	r.out_off = 0
	return 1
}

// close13 sends close_notify (one attempt, unless a record is still going out) and
// wipes the keys.
fn (mut t TlsConn) close13(fd int) {
	mut r := &t.r13
	if r.out_off >= r.out.len && r.gcm() {
		alert := [u8(1), 0]! // warning, close_notify
		r.seal(&alert[0], 2, ct_alert)
		_ = r.send(fd)
	}
	r.drop()
	C.viltrum_tls_wipe(&r.rx_sec[0], 48)
	C.viltrum_tls_wipe(&r.tx_sec[0], 48)
	C.viltrum_tls_wipe(&r.rx_iv[0], 12)
	C.viltrum_tls_wipe(&r.tx_iv[0], 12)
	t.fast = false
}
