module engine

import sync.stdatomic
import time
import viltrum.http1

// QUIC v1 (RFC 9000) on the worker's epoll loop: connections, packets, frames, ACKs,
// loss recovery and NewReno (RFC 9002), streams and flow control. The handshake is
// hs13's (quic.h); HTTP/3 on the streams is h3_linux.c.v. Each worker has its own
// UDP socket with SO_REUSEPORT on a listener's port, and our connection IDs start with
// the worker's index: a program on the port (viltrum_udp_steer) hands each datagram
// to the worker its connection ID names. A new connection goes to the worker with the
// fewest, through a Retry when it reached another (retry). Where the kernel refuses
// the program, it picks the socket by the 4-tuple, which also keeps a connection on
// one worker, just not spread evenly.
// See docs/design/1.x-http3.md for the scope; what is left out is answered with a
// connection close or dropped.

#flag -D_GNU_SOURCE

@[typedef]
struct C.viltrum_udp_batch {}

fn C.viltrum_udp_batch_new() &C.viltrum_udp_batch
fn C.viltrum_udp_open(host &char, port int) int
fn C.viltrum_udp_steer(fd int, n u32) int
fn C.viltrum_quic_retry_tag(odcid &u8, odcid_len u64, pkt &u8, len u64, tag &u8) int
fn C.viltrum_udp_recv(fd int, b &C.viltrum_udp_batch, bufs &u8, each u64) int
fn C.viltrum_udp_len(b &C.viltrum_udp_batch, i int) u32
fn C.viltrum_udp_addr(b &C.viltrum_udp_batch, i int) voidptr
fn C.viltrum_udp_addrlen(b &C.viltrum_udp_batch, i int) u32
fn C.viltrum_udp_set(b &C.viltrum_udp_batch, i int, p &u8, len u64, addr voidptr, alen u32)
fn C.viltrum_udp_send(fd int, b &C.viltrum_udp_batch, n int, gso int) int
fn C.viltrum_udp_gso(fd int) int
fn C.viltrum_quic_flight(ch &u8, ch_len u64, h &C.viltrum_hs13_hello, cert &u8, cert_len u64, key &C.viltrum_rsa, drbg &C.mbedtls_ctr_drbg_context, tp &u8, tp_len u64, sh &u8, sh_len voidptr, out &u8, cap u64, out_len voidptr, keys &C.viltrum_hs13_keys) int
fn C.viltrum_quic_random(drbg &C.mbedtls_ctr_drbg_context, p &u8, n u64) int

const quic_batch = 64 // VILTRUM_UDP_BATCH
const quic_rx_size = 2048 // a received datagram: larger ones are cut and fail to open
// shortcut: one datagram size and no path MTU discovery; fine on loopback and on
// ordinary Ethernet paths, too large for a tunnel below 1500.
const quic_dgram = 1452
const quic_min_dgram = 1200 // datagrams with an Initial packet are padded to it
const quic_cid_len = 8
const quic_idle_ns = i64(30) * 1_000_000_000
const quic_init_rtt_ns = i64(333_000_000)
const quic_granularity_ns = i64(1_000_000)
const quic_conn_window = u64(16) << 20 // initial_max_data
const quic_stream_window = u64(1) << 20 // initial_max_stream_data_bidi_remote
const quic_uni_window = u64(64) << 10 // initial_max_stream_data_uni
const quic_max_bidi = u64(128) // client request streams open at once
const quic_max_uni = u64(3) // HTTP/3's control and QPACK streams
const quic_crypto_max = 64 * 1024 // CRYPTO bytes held per level before the handshake ends
const quic_min_cwnd = 2 * quic_dgram
const quic_init_cwnd = 10 * quic_dgram
const quic_ack_ranges = 32
const quic_max_cwnd = 64 * 1024 * 1024
const quic_early_max = 1024 // pieces of a stream held while something before them is missing
const quic_half_max = 4096 // connections of a worker whose handshake is not done
const quic_delay_max = u64(1) << 30 // an ACK's delay field, before its exponent
// a connection holds this much response data not yet sent before it serves more
// requests: its memory follows what the network takes, not what was asked
const quic_unsent_max = i64(512 * 1024)

// packet number spaces
const qs_initial = 0
const qs_handshake = 1
const qs_app = 2

// transport error codes (RFC 9000 20.1)
const qe_no_error = u64(0x0)
const qe_internal = u64(0x1)
const qe_flow_control = u64(0x3)
const qe_stream_limit = u64(0x4)
const qe_stream_state = u64(0x5)
const qe_final_size = u64(0x6)
const qe_frame_encoding = u64(0x7)
const qe_transport_parameter = u64(0x8)
const qe_protocol_violation = u64(0xa)
const qe_crypto_buffer = u64(0xd)
const qe_crypto = u64(0x100) // plus the TLS alert

// what a sent packet carried that must be sent again when it is lost
const qf_crypto = u8(1)
const qf_stream = u8(2)
const qf_done = u8(3) // HANDSHAKE_DONE
const qf_max_data = u8(4)
const qf_max_streams = u8(5)
const qf_reset = u8(6) // RESET_STREAM
const qf_ping = u8(7)
const qf_max_sd = u8(8) // MAX_STREAM_DATA for a client unidirectional stream

struct QRange {
mut:
	lo u64 // half-open: [lo, hi)
	hi u64
}

struct QFrame {
	kind u8
	fin  bool
	n    u32
	id   u64
	off  u64
}

struct QSent {
mut:
	pn        u64
	time      i64
	size      int
	eliciting bool
	done      bool // acked or lost; removed once it reaches the front
	f0        int  // its frames: QuicSpace.frames[f0 - fbase .. f1 - fbase]
	f1        int
}

struct QPiece {
	off u64
mut:
	data []u8
}

@[inline]
fn (pc &QPiece) end() u64 {
	return pc.off + u64(pc.data.len)
}

// QuicSpace is one packet number space: its keys both ways, what we received (for our
// ACK frames), its CRYPTO stream, and the packets we sent that are not yet acked or lost.
struct QuicSpace {
mut:
	rx        QuicKeys
	tx        QuicKeys
	keys      bool
	rcvd      []QRange // packet numbers received, highest first, ranges inclusive as [lo, hi]
	ack_due   bool     // an ack-eliciting packet came since our last ACK
	rx_ns     i64      // when the largest packet number came
	largest   u64 = max_u64
	crx       []u8 // CRYPTO bytes received in order and not yet read
	crx_off   u64  // the offset after them
	cooo      []QPiece
	ctx       []u8 // every CRYPTO byte we send at this level
	ctx_sent  u64  // what was sent at least once
	ctx_retx  []QRange
	next_pn   u64
	sent      []QSent
	frames    []QFrame
	fbase     int
	acked     u64 = max_u64 // the largest of our packet numbers acked
	last_tx   i64 // when the last ack-eliciting packet went
	loss_ns   i64 // the time threshold's timer; 0 when none
	in_flight int // ack-eliciting packets in flight
	ping      bool
}

// QStream is a stream: what came on it, and what we send on it until the client has
// acked it all.
@[heap]
struct QStream {
mut:
	id        u64
	rx        []u8 // bytes received in order, from rx_off (a request is kept whole: 0)
	rx_off    u64
	ooo       []QPiece // in order, none overlapping (early)
	rx_fin    bool
	rx_size   u64
	rx_max    u64
	served    bool // the request went to the router
	slow      bool // counted in QuicConn.reading
	tx        []u8 // bytes from stream offset tx_off on
	tx_off    u64
	tx_base   u64  // everything before it is acked
	tx_next   u64  // the next offset never sent
	tx_max    u64  // the client's flow control limit
	tx_fin    bool // the data ends at tx_base + tx.len plus what is left of the file
	fin_out   bool // the FIN went at least once
	fin_ack   bool
	acked     []QRange
	retx      []QRange
	queued    bool // in the connection's send queue
	file_fd   int = -1
	file_off  i64
	file_left i64
	reset     bool // abandoned: RESET_STREAM to send
	gone      bool // done both ways, back in the pool
}

// QuicConn is one QUIC connection.
@[heap]
struct QuicConn {
mut:
	key       u64 // our connection ID, as the table's key
	ikey      u64 // the client's first DCID, keyed as long as Initial packets may use it
	cid       [8]u8
	odcid     [20]u8 // the client's first DCID (from our Retry's token when retried)
	odcid_len int
	rscid     [8]u8 // the connection ID our Retry gave it
	retried   bool
	dcid      [20]u8 // the client's connection ID: the DCID of our packets
	dcid_len  int
	addr      [128]u8
	addr_len  u32
	fd        int
	srv       &TlsServer = unsafe { nil }
	sp        [3]QuicSpace
	hello     C.viltrum_hs13_hello
	keys      C.viltrum_hs13_keys
	hs_done   bool // the client's Finished checked
	done_due  bool // HANDSHAKE_DONE to send
	drop_hs   bool // the Handshake keys go once this flush is out
	closing   bool
	close_err u64
	close_app bool
	dead      bool
	validated bool
	rx_bytes  i64
	tx_bytes  i64
	last_rx   i64 // ns, for the idle timeout
	born      i64
	counted   bool // holds a max_conns slot
	reading   int  // request streams still coming
	read_by   i64  // when what is coming has to be in, 0 when nothing is
	out_ns    i64  // the last write progress: an ACK of something new
	idle_ns   i64
	timer     i64 // the earliest loss, PTO or idle deadline, ns
	touched   bool
	path_resp [8]u8
	path_due  bool
	// the client's transport parameters
	peer_bidi_local u64 // how much we may send on a stream it opened
	peer_uni        u64
	peer_max_uni    u64
	peer_ack_exp    u64 = 3
	peer_ack_max    i64 = 25_000_000
	peer_scid_ok    bool
	// flow control
	tx_max_data  u64
	tx_data      u64
	rx_max_data  u64
	rx_data      u64
	max_data_due bool
	// client streams: request (bidi) streams below bidi_done are all finished; the bits
	// mark finished ones from there on. The client may open bidi_max, at most
	// quic_max_bidi past bidi_done, so an open request stream's slot is its index
	// modulo quic_max_bidi.
	bidi_done    u64
	bidi_bits    [4]u64
	bidi_max     u64 // what we let the client open
	max_strm_due bool
	bidi         [128]&QStream
	uni          [3]&QStream
	sendq        []&QStream
	held         []&QStream // requests waiting while unsent is past quic_unsent_max
	unsent       i64        // response bytes queued and not yet sent once
	ctl          &QStream = unsafe { nil } // our HTTP/3 control stream
	// QPACK (h3_linux.c.v): the dynamic table our response heads refer to, and what
	// the client's unidirectional streams are
	qenc        &QStream = unsafe { nil } // our encoder stream
	qp_peer_cap u32 // the client's SETTINGS_QPACK_MAX_TABLE_CAPACITY
	qp_cap      u32 // the capacity we set: 0 until the table is in use
	qp_used     u32 // bytes of it the entries take
	qp_ins      u32 // entries inserted
	qp_krc      u32 // Known Received Count: inserts the client has acknowledged
	qp_date_seq u32 // the date (Quic.date_seq) the newest date entry holds, 0 none
	qp_date_abs u32
	qp_ct       [h3_ct_max]u32 // content-type entries by Quic.cts index: absolute index + 1
	uni_kind    [3]u8
	uni_skip    [3]u64 // control stream bytes to drop: the rest of a frame we do not read
	uni_due     u8     // bits: the client's unidirectional streams owed a MAX_STREAM_DATA
	// recovery and congestion control
	srtt      i64
	rttvar    i64
	min_rtt   i64
	rtt_ok    bool
	pto_count int
	probes    int // packets that may go past the congestion window (PTO probes)
	cwnd      int = quic_init_cwnd
	ssthresh  int = max_int
	in_flight int
	recovery  i64 // packets sent before this were sent before the last congestion event
}

// Quic is a worker's QUIC state: its sockets, connections and buffers.
@[heap]
struct Quic {
mut:
	w       &Worker
	share   &ConnCount = unsafe { nil } // the sockets and loads every worker sees
	index   int  // this worker's: the first byte of our connection IDs when steer is set
	steer   bool // the kernel hands a datagram to the worker its connection ID names
	load_ns i64  // when this worker's count in share was last set to its own
	fds     []int
	srvs    []&TlsServer
	conns   map[u64]&QuicConn // by ckey
	salt    u64
	half    int // connections whose handshake is not done
	ended   int // how many of all are dead, for the next tick to let go of
	all     []&QuicConn
	touched []&QuicConn
	rb      &C.viltrum_udp_batch = unsafe { nil }
	sb      &C.viltrum_udp_batch = unsafe { nil }
	rbufs   []u8
	sbuf    []u8 // datagrams waiting for sendmmsg, quic_dgram apart
	nsend   int
	send_fd int = -1
	gso     int // the kernel takes UDP_SEGMENT
	next_ns i64 = max_i64
	pool    []&QStream
	bufs    [4][]&u8 // stream send buffers by size class (1, 16, 64 and 256 KiB): their
	// memory alone, since pushing a []u8 into a [][]u8 would copy it
	empty  []u8
	flight []u8
	tp     []u8
	acks   [quic_ack_ranges]QRange
	now    i64
	memo   [h3_memo_slots]H3Memo // HTTP/3 response heads (h3_linux.c.v)
	blk    []u8
	// content-type values seen in response heads, each a dynamic table entry per
	// connection; the date in heads, numbered as it changes
	cts       [h3_ct_max]string
	ncts      int
	date_seq  u32
	last_date [29]u8
	// a datagram being built: its packets are sealed together at its end
	pk_at  [3]int
	pk_hdr [3]int
	pk_pnl [3]int
	pk_len [3]int
	pk_sp  [3]int
	pk_pn  [3]u64
	npk    int
}

fn new_quic(w &Worker, share &ConnCount, index int) &Quic {
	mut q := &Quic{
		w:      w
		share:  share
		index:  index
		rb:     C.viltrum_udp_batch_new()
		sb:     C.viltrum_udp_batch_new()
		rbufs:  []u8{len: quic_batch * quic_rx_size}
		sbuf:   []u8{len: quic_batch * quic_dgram}
		flight: []u8{len: 16384}
		tp:     []u8{len: 256}
		blk:    []u8{cap: 1024}
	}
	return q
}

// --- varints (RFC 9000 16) ---

@[inline]
fn qv_len(v u64) int {
	return if v < 64 {
		1
	} else if v < 16384 {
		2
	} else if v < 1073741824 {
		4
	} else {
		8
	}
}

// qv_put writes v at p in its shortest form; the bytes written.
@[direct_array_access; inline]
fn qv_put(p &u8, v u64) int {
	unsafe {
		if v < 64 {
			p[0] = u8(v)
			return 1
		}
		if v < 16384 {
			p[0] = u8(0x40 | (v >> 8))
			p[1] = u8(v)
			return 2
		}
		if v < 1073741824 {
			p[0] = u8(0x80 | (v >> 24))
			p[1] = u8(v >> 16)
			p[2] = u8(v >> 8)
			p[3] = u8(v)
			return 4
		}
		p[0] = u8(0xc0 | (v >> 56))
		for k in 1 .. 8 {
			p[k] = u8(v >> (8 * (7 - k)))
		}
	}
	return 8
}

// qv_get reads a varint at p[i], p holding n bytes: the value and the index after it,
// or -1 as the index when it does not fit.
@[direct_array_access; inline]
fn qv_get(p &u8, n int, i int) (u64, int) {
	if u64(i) >= u64(n) { // i is -1 after a varint that did not fit
		return 0, -1
	}
	b := unsafe { p[i] }
	l := 1 << (b >> 6)
	if i + l > n {
		return 0, -1
	}
	mut v := u64(b & 0x3f)
	for k in 1 .. l {
		v = (v << 8) | u64(unsafe { p[i + k] })
	}
	return v, i + l
}

@[inline]
fn qkey(p &u8) u64 {
	mut k := u64(0)
	unsafe { vmemcpy(&k, p, 8) }
	return k
}

// ckey is the table's key for a connection ID. It mixes in q.salt, so the slot a
// client's chosen ID lands in is not the client's to predict.
@[inline]
fn (q &Quic) ckey(p &u8) u64 {
	return qkey(p) ^ q.salt
}

// --- ranges ---

// range_add adds [lo, hi) to a sorted list of half-open ranges, merging.
fn range_add(mut a []QRange, lo u64, hi u64) {
	if lo >= hi {
		return
	}
	mut i := 0
	for i < a.len && a[i].hi < lo {
		i++
	}
	if i == a.len || a[i].lo > hi {
		a.insert(i, QRange{lo, hi}) // cold: amortized, a list of a few ranges
		return
	}
	if lo < a[i].lo {
		a[i].lo = lo
	}
	if hi > a[i].hi {
		a[i].hi = hi
	}
	for i + 1 < a.len && a[i + 1].lo <= a[i].hi {
		if a[i + 1].hi > a[i].hi {
			a[i].hi = a[i + 1].hi
		}
		del_at(mut a, i + 1)
	}
}

// del_at removes a[i] without reallocating (V's delete copies the array).
fn del_at[T](mut a []T, i int) {
	unsafe {
		size := int(sizeof(T))
		rest := a.len - i - 1
		if rest > 0 {
			vmemmove(&u8(a.data) + i * size, &u8(a.data) + (i + 1) * size, rest * size)
		}
		a.len--
	}
}

// drop_front removes a's first k elements without reallocating.
fn drop_front[T](mut a []T, k int) {
	if k <= 0 {
		return
	}
	unsafe {
		if k < a.len {
			vmemmove(a.data, &u8(a.data) + k * int(sizeof(T)), (a.len - k) * int(sizeof(T)))
		}
		a.len -= k
	}
}

// --- stream send buffers ---

const quic_buf_classes = [1024, 16384, 65536, 262144]!
const quic_pool_max = 4096
// what each pool keeps, about 3 MiB a worker in all; past it a buffer goes to the GC
const quic_bufs_per_class = [512, 128, 32, 8]!

// take_buf gives st a send buffer of at least n bytes, keeping what it holds. Buffers
// come in four sizes and go back to a pool by size, so a file answer's 64 KiB is lent
// for as long as it sends, not kept by the stream after.
fn (mut q Quic) take_buf(mut st QStream, n int) {
	if st.tx.cap >= n {
		return
	}
	mut k := 0
	for k < 3 && quic_buf_classes[k] < n {
		k++
	}
	size := if n > quic_buf_classes[k] { n } else { quic_buf_classes[k] }
	mut b := if q.bufs[k].len > 0 && quic_buf_classes[k] >= n {
		unsafe { q.bufs[k].pop().vbytes(quic_buf_classes[k]) }
	} else {
		[]u8{cap: size} // cold: until the pool holds as many as are in flight
	}
	unsafe {
		vmemcpy(b.data, st.tx.data, st.tx.len)
		b.len = st.tx.len
	}
	q.give_buf(mut st.tx)
	unsafe {
		st.tx = b
	}
}

// put_buf takes a finished stream's buffer back. A small one stays with the stream,
// itself pooled: most answers fit it. So does a small request's.
fn (mut q Quic) put_buf(mut st QStream) {
	if st.rx.cap > quic_buf_classes[1] {
		st.rx = []u8{} // cold: a large body
	}
	if st.ooo.cap > 0 {
		st.ooo = []QPiece{} // cold: data out of order
	}
	unsafe {
		st.tx.len = 0
	}
	if st.tx.cap > quic_buf_classes[0] {
		q.give_buf(mut st.tx)
		unsafe {
			st.tx = q.empty
		}
	}
}

// give_buf puts b into the pool of its size, when that pool has room.
fn (mut q Quic) give_buf(mut b []u8) {
	for k in 0 .. 4 {
		if b.cap == quic_buf_classes[k] {
			if q.bufs[k].len < quic_bufs_per_class[k] {
				q.bufs[k] << &u8(b.data)
			}
			return
		}
	}
}

// --- sockets ---

// open_quic binds one UDP socket for this worker on each listener that serves HTTP/3.
// cold: startup.
fn (mut q Quic) open(listeners []Listener, srvs []&TlsServer) bool {
	// the sockets were bound for every worker in worker order (ConnCount.open_udp)
	row := if q.index < q.share.quic_fds.len { q.share.quic_fds[q.index] } else { []int{} }
	mut k := 0
	for i, ln in listeners {
		if !ln.http3 || ln.tls == none {
			continue
		}
		if k >= row.len || isnil(srvs[i]) {
			return false
		}
		q.fds << row[k]
		q.srvs << srvs[i]
		if C.viltrum_quic_random(&srvs[i].drbg, unsafe { &u8(&q.salt) }, 8) != 0 {
			return false
		}
		q.gso = C.viltrum_udp_gso(row[k])
		k++
	}
	q.steer = q.share.quic_steer
	if q.fds.len > 0 {
		q.w.h2_buffers()
	}
	return true
}

// fd_index is fd's index in q.fds, -1 for another socket. Like due, the worker calls it
// directly.
@[inline]
fn (q &Quic) fd_index(fd int) int {
	for i, f in q.fds {
		if f == fd {
			return i
		}
	}
	return -1
}

// read takes every datagram waiting on socket fi.
fn (mut q Quic) read(fi int) {
	fd := q.fds[fi]
	q.now = i64(time.sys_mono_now())
	for _ in 0 .. 64 {
		n := C.viltrum_udp_recv(fd, q.rb, q.rbufs.data, quic_rx_size)
		if n <= 0 {
			break
		}
		for i in 0 .. n {
			l := int(C.viltrum_udp_len(q.rb, i))
			p := unsafe { &u8(q.rbufs.data) + i * quic_rx_size }
			if l > 0 && l <= quic_rx_size {
				q.datagram(fi, p, l, C.viltrum_udp_addr(q.rb, i), C.viltrum_udp_addrlen(q.rb, i))
			}
		}
		if n < quic_batch {
			break
		}
	}
	q.flush()
}

// datagram handles one datagram: the packets coalesced in it, in order.
fn (mut q Quic) datagram(fi int, p &u8, n int, addr voidptr, alen u32) {
	mut off := 0
	mut counted := false
	for off < n {
		b0 := unsafe { p[off] }
		if b0 & 0x80 == 0 {
			// a short header: the 1-RTT packet runs to the datagram's end
			if n - off < 1 + quic_cid_len {
				return
			}
			mut c := q.conns[q.ckey(unsafe { p + off + 1 })] or { return }
			if !counted {
				c.rx_bytes += n
				counted = true
			}
			q.packet(mut c, qs_app, unsafe { p + off }, n - off, 1 + quic_cid_len)
			return
		}
		if n - off < 7 {
			return
		}
		v := unsafe { p + off + 1 }
		version := unsafe { u32(v[0]) << 24 | u32(v[1]) << 16 | u32(v[2]) << 8 | u32(v[3]) }
		dl := int(unsafe { p[off + 5] })
		if dl > 20 || off + 6 + dl >= n {
			return
		}
		sl := int(unsafe { p[off + 6 + dl] })
		if sl > 20 || off + 7 + dl + sl > n {
			return
		}
		if version != 1 {
			if version != 0 && off == 0 && n >= quic_min_dgram {
				q.version_negotiation(fi, p, dl, sl, addr, alen)
			}
			return
		}
		typ := (b0 >> 4) & 3
		mut i := off + 7 + dl + sl
		if typ == 3 {
			return
		}
		mut tok := 0 // an Initial's token: where and how long
		mut tok_len := 0
		if typ == 0 {
			tl, j := qv_get(p, n, i)
			if j < 0 || u64(n - j) < tl {
				return
			}
			tok = j
			tok_len = int(tl)
			i = j + int(tl)
		}
		length, j := qv_get(p, n, i)
		if j < 0 || u64(n - j) < length {
			return
		}
		end := j + int(length)
		if typ == 1 || dl < quic_cid_len {
			off = end // 0-RTT is not accepted; a DCID shorter than any we issue is not ours
			continue
		}
		dcid := unsafe { p + off + 6 }
		mut found := q.conns[q.ckey(dcid)] or { unsafe { &QuicConn(nil) } }
		if isnil(found) {
			if typ != 0 || off != 0 || n < quic_min_dgram {
				return
			}
			scid := unsafe { p + off + 7 + dl }
			if tok_len == 0 && q.steer {
				t := q.target()
				if t != q.index {
					q.retry(fi, dcid, dl, scid, sl, addr, alen, t)
					return
				}
			}
			found = q.accept(fi, dcid, dl, scid, sl, addr, alen, unsafe { p + tok }, tok_len) or {
				return
			}
		}
		mut c := found
		if !counted {
			c.rx_bytes += n
			counted = true
		}
		space := if typ == 0 { qs_initial } else { qs_handshake }
		q.packet(mut c, space, unsafe { p + off }, end - off, j - off)
		off = end
	}
}

// version_negotiation answers a packet of another QUIC version with the one we speak.
fn (mut q Quic) version_negotiation(fi int, p &u8, dl int, sl int, addr voidptr, alen u32) {
	mut b := q.slot()
	if b < 0 {
		return
	}
	mut o := unsafe { &u8(q.sbuf.data) + b * quic_dgram }
	unsafe {
		o[0] = 0x80 | 0x40
		o[1] = 0
		o[2] = 0
		o[3] = 0
		o[4] = 0
		o[5] = u8(sl) // their source is our destination, and the other way
		vmemcpy(o + 6, p + 7 + dl, sl)
		o[6 + sl] = u8(dl)
		vmemcpy(o + 7 + sl, p + 6, dl)
		x := 7 + sl + dl
		o[x] = 0
		o[x + 1] = 0
		o[x + 2] = 0
		o[x + 3] = 1
		q.queue(q.fds[fi], b, x + 4, addr, alen)
	}
}

// accept starts a connection for a client's first Initial packet.
fn (mut q Quic) accept(fi int, dcid &u8, dl int, scid &u8, sl int, addr voidptr, alen u32, tok &u8, tok_len int) ?&QuicConn {
	srv := q.srvs[fi]
	if isnil(srv.pair) || !srv.pair.own {
		return none // hs13 cannot use this certificate: QUIC has no mbedtls to fall back on
	}
	// shortcut: past quic_half_max new clients wait for a slot; a Retry that proves the
	// address (RFC 9000 8.1.2) would let them in, when someone meets the limit
	if q.half >= quic_half_max {
		return none
	}
	// a token from our Retry (retry): the client's first DCID, which the transport
	// parameters must name, while this DCID is the Retry's
	retried := tok_len >= 2 && unsafe { tok[0] } == `V` && int(unsafe { tok[1] }) <= 20
		&& tok_len == 2 + int(unsafe { tok[1] }) && dl == quic_cid_len
	mut c := &QuicConn{ // cold: one per connection
		fd:          q.fds[fi]
		srv:         srv
		idle_ns:     quic_idle_ns
		last_rx:     q.now
		born:        q.now
		bidi_max:    quic_max_bidi
		rx_max_data: quic_conn_window
	}
	if C.viltrum_quic_random(&srv.drbg, &c.cid[0], quic_cid_len) != 0 {
		return none
	}
	if q.steer {
		c.cid[0] = u8(q.index)
	}
	c.key = q.ckey(&c.cid[0])
	if c.key in q.conns {
		return none
	}
	unsafe {
		if retried {
			vmemcpy(&c.odcid[0], tok + 2, int(tok[1]))
			vmemcpy(&c.rscid[0], dcid, quic_cid_len)
		} else {
			vmemcpy(&c.odcid[0], dcid, dl)
		}
		vmemcpy(&c.dcid[0], scid, sl)
		vmemcpy(&c.addr[0], addr, int(alen))
	}
	c.retried = retried
	c.odcid_len = if retried { int(unsafe { tok[1] }) } else { dl }
	c.dcid_len = sl
	c.addr_len = alen
	c.ikey = q.ckey(dcid)
	mut secrets := [64]u8{}
	if C.viltrum_quic_initial(dcid, u64(dl), &secrets[0], &secrets[32]) != 0 {
		return none
	}
	ok := q.install(mut c, qs_initial, &secrets[0], &secrets[32])
	C.viltrum_hs13_wipe(&secrets[0], 64)
	if !ok {
		return none
	}
	if q.w.opts.max_conns > 0 {
		if !q.share.try_add(q.w.opts.max_conns) {
			c.sp[qs_initial].rx.free()
			c.sp[qs_initial].tx.free()
			return none
		}
		c.counted = true
	}
	c.hello.quic = 1
	q.half++
	q.conns[c.key] = c
	q.conns[c.ikey] = c
	q.all << c
	q.touch(mut c) // its timer runs even when none of its packets opens
	if !retried {
		q.load(1) // a retried one was counted here when the Retry went out (target)
	}
	return c
}

// load adds d to this worker's count of QUIC connections.
fn (mut q Quic) load(d int) {
	if q.index < q.share.quic_load.len {
		stdatomic.add_i64(&q.share.quic_load[q.index], d)
	}
}

// target is the worker a new connection should go to: this one unless another holds
// fewer connections, that one then counted for it already, so the Initials that come
// together spread out rather than all picking the same worker.
fn (mut q Quic) target() int {
	n := q.share.quic_load.len
	if q.index >= n {
		return q.index
	}
	for _ in 0 .. 4 {
		mine := stdatomic.load_i64(&q.share.quic_load[q.index])
		mut best := q.index
		mut low := mine
		for w in 0 .. n {
			v := stdatomic.load_i64(&q.share.quic_load[w])
			if v < low {
				low = v
				best = w
			}
		}
		if best == q.index {
			return best
		}
		slot := &q.share.quic_load[best]
		if C.atomic_compare_exchange_strong_u64(voidptr(slot), voidptr(&low), u64(low + 1)) {
			return best
		}
	}
	return q.index
}

// retry answers a client's first Initial with a Retry (RFC 9000 17.2.5) whose new
// connection ID starts with worker t's index, so the client's next Initial, sent to
// that ID, reaches t (viltrum_udp_steer). The token carries the first DCID to t for
// its transport parameters; it proves nothing about the address (the Retry is for
// placement, not validation).
fn (mut q Quic) retry(fi int, dcid &u8, dl int, scid &u8, sl int, addr voidptr, alen u32, t int) {
	b := q.slot()
	if b < 0 {
		return
	}
	mut o := unsafe { &u8(q.sbuf.data) + b * quic_dgram }
	mut cid := [quic_cid_len]u8{}
	if C.viltrum_quic_random(&q.srvs[fi].drbg, &cid[0], quic_cid_len) != 0 {
		return
	}
	cid[0] = u8(t)
	mut x := 0
	unsafe {
		o[0] = 0xf0 // long header, type Retry
		o[1] = 0
		o[2] = 0
		o[3] = 0
		o[4] = 1
		o[5] = u8(sl)
		vmemcpy(o + 6, scid, sl)
		x = 6 + sl
		o[x] = quic_cid_len
		vmemcpy(o + x + 1, &cid[0], quic_cid_len)
		x += 1 + quic_cid_len
		o[x] = `V`
		o[x + 1] = u8(dl)
		vmemcpy(o + x + 2, dcid, dl)
		x += 2 + dl
	}
	if C.viltrum_quic_retry_tag(dcid, u64(dl), o, u64(x), unsafe { o + x }) != 0 {
		return
	}
	q.queue(q.fds[fi], b, x + 16, addr, alen)
}

// --- receiving ---

// packet opens one packet of space s (len bytes at p, its packet number at pn_off)
// and handles its frames.
fn (mut q Quic) packet(mut c QuicConn, s int, p &u8, len int, pn_off int) {
	if c.dead || !c.sp[s].keys {
		return
	}
	mut sp := &c.sp[s]
	mut pn := u64(0)
	mut h := u64(0)
	mut n := u64(0)
	if C.viltrum_quic_open(sp.rx.aead, sp.rx.hp, &sp.rx.iv[0], sp.largest, p, u64(len),
		u64(pn_off), &pn, &h, &n) != 0 {
		// shortcut: no key update (RFC 9001 6); a packet under the client's next keys fails
		// here like a forged one, and the connection times out. h2load and curl never rekey.
		return
	}
	b0 := unsafe { p[0] }
	if (b0 & 0x80 != 0 && b0 & 0x0c != 0) || (b0 & 0x80 == 0 && b0 & 0x18 != 0) {
		q.close(mut c, qe_protocol_violation, false) // reserved bits set
		return
	}
	if q.seen(mut sp, pn) {
		return
	}
	c.last_rx = q.now
	if s == qs_handshake && !c.validated {
		c.validated = true // a Handshake packet proves the address (RFC 9000 8.1)
		q.drop_space(mut c, qs_initial)
	}
	eliciting := q.frames(mut c, s, unsafe { p + h }, int(n))
	if c.dead {
		return
	}
	if eliciting {
		c.sp[s].ack_due = true
	}
	q.touch(mut c)
}

// seen records packet number pn in sp's received ranges; true when it came before
// (a duplicate, dropped) or is too old to tell.
fn (mut q Quic) seen(mut sp QuicSpace, pn u64) bool {
	if sp.largest == max_u64 || pn > sp.largest {
		sp.largest = pn
		sp.rx_ns = q.now
	}
	mut i := 0
	for i < sp.rcvd.len && sp.rcvd[i].lo > pn + 1 {
		i++
	}
	if i < sp.rcvd.len && pn >= sp.rcvd[i].lo && pn <= sp.rcvd[i].hi {
		return true
	}
	if i < sp.rcvd.len && sp.rcvd[i].lo == pn + 1 {
		sp.rcvd[i].lo = pn
		if i + 1 < sp.rcvd.len && sp.rcvd[i + 1].hi + 1 == pn {
			sp.rcvd[i].lo = sp.rcvd[i + 1].lo
			del_at(mut sp.rcvd, i + 1)
		}
		return false
	}
	if i < sp.rcvd.len && sp.rcvd[i].hi + 1 == pn {
		sp.rcvd[i].hi = pn
		return false
	}
	if i > 0 && sp.rcvd[i - 1].hi + 1 == pn {
		sp.rcvd[i - 1].hi = pn
		return false
	}
	if i >= quic_ack_ranges {
		return true // older than every range we keep: treated as seen
	}
	sp.rcvd.insert(i, QRange{pn, pn}) // cold: a new range, after loss or reordering
	if sp.rcvd.len > quic_ack_ranges {
		unsafe {
			sp.rcvd.len = quic_ack_ranges
		}
	}
	return false
}

// frames handles a packet's frames; true when it was ack-eliciting.
fn (mut q Quic) frames(mut c QuicConn, s int, p &u8, n int) bool {
	mut i := 0
	mut eliciting := false
	for i < n && !c.dead {
		t, j := qv_get(p, n, i)
		if j < 0 {
			q.close(mut c, qe_frame_encoding, false)
			return false
		}
		i = j
		if t == 0x00 {
			for i < n && unsafe { p[i] } == 0 {
				i++
			}
			continue
		}
		// Initial and Handshake packets carry PADDING, PING, ACK, CRYPTO and
		// CONNECTION_CLOSE alone (RFC 9000 12.4)
		if s != qs_app && t != 0x01 && t != 0x02 && t != 0x03 && t != 0x06 && t != 0x1c {
			q.close(mut c, qe_protocol_violation, false)
			return false
		}
		if t != 0x02 && t != 0x03 && t != 0x1c && t != 0x1d {
			eliciting = true
		}
		i = match t {
			0x01 {
				i
			}
			0x02, 0x03 {
				q.on_ack(mut c, s, p, n, i, t == 0x03)
			}
			0x04 {
				q.on_reset(mut c, p, n, i)
			}
			0x05 {
				q.on_stop(mut c, p, n, i)
			}
			0x06 {
				q.on_crypto(mut c, s, p, n, i)
			}
			0x08, 0x09, 0x0a, 0x0b, 0x0c, 0x0d, 0x0e, 0x0f {
				q.on_stream(mut c, int(t), p, n, i)
			}
			0x10 {
				q.on_max_data(mut c, p, n, i)
			}
			0x11 {
				q.on_max_stream_data(mut c, p, n, i)
			}
			0x12, 0x13, 0x14, 0x16, 0x17, 0x19 {
				q.skip_v(p, n, i, 1)
			}
			0x15 {
				q.skip_v(p, n, i, 2)
			}
			0x18 {
				q.on_new_cid(p, n, i)
			}
			0x1a {
				q.on_challenge(mut c, p, n, i)
			}
			0x1b {
				if i + 8 <= n { i + 8 } else { -1 }
			}
			0x1c, 0x1d {
				q.on_close(mut c, p, n, i, t == 0x1c)
			}
			else {
				-1
			} // NEW_TOKEN and HANDSHAKE_DONE from a client, DATAGRAM, unknown
		}

		if i < 0 {
			if !c.dead {
				q.close(mut c, if t == 0x07 || t == 0x1e {
					qe_protocol_violation
				} else {
					qe_frame_encoding
				}, false)
			}
			return false
		}
	}
	return eliciting
}

fn (q &Quic) skip_v(p &u8, n int, i int, k int) int {
	mut j := i
	for _ in 0 .. k {
		_, x := qv_get(p, n, j)
		if x < 0 {
			return -1
		}
		j = x
	}
	return j
}

fn (q &Quic) on_new_cid(p &u8, n int, i int) int {
	j := q.skip_v(p, n, i, 2)
	if j < 0 || j >= n {
		return -1
	}
	l := int(unsafe { p[j] })
	if l < 1 || l > 20 || j + 1 + l + 16 > n {
		return -1
	}
	return j + 1 + l + 16 // shortcut: the client's spare IDs are not kept; we never migrate
}

fn (mut q Quic) on_challenge(mut c QuicConn, p &u8, n int, i int) int {
	if i + 8 > n {
		return -1
	}
	unsafe { vmemcpy(&c.path_resp[0], p + i, 8) }
	c.path_due = true
	return i + 8
}

fn (mut q Quic) on_close(mut c QuicConn, p &u8, n int, i int, transport bool) int {
	mut j := q.skip_v(p, n, i, if transport { 2 } else { 1 })
	if j < 0 {
		return -1
	}
	l, k := qv_get(p, n, j)
	if k < 0 || u64(n - k) < l {
		return -1
	}
	// shortcut: no draining period (RFC 9000 10.2.2); the state goes at once
	q.kill(mut c)
	return k + int(l)
}

fn (mut q Quic) on_max_data(mut c QuicConn, p &u8, n int, i int) int {
	v, j := qv_get(p, n, i)
	if j >= 0 && v > c.tx_max_data {
		c.tx_max_data = v
	}
	return j
}

fn (mut q Quic) on_max_stream_data(mut c QuicConn, p &u8, n int, i int) int {
	id, j := qv_get(p, n, i)
	v, k := qv_get(p, n, j)
	if j < 0 || k < 0 {
		return -1
	}
	mut st := c.stream(id)
	if !isnil(st) && v > st.tx_max {
		st.tx_max = v
		q.enqueue(mut c, mut st)
	}
	return k
}

fn (mut q Quic) on_reset(mut c QuicConn, p &u8, n int, i int) int {
	id, j := qv_get(p, n, i)
	k := q.skip_v(p, n, j, 2)
	if j < 0 || k < 0 {
		return -1
	}
	mut st := c.stream(id)
	if !isnil(st) && !st.served {
		// the request is abandoned before it was served: nothing to answer
		q.come(mut c, mut st)
		st.rx_fin = true
		st.tx_fin = true
		st.fin_ack = true
		st.fin_out = true
		q.stream_done(mut c, mut st)
	}
	return k
}

fn (mut q Quic) on_stop(mut c QuicConn, p &u8, n int, i int) int {
	id, j := qv_get(p, n, i)
	k := q.skip_v(p, n, j, 1)
	if j < 0 || k < 0 {
		return -1
	}
	mut st := c.stream(id)
	if !isnil(st) && !st.reset && id & 1 == 0 { // our control and encoder streams stay
		q.abandon(mut c, mut st) // the client wants no more of the response
	}
	return k
}

// abandon gives up sending on a stream: a RESET_STREAM goes instead of what is left.
fn (mut q Quic) abandon(mut c QuicConn, mut st QStream) {
	c.unsent -= i64(st.final_size() - st.tx_next)
	st.reset = true
	st.close_file()
	unsafe {
		st.retx.len = 0
	}
	q.enqueue(mut c, mut st)
}

// on_crypto takes a CRYPTO frame; the handshake moves when its messages are whole.
fn (mut q Quic) on_crypto(mut c QuicConn, s int, p &u8, n int, i int) int {
	off, j := qv_get(p, n, i)
	l, k := qv_get(p, n, j)
	if j < 0 || k < 0 || u64(n - k) < l {
		return -1
	}
	mut sp := &c.sp[s]
	// counted from the first byte not read yet: once the handshake is done nothing is
	if off + l > sp.crx_off - u64(sp.crx.len) + u64(quic_crypto_max) {
		q.close(mut c, qe_crypto_buffer, false)
		return -1
	}
	sp.crx_off = reasm(mut sp.crx, sp.crx_off, mut sp.cooo, off, unsafe { p + k }, int(l))
	if sp.cooo.len > quic_early_max {
		q.close(mut c, qe_crypto_buffer, false)
		return -1
	}
	if s == qs_initial {
		q.client_hello(mut c)
	} else if s == qs_handshake {
		q.client_finished(mut c)
	}
	return k + int(l)
}

// reasm adds bytes at stream offset off to an in-order buffer whose end is at
// offset at, holding what comes early until the gap before it fills; the new end.
fn reasm(mut buf []u8, at u64, mut ooo []QPiece, off u64, p &u8, n int) u64 {
	mut next := at
	end := off + u64(n)
	if end <= next {
		return next // all of it came before
	}
	if off > next {
		early(mut ooo, off, p, n)
		return next
	}
	skip := int(next - off)
	unsafe { buf.push_many(p + skip, n - skip) }
	next = end
	mut k := 0
	for k < ooo.len && ooo[k].off <= next {
		pc := unsafe { &ooo[k] } // a pointer: a QPiece copy in scope would pin every call (gcpin_check)
		if pc.end() > next {
			d := int(next - pc.off)
			unsafe { buf.push_many(&u8(pc.data.data) + d, pc.data.len - d) }
			next = pc.end()
		}
		k++
	}
	drop_front(mut ooo, k)
	return next
}

// early keeps the n bytes at offset off for later, those not held yet: the pieces stay in
// order and never overlap, so what a client sends twice takes nothing. The caller closes
// the connection past quic_early_max of them.
fn early(mut ooo []QPiece, off u64, p &u8, n int) {
	end := off + u64(n)
	mut a := off
	mut i := ooo.len
	for i > 0 && ooo[i - 1].end() > a {
		i--
	}
	// all before i end at or before a, all from i on after it
	for a < end {
		if i < ooo.len && ooo[i].off <= a {
			a = ooo[i].end() // held already
			i++
			continue
		}
		b := if i < ooo.len && ooo[i].off < end { ooo[i].off } else { end }
		src := unsafe { p + int(a - off) }
		if i > 0 && ooo[i - 1].end() == a {
			unsafe { ooo[i - 1].data.push_many(src, int(b - a)) }
		} else {
			ooo.insert(i, QPiece{a, unsafe { src.vbytes(int(b - a)) }.clone()}) // cold: data out of order
			i++
		}
		a = b
	}
}

// client_hello answers the ClientHello once it is whole: hs13 builds the server
// flight, which goes out as CRYPTO frames in Initial and Handshake packets.
fn (mut q Quic) client_hello(mut c QuicConn) {
	mut sp := &c.sp[qs_initial]
	if c.sp[qs_handshake].keys || sp.crx.len < 4 {
		return
	}
	mlen := 4 + int(u32(sp.crx[1]) << 16 | u32(sp.crx[2]) << 8 | u32(sp.crx[3]))
	if sp.crx[0] != 1 {
		q.close(mut c, qe_protocol_violation, false)
		return
	}
	if sp.crx.len < mlen {
		return
	}
	r := C.viltrum_hs13_parse(sp.crx.data, u64(mlen), &c.hello)
	if r <= 0 {
		// no h3, no transport parameters, or an offer hs13 cannot meet: QUIC has no
		// mbedtls to hand it to (handshake_failure, 40)
		q.close(mut c, qe_crypto + 40, false)
		return
	}
	if !q.client_params(mut c) {
		q.close(mut c, qe_transport_parameter, false)
		return
	}
	tpn := q.our_params(c)
	pair := c.srv.pair
	mut sh := [128]u8{}
	mut sh_len := u64(0)
	mut out_len := u64(0)
	need := pair.cert_msg.len + 2048
	if q.flight.len < need {
		q.flight = []u8{len: need} // cold: grows to the largest certificate chain
	}
	if C.viltrum_quic_flight(sp.crx.data, u64(mlen), &c.hello, pair.cert_msg.data,
		u64(pair.cert_msg.len), &pair.rsa, &c.srv.drbg, q.tp.data, u64(tpn), &sh[0], &sh_len,
		q.flight.data, u64(q.flight.len), &out_len, &c.keys) != 0 {
		q.close(mut c, qe_crypto + 80, false)
		return
	}
	unsafe {
		sp.ctx.push_many(&sh[0], int(sh_len))
		c.sp[qs_handshake].ctx.push_many(q.flight.data, int(out_len))
	}
	ok := q.install(mut c, qs_handshake, &c.keys.c_hs[0], &c.keys.s_hs[0])
		&& q.install(mut c, qs_app, &c.keys.c_ap[0], &c.keys.s_ap[0])
	C.viltrum_hs13_wipe(&c.keys.c_hs[0], 64)
	C.viltrum_hs13_wipe(&c.keys.c_ap[0], 64)
	if !ok {
		q.close(mut c, qe_internal, false)
		return
	}
	unsafe {
		sp.crx.len = 0
	}
	// our HTTP/3 control stream goes with the flight (0.5-RTT data, RFC 9114 6.2.1)
	q.h3_open(mut c)
}

fn (mut q Quic) install(mut c QuicConn, s int, cs &u8, ss &u8) bool {
	if !c.sp[s].rx.set(cs) {
		return false
	}
	if !c.sp[s].tx.set(ss) {
		c.sp[s].rx.free()
		return false
	}
	c.sp[s].keys = true
	return true
}

// client_finished checks the client's Finished: the handshake is done and confirmed.
fn (mut q Quic) client_finished(mut c QuicConn) {
	mut sp := &c.sp[qs_handshake]
	if c.hs_done || sp.crx.len < 36 {
		return
	}
	if C.viltrum_hs13_finished_ok(sp.crx.data, 36, &c.keys) == 0 {
		q.close(mut c, qe_crypto + 51, false) // decrypt_error
		return
	}
	C.viltrum_hs13_wipe(&c.keys, sizeof(C.viltrum_hs13_keys))
	c.hs_done = true
	q.half--
	c.done_due = true
	c.drop_hs = true // after the ACK of the Finished goes (flush)
	unsafe {
		sp.crx.len = 0
	}
}

// client_params reads the client's transport parameters (RFC 9000 18.2).
fn (mut q Quic) client_params(mut c QuicConn) bool {
	p := c.hello.tp
	n := int(c.hello.tp_len)
	mut i := 0
	for i < n {
		id, j := qv_get(p, n, i)
		l, k := qv_get(p, n, j)
		if j < 0 || k < 0 || u64(n - k) < l {
			return false
		}
		v, e := qv_get(p, k + int(l), k)
		match id {
			0x00, 0x02, 0x0d, 0x10 {
				return false // the server's alone
			}
			0x01 {
				ms := i64(v) * 1_000_000
				if e > 0 && ms > 0 && ms < c.idle_ns {
					c.idle_ns = ms
				}
			}
			0x03 {
				if e < 0 || v < 1200 {
					return false
				}
			}
			0x04 {
				c.tx_max_data = v
			}
			0x05 {
				c.peer_bidi_local = v
			}
			0x07 {
				c.peer_uni = v
			}
			0x09 {
				c.peer_max_uni = v
			}
			0x0a {
				if e < 0 || v > 20 {
					return false
				}
				c.peer_ack_exp = v
			}
			0x0b {
				if e < 0 || v >= 16384 {
					return false
				}
				c.peer_ack_max = i64(v) * 1_000_000
			}
			0x0f {
				c.peer_scid_ok = int(l) == c.dcid_len
					&& unsafe { vmemcmp(p + k, &c.dcid[0], int(l)) } == 0
			}
			else {}
		}

		i = k + int(l)
	}
	return c.peer_scid_ok
}

// our_params writes our transport parameters to q.tp; their length.
fn (mut q Quic) our_params(c &QuicConn) int {
	mut p := unsafe { &u8(q.tp.data) }
	mut n := 0
	n += q.tp_bytes(p, n, 0x00, &c.odcid[0], c.odcid_len)
	n += q.tp_int(p, n, 0x01, u64(quic_idle_ns / 1_000_000))
	n += q.tp_int(p, n, 0x04, quic_conn_window)
	n += q.tp_int(p, n, 0x06, quic_stream_window)
	n += q.tp_int(p, n, 0x07, quic_uni_window)
	n += q.tp_int(p, n, 0x08, quic_max_bidi)
	n += q.tp_int(p, n, 0x09, quic_max_uni)
	n += q.tp_bytes(p, n, 0x0c, unsafe { nil }, 0)
	n += q.tp_bytes(p, n, 0x0f, &c.cid[0], quic_cid_len)
	if c.retried {
		n += q.tp_bytes(p, n, 0x10, &c.rscid[0], quic_cid_len) // retry_source_connection_id
	}
	return n
}

fn (q &Quic) tp_int(p &u8, at int, id u64, v u64) int {
	mut n := qv_put(unsafe { p + at }, id)
	n += qv_put(unsafe { p + at + n }, u64(qv_len(v)))
	n += qv_put(unsafe { p + at + n }, v)
	return n
}

fn (q &Quic) tp_bytes(p &u8, at int, id u64, b &u8, l int) int {
	mut n := qv_put(unsafe { p + at }, id)
	n += qv_put(unsafe { p + at + n }, u64(l))
	if l > 0 {
		unsafe { vmemcpy(p + at + n, b, l) }
	}
	return n + l
}

// --- streams ---

// stream finds an open stream by id; nil when none.
fn (c &QuicConn) stream(id u64) &QStream {
	st := match id & 3 {
		0 {
			c.bidi[(id >> 2) & 127]
		}
		2 {
			if id >> 2 < quic_max_uni { c.uni[id >> 2] } else { unsafe { &QStream(nil) } }
		}
		3 {
			if id == 3 {
				c.ctl
			} else if id == 7 {
				c.qenc
			} else {
				unsafe { &QStream(nil) }
			}
		}
		else {
			unsafe { &QStream(nil) }
		}
	}

	if isnil(st) || st.id != id || st.gone {
		return unsafe { nil }
	}
	return st
}

// open_stream takes a stream from the pool for the client's stream id (its index
// checked against the limits): the finished one in its slot goes back to the pool.
fn (mut q Quic) open_stream(mut c QuicConn, id u64) &QStream {
	mut st := if q.pool.len > 0 { q.pool.pop() } else { &QStream{} } // cold: the pool grows to the most streams open at once
	st.reuse(id)
	if id & 3 == 0 {
		k := int((id >> 2) & 127)
		if !isnil(c.bidi[k]) {
			q.pool_put(c.bidi[k])
		}
		c.bidi[k] = st
	} else {
		k := int(id >> 2)
		if !isnil(c.uni[k]) {
			q.pool_put(c.uni[k])
		}
		c.uni[k] = st
	}
	return st
}

fn (mut st QStream) reuse(id u64) {
	st.id = id
	unsafe {
		st.rx.len = 0
		st.tx.len = 0
		st.acked.len = 0
		st.retx.len = 0
		st.ooo.len = 0
	}
	st.rx_fin = false
	st.rx_off = 0
	st.rx_size = 0
	st.rx_max = quic_stream_window
	st.served = false
	st.slow = false
	st.tx_base = 0
	st.tx_off = 0
	st.tx_next = 0
	st.tx_max = 0
	st.tx_fin = false
	st.fin_out = false
	st.fin_ack = false
	st.queued = false
	st.file_fd = -1
	st.file_left = 0
	st.reset = false
	st.gone = false
}

fn (mut st QStream) close_file() {
	if st.file_fd >= 0 {
		http1.close_file(st.file_fd)
		st.file_fd = -1
		st.file_left = 0
	}
}

// on_stream takes a STREAM frame.
fn (mut q Quic) on_stream(mut c QuicConn, t int, p &u8, n int, i int) int {
	id, j := qv_get(p, n, i)
	if j < 0 {
		return -1
	}
	mut k := j
	mut off := u64(0)
	if t & 0x04 != 0 {
		off, k = qv_get(p, n, k)
		if k < 0 {
			return -1
		}
	}
	mut l := u64(n - k)
	if t & 0x02 != 0 {
		l, k = qv_get(p, n, k)
		if k < 0 || u64(n - k) < l {
			return -1
		}
	}
	fin := t & 0x01 != 0
	end := k + int(l)
	if id & 1 != 0 {
		q.close(mut c, qe_stream_state, false) // our streams: the client sends nothing on them
		return -1
	}
	mut st := c.stream(id)
	if isnil(st) {
		idx := id >> 2
		if id & 2 == 0 {
			if idx >= c.bidi_max {
				q.close(mut c, qe_stream_limit, false)
				return -1
			}
			if c.bidi_finished(idx) {
				return end // a stream already done: a retransmission
			}
		} else if idx >= quic_max_uni {
			q.close(mut c, qe_stream_limit, false)
			return -1
		}
		st = q.open_stream(mut c, id)
		if id & 2 != 0 {
			st.rx_max = quic_uni_window
			st.served = true // the client's control and QPACK streams: h3_uni reads them
		} else {
			st.tx_max = c.peer_bidi_local
		}
	}
	fend := off + l
	if fend > st.rx_max {
		q.close(mut c, qe_flow_control, false)
		return -1
	}
	if st.rx_fin && (fend > st.rx_size || (fin && fend != st.rx_size)) {
		q.close(mut c, qe_final_size, false)
		return -1
	}
	// connection flow control counts the highest offset of each stream
	have := st.ooo_end()
	if fin {
		if fend < have {
			q.close(mut c, qe_final_size, false)
			return -1
		}
		st.rx_fin = true
		st.rx_size = fend
	}
	if fend > have {
		c.rx_data += fend - have
		if c.rx_data > c.rx_max_data {
			q.close(mut c, qe_flow_control, false)
			return -1
		}
		if c.rx_max_data - c.rx_data < quic_conn_window / 2 {
			c.rx_max_data = c.rx_data + quic_conn_window
			c.max_data_due = true
		}
	}
	if id & 2 != 0 {
		// read as it comes (h3_uni keeps only an instruction or frame cut short), the
		// window moved on as it is
		st.rx_off = reasm(mut st.rx, st.rx_off, mut st.ooo, off, unsafe { p + k }, int(l))
		if st.ooo.len > quic_early_max {
			q.close(mut c, qe_internal, false)
			return -1
		}
		if !q.h3_uni(mut c, int(id >> 2), mut st) {
			return -1
		}
		used := st.rx_off - u64(st.rx.len)
		if st.rx_max - used < quic_uni_window / 2 {
			st.rx_max = used + quic_uni_window
			c.uni_due |= u8(1) << (id >> 2)
		}
		return end
	}
	_ = reasm(mut st.rx, u64(st.rx.len), mut st.ooo, off, unsafe { p + k }, int(l))
	if st.served {
		return end
	}
	if st.rx_fin && u64(st.rx.len) == st.rx_size {
		q.come(mut c, mut st)
		if st.reset {
			q.stream_done(mut c, mut st) // the client wants no answer (on_stop)
		} else if c.unsent >= quic_unsent_max || c.held.len > 0 {
			c.held << st
		} else {
			q.h3_request(mut c, mut st)
		}
		return end
	}
	if st.ooo.len > quic_early_max {
		q.close(mut c, qe_internal, false)
		return -1
	}
	if !st.slow {
		st.slow = true
		c.reading++
		if c.read_by == 0 {
			c.read_by = q.now + i64(q.w.opts.read_timeout)
		}
	}
	return end
}

// come marks a request as in, or given up; the read timeout starts over for those that
// are still coming.
fn (mut q Quic) come(mut c QuicConn, mut st QStream) {
	st.served = true
	if st.slow {
		st.slow = false
		c.reading--
		c.read_by = if c.reading > 0 { q.now + i64(q.w.opts.read_timeout) } else { i64(0) }
	}
}

// ooo_end is the highest offset received on the stream.
fn (st &QStream) ooo_end() u64 {
	return if st.ooo.len > 0 { st.ooo[st.ooo.len - 1].end() } else { st.rx_off + u64(st.rx.len) }
}

fn (c &QuicConn) bidi_finished(idx u64) bool {
	if idx < c.bidi_done {
		return true
	}
	d := idx - c.bidi_done
	return d < 256 && c.bidi_bits[d >> 6] & (u64(1) << (d & 63)) != 0
}

// stream_done frees a stream that is done both ways, and lets the client open more.
fn (mut q Quic) stream_done(mut c QuicConn, mut st QStream) {
	// a reset counts as the FIN once acked (frames_acked)
	if st.gone || !st.served || !st.rx_fin || !st.fin_ack || st.tx_base < st.tx_next {
		return
	}
	st.gone = true
	st.close_file()
	q.put_buf(mut st)
	if st.queued {
		// out of the send queue before its slot can hand it to another stream
		for i in 0 .. c.sendq.len {
			if c.sendq[i] == st {
				del_at(mut c.sendq, i)
				break
			}
		}
		st.queued = false
	}
	if st.id & 3 != 0 {
		return
	}
	for i in 0 .. c.held.len {
		if c.held[i] == st {
			del_at(mut c.held, i) // given up while it waited: its slot may go to another connection
			break
		}
	}
	d := (st.id >> 2) - c.bidi_done
	if d < 256 {
		c.bidi_bits[d >> 6] |= u64(1) << (d & 63)
	}
	for c.bidi_bits[0] & 1 != 0 {
		// shift the window by one finished stream
		for w in 0 .. 3 {
			c.bidi_bits[w] = (c.bidi_bits[w] >> 1) | (c.bidi_bits[w + 1] << 63)
		}
		c.bidi_bits[3] >>= 1
		c.bidi_done++
	}
	if c.bidi_done + quic_max_bidi >= c.bidi_max + quic_max_bidi / 4 {
		c.bidi_max = c.bidi_done + quic_max_bidi
		c.max_strm_due = true
		q.touch(mut c)
	}
	// back to the pool now, not when its slot is next used: the memory a connection
	// holds follows its open streams (bidi_finished drops a late retransmission)
	k := int((st.id >> 2) & 127)
	if c.bidi[k] == st {
		c.bidi[k] = unsafe { nil }
		q.pool_put(st)
	}
}

// pool_put keeps a finished stream for the next one, up to quic_pool_max a worker.
fn (mut q Quic) pool_put(st &QStream) {
	if q.pool.len < quic_pool_max {
		q.pool << st
	}
}

// enqueue puts a stream with something to send in the connection's send queue.
fn (mut q Quic) enqueue(mut c QuicConn, mut st QStream) {
	if !st.queued {
		st.queued = true
		c.sendq << st
	}
	q.touch(mut c)
}

// --- acknowledgements and loss (RFC 9002) ---

// on_ack takes an ACK frame for space s.
fn (mut q Quic) on_ack(mut c QuicConn, s int, p &u8, n int, i int, ecn bool) int {
	largest, j := qv_get(p, n, i)
	delay, j2 := qv_get(p, n, j)
	count, j3 := qv_get(p, n, j2)
	first, j4 := qv_get(p, n, j3)
	if j < 0 || j2 < 0 || j3 < 0 || j4 < 0 || first > largest {
		return -1
	}
	mut sp := &c.sp[s]
	if largest >= sp.next_pn {
		q.close(mut c, qe_protocol_violation, false)
		return -1
	}
	mut nr := 1
	q.acks[0] = QRange{largest - first, largest + 1}
	mut k := j4
	mut lo := largest - first
	for _ in 0 .. count {
		gap, a := qv_get(p, n, k)
		len, b := qv_get(p, n, a)
		if a < 0 || b < 0 || gap + 2 > lo || len > lo - gap - 2 {
			return -1
		}
		hi := lo - gap - 2
		lo = hi - len
		if nr < quic_ack_ranges {
			q.acks[nr] = QRange{lo, hi + 1}
			nr++
		}
		k = b
	}
	if ecn {
		k = q.skip_v(p, n, k, 3)
		if k < 0 {
			return -1
		}
	}
	if sp.acked == max_u64 || largest > sp.acked {
		sp.acked = largest
	}
	// sent is in packet number order, the ranges highest first
	mut r := nr - 1
	mut newly := false
	mut rtt_from := i64(-1)
	for x in 0 .. sp.sent.len {
		mut pk := &sp.sent[x]
		for r >= 0 && q.acks[r].hi <= pk.pn {
			r--
		}
		if r < 0 {
			break
		}
		if pk.done || pk.pn < q.acks[r].lo {
			continue
		}
		pk.done = true
		newly = true
		q.frames_acked(mut c, mut sp, pk)
		if pk.eliciting {
			c.in_flight -= pk.size
			sp.in_flight--
			if pk.time > c.recovery {
				c.cc_ack(pk.size)
			}
		}
		if pk.pn == largest && pk.eliciting {
			rtt_from = pk.time
		}
	}
	if rtt_from >= 0 {
		// capped before the shift: a made-up delay must not wrap around into the RTT
		mut ad := i64((if delay < quic_delay_max { delay } else { quic_delay_max }) << c.peer_ack_exp) * 1000
		if s != qs_app {
			ad = 0
		} else if c.hs_done && ad > c.peer_ack_max {
			ad = c.peer_ack_max
		}
		c.rtt_sample(q.now - rtt_from, ad)
	}
	if newly {
		c.out_ns = q.now
		c.pto_count = 0
		q.detect_lost(mut c, s)
		q.compact(mut sp)
	}
	return k
}

fn (mut c QuicConn) rtt_sample(latest i64, ack_delay i64) {
	l := if latest < 1 { i64(1) } else { latest }
	if !c.rtt_ok {
		c.rtt_ok = true
		c.min_rtt = l
		c.srtt = l
		c.rttvar = l / 2
		return
	}
	if l < c.min_rtt {
		c.min_rtt = l
	}
	mut adj := l
	if l >= c.min_rtt + ack_delay {
		adj = l - ack_delay
	}
	d := if c.srtt > adj { c.srtt - adj } else { adj - c.srtt }
	c.rttvar = (3 * c.rttvar + d) / 4
	c.srtt = (7 * c.srtt + adj) / 8
}

fn (mut c QuicConn) cc_ack(size int) {
	if c.cwnd >= quic_max_cwnd {
		return
	}
	if c.cwnd < c.ssthresh {
		c.cwnd += size
	} else {
		c.cwnd += quic_dgram * size / c.cwnd
	}
}

fn (mut c QuicConn) cc_loss(sent_time i64, now i64) {
	if sent_time <= c.recovery {
		return
	}
	c.recovery = now
	c.ssthresh = c.cwnd / 2
	if c.ssthresh < quic_min_cwnd {
		c.ssthresh = quic_min_cwnd
	}
	c.cwnd = c.ssthresh
}

// detect_lost declares lost what was sent long enough before, or enough packets before,
// the largest packet acked (RFC 9002 6.1), and arms the time threshold's timer.
fn (mut q Quic) detect_lost(mut c QuicConn, s int) {
	mut sp := &c.sp[s]
	sp.loss_ns = 0
	if sp.acked == max_u64 {
		return
	}
	rtt := if c.rtt_ok {
		if c.srtt > c.min_rtt { c.srtt } else { c.min_rtt }
	} else {
		quic_init_rtt_ns
	}
	mut delay := rtt * 9 / 8
	if delay < quic_granularity_ns {
		delay = quic_granularity_ns
	}
	mut lost_time := i64(-1)
	for x in 0 .. sp.sent.len {
		mut pk := &sp.sent[x]
		if pk.pn > sp.acked {
			break
		}
		if pk.done {
			continue
		}
		if pk.time <= q.now - delay || sp.acked >= pk.pn + 3 {
			pk.done = true
			q.frames_lost(mut c, mut sp, pk)
			if pk.eliciting {
				c.in_flight -= pk.size
				sp.in_flight--
				if pk.time > lost_time {
					lost_time = pk.time
				}
			}
		} else {
			t := pk.time + delay
			if sp.loss_ns == 0 || t < sp.loss_ns {
				sp.loss_ns = t
			}
		}
	}
	if lost_time >= 0 {
		c.cc_loss(lost_time, q.now)
	}
}

// compact removes acked and lost packets from the front of sp.sent, and their frames.
fn (mut q Quic) compact(mut sp QuicSpace) {
	mut k := 0
	for k < sp.sent.len && sp.sent[k].done {
		k++
	}
	if k == 0 {
		return
	}
	drop_front(mut sp.sent, k)
	upto := if sp.sent.len > 0 { sp.sent[0].f0 } else { sp.fbase + sp.frames.len }
	drop_front(mut sp.frames, upto - sp.fbase)
	sp.fbase = upto
}

fn (mut q Quic) frames_acked(mut c QuicConn, mut sp QuicSpace, pk &QSent) {
	for f in pk.f0 .. pk.f1 {
		fr := sp.frames[f - sp.fbase]
		if fr.kind == qf_stream {
			mut st := c.stream(fr.id)
			if !isnil(st) {
				st.ack(fr.off, u64(fr.n), fr.fin)
				q.stream_done(mut c, mut st)
			}
		} else if fr.kind == qf_reset {
			mut st := c.stream(fr.id)
			if !isnil(st) {
				st.fin_ack = true
				st.tx_base = st.tx_next
				q.stream_done(mut c, mut st)
			}
		}
	}
}

// frames_lost puts what a lost packet carried back to be sent again.
fn (mut q Quic) frames_lost(mut c QuicConn, mut sp QuicSpace, pk &QSent) {
	for f in pk.f0 .. pk.f1 {
		fr := sp.frames[f - sp.fbase]
		match fr.kind {
			qf_crypto {
				range_add(mut sp.ctx_retx, fr.off, fr.off + u64(fr.n))
			}
			qf_stream {
				mut st := c.stream(fr.id)
				if !isnil(st) && !st.reset {
					range_add(mut st.retx, fr.off, fr.off + u64(fr.n))
					if fr.fin {
						st.fin_out = false
					}
					q.enqueue(mut c, mut st)
				}
			}
			qf_reset {
				mut st := c.stream(fr.id)
				if !isnil(st) {
					q.enqueue(mut c, mut st)
				}
			}
			qf_done {
				c.done_due = true
			}
			qf_max_data {
				c.max_data_due = true
			}
			qf_max_streams {
				c.max_strm_due = true
			}
			qf_max_sd {
				if !isnil(c.stream(fr.id)) {
					c.uni_due |= u8(1) << (fr.id >> 2)
				}
			}
			else {}
		}
	}
	q.touch(mut c)
}

// ack marks [off, off+n) of the stream acked, and the FIN with it.
fn (mut st QStream) ack(off u64, n u64, fin bool) {
	if fin {
		st.fin_ack = true
	}
	// acked before, through a copy sent again: a range left below tx_base would sit at
	// the front and stop it from moving (the stream never done, MAX_STREAMS stuck)
	if off + n <= st.tx_base {
		return
	}
	range_add(mut st.acked, off, off + n)
	for st.acked.len > 0 && st.acked[0].lo <= st.tx_base {
		if st.acked[0].hi > st.tx_base {
			st.tx_base = st.acked[0].hi // the bytes stay until pull_file needs the room
		}
		drop_front(mut st.acked, 1)
	}
}

// --- timers ---

// pto is the probe timeout's base (RFC 9002 6.2.1).
fn (c &QuicConn) pto(s int) i64 {
	if !c.rtt_ok {
		return 2 * quic_init_rtt_ns
	}
	mut v := 4 * c.rttvar
	if v < quic_granularity_ns {
		v = quic_granularity_ns
	}
	mut t := c.srtt + v
	if s == qs_app {
		t += c.peer_ack_max
	}
	return t
}

// deadline is when the connection is given up: idle, its handshake or a request too long
// in coming (the read timeout), or its output not taken (the write timeout).
fn (q &Quic) deadline(c &QuicConn) i64 {
	mut t := c.last_rx + c.idle_ns
	by := if c.hs_done { c.read_by } else { c.born + i64(q.w.opts.read_timeout) }
	if by > 0 && by < t {
		t = by
	}
	if c.hs_done && (c.in_flight > 0 || c.unsent > 0) {
		w := c.out_ns + i64(q.w.opts.write_timeout)
		if w < t {
			t = w
		}
	}
	return t
}

// arm sets the connection's timer: the time threshold, else the PTO, else its deadline.
fn (mut q Quic) arm(mut c QuicConn) {
	mut t := q.deadline(c)
	for s in 0 .. 3 {
		sp := &c.sp[s]
		if sp.loss_ns > 0 && sp.loss_ns < t {
			t = sp.loss_ns
		}
	}
	if !c.validated && c.tx_bytes >= 3 * c.rx_bytes {
		// blocked by the amplification limit: only the client can move things
	} else {
		for s in 0 .. 3 {
			sp := &c.sp[s]
			if sp.in_flight > 0 && sp.loss_ns == 0 && (s != qs_app || c.hs_done) {
				pt := sp.last_tx + (c.pto(s) << c.pto_count)
				if pt < t {
					t = pt
				}
			}
		}
	}
	c.timer = t
	if t < q.next_ns {
		q.next_ns = t
	}
}

// due reads the clock and reports whether a timer is due, for tick. The worker calls it
// on every turn, directly: it touches only q's fields, so it links none of the QUIC code.
@[inline]
fn (mut q Quic) due() bool {
	q.now = i64(time.sys_mono_now())
	if q.steer && q.now - q.load_ns >= 1_000_000_000 {
		// shortcut: a Retry never answered, or a second one for an Initial in two
		// datagrams, counted a connection that never came; the real count replaces it
		// once a second, dropping Retries still in flight. Count those apart if a burst
		// straddling it ever piles up on one worker.
		q.load_ns = q.now
		stdatomic.store_i64(&q.share.quic_load[q.index], q.all.len)
	}
	return q.now >= q.next_ns
}

// tick runs the timers that are due, once due said some are.
fn (mut q Quic) tick() {
	q.next_ns = max_i64
	mut i := 0
	for i < q.all.len {
		mut c := q.all[i]
		if c.dead {
			q.forget(i)
			continue
		}
		if c.timer <= q.now {
			q.on_timer(mut c)
		}
		if c.dead {
			q.forget(i)
			continue
		}
		if c.timer < q.next_ns {
			q.next_ns = c.timer
		}
		i++
	}
	q.ended = 0
	q.flush()
}

fn (mut q Quic) on_timer(mut c QuicConn) {
	if q.now >= q.deadline(c) {
		q.kill(mut c) // closed without a word (RFC 9000 10.1)
		return
	}
	for s in 0 .. 3 {
		if c.sp[s].loss_ns > 0 && c.sp[s].loss_ns <= q.now {
			q.detect_lost(mut c, s)
			q.compact(mut c.sp[s])
			q.arm(mut c)
			q.touch(mut c)
			return
		}
	}
	// a PTO: the oldest data in flight goes again, as two probes past the window
	for s in 0 .. 3 {
		mut sp := &c.sp[s]
		if sp.in_flight == 0 || (s == qs_app && !c.hs_done) {
			continue
		}
		pt := sp.last_tx + (c.pto(s) << c.pto_count)
		if pt > q.now {
			continue
		}
		if c.pto_count < 16 {
			c.pto_count++
		}
		c.probes = 2
		mut queued := false
		for x in 0 .. sp.sent.len {
			if !sp.sent[x].done && sp.sent[x].eliciting {
				pk := sp.sent[x]
				q.frames_lost(mut c, mut sp, &pk)
				queued = true
				break
			}
		}
		if !queued {
			sp.ping = true
		}
		sp.ping = true // the probe is ack-eliciting even when its frames were acked meanwhile
		q.touch(mut c)
		break
	}
	q.arm(mut c)
}

fn (mut q Quic) forget(i int) {
	q.all[i] = q.all[q.all.len - 1]
	unsafe {
		q.all.len--
	}
}

// --- closing ---

// close ends the connection with an error code: a CONNECTION_CLOSE goes out at the
// highest level the client can open, and the state goes (no closing period).
fn (mut q Quic) close(mut c QuicConn, code u64, app bool) {
	if c.closing || c.dead {
		return
	}
	c.closing = true
	c.close_err = code
	c.close_app = app
	q.touch(mut c)
}

// kill forgets a connection at once.
fn (mut q Quic) kill(mut c QuicConn) {
	if c.dead {
		return
	}
	c.dead = true
	q.ended++
	if q.ended > 64 + q.all.len / 4 {
		q.next_ns = 0 // a tick now: until one runs, the dead keep their memory
	}
	q.load(-1)
	if !c.hs_done {
		q.half--
	}
	if c.counted {
		q.share.release()
	}
	q.conns.delete(c.key)
	if c.ikey != 0 {
		q.conns.delete(c.ikey)
	}
	for s in 0 .. 3 {
		q.drop_space(mut c, s)
	}
	for k in 0 .. c.bidi.len {
		q.give_back(c.bidi[k])
		c.bidi[k] = unsafe { nil }
	}
	for k in 0 .. c.uni.len {
		q.give_back(c.uni[k])
		c.uni[k] = unsafe { nil }
	}
	q.give_back(c.ctl)
	c.ctl = unsafe { nil }
	q.give_back(c.qenc)
	c.qenc = unsafe { nil }
	unsafe {
		c.sendq.len = 0
		c.held.len = 0
	}
}

fn (mut q Quic) give_back(s &QStream) {
	if !isnil(s) {
		mut st := unsafe { s }
		st.gone = true
		st.close_file()
		q.put_buf(mut st)
		q.pool_put(st)
	}
}

// drop_space discards a space's keys and what it had in flight (RFC 9001 4.9).
fn (mut q Quic) drop_space(mut c QuicConn, s int) {
	mut sp := &c.sp[s]
	if !sp.keys {
		return
	}
	sp.keys = false
	sp.rx.free()
	sp.tx.free()
	for x in 0 .. sp.sent.len {
		if !sp.sent[x].done && sp.sent[x].eliciting {
			c.in_flight -= sp.sent[x].size
		}
	}
	unsafe {
		sp.sent.len = 0
		sp.frames.len = 0
		sp.ctx_retx.len = 0
	}
	sp.fbase = 0
	sp.in_flight = 0
	sp.loss_ns = 0
	sp.ack_due = false
	sp.ping = false
	if s == qs_initial && c.ikey != 0 {
		q.conns.delete(c.ikey)
		c.ikey = 0
	}
	if s != qs_app {
		sp.ctx = []u8{} // cold: once per connection
		sp.crx = []u8{} // cold: once per connection
		sp.cooo = []QPiece{} // cold: once per connection
	}
	c.pto_count = 0
}

// --- sending ---

fn (mut q Quic) touch(mut c QuicConn) {
	if !c.touched && !c.dead {
		c.touched = true
		q.touched << c
	}
}

// flush sends what every touched connection has to send.
fn (mut q Quic) flush() {
	for i in 0 .. q.touched.len {
		mut c := q.touched[i]
		c.touched = false
		if c.dead {
			continue
		}
		for c.held.len > 0 && c.unsent < quic_unsent_max && !c.closing {
			mut st := c.held[0]
			del_at(mut c.held, 0)
			if !st.reset {
				q.h3_request(mut c, mut st)
			}
		}
		q.send(mut c)
		if c.closing {
			q.kill(mut c)
			continue
		}
		if c.drop_hs {
			c.drop_hs = false
			q.drop_space(mut c, qs_handshake)
		}
		q.arm(mut c)
	}
	unsafe {
		q.touched.len = 0
	}
	q.send_now()
}

// slot is the index of a free datagram buffer, sending what is queued when all are
// taken; -1 when none frees.
fn (mut q Quic) slot() int {
	if q.nsend == quic_batch {
		q.send_now()
	}
	return if q.nsend < quic_batch { q.nsend } else { -1 }
}

fn (mut q Quic) queue(fd int, b int, len int, addr voidptr, alen u32) {
	if q.send_fd != fd && q.nsend > 0 {
		q.send_now()
	}
	q.send_fd = fd
	C.viltrum_udp_set(q.sb, q.nsend, unsafe { &u8(q.sbuf.data) + b * quic_dgram }, u64(len), addr,
		alen)
	q.nsend++
}

fn (mut q Quic) send_now() {
	if q.nsend > 0 {
		C.viltrum_udp_send(q.send_fd, q.sb, q.nsend, q.gso)
		q.nsend = 0
	}
}

// send builds and queues the connection's datagrams until it has nothing to send or
// the congestion window, flow control or the amplification limit stops it.
fn (mut q Quic) send(mut c QuicConn) {
	for _ in 0 .. 256 {
		b := q.slot()
		if b < 0 {
			return
		}
		mut room := quic_dgram
		if !c.validated {
			left := 3 * c.rx_bytes - c.tx_bytes
			if left < i64(room) {
				room = int(left)
			}
			if room < quic_min_dgram {
				return
			}
		}
		n := q.datagram_out(mut c, b, room)
		if n == 0 {
			return
		}
		c.tx_bytes += n
		q.queue(c.fd, b, n, &c.addr[0], c.addr_len)
		if c.closing {
			return
		}
	}
}

// datagram_out builds one datagram in buffer b, at most room bytes: a packet per space
// with something to send, Initial first and 1-RTT last. Its length, 0 when empty.
fn (mut q Quic) datagram_out(mut c QuicConn, b int, room int) int {
	base := unsafe { &u8(q.sbuf.data) + b * quic_dgram }
	q.npk = 0
	mut at := 0
	mut initial := false
	for s in 0 .. 3 {
		if !c.sp[s].keys {
			continue
		}
		n := q.packet_out(mut c, s, base, at, room - at)
		if n > 0 {
			at += n
			if s == qs_initial {
				initial = true
			}
		}
	}
	if q.npk == 0 {
		return 0
	}
	// a datagram with an Initial packet is padded to 1200 bytes, in its last packet
	if initial && at < quic_min_dgram {
		pad := quic_min_dgram - at
		k := q.npk - 1
		unsafe { vmemset(base + q.pk_at[k] + q.pk_hdr[k] + q.pk_len[k], 0, pad) }
		q.pk_len[k] += pad
		if q.pk_sp[k] != qs_app {
			q.put_length(unsafe { base + q.pk_at[k] }, q.pk_hdr[k], q.pk_pnl[k], q.pk_len[k])
		}
		at += pad
	}
	for k in 0 .. q.npk {
		sp := &c.sp[q.pk_sp[k]]
		at_k := unsafe { base + q.pk_at[k] }
		C.viltrum_quic_seal(sp.tx.aead, sp.tx.hp, &sp.tx.iv[0], q.pk_pn[k], at_k, u64(q.pk_hdr[k]),
			u64(q.pk_pnl[k]), u64(q.pk_len[k]))
	}
	return at
}

// put_length writes a long header's Length (2 bytes, before the packet number).
fn (q &Quic) put_length(p &u8, hdr int, pnl int, payload int) {
	v := pnl + payload + 16
	unsafe {
		p[hdr - pnl - 2] = u8(0x40 | (v >> 8))
		p[hdr - pnl - 1] = u8(v)
	}
}

// packet_out writes one packet of space s at base[at..], at most room bytes, unsealed;
// its length (with the tag), 0 when it has nothing to carry.
fn (mut q Quic) packet_out(mut c QuicConn, s int, base &u8, at int, room int) int {
	mut sp := &c.sp[s]
	if room < 64 {
		return 0
	}
	pnl := if sp.acked == max_u64 {
		if sp.next_pn < 16384 { 2 } else { 4 }
	} else if sp.next_pn - sp.acked < 16384 {
		2
	} else {
		4
	}
	p := unsafe { base + at }
	mut h := 0
	unsafe {
		if s == qs_app {
			p[0] = u8(0x40 | (pnl - 1))
			vmemcpy(p + 1, &c.dcid[0], c.dcid_len)
			h = 1 + c.dcid_len
		} else {
			p[0] = u8(0xc0 | (if s == qs_initial { 0 } else { 0x20 }) | (pnl - 1))
			p[1] = 0
			p[2] = 0
			p[3] = 0
			p[4] = 1
			p[5] = u8(c.dcid_len)
			vmemcpy(p + 6, &c.dcid[0], c.dcid_len)
			h = 6 + c.dcid_len
			p[h] = quic_cid_len
			vmemcpy(p + h + 1, &c.cid[0], quic_cid_len)
			h += 1 + quic_cid_len
			if s == qs_initial {
				p[h] = 0 // no token
				h++
			}
			h += 2 // Length, written below
		}
		pn := sp.next_pn
		for k in 0 .. pnl {
			p[h + k] = u8(pn >> (8 * (pnl - 1 - k)))
		}
	}
	h += pnl
	limit := room - h - 16
	mut n := 0
	f0 := sp.fbase + sp.frames.len
	mut eliciting := false
	if c.closing {
		n += q.put_close(c, s, unsafe { p + h }, limit)
		eliciting = false
	} else {
		if sp.ack_due {
			n += q.put_ack(mut sp, unsafe { p + h }, limit, s)
		}
		cw := c.cwnd - c.in_flight
		if cw >= room || c.probes > 0 {
			before := n
			n += q.put_data(mut c, s, unsafe { p + h + n }, limit - n)
			eliciting = n > before
			if sp.ping && !eliciting && n < limit {
				unsafe {
					p[h + n] = 0x01
				}
				n++
				eliciting = true
			}
			if eliciting {
				sp.ping = false
			}
		}
	}
	if n == 0 {
		return 0
	}
	// header protection samples 16 bytes from 4 past the packet number's start
	for n + pnl < 4 {
		unsafe {
			p[h + n] = 0
		}
		n++
	}
	if s != qs_app {
		q.put_length(p, h, pnl, n)
	}
	k := q.npk
	q.pk_at[k] = at
	q.pk_hdr[k] = h
	q.pk_pnl[k] = pnl
	q.pk_len[k] = n
	q.pk_sp[k] = s
	q.pk_pn[k] = sp.next_pn
	q.npk++
	size := h + n + 16
	sp.next_pn++
	if eliciting {
		// a packet of ACKs alone is not kept: a client that answers with none of its own
		// would have us keep every one
		sp.sent << QSent{
			pn:        sp.next_pn - 1
			time:      q.now
			size:      size
			eliciting: true
			f0:        f0
			f1:        sp.fbase + sp.frames.len
		}
		if c.in_flight == 0 {
			c.out_ns = q.now
		}
		c.in_flight += size
		sp.in_flight++
		sp.last_tx = q.now
		if c.probes > 0 {
			c.probes--
		}
	}
	return size
}

// put_ack writes an ACK frame of the ranges received in sp.
fn (mut q Quic) put_ack(mut sp QuicSpace, p &u8, room int, s int) int {
	if sp.rcvd.len == 0 || room < 26 {
		return 0
	}
	top := sp.rcvd[0]
	mut delay := u64(0)
	if s == qs_app {
		delay = u64((q.now - sp.rx_ns) / 1000) >> 3 // our ack_delay_exponent is 3
	}
	mut nr := sp.rcvd.len
	// what fits however large the numbers are: 26 bytes, and 16 for each range more
	if 10 + 16 * nr > room {
		nr = (room - 10) / 16
	}
	mut i := 0
	unsafe {
		p[i] = 0x02
	}
	i++
	i += qv_put(unsafe { p + i }, top.hi)
	i += qv_put(unsafe { p + i }, delay)
	i += qv_put(unsafe { p + i }, u64(nr - 1))
	i += qv_put(unsafe { p + i }, top.hi - top.lo)
	mut lo := top.lo
	for k in 1 .. nr {
		r := sp.rcvd[k]
		i += qv_put(unsafe { p + i }, lo - r.hi - 2)
		i += qv_put(unsafe { p + i }, r.hi - r.lo)
		lo = r.lo
	}
	sp.ack_due = false
	return i
}

fn (mut q Quic) put_close(c &QuicConn, s int, p &u8, room int) int {
	if room < 16 {
		return 0
	}
	mut i := 0
	app := c.close_app && s == qs_app
	unsafe {
		p[0] = if app { u8(0x1d) } else { u8(0x1c) }
	}
	i++
	// an application error before 1-RTT turns into APPLICATION_ERROR (RFC 9000 10.2.3)
	code := if c.close_app && !app { u64(0x0c) } else { c.close_err }
	i += qv_put(unsafe { p + i }, code)
	if !app {
		unsafe {
			p[i] = 0 // frame type
		}
		i++
	}
	unsafe {
		p[i] = 0 // no reason phrase
	}
	return i + 1
}

// put_data writes the ack-eliciting frames space s has to send: CRYPTO in Initial and
// Handshake; control frames then STREAM data in 1-RTT.
fn (mut q Quic) put_data(mut c QuicConn, s int, p &u8, room int) int {
	mut sp := &c.sp[s]
	mut n := 0
	if s != qs_app {
		for sp.ctx_retx.len > 0 && room - n > 24 {
			r := sp.ctx_retx[0]
			k := q.put_crypto(mut sp, unsafe { p + n }, room - n, r.lo, r.hi)
			if k == 0 {
				break
			}
			n += k
		}
		for sp.ctx_sent < u64(sp.ctx.len) && room - n > 24 {
			k := q.put_crypto(mut sp, unsafe { p + n }, room - n, sp.ctx_sent, u64(sp.ctx.len))
			if k == 0 {
				break
			}
			n += k
		}
		return n
	}
	if c.done_due && room - n > 1 {
		unsafe {
			p[n] = 0x1e
		}
		n++
		c.done_due = false
		sp.frames << QFrame{
			kind: qf_done
		}
	}
	if c.path_due && room - n > 9 {
		unsafe {
			p[n] = 0x1b
			vmemcpy(p + n + 1, &c.path_resp[0], 8)
		}
		n += 9
		c.path_due = false
	}
	if c.max_data_due && room - n > 9 {
		unsafe {
			p[n] = 0x10
		}
		n += 1 + qv_put(unsafe { p + n + 1 }, c.rx_max_data)
		c.max_data_due = false
		sp.frames << QFrame{
			kind: qf_max_data
		}
	}
	if c.uni_due != 0 {
		for k in 0 .. c.uni.len {
			if c.uni_due & (u8(1) << k) == 0 || room - n < 17 {
				continue
			}
			c.uni_due &= ~(u8(1) << k)
			st := c.uni[k]
			if isnil(st) || st.gone {
				continue
			}
			unsafe {
				p[n] = 0x11
			}
			n++
			n += qv_put(unsafe { p + n }, st.id)
			n += qv_put(unsafe { p + n }, st.rx_max)
			sp.frames << QFrame{
				kind: qf_max_sd
				id:   st.id
			}
		}
	}
	if c.max_strm_due && room - n > 9 {
		unsafe {
			p[n] = 0x12
		}
		n += 1 + qv_put(unsafe { p + n + 1 }, c.bidi_max)
		c.max_strm_due = false
		sp.frames << QFrame{
			kind: qf_max_streams
		}
	}
	// streams, in the order they asked
	mut i := 0
	for i < c.sendq.len && room - n > 32 {
		mut st := c.sendq[i]
		k := q.put_stream(mut c, mut st, unsafe { p + n }, room - n)
		n += k
		if st.gone || !st.has_output() {
			st.queued = false
			del_at(mut c.sendq, i)
			continue
		}
		if k == 0 {
			i++
		}
	}
	return n
}

fn (mut q Quic) put_crypto(mut sp QuicSpace, p &u8, room int, lo u64, hi u64) int {
	head := 1 + qv_len(lo) + 2
	mut l := int(hi - lo)
	if l > room - head {
		l = room - head
	}
	if l <= 0 {
		return 0
	}
	mut i := 0
	unsafe {
		p[0] = 0x06
	}
	i++
	i += qv_put(unsafe { p + i }, lo)
	unsafe {
		p[i] = u8(0x40 | (l >> 8))
		p[i + 1] = u8(l)
		vmemcpy(p + i + 2, &u8(sp.ctx.data) + lo, l)
	}
	i += 2 + l
	sp.frames << QFrame{
		kind: qf_crypto
		off:  lo
		n:    u32(l)
	}
	end := lo + u64(l)
	if sp.ctx_retx.len > 0 && sp.ctx_retx[0].lo == lo {
		if end >= sp.ctx_retx[0].hi {
			drop_front(mut sp.ctx_retx, 1)
		} else {
			sp.ctx_retx[0].lo = end
		}
	} else if end > sp.ctx_sent {
		sp.ctx_sent = end
	}
	return i
}

// has_output is whether the stream has anything left to send now or later.
fn (st &QStream) has_output() bool {
	if st.reset {
		return st.queued && !st.fin_ack
	}
	if st.retx.len > 0 {
		return true
	}
	end := st.tx_off + u64(st.tx.len)
	if st.tx_next < end || st.file_left > 0 {
		return true
	}
	return st.tx_fin && !st.fin_out
}

// put_stream writes STREAM frames for st: what was lost first, then new data as flow
// control allows, the FIN with the last of it. The bytes written.
fn (mut q Quic) put_stream(mut c QuicConn, mut st QStream, p &u8, room int) int {
	mut sp := &c.sp[qs_app]
	if st.reset {
		if room < 24 {
			return 0
		}
		mut i := 1
		unsafe {
			p[0] = 0x04
		}
		i += qv_put(unsafe { p + i }, st.id)
		i += qv_put(unsafe { p + i }, 0x10c) // H3_REQUEST_CANCELLED
		i += qv_put(unsafe { p + i }, st.tx_next)
		sp.frames << QFrame{
			kind: qf_reset
			id:   st.id
		}
		st.queued = false // until it is lost
		return i
	}
	mut n := 0
	for st.retx.len > 0 && room - n > 24 {
		mut r := st.retx[0]
		if r.lo < st.tx_base {
			r.lo = st.tx_base
		}
		if r.hi > st.tx_next {
			r.hi = st.tx_next
		}
		if r.lo >= r.hi {
			drop_front(mut st.retx, 1)
			continue
		}
		fin := st.tx_fin && !st.fin_out && r.hi == st.tx_next && st.tx_next == st.final_size()
		k, sent := q.put_stream_frame(mut sp, mut st, unsafe { p + n }, room - n, r.lo, r.hi, fin)
		if k == 0 {
			return n
		}
		n += k
		if r.lo + sent >= r.hi {
			drop_front(mut st.retx, 1)
		} else {
			st.retx[0].lo = r.lo + sent
		}
	}
	for room - n > 24 {
		if st.tx_next == st.tx_off + u64(st.tx.len) && st.file_left > 0 {
			if !q.pull_file(mut st) {
				q.abandon(mut c, mut st)
				return n
			}
		}
		end := st.tx_off + u64(st.tx.len)
		mut hi := end
		if hi > st.tx_max {
			hi = st.tx_max
		}
		conn_left := c.tx_max_data - c.tx_data
		if hi - st.tx_next > conn_left {
			hi = st.tx_next + conn_left
		}
		if hi <= st.tx_next && !(st.tx_fin && !st.fin_out && st.tx_next == st.final_size()) {
			break
		}
		fin := st.tx_fin && hi == st.final_size()
		if hi < st.tx_next {
			hi = st.tx_next
		}
		k, sent :=
			q.put_stream_frame(mut sp, mut st, unsafe { p + n }, room - n, st.tx_next, hi, fin)
		if k == 0 {
			break
		}
		n += k
		st.tx_next += sent
		c.tx_data += sent
		if st.id & 3 == 0 {
			c.unsent -= i64(sent)
		}
		if st.tx_next >= hi && (!fin || st.fin_out) && st.file_left == 0 {
			break
		}
	}
	return n
}

fn (st &QStream) final_size() u64 {
	return st.tx_off + u64(st.tx.len) + u64(st.file_left)
}

// put_stream_frame writes one STREAM frame of [lo, hi) as far as room allows, with
// the FIN when fin is set and it all fits; its size and the data bytes it carried.
fn (mut q Quic) put_stream_frame(mut sp QuicSpace, mut st QStream, p &u8, room int, lo u64, hi u64, fin bool) (int, u64) {
	head := 1 + qv_len(st.id) + (if lo > 0 { qv_len(lo) } else { 0 }) + 2
	mut l := int(hi - lo)
	if l > room - head {
		l = room - head
	}
	if l < 0 || (l == 0 && !(fin && hi == lo)) {
		return 0, 0
	}
	whole := lo + u64(l) == hi
	f := fin && whole
	mut i := 1
	unsafe {
		p[0] = u8(0x08 | 0x02 | (if lo > 0 { 0x04 } else { 0 }) | (if f { 1 } else { 0 }))
	}
	i += qv_put(unsafe { p + i }, st.id)
	if lo > 0 {
		i += qv_put(unsafe { p + i }, lo)
	}
	unsafe {
		p[i] = u8(0x40 | (l >> 8))
		p[i + 1] = u8(l)
		if l > 0 {
			vmemcpy(p + i + 2, &u8(st.tx.data) + int(lo - st.tx_off), l)
		}
	}
	i += 2 + l
	if f {
		st.fin_out = true
	}
	sp.frames << QFrame{
		kind: qf_stream
		id:   st.id
		off:  lo
		n:    u32(l)
		fin:  f
	}
	return i, u64(l)
}

// pull_file reads the next part of a file answer into the stream's buffer; false when
// the file shrank or failed under us, and the stream can only be abandoned.
fn (mut q Quic) pull_file(mut st QStream) bool {
	want := if st.file_left > 32768 { 32768 } else { int(st.file_left) }
	if st.tx_base > st.tx_off {
		// what the client acked makes room: once a read, not on every ACK
		k := int(st.tx_base - st.tx_off)
		drop_front(mut st.tx, if k < st.tx.len { k } else { st.tx.len })
		st.tx_off = st.tx_base
	}
	old := st.tx.len
	q.take_buf(mut st, old + want)
	got := int(http1.read_at(st.file_fd, unsafe { &u8(st.tx.data) + old }, want, st.file_off))
	if got <= 0 {
		return false
	}
	unsafe {
		st.tx.len = old + got
	}
	st.file_off += got
	st.file_left -= got
	if st.file_left == 0 {
		st.close_file()
	}
	return true
}
