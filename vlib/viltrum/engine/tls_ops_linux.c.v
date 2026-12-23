module engine

// V 0.5.2 built mbedtls' objects with -flto, so -prod dropped the ones an app does not
// use. V 0.5.3 builds them without, and every app carried all of mbedtls: 1.7 MB for one
// that serves cleartext only. In sections of their own the linker can drop them again.
$if !tinyc {
	#flag linux -ffunction-sections
	#flag linux -fdata-sections
	#flag linux -Wl,--gc-sections
}

// TlsOps is how the worker reaches TLS and HTTP/3: through these pointers, never by a
// direct call. serve_listeners fills the table when a listener has a certificate;
// serve (cleartext only) leaves Loop.tls nil. Nothing reachable from serve then calls
// the TLS code, so V's mark-used and the linker drop it, mbedtls and QUIC with it,
// from an app that never serves TLS (docs/design/3.x-modules.md, "A protocol table").
// A cleartext connection never reads the table: the worker tests c.tls or l.quic
// first, as it did before, and finds QUIC's sockets and due timers itself (Quic.fd_index,
// Quic.due), so a turn with nothing for HTTP/3 makes no call through it either.
@[heap]
struct TlsOps {
	server      TlsServerFn = unsafe { nil }
	free_server TlsSrvFn    = unsafe { nil }
	reload      TlsSrvFn    = unsafe { nil }
	start       TlsStartFn  = unsafe { nil }
	fresh       TlsTestFn   = unsafe { nil }
	handshake   TlsStepFn   = unsafe { nil }
	pending     TlsTestFn   = unsafe { nil }
	read        TlsIoFn     = unsafe { nil }
	write       TlsIoFn     = unsafe { nil }
	spend       TlsSpendFn  = unsafe { nil }
	close       TlsCloseFn  = unsafe { nil }
	quic_open   QuicOpenFn  = unsafe { nil }
	quic_read   QuicReadFn  = unsafe { nil }
	quic_tick   QuicTickFn  = unsafe { nil }
}

// Named, not written out in the fields: V 0.5.2 resolves an anonymous fn type in a struct
// field under the module's short name, so with viltrum linked into ~/.vmodules (CI) it
// called TlsConn and the others private to `engine` inside `viltrum.engine`.
type TlsServerFn = fn (o TlsOptions, logs bool, h2 bool, index int) &TlsServer

type TlsSrvFn = fn (mut s TlsServer)

type TlsStartFn = fn (mut c Conn, srv &TlsServer, mut w Worker) bool

type TlsTestFn = fn (t &TlsConn) bool

type TlsStepFn = fn (mut t TlsConn) int

type TlsIoFn = fn (mut t TlsConn, buf &u8, n int) int

type TlsSpendFn = fn (mut t TlsConn, n int)

type TlsCloseFn = fn (mut t TlsConn)

type QuicOpenFn = fn (w &Worker, count &ConnCount, index int, listeners []Listener, srvs []&TlsServer) &Quic

type QuicReadFn = fn (mut q Quic, fi int)

type QuicTickFn = fn (mut q Quic)

// new_tls_ops is the table of the TLS and HTTP/3 code; only serve_listeners calls it.
fn new_tls_ops() &TlsOps {
	return &TlsOps{ // cold: once per serve_listeners
		server:      tls_op_server
		free_server: tls_op_free_server
		reload:      tls_op_reload
		start:       tls_op_start
		fresh:       tls_op_fresh
		handshake:   tls_op_handshake
		pending:     tls_op_pending
		read:        tls_op_read
		write:       tls_op_write
		spend:       tls_op_spend
		close:       tls_op_close
		quic_open:   quic_op_open
		quic_read:   quic_op_read
		quic_tick:   quic_op_tick
	}
}

// tls_op_server is new_tls_server for a worker: nil, after saying why, when it fails.
fn tls_op_server(o TlsOptions, logs bool, h2 bool, index int) &TlsServer {
	return new_tls_server(o, logs, h2) or {
		eprintln('[viltrum] worker ${index}: ${err.msg()}') // cold: startup failure
		unsafe { &TlsServer(nil) }
	}
}

fn tls_op_free_server(mut s TlsServer) {
	s.free()
}

fn tls_op_reload(mut s TlsServer) {
	s.reload()
}

fn tls_op_start(mut c Conn, srv &TlsServer, mut w Worker) bool {
	return c.tls_start(srv, mut w)
}

fn tls_op_fresh(t &TlsConn) bool {
	return t.fresh()
}

fn tls_op_handshake(mut t TlsConn) int {
	return t.handshake()
}

fn tls_op_pending(t &TlsConn) bool {
	return t.pending()
}

fn tls_op_read(mut t TlsConn, buf &u8, n int) int {
	return t.read(buf, n)
}

fn tls_op_write(mut t TlsConn, buf &u8, n int) int {
	return t.write(buf, n)
}

fn tls_op_spend(mut t TlsConn, n int) {
	t.spend(n)
}

fn tls_op_close(mut t TlsConn) {
	t.close()
}

// quic_op_open opens worker index's HTTP/3 sockets: nil when that fails.
fn quic_op_open(w &Worker, count &ConnCount, index int, listeners []Listener, srvs []&TlsServer) &Quic {
	mut q := new_quic(w, count, index)
	if !q.open(listeners, srvs) {
		return unsafe { nil }
	}
	return q
}

// quic_op_read reads the datagrams waiting on q's socket fi.
fn quic_op_read(mut q Quic, fi int) {
	q.read(fi)
}

fn quic_op_tick(mut q Quic) {
	q.tick()
}
