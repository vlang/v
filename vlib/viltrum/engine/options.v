module engine

import sync.stdatomic
import time
import viltrum.http1
import viltrum.driver

pub struct Options {
pub:
	// workers is the number of event loops; 0 means VILTRUM_WORKERS, else the CPUs
	// in the process affinity mask.
	workers int
	// pin_workers keeps worker i on the i-th CPU of the affinity mask (Linux) while it is
	// busy, when there are as many workers as CPUs there. VILTRUM_PIN=0 turns it off as well.
	pin_workers   bool = true
	limits        http1.Limits
	read_timeout  time.Duration = 30 * time.second // from a request's first byte to its last
	write_timeout time.Duration = 30 * time.second // while output is pending
	idle_timeout  time.Duration = 60 * time.second // between keep-alive requests
	max_conns     int // 0 = unlimited; excess connections get 503 and are closed
	// max_pending pauses pipelined processing while this much output waits to be sent.
	max_pending    int  = 1024 * 1024
	send_date      bool = true
	server_header  string
	require_host   bool  = true
	handle_signals bool  = true
	stop           &Stop = unsafe { nil } // stop a server without signals (tests, embedding)
	hub            &Hub  = unsafe { nil } // WebSocket publish and send from any thread (viltrum.App sets it)
	upstreams      []UpstreamSpec // what Ctx.fetch can reach, by Upstream.id (viltrum.App sets it)
pub mut:
	driver_factories []driver.DriverFactory // factories App.driver registers, one per worker at startup
}

// TlsOptions names the PEM files a TLS listener serves. Both are read again when
// they change on disk (checked once a second); a pair that fails to load is skipped
// and the last good one stays in use.
pub struct TlsOptions {
pub:
	cert_file string // certificate chain, leaf first
	key_file  string // private key, unencrypted
	// viltrum's own TLS 1.3 handshake (X25519, RSA-PSS) and AES-GCM records serve the
	// sessions they can, mbedtls and kTLS the rest (Linux). Off: mbedtls shakes every
	// hand and the kernel (kTLS) does the records.
	own_stack bool
}

// Listener is one address to serve; with tls set it speaks HTTPS. With http2 set it
// also serves HTTP/2: over TLS to clients ALPN agrees h2 with, in cleartext to clients
// that start with its preface (prior knowledge, as `curl --http2-prior-knowledge` and
// proxies speaking h2c do). Everyone else gets HTTP/1.1. With http3 set, a TLS
// listener also answers HTTP/3 over QUIC on the same port number, over UDP (Linux).
// With h2_only set as well, a cleartext listener speaks HTTP/2 alone: a client that does
// not open with the preface gets GOAWAY(PROTOCOL_ERROR) instead of HTTP/1.1.
pub struct Listener {
pub:
	addr    string
	tls     ?TlsOptions
	http2   bool
	http3   bool
	h2_only bool
}

// Stop asks a running server to shut down; workers notice within a second.
@[heap]
pub struct Stop {
mut:
	flag u64
}

pub fn (mut o Options) add_driver(make driver.DriverFactory) driver.DriverId {
	o.driver_factories << make
	return driver.DriverId{
		id: o.driver_factories.len - 1
	}
}

pub fn new_stop() &Stop {
	return &Stop{}
}

pub fn (mut s Stop) request() {
	stdatomic.store_u64(&s.flag, 1)
}

pub fn (s &Stop) requested() bool {
	return stdatomic.load_u64(&s.flag) == 1
}
