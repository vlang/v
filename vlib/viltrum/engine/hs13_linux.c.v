module engine

// The TLS 1.3 server handshake viltrum does itself (hs13.h), for QUIC (RFC 9001):
// mbedtls has no QUIC interface. Over TCP mbedtls does every handshake (tls_linux.c.v).

#include "@VMODROOT/engine/hs13.h"

@[typedef]
struct C.viltrum_hs13_hello {
	share          [32]u8
	session_id_len u64
	alpn           int
	h2             int
	quic           int
	tp             &u8
	tp_len         u64
}

@[typedef]
struct C.viltrum_hs13_keys {
	c_key [16]u8
	c_iv  [12]u8
	c_ap  [32]u8
	s_ap  [32]u8
	s_iv  [12]u8
	s_seq u64
	c_hs  [32]u8
	s_hs  [32]u8
	c_fin [32]u8
}

@[typedef]
struct C.viltrum_rsa {
	ok int
}

fn C.viltrum_hs13_supported() int
fn C.viltrum_hs13_parse(msg &u8, len u64, h &C.viltrum_hs13_hello) int
fn C.viltrum_hs13_finished_ok(msg &u8, len u64, keys &C.viltrum_hs13_keys) int
fn C.viltrum_hs13_cert_msg(crt &C.mbedtls_x509_crt, out &u8, cap u64) u64
fn C.viltrum_hs13_wipe(p voidptr, n u64)
fn C.viltrum_rsa_load(key &C.viltrum_rsa, pk &C.mbedtls_pk_context, drbg &C.mbedtls_ctr_drbg_context) int

// hs13_supported is whether this build and CPU can run hs13 (AES-NI and PCLMUL for
// the records, 128-bit integers for X25519 and RSA).
const hs13_supported = C.viltrum_hs13_supported() != 0

// hs13_load prepares a pair for hs13: the key in signing form and the Certificate
// message. A pair hs13 cannot use (not RSA, an unusual size) keeps p.own false, and
// QUIC refuses its handshakes. cold: certificate load.
fn (mut p CertPair) hs13_load(mut s TlsServer) {
	p.own = false
	if !hs13_supported || C.viltrum_rsa_load(&p.rsa, &p.key, &s.drbg) != 0 {
		return
	}
	need := C.viltrum_hs13_cert_msg(&p.crt, unsafe { nil }, 0)
	p.cert_msg = []u8{len: int(need)}
	if C.viltrum_hs13_cert_msg(&p.crt, p.cert_msg.data, need) != need {
		return
	}
	p.own = true
}
