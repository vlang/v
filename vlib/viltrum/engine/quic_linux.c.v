module engine

// QUIC v1 packet protection (quic.h): Initial secrets, packet keys, AEAD and header
// protection. The transport on top of it is docs/design/1.x-http3.md's next phases.

#include "@VMODROOT/engine/quic.h"

fn C.viltrum_quic_initial(dcid &u8, dcid_len u64, client &u8, server &u8) int
fn C.viltrum_quic_keys(secret &u8, key &u8, iv &u8, hp &u8) int
fn C.viltrum_quic_mask(hp &C.viltrum_gcm, sample &u8, mask &u8)
fn C.viltrum_quic_seal(aead &C.viltrum_gcm, hp &C.viltrum_gcm, iv &u8, pn u64, pkt &u8, hdr_len u64, pn_len u64, n u64)
fn C.viltrum_quic_open(aead &C.viltrum_gcm, hp &C.viltrum_gcm, iv &u8, largest u64, pkt &u8, len u64, pn_off u64, pn &u64, hdr_len &u64, n &u64) int
fn C.viltrum_quic_decode_pn(largest u64, truncated u64, pn_len u64) u64

// QuicKeys protects the packets of one direction at one encryption level.
struct QuicKeys {
mut:
	aead &C.viltrum_gcm = unsafe { nil }
	hp   &C.viltrum_gcm = unsafe { nil }
	iv   [12]u8
}

// QuicKeys.from derives the keys of a traffic secret; none when this CPU cannot run
// aesgcm.h.
fn QuicKeys.from(secret []u8) ?QuicKeys {
	if secret.len != 32 {
		return none
	}
	mut k := QuicKeys{}
	if !k.set(secret.data) {
		return none
	}
	return k
}

// set derives k from the 32-byte traffic secret at secret, in place: a connection's
// keys are written where they live, with no QuicKeys copy in scope to pin (gcpin_check).
fn (mut k QuicKeys) set(secret &u8) bool {
	if !aesgcm_supported {
		return false
	}
	mut key := [16]u8{}
	mut hp := [16]u8{}
	k.aead = C.viltrum_gcm_new()
	k.hp = C.viltrum_gcm_new()
	ok := C.viltrum_quic_keys(secret, &key[0], &k.iv[0], &hp[0]) == 0
		&& C.viltrum_gcm_init(k.aead, &key[0], 16) == 0 && C.viltrum_gcm_init(k.hp, &hp[0], 16) == 0
	C.viltrum_hs13_wipe(&key[0], 16)
	C.viltrum_hs13_wipe(&hp[0], 16)
	if !ok {
		k.free()
	}
	return ok
}

fn (mut k QuicKeys) free() {
	if !isnil(k.aead) {
		C.viltrum_gcm_wipe(k.aead)
		unsafe { C.free(k.aead) }
	}
	if !isnil(k.hp) {
		C.viltrum_gcm_wipe(k.hp)
		unsafe { C.free(k.hp) }
	}
	k.aead = unsafe { nil }
	k.hp = unsafe { nil }
}

// quic_initial_keys are the Initial keys a client's first Destination Connection ID
// sets up: the client's, which open its packets, and ours.
fn quic_initial_keys(dcid []u8) ?(QuicKeys, QuicKeys) {
	mut cs := []u8{len: 32}
	mut ss := []u8{len: 32}
	if C.viltrum_quic_initial(dcid.data, u64(dcid.len), cs.data, ss.data) != 0 {
		return none
	}
	defer {
		C.viltrum_hs13_wipe(cs.data, 32)
		C.viltrum_hs13_wipe(ss.data, 32)
	}
	mut client := QuicKeys.from(cs)?
	server := QuicKeys.from(ss) or {
		client.free()
		return none
	}
	return client, server
}

// seal protects pkt in place: hdr_len bytes of header ending in a pn_len-byte packet
// number pn, then n bytes of frames, then 16 bytes of room for the tag.
fn (k &QuicKeys) seal(mut pkt []u8, pn u64, hdr_len int, pn_len int, n int) {
	C.viltrum_quic_seal(k.aead, k.hp, &k.iv[0], pn, pkt.data, u64(hdr_len), u64(pn_len), u64(n))
}

// QuicOpened is where a packet's frames are after open: pkt[hdr_len..hdr_len + n].
struct QuicOpened {
	pn      u64
	hdr_len int
	n       int
}

// open removes the protection of the packet in pkt[..len], whose packet number starts
// at pn_off; largest is the highest packet number seen in its space, max_u64 when none.
fn (k &QuicKeys) open(mut pkt []u8, len int, pn_off int, largest u64) ?QuicOpened {
	if len > pkt.len {
		return none
	}
	mut pn := u64(0)
	mut h := u64(0)
	mut n := u64(0)
	if C.viltrum_quic_open(k.aead, k.hp, &k.iv[0], largest, pkt.data, u64(len), u64(pn_off), &pn,
		&h, &n) != 0 {
		return none
	}
	return QuicOpened{
		pn:      pn
		hdr_len: int(h)
		n:       int(n)
	}
}
