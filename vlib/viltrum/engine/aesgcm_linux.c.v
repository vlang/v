module engine

#include "@VMODROOT/engine/aesgcm.h"

@[typedef]
struct C.viltrum_gcm {}

fn C.viltrum_aesgcm_supported() int
fn C.viltrum_gcm_new() &C.viltrum_gcm
fn C.viltrum_gcm_wipe(g &C.viltrum_gcm)
fn C.viltrum_gcm_init(g &C.viltrum_gcm, key &u8, key_len int) int
fn C.viltrum_gcm_seal(g &C.viltrum_gcm, iv &u8, aad &u8, aad_len u64, src &u8, dst &u8, n u64, tag &u8)
fn C.viltrum_gcm_seal_record(g &C.viltrum_gcm, iv &u8, aad &u8, aad_len u64, src &u8, n u64, typ u8, dst &u8, tag &u8)
fn C.viltrum_gcm_open(g &C.viltrum_gcm, iv &u8, aad &u8, aad_len u64, src &u8, dst &u8, n u64, tag &u8) int

// release_gcm wipes and releases the aligned storage owned by viltrum_gcm_new.
fn release_gcm(g &C.viltrum_gcm) {
	if !isnil(g) {
		C.viltrum_gcm_wipe(g)
		// viltrum_gcm_new uses posix_memalign, outside the V allocator.
		unsafe { C.free(g) }
	}
}

// aesgcm_supported is whether this build and CPU can run aesgcm.h; without it TLS
// stays on mbedtls.
const aesgcm_supported = C.viltrum_aesgcm_supported() != 0
