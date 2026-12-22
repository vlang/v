// vtest build: !sanitized_job?
// vtest vflags: -prealloc -gc none
// With `-prealloc`, `free` does not release memory, so the state can be read after it.
// aes_key_wipe_test.c.v checks the wipe for memory that is released.
module aes

import os

// zero_words reports whether the `n` words at `p` are all zero. The round keys are read through
// the pointer that `free` wipes: `-autofree` copies an array on assignment, and a copy would
// not show the wipe.
fn zero_words(p &u32, n int) bool {
	for i in 0 .. n {
		if unsafe { p[i] } != 0 {
			return false
		}
	}
	return true
}

fn test_cipher_free_wipes_the_round_keys_with_prealloc() {
	$if !prealloc {
		eprintln('skipping: this test needs -prealloc')
		return
	}
	for n in [16, 24, 32] {
		mut block := new_cipher([]u8{len: n, init: u8(index + 1)}) or { panic(err) }
		mut c := block as &AesCipher
		enc, enc_len := &u32(c.enc.data), c.enc.len
		dec, dec_len := &u32(c.dec.data), c.dec.len
		assert !zero_words(enc, enc_len)
		assert !zero_words(dec, dec_len)
		unsafe { c.free() }
		assert zero_words(enc, enc_len)
		assert zero_words(dec, dec_len)
		// a second call does nothing
		unsafe { c.free() }
	}
}

fn test_gcm_free_wipes_the_state_with_prealloc() {
	$if !prealloc {
		eprintln('skipping: this test needs -prealloc')
		return
	}
	mut g := new_aes_gcm([]u8{len: 16, init: u8(index + 1)}) or { panic(err) }
	c := g.block as &AesCipher
	enc, enc_len := &u32(c.enc.data), c.enc.len
	assert !zero_words(&u32(&g.h[0]), 4)
	unsafe { g.free() }
	assert zero_words(&u32(&g.h[0]), 4)
	assert zero_words(enc, enc_len)
	nonce := []u8{len: gcm_nonce_size}
	if _ := g.encrypt([u8(1)], nonce, []u8{}) {
		assert false, 'encrypt must fail after free'
	}
	if _ := g.decrypt([]u8{len: 20}, nonce, []u8{}) {
		assert false, 'decrypt must fail after free'
	}
	// a second call does nothing
	unsafe { g.free() }
}

// A freed cipher must stop the program, not encrypt with a wiped or released key.
fn test_cipher_used_after_free_panics() {
	// Ignore the caller's VFLAGS, so that each memory mode below is the one that runs.
	os.unsetenv('VFLAGS')
	prog := os.join_path(@DIR, 'testdata', 'use_after_free.vv')
	// Each build gets its own file: `v run` would write beside `prog`, where test runs that go on
	// at the same time overwrite each other's program.
	dir := os.join_path(os.vtmp_dir(), 'aes_use_after_free_${os.getpid()}')
	os.mkdir_all(dir)!
	defer {
		os.rmdir_all(dir) or {}
	}
	for mode in ['default', '-prealloc'] {
		exe := os.join_path(dir, mode.trim_left('-'))
		mut build := [@VEXE]
		if mode == '-prealloc' {
			build << ['-prealloc', '-gc', 'none']
		}
		build << ['-o', exe, prog]
		built := os.exec(build)
		assert built.exit_code == 0, '${mode}: ${built.output}'
		for op in ['encrypt', 'decrypt'] {
			res := os.exec([exe, op])
			assert res.exit_code != 0, '${mode} ${op}: ${res.output}'
			assert res.output.contains('crypto.aes: cipher used after free'), '${mode} ${op}: ${res.output}'
			assert !res.output.contains('used:'), '${mode} ${op}: ${res.output}'
		}
	}
}
