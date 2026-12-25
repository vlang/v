// vtest build: !sanitized_job?
// vtest vflags: -prealloc -gc none
// With `-prealloc`, `wipe` does not release memory, so the state can be read after it.
// aes_key_wipe_test.c.v checks the wipe for memory that is released.
module aes

import os

// zero_words reports whether the `n` words at `p` are all zero. The round keys are read through
// the pointer that `wipe` wipes: `-autofree` copies an array on assignment, and a copy would
// not show the wipe.
fn zero_words(p &u32, n int) bool {
	for i in 0 .. n {
		if unsafe { p[i] } != 0 {
			return false
		}
	}
	return true
}

fn test_cipher_wipe_wipes_the_round_keys_with_prealloc() {
	$if !prealloc {
		eprintln('skipping: this test needs -prealloc')
		return
	}
	for n in [16, 24, 32] {
		mut block := new_cipher([]u8{len: n, init: u8(index + 1)}) or { panic(err) }
		mut c := block as &AesCipher
		enc, enc_len := &u32(c.keys.enc.data), c.keys.enc.len
		dec, dec_len := &u32(c.keys.dec.data), c.keys.dec.len
		assert !zero_words(enc, enc_len)
		assert !zero_words(dec, dec_len)
		unsafe { c.wipe() }
		assert zero_words(enc, enc_len)
		assert zero_words(dec, dec_len)
		// The memory is not released, but the cipher no longer points at it.
		assert c.keys.enc.len == 0 && c.keys.dec.len == 0
		// a second call does nothing
		unsafe { c.wipe() }
	}
}

fn test_gcm_wipe_wipes_the_state_with_prealloc() {
	$if !prealloc {
		eprintln('skipping: this test needs -prealloc')
		return
	}
	mut g := new_aes_gcm([]u8{len: 16, init: u8(index + 1)}) or { panic(err) }
	c := g.state.cipher
	enc, enc_len := &u32(c.keys.enc.data), c.keys.enc.len
	h := &u32(&g.state.h[0])
	assert !zero_words(h, 4)
	unsafe { g.wipe() }
	assert zero_words(h, 4)
	assert zero_words(enc, enc_len)
	assert g.state.cipher == unsafe { nil }, 'the state still points at the cipher'
	nonce := []u8{len: gcm_nonce_size}
	if _ := g.encrypt([u8(1)], nonce, []u8{}) {
		assert false, 'encrypt must fail after wipe'
	}
	if _ := g.decrypt([]u8{len: 20}, nonce, []u8{}) {
		assert false, 'decrypt must fail after wipe'
	}
	// a second call does nothing
	unsafe { g.wipe() }
}

// The zero value has no round keys: `wipe` on it must do nothing, also twice.
fn test_wipe_on_the_zero_value_does_nothing() {
	mut c := AesCipher{}
	unsafe {
		c.wipe()
		c.wipe()
	}
	assert c.keys == unsafe { nil }
}

// A second `wipe` must do nothing. After the first one the round keys are empty arrays, so a
// second pass over them would leave no trace: the test puts marked words in their place, and a
// second wipe must leave them as they are.
fn test_second_wipe_does_nothing() {
	mut block := new_cipher([]u8{len: 16, init: u8(index + 1)}) or { panic(err) }
	mut c := block as &AesCipher
	unsafe { c.wipe() }
	assert c.keys.wiped
	c.keys.enc = []u32{len: 4, init: 7}
	c.keys.dec = []u32{len: 4, init: 9}
	unsafe { c.wipe() }
	assert c.keys.enc == [u32(7), 7, 7, 7]
	assert c.keys.dec == [u32(9), 9, 9, 9]
	assert c.keys.wiped
}

// build_prog builds `prog` with `flags` into `dir` and returns the program's path.
fn build_prog(dir string, name string, flags []string, prog string) string {
	exe := os.join_path(dir, name)
	mut build := [@VEXE]
	build << flags
	build << ['-o', exe, prog]
	built := os.exec(build)
	assert built.exit_code == 0, '${name}: ${built.output}'
	return exe
}

// A wiped cipher must stop the program, not encrypt with a wiped or released key, through every
// handle and in every memory mode. A cipher that was never wiped must keep working.
fn test_cipher_used_after_wipe_panics() {
	// Ignore the caller's VFLAGS, so that each memory mode below is the one that runs.
	os.unsetenv('VFLAGS')
	testdata := os.join_path(@DIR, 'testdata')
	// Each build gets its own file: `v run` would write beside the program, where test runs that
	// go on at the same time overwrite each other's program.
	dir := os.join_path(os.vtmp_dir(), 'aes_use_after_free_${os.getpid()}')
	os.mkdir_all(dir)!
	defer {
		os.rmdir_all(dir) or {}
	}
	// `-ownership` is left out: the tests of this module do not build with it, also on master.
	modes := {
		'default':  []string{}
		'gc_none':  ['-gc', 'none']
		'prealloc': ['-prealloc', '-gc', 'none']
		'autofree': ['-autofree']
	}
	for mode, flags in modes {
		exe := build_prog(dir, mode, flags, os.join_path(testdata, 'use_after_free.vv'))
		for op in ['encrypt', 'decrypt', 'zero_encrypt'] {
			res := os.exec([exe, op])
			assert res.exit_code != 0, '${mode} ${op}: ${res.output}'
			assert res.output.contains('crypto.aes: cipher used after wipe'), '${mode} ${op}: ${res.output}'
			assert !res.output.contains('used:'), '${mode} ${op}: ${res.output}'
		}
		// A copy of a cipher that is never wiped must not wipe its keys when it goes away.
		kept := build_prog(dir, 'kept_${mode}', flags, os.join_path(testdata, 'wipe_kept.vv'))
		for op in ['helper', 'returned'] {
			res := os.exec([kept, op])
			assert res.exit_code == 0 && res.output.contains('kept: same'), '${mode} ${op}: ${res.output}'
		}
		copies := build_prog(dir, 'copies_${mode}', flags, os.join_path(testdata, 'wipe_copies.vv'))
		for op in ['copy_after_orig', 'orig_after_copy'] {
			res := os.exec([copies, op])
			assert res.exit_code != 0, '${mode} ${op}: ${res.output}'
			assert res.output.contains('crypto.aes: cipher used after wipe'), '${mode} ${op}: ${res.output}'
			assert !res.output.contains('used:'), '${mode} ${op}: ${res.output}'
		}
		both := os.exec([copies, 'both'])
		assert both.exit_code == 0 && both.output.contains('both wiped'), '${mode} both: ${both.output}'
	}
}
