// Copyright (c) 2024 blackshirt.
// Use of this source code is governed by an MIT license
// that can be found in the LICENSE file.
//
// The module moved to `crypto.poly1305`, which also does the work for this old path. `Poly1305`
// is a type of its own, so that code that embeds it or uses it in a sum type keeps working.
// See README.md for how to switch.
@[deprecated: 'use crypto.poly1305 instead']
@[deprecated_after: '2027-06-30']
module poly1305

import crypto.poly1305 as current
import crypto.subtle

// key_size is the size of the key in bytes
const key_size = 32

// Poly1305 mac instance. It holds a `crypto.poly1305.Poly1305`.
@[noinit]
pub struct Poly1305 {
mut:
	inner current.Poly1305
}

// create_tag calls `crypto.poly1305.create_tag`.
pub fn create_tag(mut out []u8, msg []u8, key []u8) ! {
	current.create_tag(mut out, msg, key)!
}

// verify_tag calls `crypto.poly1305.verify_tag`.
pub fn verify_tag(tag []u8, msg []u8, key []u8) bool {
	return current.verify_tag(tag, msg, key)
}

// new creates a new Poly1305 mac instance from 32 bytes of key provided.
pub fn new(key []u8) !&Poly1305 {
	if key.len != key_size {
		return error('poly1305: bad key length')
	}
	// `reinit` puts the key in place, so there is no second copy to wipe
	mut po := &Poly1305{}
	po.inner.reinit(key)
	return po
}

// free wipes the Poly1305 instance and releases the resources it holds. Do not use `po` after it.
// A plain copy (`*po`) shares the buffer of `po`, so do not use it either; `clone` does not.
@[unsafe]
pub fn (mut po Poly1305) free() {
	unsafe { po.inner.free() }
}

// clone returns the clone of the current Poly1305 state
pub fn (po &Poly1305) clone() &Poly1305 {
	inner := po.inner.clone()
	size := int(sizeof(current.Poly1305))
	mut poc := &Poly1305{}
	// Move `inner` into `poc`, buffer included. A plain copy, `*inner`, does not build with
	// `-autofree`, because the type holds an array.
	unsafe {
		// the buffer that `poc` was made with
		poc.inner.free()
		vmemcpy(&poc.inner, inner, size)
	}
	// Overwrite what `inner` still holds: the key, and the reference to the buffer, so that nothing
	// releases the buffer through `inner`.
	mut left := unsafe { (&u8(inner)).vbytes(size) }
	subtle.secure_zero(mut left)
	$if !autofree {
		unsafe { free(inner) }
	}
	return poc
}

// update updates internal of Poly1305 state by message.
pub fn (mut po Poly1305) update(msg []u8) {
	po.inner.update(msg)
}

// verify verifies if the `tag` is a valid message authenticated code for current state of
// Poly1305 instance. Internally, it works on clone of the current instance.
pub fn (po Poly1305) verify(tag []u8) bool {
	return po.inner.verify(tag)
}

// finish finalizes the message authentication code calculation and stores the result into out.
// After calls this method, don't use the instance anymore to do most anything, but,
// you should reinitialize the instance with the new key with .`reinit` method instead.
pub fn (mut po Poly1305) finish(mut out []u8) {
	po.inner.finish(mut out)
}

// reinit reinitializes Poly1305 mac instance by resetting internal fields, and
// then reinit instance with the new key.
pub fn (mut po Poly1305) reinit(key []u8) {
	po.inner.reinit(key)
}
