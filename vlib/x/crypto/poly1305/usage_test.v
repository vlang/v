module poly1305

import encoding.hex

// perform test for oneshot function for poly1305 mac creation and verifying it.
fn test_fn_create_and_verify_tag() ! {
	// Sample messages from RFC A.3 Test vector 2
	// set secure key
	key := hex.decode('0000000000000000000000000000000036e5f6b5c5e06070f0efca96227a863e')!
	// messages to be authenticated
	msg := 'Any submission to the IETF intended by the Contributor for publication as all or part of an IETF Internet-Draft or RFC and any statement made within the context of an IETF activity is considered an "IETF Contribution". Such statements include oral statements in IETF sessions, as well as written and electronic communications made at any time or place, which are addressed to'
		.bytes()

	// lets creates buffers output and build the tag
	mut out := []u8{len: tag_size}
	create_tag(mut out, msg, key)!
	// we have expected tag
	expected_tag := hex.decode('36e5f6b5c5e06070f0efca96227a863e')!
	assert out == expected_tag

	// lets assume we have a tag, and want to verify this
	status := verify_tag(expected_tag, msg, key)
	assert status == true
}

// perform test for instance based method.
fn test_create_and_verify_tag_with_poly1305_instance() ! {
	// Sample messages from RFC A.3 Test vector 2
	// set secure key
	key := hex.decode('0000000000000000000000000000000036e5f6b5c5e06070f0efca96227a863e')!
	// messages to be authenticated
	msg := 'Any submission to the IETF intended by the Contributor for publication as all or part of an IETF Internet-Draft or RFC and any statement made within the context of an IETF activity is considered an "IETF Contribution". Such statements include oral statements in IETF sessions, as well as written and electronic communications made at any time or place, which are addressed to'
		.bytes()

	// lets creates buffers output and build the tag
	mut out := []u8{len: tag_size}
	// we have expected tag
	expected_tag := hex.decode('36e5f6b5c5e06070f0efca96227a863e')!

	// create a new Poly1305 instance
	mut po := new(key)!
	po.update(msg)
	// you can check for the current state, we have expected tag
	// dont call .verify after calling .finish, when its happens,
	// you should reinit it with new key to make it usable.
	valid_current_tag := po.verify(expected_tag)
	assert valid_current_tag == true

	// after call to .finish, you should not use the instance
	po.finish(mut out)
	assert out == expected_tag
}

// In this test, we perform test for methods based Poly1305 instance in incremental manner,
// updates state by multiples block of messages by calling .update method of the Poly1305 instance
fn test_create_and_verify_tag_with_poly1305_instance_in_incremental_updates() ! {
	// Sample messages from RFC A.3 Test vector 2
	// set secure key
	key := hex.decode('0000000000000000000000000000000036e5f6b5c5e06070f0efca96227a863e')!
	// messages to be authenticated
	// msg := 'Any submission to the IETF intended by the Contributor for publication as all or part of an IETF Internet-Draft or RFC and any statement made within the context of an IETF activity is considered an "IETF Contribution". Such statements include oral statements in IETF sessions, as well as written and electronic communications made at any time or place, which are addressed to'
	//	.bytes()

	// we split above message to five msg block
	msg0 := 'Any submission to the IETF intended by the Contributor for publication as all '.bytes()
	msg1 := 'or part of an IETF Internet-Draft or RFC and any statement made within '.bytes()
	msg2 :=
		'the context of an IETF activity is considered an "IETF Contribution". Such statements '.bytes()
	msg3 := 'include oral statements in IETF sessions, as well as written and electronic '.bytes()
	msg4 := 'communications made at any time or place, which are addressed to'.bytes()
	// lets creates buffers output and build the tag
	mut out := []u8{len: tag_size}
	// we have expected tag
	expected_tag := hex.decode('36e5f6b5c5e06070f0efca96227a863e')!

	// create a new Poly1305 instance
	mut po := new(key)!
	po.update(msg0)
	po.update(msg1)
	po.update(msg2)
	po.update(msg3)
	po.update(msg4)
	// after call to .finish, you should not use the instance
	po.finish(mut out)
	assert out == expected_tag
}

// Clone tests use the RFC 8439 A.3 test vector 2 above and compare create_tag
// with incremental updates forked by clone.
//
// Clones retain independent buffers, so each side may continue absorbing after a fork.
// finish consumes its instance; use another clone when checking the same state twice.

// rfc8439_key is the one-time Poly1305 key from RFC 8439 A.3 test vector 2.
fn rfc8439_key() ![]u8 {
	return hex.decode('0000000000000000000000000000000036e5f6b5c5e06070f0efca96227a863e')!
}

// rfc8439_msg is the message RFC 8439 A.3 test vector 2 authenticates.
fn rfc8439_msg() []u8 {
	return 'Any submission to the IETF intended by the Contributor for publication as all or part of an IETF Internet-Draft or RFC and any statement made within the context of an IETF activity is considered an "IETF Contribution". Such statements include oral statements in IETF sessions, as well as written and electronic communications made at any time or place, which are addressed to'
		.bytes()
}

// rfc8439_tag is the tag RFC 8439 A.3 test vector 2 publishes for that message.
fn rfc8439_tag() ![]u8 {
	return hex.decode('36e5f6b5c5e06070f0efca96227a863e')!
}

// ladder_key is a 32 byte key whose clamped r half is non-zero, so the resulting
// tag does depend on the message. Its tag values are not published anywhere; they
// are measured with the oneshot create_tag in this file and reused, so every
// expectation here is a cross-check of clone against another entry point rather
// than a remembered constant.
//
// The r half of rfc8439_key clamps to zero, so that key tags every message with
// the same value — the s half alone — and would let every assertion in this file
// pass for the wrong reason.
fn ladder_key() ![]u8 {
	return hex.decode('01020304050607080000000000000000a0a1a2a3a4a5a6a7a8a9aaabacadaeaf')!
}

// ladder_msg is 85 bytes, so it crosses the 16-byte block boundary repeatedly and
// its final partial block is one byte long.
fn ladder_msg() []u8 {
	return 'Any submission to the IETF intended by the Contributor for publication as all or part'.bytes()
}

fn tag_of(msg []u8, key []u8) ![]u8 {
	mut out := []u8{len: 16}
	create_tag(mut out, msg, key)!
	return out
}

fn finish_of(mut po Poly1305) []u8 {
	mut out := []u8{len: 16}
	po.finish(mut out)
	return out
}

fn test_poly1305_clone_of_fresh_instance() ! {
	key := rfc8439_key()!
	mut po := new(key)!
	mut cl := po.clone()

	// Both are the tag of the empty message, which for that key is the s half
	// itself, and which RFC 8439 A.3 test vector 2 happens to publish.
	assert finish_of(mut cl) == rfc8439_tag()!
	assert finish_of(mut po.clone()) == rfc8439_tag()!
	assert finish_of(mut po.clone()) == tag_of([]u8{}, key)!
}

// The clone absorbs the whole message from the forked state across block boundaries.
fn test_poly1305_clone_absorbs_from_the_fork() ! {
	key := ladder_key()!
	msg := ladder_msg()

	for n in [0, 1, 8, 15, 16, 17, 31, 32, 33, 64] {
		full := tag_of(msg, key)!

		mut po := new(key)!
		po.update(msg[..n])
		mut cl := po.clone()
		cl.update(msg[n..])

		assert finish_of(mut cl) == full, 'clone finished the whole message after ${n} bytes'
	}
}

// The parent finishes the message; the clone is left alone afterwards.
fn test_poly1305_clone_leaves_the_parent_intact() ! {
	key := ladder_key()!
	msg := ladder_msg()

	for n in [0, 1, 8, 15, 16, 17, 31, 32, 33, 64] {
		full := tag_of(msg, key)!

		mut po := new(key)!
		po.update(msg[..n])
		_ := po.clone()
		po.update(msg[n..])

		assert finish_of(mut po) == full, 'parent finished after absorbing from ${n} bytes'
	}
}

// The published vector, reached through a fork at the midpoint rather than in one
// update. The clone then finishes independently.
fn test_poly1305_clone_converges_on_published_vector() ! {
	key := rfc8439_key()!
	msg := rfc8439_msg()

	half := msg.len / 2
	mut po := new(key)!
	po.update(msg[..half])
	mut cl := po.clone()
	cl.update(msg[half..])

	assert finish_of(mut cl) == rfc8439_tag()!, 'clone tag after a fork at the midpoint'
}

// verify() works on a copy of the instance and does not consume it, so a clone
// taken before verification still verifies, and still finishes afterwards.
fn test_poly1305_clone_preserves_verify() ! {
	key := ladder_key()!
	msg := ladder_msg()
	tag := tag_of(msg, key)!

	mut po := new(key)!
	po.update(msg)
	mut cl := po.clone()
	assert cl.verify(tag)
	assert po.verify(tag), 'verify consumed the instance it was called on'

	assert finish_of(mut cl) == tag

	// A wrong tag must not verify, whichever instance it is checked against.
	mut bad := tag.clone()
	bad[0] ^= 0xff
	mut fresh := new(key)!
	fresh.update(msg)
	assert !fresh.verify(bad)
	fresh_clone := fresh.clone()
	assert !fresh_clone.verify(bad)
}

// A double fork. The clone of the clone finishes from the state it captured,
// which is the prefix the chain has absorbed.
fn test_poly1305_clone_of_clone() ! {
	key := ladder_key()!
	msg := ladder_msg()

	mut a := new(key)!
	a.update(msg[..8])
	mut b := a.clone()
	a.update(msg[8..16])
	mut c := b.clone()

	// c holds 8 bytes; finishing it from there is safe because neither side
	// has absorbed anything more.
	assert finish_of(mut c) == tag_of(msg[..8], key)!, 'clone of clone'
}

fn test_poly1305_clone_has_an_independent_buffer() ! {
	key := ladder_key()!
	msg := ladder_msg()

	// Interleaving writes on both sides must preserve the complete message.
	for n in [0, 8, 16] {
		full := tag_of(msg, key)!

		mut po := new(key)!
		po.update(msg[..n])
		mut cl := po.clone()
		po.update(msg[n..])
		cl.update(msg[n..])

		parent := finish_of(mut po)
		clone := finish_of(mut cl)
		assert parent == full, 'parent after a fork at ${n} bytes'
		assert clone == full, 'clone after a fork at ${n} bytes'
	}
}

fn ci_tag(msg []u8, key []u8) []u8 {
	mut po := new(key) or { panic(err) }
	po.update(msg)
	mut out := []u8{len: 16}
	po.finish(mut out)
	return out
}

// clone must produce an independent state, not a second handle on the same
// one. `buffer` is a V array, so copying the struct field copies the array
// header and the two instances alias one allocation: each `update` appends
// at the other's `leftover` offset over the other's bytes, and `finish`'s
// reset zeroes the buffer out from under whichever finishes second.
//
// Fork, absorb the SAME remainder on both sides, and both must reach the tag
// of the whole message. Measured before the fix: the parent was right and the
// clone was not, at every fork point.
fn test_poly1305_clone_is_independent_of_its_parent() {
	key := [u8(0x85), 0xd6, 0xbe, 0x78, 0x57, 0x55, 0xc6, 0xe2, 0x47, 0x63, 0x92, 0x6b, 0xd9, 0x02,
		0xe7, 0x35, 0x47, 0x47, 0x24, 0x7b, 0x23, 0x9f, 0x03, 0xde, 0x22, 0x42, 0x9c, 0x29, 0x8c,
		0x0f, 0x87, 0x1b]
	msg := 'The quick brown fox jumps over the lazy dog, and the clone must not disturb the parent.'.bytes()
	full := ci_tag(msg, key)

	for n in [0, 1, 7, 16, 32] {
		mut parent := new(key) or { panic(err) }
		parent.update(msg[..n])
		mut clone := parent.clone()
		parent.update(msg[n..])
		clone.update(msg[n..])

		mut pout := []u8{len: 16}
		mut cout := []u8{len: 16}
		parent.finish(mut pout)
		clone.finish(mut cout)

		assert pout == full, 'fork at ${n}: parent tag does not match the whole message'
		assert cout == full, 'fork at ${n}: clone tag does not match the whole message'
	}
}

// A clone of an untouched instance must be indistinguishable from it, so
// authenticating the same message through either gives the same tag. This is
// the property a caller relying on clone() actually needs.
fn test_poly1305_clone_of_a_fresh_instance_matches_the_original() {
	key := [u8(0xee), 0xa6, 0xa7, 0x25, 0x1c, 0x1e, 0x72, 0x91, 0x6d, 0x11, 0xc2, 0xcb, 0x21, 0x4d,
		0x3c, 0x25, 0x25, 0x39, 0x12, 0x1d, 0x8e, 0x23, 0x4e, 0x65, 0x2d, 0x65, 0x1f, 0xa4, 0xc8,
		0xcf, 0xf8, 0x80]
	msg := 'Any submission to the IETF intended by the Contributor for publication as all or part of an IETF Internet-Draft or RFC and any statement made within the context of an IETF activity is considered an "IETF Contribution". Such statements include oral statements in IETF sessions, as well as written and electronic communications made at any time or place, which are addressed to'.bytes()

	mut parent := new(key) or { panic(err) }
	mut clone := parent.clone()
	parent.update(msg)
	clone.update(msg)

	mut pout := []u8{len: 16}
	mut cout := []u8{len: 16}
	parent.finish(mut pout)
	clone.finish(mut cout)
	assert pout == cout
}

fn test_poly1305_clones_match_rfc8439_vector_at_every_offset() ! {
	// RFC 8439, section 2.5.2.
	key := hex.decode('85d6be7857556d337f4452fe42d506a80103808afb0db2fd4abff6af4149f51b')!
	msg := 'Cryptographic Forum Research Group'.bytes()
	tag := hex.decode('a8061dc1305136c6c22b8baf0c0127a9')!
	for n in 0 .. msg.len + 1 {
		mut parent := new(key)!
		parent.update(msg[..n])
		mut child := parent.clone()
		parent.update(msg[n..])
		child.update(msg[n..])
		mut a := []u8{len: 16}
		mut b := []u8{len: 16}
		if n % 2 == 0 {
			parent.finish(mut a)
			child.finish(mut b)
		} else {
			child.finish(mut b)
			parent.finish(mut a)
		}
		assert a == tag
		assert b == tag
	}
}
