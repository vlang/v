// Copyright (c) 2026 V language contributors. All rights reserved.
// Use of this source code is governed by an MIT license
// that can be found in the LICENSE file.

module age

// spec_identity is the example X25519 identity from the age specification.
const spec_identity = 'AGE-SECRET-KEY-1GFPYYSJZGFPYYSJZGFPYYSJZGFPYYSJZGFPYYSJZGFPYYSJZGFPQ4EGAEX'

// spec_recipient is the recipient corresponding to spec_identity.
const spec_recipient = 'age1zvkyg2lqzraa2lnjvqej32nkuu0ues2s82hzrye869xeexvn73equnujwj'

// make_plaintext returns deterministic plaintext of length n.
fn make_plaintext(n int) []u8 {
	mut out := []u8{len: n}
	for i in 0 .. n {
		out[i] = u8((i * 7 + 3) % 251)
	}
	return out
}

// decrypt_fails reports whether decryption with identity fails.
fn decrypt_fails(ciphertext []u8, identity string) bool {
	decrypt(ciphertext, [identity]) or { return true }
	return false
}

// decrypt_with_passphrase_fails reports whether decryption with passphrase fails.
fn decrypt_with_passphrase_fails(ciphertext []u8, passphrase string) bool {
	decrypt_with_passphrase(ciphertext, passphrase) or { return true }
	return false
}

// identity_to_recipient_fails reports whether identity conversion fails.
fn identity_to_recipient_fails(identity string) bool {
	identity_to_recipient(identity) or { return true }
	return false
}

// encrypt_fails reports whether encryption to recipient fails.
fn encrypt_fails(recipient string) bool {
	encrypt('data'.bytes(), [recipient]) or { return true }
	return false
}

// encrypt_without_recipients_fails reports whether encryption to nobody fails.
fn encrypt_without_recipients_fails() bool {
	encrypt('data'.bytes(), []) or { return true }
	return false
}

// decrypt_without_identities_fails reports whether decryption with no keys fails.
fn decrypt_without_identities_fails(ciphertext []u8) bool {
	decrypt(ciphertext, []) or { return true }
	return false
}

// test_spec_example checks the identity/recipient pair from the age spec.
fn test_spec_example() ! {
	assert identity_to_recipient(spec_identity)! == spec_recipient
}

// test_generated_key_encoding checks the case and prefixes of generated keys.
fn test_generated_key_encoding() ! {
	identity := generate_identity()!
	assert identity.starts_with('AGE-SECRET-KEY-1')
	recipient := identity_to_recipient(identity)!
	assert recipient.starts_with('age1')
}

// test_round_trip_single_recipient checks a basic encrypt/decrypt cycle.
fn test_round_trip_single_recipient() ! {
	identity := generate_identity()!
	recipient := identity_to_recipient(identity)!
	plaintext := make_plaintext(1024)
	ciphertext := encrypt(plaintext, [recipient])!
	assert ciphertext != plaintext
	assert decrypt(ciphertext, [identity])! == plaintext
}

// test_round_trip_multiple_recipients checks that every recipient can decrypt.
fn test_round_trip_multiple_recipients() ! {
	mut identities := []string{}
	mut recipients := []string{}
	for _ in 0 .. 3 {
		identity := generate_identity()!
		identities << identity
		recipients << identity_to_recipient(identity)!
	}
	plaintext := make_plaintext(1000)
	ciphertext := encrypt(plaintext, recipients)!
	assert ciphertext.bytestr().count('-> X25519') == recipients.len
	for identity in identities {
		assert decrypt(ciphertext, [identity])! == plaintext
	}
}

// test_stream_chunk_boundaries checks payloads around the 64 KiB chunk size.
fn test_stream_chunk_boundaries() ! {
	identity := generate_identity()!
	recipient := identity_to_recipient(identity)!
	for size in [0, 1, 65535, 65536, 65537, 131072, 200000] {
		plaintext := make_plaintext(size)
		ciphertext := encrypt(plaintext, [recipient])!
		assert decrypt(ciphertext, [identity])! == plaintext, 'failed for size ${size}'
	}
}

// test_passphrase_round_trip checks scrypt encryption and decryption.
fn test_passphrase_round_trip() ! {
	for passphrase in ['', 'password', 'correct horse battery staple'] {
		plaintext := make_plaintext(5000)
		ciphertext := encrypt_with_passphrase_work_factor(plaintext, passphrase, 10)!
		assert decrypt_with_passphrase(ciphertext, passphrase)! == plaintext
		assert decrypt_with_passphrase_fails(ciphertext, passphrase + 'x')
	}
}

// test_tamper_rejection checks that modified files do not decrypt.
fn test_tamper_rejection() ! {
	identity := generate_identity()!
	recipient := identity_to_recipient(identity)!
	ciphertext := encrypt(make_plaintext(1000), [recipient])!
	// A byte in the version line.
	mut version_tampered := ciphertext.clone()
	version_tampered[3] = version_tampered[3] ^ 1
	assert decrypt_fails(version_tampered, identity)
	// A byte in the header MAC.
	mac_start := ciphertext.bytestr().index('--- ') or { panic('no MAC line') }
	mut mac_tampered := ciphertext.clone()
	mac_tampered[mac_start + 10] = mac_tampered[mac_start + 10] ^ 1
	assert decrypt_fails(mac_tampered, identity)
	// A byte in the payload tag.
	mut payload_tampered := ciphertext.clone()
	payload_tampered[payload_tampered.len - 1] = payload_tampered[payload_tampered.len - 1] ^ 1
	assert decrypt_fails(payload_tampered, identity)
	// Truncation.
	assert decrypt_fails(ciphertext[..ciphertext.len - 1], identity)
	// A different identity.
	other := generate_identity()!
	assert decrypt_fails(ciphertext, other)
}

// test_invalid_keys checks that malformed identity and recipient strings
// are rejected.
fn test_invalid_keys() ! {
	for identity in ['', 'nope', spec_recipient,
		'age1qqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqq'] {
		assert identity_to_recipient_fails(identity), 'accepted identity: ${identity}'
	}
	// Bad checksum.
	bad_checksum := spec_identity[..spec_identity.len - 1] + 'Q'
	assert identity_to_recipient_fails(bad_checksum)
	// Mixed case.
	mixed_case := spec_identity[..10].to_lower() + spec_identity[10..]
	assert identity_to_recipient_fails(mixed_case)
	// Valid bech32 but not a 32-byte key.
	short_key := bech32_encode(bech32_hrp_recipient, convert_bits([]u8{len: 31}, 8, 5,
		true)!)
	assert identity_to_recipient_fails(short_key)
	for recipient in ['', 'nope', spec_identity,
		'age1bqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqqq'] {
		assert encrypt_fails(recipient), 'accepted recipient: ${recipient}'
	}
}

// test_empty_arguments checks that empty recipient or identity lists are rejected.
fn test_empty_arguments() ! {
	identity := generate_identity()!
	recipient := identity_to_recipient(identity)!
	ciphertext := encrypt('data'.bytes(), [recipient])!
	assert encrypt_without_recipients_fails()
	assert decrypt_without_identities_fails(ciphertext)
}

// test_armor_round_trip checks ASCII armor encoding and decoding.
fn test_armor_round_trip() ! {
	identity := generate_identity()!
	recipient := identity_to_recipient(identity)!
	plaintext := make_plaintext(777)
	ciphertext := encrypt(plaintext, [recipient])!
	armored := armor(ciphertext)
	assert armored.starts_with(armor_header + '\n')
	assert armored.ends_with(armor_footer + '\n')
	assert dearmor(armored)! == ciphertext
	assert decrypt(dearmor(armored)!, [identity])! == plaintext
}

// test_short_identity_rejected checks that an X25519 identity that is not 32
// bytes is rejected.
fn test_short_identity_rejected() ! {
	short := bech32_encode(bech32_hrp_identity, convert_bits([]u8{len: 16}, 8, 5, true)!).to_upper()
	assert identity_to_recipient_fails(short)
}

fn test_scrypt_work_factor_respects_buffer_limit() ! {
	assert parse_work_factor('20')! == 20
	for factor in [21, 22] {
		if _ := parse_work_factor(factor.str()) {
			assert false, 'accepted a work factor that exceeds the scrypt buffer limit'
		}
		if _ := encrypt_with_passphrase_work_factor([], 'example', factor) {
			assert false, 'accepted an unsupported work factor'
		} else {
			assert err.msg().contains('work factor')
		}
	}
}
