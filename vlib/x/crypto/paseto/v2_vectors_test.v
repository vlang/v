module paseto

import crypto.ed25519
import encoding.hex
import json2
import os

// V2Vector is one entry of the official PASETO v2 test-vector file.
struct V2Vector {
	name               string
	expect_fail        bool @[json: 'expect-fail']
	nonce              ?string
	key                ?string
	token              string
	payload            ?string
	footer             string
	implicit_assertion string  @[json: 'implicit-assertion']
	public_key         ?string @[json: 'public-key']
	secret_key         ?string @[json: 'secret-key']
}

// V2VectorFile is the official PASETO v2 test-vector file.
struct V2VectorFile {
	name  string
	tests []V2Vector
}

fn load_v2_vectors() !V2VectorFile {
	path := os.join_path(os.dir(@FILE), 'testdata', 'v2.json')
	return json2.decode[V2VectorFile](os.read_file(path)!)
}

fn test_official_v2_vectors() ! {
	vectors := load_v2_vectors()!
	assert vectors.tests.len == 15
	for vector in vectors.tests {
		// implicit-assertion is a v3/v4 feature. v2 has no implicit assertions,
		// so the field is deliberately discarded here; its values are either
		// "discarded-anyway" or only meaningful to other protocol versions.
		if vector.token.starts_with('v2.local.') {
			check_local_vector(vector)!
		} else if vector.token.starts_with('v2.public.') {
			check_public_vector(vector)!
		} else {
			// 2-F-3 is a v1.local token: the fixed v2 header must reject it.
			key := hex.decode(vector.key or { '' })!
			if _ := decrypt_local(vector.token, key) {
				assert false, '${vector.name}: accepted a non-v2 token'
			} else {
				assert err.msg().contains('expected header "v2.local."')
			}
		}
	}
}

fn check_local_vector(vector V2Vector) ! {
	if vector.expect_fail {
		if key := vector.key {
			if _ := decrypt_local(vector.token, hex.decode(key)!) {
				assert false, '${vector.name}: expected decryption to fail'
			}
		} else {
			// 2-F-1 supplies public keys only. It must fail both as a local
			// token (wrong key) and as a public token (wrong purpose).
			public_key := hex.decode(vector.public_key or { '' })!
			if _ := verify_public(vector.token, public_key) {
				assert false, '${vector.name}: expected public verification to fail'
			}
			if _ := decrypt_local(vector.token, []u8{len: local_key_size}) {
				assert false, '${vector.name}: expected decryption to fail'
			}
		}
		return
	}
	key := hex.decode(vector.key or { panic('${vector.name}: missing key') })!
	expected_payload := (vector.payload or { '' }).bytes()
	expected_footer := vector.footer.bytes()

	raw := decrypt_local(vector.token, key)!
	assert raw.payload == expected_payload, '${vector.name}: payload mismatch'
	assert raw.footer == expected_footer, '${vector.name}: footer mismatch'

	// Re-encrypt deterministically. The vector "nonce" is the random seed that
	// the v2 spec hashes with BLAKE2b over the message; deriving it again must
	// reproduce the token byte for byte.
	seed := hex.decode(vector.nonce or { panic('${vector.name}: missing nonce') })!
	nonce := derive_nonce(raw.payload, seed)!
	rebuilt := encrypt_local_with_nonce(raw.payload, key, expected_footer, nonce)!
	assert rebuilt == vector.token, '${vector.name}: re-encryption mismatch'
}

fn check_public_vector(vector V2Vector) ! {
	public_key := if encoded := vector.public_key {
		hex.decode(encoded)!
	} else {
		// 2-F-2 provides no keys: an expect-fail token must not verify with any key.
		[]u8{len: ed25519.public_key_size}
	}
	if vector.expect_fail {
		if _ := verify_public(vector.token, public_key) {
			assert false, '${vector.name}: expected verification to fail'
		}
		return
	}
	expected_payload := (vector.payload or { '' }).bytes()
	expected_footer := vector.footer.bytes()

	raw := verify_public(vector.token, public_key)!
	assert raw.payload == expected_payload, '${vector.name}: payload mismatch'
	assert raw.footer == expected_footer, '${vector.name}: footer mismatch'

	// Ed25519 signatures are deterministic, so signing must reproduce the token.
	secret_key := hex.decode(vector.secret_key or { panic('${vector.name}: missing secret key') })!
	rebuilt := sign_public_raw(raw.payload, secret_key, expected_footer)!
	assert rebuilt == vector.token, '${vector.name}: re-signing mismatch'
}
