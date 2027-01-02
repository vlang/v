module argon2

// Crafted PHC strings with excessive time or memory must be rejected during
// decoding, before derive_key allocates blocks or runs passes.
fn test_decode_hash_rejects_excessive_verify_params() {
	salt_b64 := 'B'.repeat(22)
	digest_b64 := 'A'.repeat(43)
	for encoded in [
		'\$argon2id\$v=19\$m=32,t=11,p=1\$${salt_b64}\$${digest_b64}',
		'\$argon2id\$v=19\$m=999999,t=1,p=1\$${salt_b64}\$${digest_b64}',
	] {
		decode_hash(encoded) or {
			assert err.msg().contains('limit'), err.msg()
			continue
		}
		assert false, 'expected decode_hash to reject excessive parameters: ${encoded}'
	}
}

fn test_compare_hash_and_password_rejects_excessive_time() {
	encoded := '\$argon2id\$v=19\$m=32,t=11,p=1\$${'B'.repeat(22)}\$${'A'.repeat(43)}'
	compare_hash_and_password('password'.bytes(), encoded.bytes()) or {
		assert err.msg().contains('limit'), err.msg()
		return
	}
	assert false, 'expected compare_hash_and_password to reject excessive time'
}
