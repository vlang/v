// Copyright (c) 2026 blackshirt.
//
// RSA tests: PKCS #1 RSAPublicKey decode against hand-built DER, plus verify
// paths for PKCS1-v1_5 and PSS. Every malformed key shape must reject.
module pki

import crypto.sha256
import encoding.hex

// rsa_seq concatenates the given child TLV byte arrays and wraps them in a
// short-form DER SEQUENCE (tag 0x30). Every fixture here stays under 128 bytes,
// so a single length octet suffices. It exists because V rejects `[]u8 + []u8`
// concatenation of these literals; appending via `<<` is the portable form.
fn rsa_seq(parts [][]u8) []u8 {
	mut body := []u8{}
	for p in parts {
		body << p
	}
	mut der := []u8{}
	der << u8(0x30)
	der << u8(body.len)
	der << body
	return der
}

fn test_parse_rsa_public_key_valid() ! {
	// SEQUENCE { INTEGER n=0x00ABCD, INTEGER e=65537 (0x010001) }.
	n_int := [u8(0x02), 0x03, 0x00, 0xab, 0xcd]
	e_int := [u8(0x02), 0x03, 0x01, 0x00, 0x01]
	der := rsa_seq([n_int, e_int])

	k := parse_rsa_public_key(der)!
	assert k.e == 65537
	// The leading 0x00 sign byte must be stripped, leaving a 2-byte modulus.
	assert k.size_bytes == 2
}

fn test_parse_rsa_public_key_rejects_non_sequence() ! {
	// The outer element must be a SEQUENCE (0x30); an INTEGER (0x02) is refused.
	parse_rsa_public_key([u8(0x02), 0x01, 0x05]) or {
		assert err.msg().contains('expected SEQUENCE')
		return
	}
	assert false
}

fn test_parse_rsa_public_key_rejects_too_few_elements() ! {
	// A SEQUENCE holding a single INTEGER is not a valid RSAPublicKey.
	one := [u8(0x02), 0x01, 0x05]
	der := rsa_seq([one])
	parse_rsa_public_key(der) or {
		assert err.msg().contains('invalid RSAPublicKey sequence length')
		return
	}
	assert false
}

fn test_parse_rsa_public_key_rejects_empty_modulus() ! {
	// n = INTEGER 0x00 strips its sign byte down to an empty modulus.
	n_int := [u8(0x02), 0x01, 0x00]
	e_int := [u8(0x02), 0x01, 0x01]
	der := rsa_seq([n_int, e_int])
	parse_rsa_public_key(der) or {
		assert err.msg().contains('empty modulus')
		return
	}
	assert false
}

fn test_parse_rsa_public_key_rejects_zero_exponent() ! {
	// e = 0 is invalid even when the modulus itself parses.
	n_int := [u8(0x02), 0x01, 0x07]
	e_int := [u8(0x02), 0x01, 0x00]
	der := rsa_seq([n_int, e_int])
	parse_rsa_public_key(der) or {
		assert err.msg().contains('exponent must be non-zero')
		return
	}
	assert false
}

fn test_parse_rsa_public_key_rejects_degenerate_exponent() ! {
	// e = 1 makes RSAVP1 the identity (m = s^1 mod n = s), so any key-length
	// byte string would "verify" — a universal forgery, hence refused.
	n_int := [u8(0x02), 0x01, 0x07]
	e_int := [u8(0x02), 0x01, 0x01]
	der := rsa_seq([n_int, e_int])
	parse_rsa_public_key(der) or {
		assert err.msg().contains('exponent 1 is degenerate')
		return
	}
	assert false
}

fn test_parse_rsa_public_key_rejects_even_exponent() ! {
	// RFC 8017 §5: the RSA public exponent must be odd; e=2 (and any other
	// even value) lives in a small multiplicative subgroup mod n and would
	// halve the effective security of every signature checked with the key.
	n_int := [u8(0x02), 0x01, 0x07]
	e_int := [u8(0x02), 0x01, 0x02]
	der := rsa_seq([n_int, e_int])
	parse_rsa_public_key(der) or {
		assert err.msg().contains('must be odd')
		return
	}
	assert false
}

fn test_parse_rsa_public_key_rejects_oversized_exponent() ! {
	// A 9-byte exponent overflows the u64 accumulator and must be rejected.
	n_int := [u8(0x02), 0x01, 0x07]
	e_int := [u8(0x02), 0x09, 0x01, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00]
	der := rsa_seq([n_int, e_int])
	parse_rsa_public_key(der) or {
		assert err.msg().contains('exponent exceeds 64 bits')
		return
	}
	assert false
}

fn test_digest_bytes_known_answers() ! {
	// SHA-256("abc") is a fixed published value; pins digest_bytes' routing.
	assert hex.encode(digest_bytes('sha256', 'abc'.bytes())!) == 'ba7816bf8f01cfea414140de5dae2223b00361a396177a9cb410ff61f20015ad'
	// The other selectors must yield their correct output length.
	assert digest_bytes('sha384', 'abc'.bytes())!.len == 48
	assert digest_bytes('sha512', 'abc'.bytes())!.len == 64
	// Any other name is unsupported.
	digest_bytes('md5', 'abc'.bytes()) or {
		assert err.msg().contains('unsupported digest')
		return
	}
	assert false
}

fn test_mgf1_framing_and_truncation() ! {
	seed := 'seed'.bytes()
	// MGF1's first block is Hash(seed || 0x00000000): a big-endian counter appended
	// to the seed. Reconstructing it independently confirms the counter endianness
	// and concatenation order that RSA-PSS mask generation relies on.
	mut b0_in := seed.clone()
	b0_in << [u8(0), 0x00, 0x00, 0x00]
	b0 := sha256.sum256(b0_in)
	// A mask_len of exactly one digest length returns that block verbatim...
	assert mgf1(seed, 32, sha256.sum256) == b0
	// ...and a shorter request truncates it.
	assert mgf1(seed, 16, sha256.sum256) == b0[..16]
	// A longer request spans a second block (counter = 1) while keeping total length.
	mut b1_in := seed.clone()
	b1_in << [u8(0), 0x00, 0x00, 0x01]
	b1 := sha256.sum256(b1_in)
	full := mgf1(seed, 40, sha256.sum256)
	assert full.len == 40
	assert full[..32] == b0
	assert full[32..] == b1[..8]
}

fn test_mgf1_for_selects_hash() ! {
	seed := 'seed'.bytes()
	// The sha256 branch must match MGF1 run directly under sum256.
	assert mgf1_for('sha256', seed, 20)! == mgf1(seed, 20, sha256.sum256)
	// An unknown digest is rejected.
	mgf1_for('bogus', seed, 20) or {
		assert err.msg().contains('unsupported digest')
		return
	}
	assert false
}

fn test_rsa_verify_raw_rejects_bad_length() ! {
	// A 2-byte modulus key: a signature of the wrong length is rejected before any
	// modular arithmetic (RFC 8017 §5.2.2 requires s be k octets).
	n_int := [u8(0x02), 0x03, 0x00, 0xab, 0xcd]
	e_int := [u8(0x02), 0x03, 0x01, 0x00, 0x01]
	der := rsa_seq([n_int, e_int])
	k := parse_rsa_public_key(der)!
	assert k.size_bytes == 2
	k.rsa_verify_raw([u8(0x01)]) or {
		assert err.msg().contains('does not match key size')
		return
	}
	assert false
}

fn test_rsa_verify_raw_rejects_out_of_range() ! {
	n_int := [u8(0x02), 0x03, 0x00, 0xab, 0xcd]
	e_int := [u8(0x02), 0x03, 0x01, 0x00, 0x01]
	der := rsa_seq([n_int, e_int])
	k := parse_rsa_public_key(der)!
	// s = 0xffff (65535) >= n = 0xabcd (43981); RSAVP1 requires s < n.
	k.rsa_verify_raw([u8(0xff), 0xff]) or {
		assert err.msg().contains('out of range')
		return
	}
	assert false
}

// rsa_long_form builds a SEQUENCE over long-form (>=128-byte) DER lengths. The
// short-form rsa_seq helper cannot encode a >127-byte body, and the oversized
// modulus test needs a 1025-byte modulus — exactly the shape a malicious cert
// would carry to make each RSA verification do a multi-megabit modexp.
fn rsa_long_form(n_content []u8, e_content []u8) []u8 {
	// INTEGER tag + long-form length + content, for the modulus and the exponent.
	mut n_tlv := []u8{}
	n_tlv << u8(0x02)
	n_tlv << u8(0x82)
	n_tlv << u8((n_content.len >> 8) & 0xff)
	n_tlv << u8(n_content.len & 0xff)
	n_tlv << n_content
	mut e_tlv := []u8{}
	e_tlv << u8(0x02)
	e_tlv << u8(0x03)
	e_tlv << e_content
	// Wrap both in a SEQUENCE with a long-form length.
	mut body := []u8{}
	body << n_tlv
	body << e_tlv
	mut der := []u8{}
	der << u8(0x30)
	der << u8(0x82)
	der << u8((body.len >> 8) & 0xff)
	der << u8(body.len & 0xff)
	der << body
	return der
}

fn test_parse_rsa_public_key_rejects_oversized_modulus() ! {
	// A 1025-byte modulus (8200 bits) exceeds the 1024-byte (8192-bit) ceiling.
	// Leading 0x7f keeps it positive without an ASN.1 sign byte, so size_bytes is
	// exactly 1025. Must be rejected before any verification work is possible.
	mut n_content := []u8{len: max_rsa_modulus_bytes + 1, init: 0x7f}
	n_content[0] = 0x7f
	e_content := [u8(0x01), 0x00, 0x01]
	der := rsa_long_form(n_content, e_content)
	parse_rsa_public_key(der) or {
		assert err.msg().contains('exceeds maximum supported')
		return
	}
	assert false
}

fn test_parse_rsa_public_key_accepts_modulus_at_ceiling() ! {
	// Exactly max_rsa_modulus_bytes must still parse — only strictly-larger is refused.
	n_content := []u8{len: max_rsa_modulus_bytes, init: 0x7f}
	e_content := [u8(0x01), 0x00, 0x01]
	der := rsa_long_form(n_content, e_content)
	k := parse_rsa_public_key(der)!
	assert k.size_bytes == max_rsa_modulus_bytes
	assert k.e == 65537
}

fn test_verify_pss_openssl_2049_bit_key() ! {
	// OpenSSL-generated RSA-PSS/SHA-256 signature with a 32-byte salt.
	// RFC 8017 §8.1.2 requires emLen = ceil((modBits - 1) / 8) = 256,
	// even though this 2049-bit key and its signature are 257 bytes long.
	der := hex.decode('3082010a0282010101d24965d0993e36a610f29347d72ede9338405bd0f5c2a3219734afab7fd44d02dba1cc58ed8ea8ec80512a778278fdfc6512f8c46e1f367b66f0782d8053ab3e8cf997b55b7332d54f59ec6f8d6f907e404695b211ef4a377e20d2b9ebf498204b3e0889692ddf13e507160adda1d903fec4699ecd3f84700deab9be26fcd104ed12cbec0734f6229be94293376556543fb401e532848fdf93483d079befcf13b4c3cae638015ea4dc4a139c629a0abed1ee73976ca8f4632acf313ebfa5648b3ce94d5db4bf7e43e666c7b95b88b660a38d5c227d5407e032c6580606a11520bd85cab74f0b9399f38e4e28139f9c2009430e4ef437e266c76fc85c8d7d9c770203010001')!
	sig := hex.decode('00c9f2b27f50d90190c655999e49d8d3298ad9c1ffbc86b6e690983e01bf92e7e3cbf439845d6ea2752bf5460de6dc55b895631731c62d807ed914e2185310368ab5cafdaa0448a0000369b070d8cec6925358d7beaaabbaffe327199ad71f5a939c07d0a9f356c7c6ee08e19f59b22c1dd29ccc65d47fb93342031fcd2e578450f5d5f859654bc30ea222b0df140f8d75f8011eac92cb132e3c52a1f460fa0e18657c7d2714bd3eca03cb087bf4c8613d9ebb0b2cd56120260ef5b6ce5ad719a6ff366f0578175af2689282796bdf35db3a5a7cce14ae8bfbbc819a833df19ac883c8faa70ad84ab575d31de1ff88a081bfb0656b1995a83cdae8af2c9f614185')!
	message := hex.decode('56205253412d50535320323034392d62697420696e7465726f7065726162696c6974792074657374')!
	k := parse_rsa_public_key(der)!
	assert k.modulus_bits == 2049
	assert sig.len == k.size_bytes
	assert k.verify_pss('sha256', sha256.sum256(message), sig)!
}
