module mlkem

import crypto.rand
import crypto.subtle

// EncapsulationKey holds a validated FIPS 203 ML-KEM encapsulation (public) key.
pub struct EncapsulationKey {
	kind      Kind
	raw       []u8
	validated bool
}

// DecapsulationKey holds a FIPS 203 ML-KEM decapsulation (private) key.
pub struct DecapsulationKey {
	kind Kind
mut:
	raw      []u8
	zeroized bool
}

// kind returns the ML-KEM parameter set of this encapsulation key.
pub fn (ek &EncapsulationKey) kind() Kind {
	return ek.kind
}

// bytes returns a copy of the encoded encapsulation key bytes.
pub fn (ek &EncapsulationKey) bytes() []u8 {
	return ek.raw.clone()
}

// equal returns true if both encapsulation keys have the same parameter set and bytes
// in constant time.
pub fn (ek &EncapsulationKey) equal(other &EncapsulationKey) bool {
	return ek.kind == other.kind && subtle.constant_time_compare(ek.raw, other.raw) == 1
}

// encapsulation_key_from_bytes validates and wraps an encoded FIPS 203 encapsulation key
// (FIPS 203 Section 7.2 type check + modulus check: every 12-bit coefficient < 3329).
pub fn encapsulation_key_from_bytes(kind Kind, raw []u8) !EncapsulationKey {
	p := kind.params()
	expected_len := 384 * p.k + 32
	if raw.len != expected_len {
		return error('mlkem: invalid encapsulation key length ${raw.len} for ${kind.name()}, expected ${expected_len}')
	}
	mut tmp := [256]i16{}
	for i in 0 .. p.k {
		byte_decode_12_checked_into(raw[384 * i..384 * (i + 1)], mut tmp)!
	}
	return EncapsulationKey{
		kind:      kind
		raw:       raw.clone()
		validated: true
	}
}

// kind returns the ML-KEM parameter set of this decapsulation key.
pub fn (dk &DecapsulationKey) kind() Kind {
	return dk.kind
}

// bytes returns a copy of the encoded decapsulation key bytes.
// Call `zeroize(mut b)` on the returned slice after serialization.
pub fn (dk &DecapsulationKey) bytes() []u8 {
	return dk.raw.clone()
}

// encapsulation_key extracts and validates the embedded encapsulation key from `dk`.
pub fn (dk &DecapsulationKey) encapsulation_key() !EncapsulationKey {
	if dk.zeroized {
		return error('mlkem: decapsulation key has been zeroized')
	}
	p := dk.kind.params()
	ek_start := 384 * p.k
	ek_end := 768 * p.k + 32
	if dk.raw.len != 768 * p.k + 96 {
		return error('mlkem: decapsulation key has been zeroized or has invalid length')
	}
	return encapsulation_key_from_bytes(dk.kind, dk.raw[ek_start..ek_end])
}

// zeroize securely wipes the decapsulation key material from memory.
pub fn (mut dk DecapsulationKey) zeroize() {
	if dk.zeroized {
		return
	}
	zeroize(mut dk.raw)
	dk.zeroized = true
}

// is_zeroized reports whether `zeroize` has been called on this decapsulation key.
pub fn (dk &DecapsulationKey) is_zeroized() bool {
	return dk.zeroized
}

// decapsulation_key_from_bytes validates and wraps an encoded FIPS 203 decapsulation key
// (FIPS 203 Section 7.3 length check + H(ek) hash consistency check + ek modulus check).
pub fn decapsulation_key_from_bytes(kind Kind, raw []u8) !DecapsulationKey {
	p := kind.params()
	expected_len := 768 * p.k + 96
	if raw.len != expected_len {
		return error('mlkem: invalid decapsulation key length ${raw.len} for ${kind.name()}, expected ${expected_len}')
	}
	ek_start := 384 * p.k
	ek_end := 768 * p.k + 32
	h_start := ek_end
	h_end := h_start + 32

	ek_bytes := raw[ek_start..ek_end]
	mut tmp := [256]i16{}
	for i in 0 .. p.k {
		byte_decode_12_checked_into(ek_bytes[384 * i..384 * (i + 1)], mut tmp)!
	}

	mut computed_h := [32]u8{}
	sha3_256_into(ek_bytes, mut computed_h[..])
	stored_h := raw[h_start..h_end]
	if subtle.constant_time_compare(computed_h[..], stored_h) != 1 {
		return error('mlkem: decapsulation key failed H(ek) consistency check')
	}
	return DecapsulationKey{
		kind: kind
		raw:  raw.clone()
	}
}

// keygen generates a fresh FIPS 203 ML-KEM keypair using `crypto.rand.bytes`.
pub fn keygen(kind Kind) !(EncapsulationKey, DecapsulationKey) {
	mut d := rand.bytes(seed_d_size)!
	mut z := rand.bytes(seed_z_size)!
	defer {
		zeroize(mut d)
		zeroize(mut z)
	}
	return keygen_derand(kind, d, z)
}

// keygen_derand deterministically derives an ML-KEM keypair from `(d, z)` per FIPS 203 Algorithm 16.
// WARNING: Intended ONLY for NIST ACVP/KAT verification and reproducible tests; production callers
// MUST use `keygen`.
pub fn keygen_derand(kind Kind, d []u8, z []u8) !(EncapsulationKey, DecapsulationKey) {
	if d.len != seed_d_size {
		return error('mlkem: invalid d seed length ${d.len}, expected ${seed_d_size}')
	}
	if z.len != seed_z_size {
		return error('mlkem: invalid z seed length ${z.len}, expected ${seed_z_size}')
	}
	p := kind.params()
	ek_pke, mut dk_pke := kpke_keygen(d, p)
	defer {
		zeroize(mut dk_pke)
	}
	mut h_ek := [32]u8{}
	sha3_256_into(ek_pke, mut h_ek[..])

	mut dk := []u8{cap: 768 * p.k + 96}
	dk << dk_pke
	dk << ek_pke
	dk << h_ek[..]
	dk << z

	ek := EncapsulationKey{
		kind:      kind
		raw:       ek_pke
		validated: true
	}
	dec_key := DecapsulationKey{
		kind: kind
		raw:  dk
	}
	return ek, dec_key
}

// encaps generates a fresh ciphertext and 32-byte shared secret for `ek` using `crypto.rand.bytes`
// (FIPS 203 Algorithm 20). Returns `(ciphertext, shared_secret)`.
pub fn encaps(ek &EncapsulationKey) !([]u8, []u8) {
	mut m := rand.bytes(encaps_random_size)!
	defer {
		zeroize(mut m)
	}
	return encaps_derand(ek, m)
}

// encaps_derand deterministically encapsulates using explicit randomness `m` per FIPS 203 Algorithm 17.
// WARNING: Intended ONLY for NIST ACVP/KAT verification and reproducible tests; production callers
// MUST use `encaps`.
pub fn encaps_derand(ek &EncapsulationKey, m []u8) !([]u8, []u8) {
	if m.len != encaps_random_size {
		return error('mlkem: invalid randomness length ${m.len}, expected ${encaps_random_size}')
	}
	p := ek.kind.params()
	if ek.raw.len != 384 * p.k + 32 {
		return error('mlkem: invalid encapsulation key length ${ek.raw.len}')
	}

	mut h_ek := [32]u8{}
	sha3_256_into(ek.raw, mut h_ek[..])
	mut kr := [64]u8{}
	sha3_512_pair(m, h_ek[..], mut kr)
	defer {
		zeroize_fixed64(mut kr)
	}

	k_shared := kr[..32].clone()
	r := unsafe { kr[32..64] }

	// Skip redundant ek modulus re-check when ek was already validated at construction.
	ct := kpke_encrypt_checked(ek.raw, m, r, p, !ek.validated)!
	return ct, k_shared
}

// decaps decapsulates `ciphertext` using `dk` per FIPS 203 Algorithm 18 / 21 with
// constant-time implicit rejection (no distinguishable failure oracle on ciphertext tampering).
pub fn decaps(dk &DecapsulationKey, ciphertext []u8) ![]u8 {
	if dk.zeroized {
		return error('mlkem: decapsulation key has been zeroized')
	}
	p := dk.kind.params()
	expected_dk_len := 768 * p.k + 96
	expected_ct_len := 32 * (p.du * p.k + p.dv)
	if dk.raw.len != expected_dk_len {
		return error('mlkem: invalid decapsulation key length ${dk.raw.len}, expected ${expected_dk_len}')
	}
	if ciphertext.len != expected_ct_len {
		return error('mlkem: invalid ciphertext length ${ciphertext.len}, expected ${expected_ct_len}')
	}

	dk_pke := dk.raw[..384 * p.k]
	ek_pke := dk.raw[384 * p.k..768 * p.k + 32]
	h_ek := dk.raw[768 * p.k + 32..768 * p.k + 64]
	z := dk.raw[768 * p.k + 64..768 * p.k + 96]

	mut m_prime := kpke_decrypt(dk_pke, ciphertext, p)
	mut kr := [64]u8{}
	sha3_512_pair(m_prime, h_ek, mut kr)

	k_prime := unsafe { kr[..32] }
	r_prime := unsafe { kr[32..64] }

	mut k_bar := [32]u8{}
	shake256_pair_into(z, ciphertext, mut k_bar[..])
	defer {
		zeroize(mut m_prime)
		zeroize_fixed64(mut kr)
		zeroize_fixed32(mut k_bar)
	}

	// `ek_pke` inside a validated `DecapsulationKey` has already passed modulus bounds.
	c_prime := kpke_encrypt_checked(ek_pke, m_prime, r_prime, p, false)!

	eq := subtle.constant_time_compare(ciphertext, c_prime)
	mut out := k_bar[..].clone()
	subtle.constant_time_copy(eq, mut out, k_prime)
	return out
}
