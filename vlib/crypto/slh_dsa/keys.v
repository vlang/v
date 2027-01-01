module slh_dsa

// PrivateKey wraps a Pure-V FIPS 205 SLH-DSA keypair across all 12 standardized
// parameter sets with zero `-lcrypto` linkage.
pub struct PrivateKey {
	kind Kind
mut:
	pure  PurePrivateKey
	freed bool
}

// PublicKey wraps a Pure-V FIPS 205 SLH-DSA verification key across all 12 standardized
// parameter sets with zero `-lcrypto` linkage.
pub struct PublicKey {
	kind Kind
	pure PurePublicKey
}

// has_openssl_provider returns false in default Pure-V builds (zero `-lcrypto` linkage).
pub fn has_openssl_provider() bool {
	return false
}

// is_available returns false for the optional OpenSSL 3.5+ FFI provider in default Pure-V builds.
// Use `is_pure_v_available()` or `is_kind_available(kind)` to check Pure-V support.
pub fn is_available() bool {
	return false
}

// is_kind_available returns true for all 12 standardized FIPS 205 SLH-DSA parameter sets in Pure V.
pub fn is_kind_available(kind Kind) bool {
	return kind.is_pure_v_supported()
}

// provider_name returns the active SLH-DSA backend identifier (`pure-v-fips205`).
pub fn provider_name() string {
	return 'pure-v-fips205'
}

// generate creates a Pure-V SLH-DSA keypair for any of the 12 standardized FIPS 205 variants.
pub fn generate(kind Kind) !PrivateKey {
	pure := pure_generate(kind)!
	return PrivateKey{
		kind: kind
		pure: pure
	}
}

// from_seed deterministically derives a Pure-V SLH-DSA keypair from `3 * n` seed bytes.
pub fn from_seed(seed []u8, kind Kind) !PrivateKey {
	pure := pure_from_seed(seed, kind)!
	return PrivateKey{
		kind: kind
		pure: pure
	}
}

// private_key_from_bytes decodes a `4 * n` byte Pure-V SLH-DSA private key.
pub fn private_key_from_bytes(raw []u8, kind Kind) !PrivateKey {
	pure := pure_private_key_from_bytes(raw, kind)!
	return PrivateKey{
		kind: kind
		pure: pure
	}
}

// public_key_from_bytes decodes a `2 * n` byte Pure-V SLH-DSA public key.
pub fn public_key_from_bytes(raw []u8, kind Kind) !PublicKey {
	pure := pure_public_key_from_bytes(raw, kind)!
	return PublicKey{
		kind: kind
		pure: pure
	}
}

// kind returns the SLH-DSA parameter set for this key handle.
pub fn (sk &PrivateKey) kind() Kind {
	return sk.kind
}

// public_key returns the corresponding verification key.
pub fn (sk &PrivateKey) public_key() !PublicKey {
	if sk.freed {
		return error('slhdsa: private key has been zeroized')
	}
	pure := sk.pure.public_key()!
	return PublicKey{
		kind: sk.kind
		pure: pure
	}
}

// bytes returns the encoded private key (4 * n bytes).
pub fn (sk &PrivateKey) bytes() ![]u8 {
	if sk.freed {
		return error('slhdsa: private key has been zeroized')
	}
	return sk.pure.bytes()
}

// sign signs `msg` using the Pure-V FIPS 205 provider.
pub fn (sk &PrivateKey) sign(msg []u8, opts SignerOpts) ![]u8 {
	if sk.freed {
		return error('slhdsa: private key has been zeroized')
	}
	return sk.pure.sign(msg, opts)
}

// verify verifies `sig` over `msg` using the Pure-V FIPS 205 provider.
pub fn (sk &PrivateKey) verify(sig []u8, msg []u8, opts SignerOpts) !bool {
	if sk.freed {
		return error('slhdsa: private key has been zeroized')
	}
	return sk.pure.verify(sig, msg, opts)
}

// free zeroizes the Pure-V private key material.
pub fn (mut sk PrivateKey) free() {
	if sk.freed {
		return
	}
	sk.pure.zeroize()
	sk.freed = true
}

// kind returns the SLH-DSA parameter set for this public key handle.
pub fn (pk &PublicKey) kind() Kind {
	return pk.kind
}

// bytes returns the encoded public key (2 * n bytes).
pub fn (pk &PublicKey) bytes() []u8 {
	return pk.pure.bytes()
}

// verify verifies `sig` over `msg` using the Pure-V FIPS 205 provider.
pub fn (pk &PublicKey) verify(sig []u8, msg []u8, opts SignerOpts) !bool {
	return pk.pure.verify(sig, msg, opts)
}

// free is a no-op for Pure-V public keys.
pub fn (mut pk PublicKey) free() {}
