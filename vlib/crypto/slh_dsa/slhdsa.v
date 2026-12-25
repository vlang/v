module slh_dsa

// max_context_len is the FIPS 205 maximum context string length (255 bytes).
pub const max_context_len = 255

// Kind selects one of the 12 standardized FIPS 205 SLH-DSA parameter sets.
pub enum Kind {
	sha2_128s
	sha2_128f
	sha2_192s
	sha2_192f
	sha2_256s
	sha2_256f
	shake_128s
	shake_128f
	shake_192s
	shake_192f
	shake_256s
	shake_256f
}

// ParamInfo describes the standardized sizes and security parameters of a FIPS 205 SLH-DSA variant.
pub struct ParamInfo {
pub:
	kind            Kind
	name            string
	n_bytes         int
	seed_size       int
	public_key_size int
	secret_key_size int
	signature_size  int
}

// SignerOpts configures SLH-DSA signing and verification options.
@[params]
pub struct SignerOpts {
pub:
	context       string
	deterministic bool
}

// name returns the canonical FIPS 205 algorithm name.
pub fn (k Kind) name() string {
	return match k {
		.sha2_128s { 'SLH-DSA-SHA2-128s' }
		.sha2_128f { 'SLH-DSA-SHA2-128f' }
		.sha2_192s { 'SLH-DSA-SHA2-192s' }
		.sha2_192f { 'SLH-DSA-SHA2-192f' }
		.sha2_256s { 'SLH-DSA-SHA2-256s' }
		.sha2_256f { 'SLH-DSA-SHA2-256f' }
		.shake_128s { 'SLH-DSA-SHAKE-128s' }
		.shake_128f { 'SLH-DSA-SHAKE-128f' }
		.shake_192s { 'SLH-DSA-SHAKE-192s' }
		.shake_192f { 'SLH-DSA-SHAKE-192f' }
		.shake_256s { 'SLH-DSA-SHAKE-256s' }
		.shake_256f { 'SLH-DSA-SHAKE-256f' }
	}
}

// param_info returns standardized FIPS 205 key, seed, and signature byte sizes for `k`.
pub fn (k Kind) param_info() ParamInfo {
	return match k {
		.sha2_128s { ParamInfo{k, k.name(), 16, 48, 32, 64, 7856} }
		.sha2_128f { ParamInfo{k, k.name(), 16, 48, 32, 64, 17088} }
		.sha2_192s { ParamInfo{k, k.name(), 24, 72, 48, 96, 16224} }
		.sha2_192f { ParamInfo{k, k.name(), 24, 72, 48, 96, 35664} }
		.sha2_256s { ParamInfo{k, k.name(), 32, 96, 64, 128, 29792} }
		.sha2_256f { ParamInfo{k, k.name(), 32, 96, 64, 128, 49856} }
		.shake_128s { ParamInfo{k, k.name(), 16, 48, 32, 64, 7856} }
		.shake_128f { ParamInfo{k, k.name(), 16, 48, 32, 64, 17088} }
		.shake_192s { ParamInfo{k, k.name(), 24, 72, 48, 96, 16224} }
		.shake_192f { ParamInfo{k, k.name(), 24, 72, 48, 96, 35664} }
		.shake_256s { ParamInfo{k, k.name(), 32, 96, 64, 128, 29792} }
		.shake_256f { ParamInfo{k, k.name(), 32, 96, 64, 128, 49856} }
	}
}

// public_key_size returns the encoded public key size in bytes (2 * n).
pub fn (k Kind) public_key_size() int {
	return k.param_info().public_key_size
}

// private_key_size returns the encoded private key size in bytes (4 * n).
pub fn (k Kind) private_key_size() int {
	return k.param_info().secret_key_size
}

// signature_size returns the encoded signature size in bytes.
pub fn (k Kind) signature_size() int {
	return k.param_info().signature_size
}

// seed_size returns the required seed size in bytes (3 * n).
pub fn (k Kind) seed_size() int {
	return k.param_info().seed_size
}

// validate_context ensures `context` does not exceed FIPS 205's 255-byte limit.
pub fn validate_context(context string) ! {
	if context.len > max_context_len {
		return error('slhdsa: context length ${context.len} exceeds FIPS 205 maximum ${max_context_len}')
	}
}
