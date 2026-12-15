module mlkem

// q is the ML-KEM prime modulus (3329).
pub const q = 3329

// n is the polynomial ring degree (256).
pub const n = 256

// shared_secret_size is the fixed 32-byte ML-KEM shared secret length.
pub const shared_secret_size = 32

// seed_d_size is the 32-byte d seed length for key generation.
pub const seed_d_size = 32

// seed_z_size is the 32-byte z rejection-seed length for key generation.
pub const seed_z_size = 32

// encaps_random_size is the 32-byte randomness length for encapsulation.
pub const encaps_random_size = 32

// ek_size_512 is the encapsulation key size in bytes for ML-KEM-512.
pub const ek_size_512 = 800

// ek_size_768 is the encapsulation key size in bytes for ML-KEM-768.
pub const ek_size_768 = 1184

// ek_size_1024 is the encapsulation key size in bytes for ML-KEM-1024.
pub const ek_size_1024 = 1568

// dk_size_512 is the decapsulation key size in bytes for ML-KEM-512.
pub const dk_size_512 = 1632

// dk_size_768 is the decapsulation key size in bytes for ML-KEM-768.
pub const dk_size_768 = 2400

// dk_size_1024 is the decapsulation key size in bytes for ML-KEM-1024.
pub const dk_size_1024 = 3168

// ct_size_512 is the ciphertext size in bytes for ML-KEM-512.
pub const ct_size_512 = 768

// ct_size_768 is the ciphertext size in bytes for ML-KEM-768.
pub const ct_size_768 = 1088

// ct_size_1024 is the ciphertext size in bytes for ML-KEM-1024.
pub const ct_size_1024 = 1568

// Kind identifies a standardized FIPS 203 ML-KEM parameter set.
pub enum Kind {
	ml_kem_512
	ml_kem_768
	ml_kem_1024
}

struct Params {
	k    int
	eta1 int
	eta2 int
	du   int
	dv   int
}

const params_512 = Params{
	k:    2
	eta1: 3
	eta2: 2
	du:   10
	dv:   4
}

const params_768 = Params{
	k:    3
	eta1: 2
	eta2: 2
	du:   10
	dv:   4
}

const params_1024 = Params{
	k:    4
	eta1: 2
	eta2: 2
	du:   11
	dv:   5
}

fn (k Kind) params() Params {
	return match k {
		.ml_kem_512 { params_512 }
		.ml_kem_768 { params_768 }
		.ml_kem_1024 { params_1024 }
	}
}

// public_key_size returns the encapsulation key byte length for this parameter set.
pub fn (k Kind) public_key_size() int {
	p := k.params()
	return 384 * p.k + 32
}

// encapsulation_key_size returns the encapsulation key byte length for this parameter set.
pub fn (k Kind) encapsulation_key_size() int {
	return k.public_key_size()
}

// decapsulation_key_size returns the decapsulation key byte length for this parameter set.
pub fn (k Kind) decapsulation_key_size() int {
	p := k.params()
	return 768 * p.k + 96
}

// ciphertext_size returns the ciphertext byte length for this parameter set.
pub fn (k Kind) ciphertext_size() int {
	p := k.params()
	return 32 * (p.du * p.k + p.dv)
}

// name returns the canonical FIPS 203 algorithm name.
pub fn (k Kind) name() string {
	return match k {
		.ml_kem_512 { 'ML-KEM-512' }
		.ml_kem_768 { 'ML-KEM-768' }
		.ml_kem_1024 { 'ML-KEM-1024' }
	}
}
