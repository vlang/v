module x509

import crypto.ed25519

// SignFn signs DER-encoded to-be-signed bytes and returns the signature.
pub type SignFn = fn (data []u8) ![]u8

// SignatureAlgorithm is the signature scheme written into a CSR or certificate.
pub enum SignatureAlgorithm {
	ed25519
	ecdsa_with_sha256
	sha256_with_rsa
}

fn (algorithm SignatureAlgorithm) signature_oid() string {
	return match algorithm {
		.ed25519 { oid_ed25519 }
		.ecdsa_with_sha256 { oid_ecdsa_with_sha256 }
		.sha256_with_rsa { oid_sha256_with_rsa }
	}
}

// signature_parameters returns the AlgorithmIdentifier parameters TLV. Only
// RSA takes parameters (NULL); Ed25519 and ECDSA must omit them (RFC 8410, RFC 5758).
fn (algorithm SignatureAlgorithm) signature_parameters() []u8 {
	return match algorithm {
		.ed25519, .ecdsa_with_sha256 { []u8{} }
		.sha256_with_rsa { encode_tlv(tag_null, []u8{}) }
	}
}

fn (algorithm SignatureAlgorithm) key_oid() string {
	return match algorithm {
		.ed25519 { oid_ed25519 }
		.ecdsa_with_sha256 { oid_ec_public_key }
		.sha256_with_rsa { oid_rsa_encryption }
	}
}

// key_parameters returns the SubjectPublicKeyInfo algorithm parameters. The
// ECDSA helper assumes the NIST P-256 curve.
fn (algorithm SignatureAlgorithm) key_parameters() ![]u8 {
	return match algorithm {
		.ed25519 { []u8{} }
		.ecdsa_with_sha256 { encode_oid(oid_secp256r1)! }
		.sha256_with_rsa { encode_tlv(tag_null, []u8{}) }
	}
}

// Signer supplies the subject public key and signature operation used when
// building a certificate request or a self-signed certificate.
pub struct Signer {
pub:
	algorithm SignatureAlgorithm
	// public_key is the subjectPublicKey BIT STRING contents without the
	// unused-bits byte: 32 raw bytes for Ed25519, an uncompressed EC point for
	// ECDSA, or a DER RSAPublicKey for RSA.
	public_key []u8
	// sign_fn signs the DER bytes of a to-be-signed structure.
	sign_fn SignFn = unsafe { nil }
}

fn (signer Signer) validate() ! {
	if signer.sign_fn == unsafe { nil } {
		return error('x509: signer has no signing function')
	}
	if signer.public_key.len == 0 {
		return error('x509: signer has no public key')
	}
}

fn (signer Signer) encode_spki() ![]u8 {
	algorithm := encode_algorithm_identifier(signer.algorithm.key_oid(), signer.algorithm.key_parameters()!)!
	return encode_sequence([algorithm, encode_bit_string(signer.public_key)])
}

fn (signer Signer) encode_signature_algorithm() ![]u8 {
	return encode_algorithm_identifier(signer.algorithm.signature_oid(), signer.algorithm.signature_parameters())!
}

// new_ed25519_signer returns a Signer backed by an Ed25519 private key.
pub fn new_ed25519_signer(private_key ed25519.PrivateKey) !Signer {
	if private_key.len != ed25519.private_key_size {
		return error('x509: invalid Ed25519 private key length ${private_key.len}')
	}
	key := ed25519.PrivateKey(private_key.clone())
	return Signer{
		algorithm:  .ed25519
		public_key: key.public_key()
		sign_fn:    fn [key] (data []u8) ![]u8 {
			return key.sign(data)
		}
	}
}
