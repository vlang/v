module webauthn

import crypto.sha256
import encoding.cbor
import encoding.cose

// AttestationObject is the parsed attestationObject (WebAuthn §6.5.4).
struct AttestationObject {
	fmt       string
	att_stmt  cbor.Value
	auth_data []u8
}

// parse_attestation_object decodes the CBOR attestationObject and pulls out
// its fmt, attStmt and authData members.
fn parse_attestation_object(raw []u8) !AttestationObject {
	if raw.len == 0 {
		return error('webauthn: attestationObject is empty')
	}
	value := cbor.decode[cbor.Value](raw, cbor.DecodeOpts{
		deny_duplicate_keys: true
	}) or {
		return error('webauthn: invalid attestationObject CBOR: ${err}')
	}
	fmt_value := value.get('fmt') or {
		return error('webauthn: attestationObject is missing fmt')
	}
	fmt := fmt_value.as_string() or {
		return error('webauthn: attestationObject fmt is not a string')
	}
	att_stmt := value.get('attStmt') or {
		return error('webauthn: attestationObject is missing attStmt')
	}
	auth_data_value := value.get('authData') or {
		return error('webauthn: attestationObject is missing authData')
	}
	auth_data_bytes := auth_data_value.as_bytes() or {
		return error('webauthn: attestationObject authData is not a byte string')
	}
	return AttestationObject{
		fmt:       fmt
		att_stmt:  att_stmt
		auth_data: auth_data_bytes
	}
}

// verify_attestation checks the attestation statement against the credential
// public key. Only "none" and self attestation with "packed" are supported;
// attestation certificate chains (x5c) are out of scope.
fn verify_attestation(att AttestationObject, key cose.Key, algorithm cose.Algorithm, client_data_json []u8) ! {
	match att.fmt {
		'none' {
			stmt := att.att_stmt.as_map() or {
				return error('webauthn: "none" attestation statement must be a CBOR map')
			}
			if stmt.len != 0 {
				return error('webauthn: "none" attestation statement must be empty')
			}
		}
		'packed' {
			verify_packed_self_attestation(att, key, algorithm, client_data_json)!
		}
		else {
			return error('webauthn: unsupported attestation statement format "${att.fmt}"')
		}
	}
}

// verify_packed_self_attestation verifies a packed attestation statement in
// its self attestation form: {alg, sig} signed by the credential key itself.
// A statement carrying x5c needs certificate chain validation and is rejected.
fn verify_packed_self_attestation(att AttestationObject, key cose.Key, algorithm cose.Algorithm, client_data_json []u8) ! {
	if _ := att.att_stmt.get('x5c') {
		return error('webauthn: packed attestation with x5c is not supported (certificate chain validation is out of scope)')
	}
	alg_value := att.att_stmt.get('alg') or {
		return error('webauthn: packed attestation statement is missing alg')
	}
	alg_code := alg_value.as_int() or {
		return error('webauthn: packed attestation alg is not an integer')
	}
	sig_value := att.att_stmt.get('sig') or {
		return error('webauthn: packed attestation statement is missing sig')
	}
	sig := sig_value.as_bytes() or {
		return error('webauthn: packed attestation sig is not a byte string')
	}
	if alg_code != i64(algorithm) {
		return error('webauthn: packed attestation alg ${algorithm_name(alg_code)} does not match credential algorithm ${algorithm.name()}')
	}
	client_data_hash := sha256.sum256(client_data_json)
	mut signed := att.auth_data.clone()
	signed << client_data_hash
	verify_credential_signature(key, signed, sig)!
}
