module webauthn

import encoding.cbor

// auth_data_min_len is the size of authenticator data without the optional
// attested credential data and extensions: rpIdHash(32) + flags(1) +
// signCount(4).
const auth_data_min_len = 37

// Authenticator data flag bits (WebAuthn §6.1).
const flag_user_present = u8(0x01)
const flag_user_verified = u8(0x04)
const flag_attested_credential_data = u8(0x40)
const flag_extension_data = u8(0x80)

// AuthenticatorData is the parsed authenticator data (WebAuthn §6.1).
struct AuthenticatorData {
	// rp_id_hash is the SHA-256 of the relying party id.
	rp_id_hash []u8
	// flags is the raw flags byte.
	flags u8
	// sign_count is the 32-bit big-endian signature counter.
	sign_count u32
	// user_present and user_verified mirror the UP and UV flags.
	user_present  bool
	user_verified bool
	// attested_credential_data reports the AT flag.
	attested_credential_data bool
	// extension_data reports the ED flag.
	extension_data bool
	// aaguid, credential_id and credential_public_key are only filled when
	// the AT flag is set (registration ceremonies).
	aaguid                []u8
	credential_id         []u8
	credential_public_key []u8
	// extensions holds the raw CBOR extensions when the ED flag is set.
	extensions []u8
}

// parse_authenticator_data validates and parses authenticator data. User
// presence is always required; attested credential data is only required for
// registration.
fn parse_authenticator_data(data []u8, registration bool) !AuthenticatorData {
	if data.len < auth_data_min_len {
		return error('webauthn: authenticator data is ${data.len} bytes, expected at least ${auth_data_min_len}')
	}
	flags := data[32]
	sign_count := u32(data[33]) << 24 | u32(data[34]) << 16 | u32(data[35]) << 8 | u32(data[36])
	user_present := flags & flag_user_present != 0
	user_verified := flags & flag_user_verified != 0
	attested_credential_data := flags & flag_attested_credential_data != 0
	extension_data := flags & flag_extension_data != 0
	if !user_present {
		return error('webauthn: user presence flag is not set')
	}
	rp_id_hash := data[..32].clone()
	if !registration {
		return AuthenticatorData{
			rp_id_hash:               rp_id_hash
			flags:                    flags
			sign_count:               sign_count
			user_present:             user_present
			user_verified:            user_verified
			attested_credential_data: attested_credential_data
			extension_data:           extension_data
		}
	}
	if !attested_credential_data {
		return error('webauthn: attested credential data flag is not set')
	}
	mut pos := auth_data_min_len
	if data.len < pos + 18 {
		return error('webauthn: authenticator data is truncated before the credential id')
	}
	aaguid := data[pos..pos + 16].clone()
	pos += 16
	credential_id_len := int(u16(data[pos]) << 8 | u16(data[pos + 1]))
	pos += 2
	if credential_id_len == 0 {
		return error('webauthn: credential id is empty')
	}
	if data.len < pos + credential_id_len {
		return error('webauthn: authenticator data is truncated in the credential id')
	}
	credential_id := data[pos..pos + credential_id_len].clone()
	pos += credential_id_len
	if pos >= data.len {
		return error('webauthn: authenticator data is missing the credential public key')
	}
	mut key_unpacker := cbor.new_unpacker(data[pos..], cbor.DecodeOpts{})
	key_unpacker.skip_value()!
	public_key_len := key_unpacker.pos
	credential_public_key := data[pos..pos + public_key_len].clone()
	pos += public_key_len
	mut extensions := []u8{}
	if extension_data {
		mut ext_unpacker := cbor.new_unpacker(data[pos..], cbor.DecodeOpts{})
		ext_unpacker.skip_value()!
		if !ext_unpacker.done() {
			return error('webauthn: trailing bytes after the authenticator extensions')
		}
		extensions = data[pos..].clone()
	} else if pos != data.len {
		return error('webauthn: unexpected trailing bytes in the authenticator data')
	}
	return AuthenticatorData{
		rp_id_hash:               rp_id_hash
		flags:                    flags
		sign_count:               sign_count
		user_present:             user_present
		user_verified:            user_verified
		attested_credential_data: attested_credential_data
		extension_data:           extension_data
		aaguid:                   aaguid
		credential_id:            credential_id
		credential_public_key:    credential_public_key
		extensions:               extensions
	}
}
