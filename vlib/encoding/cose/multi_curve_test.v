// Tests for ES384 and ES512 (P-384 and P-521 curves), validating that
// the DER ↔ R||S conversion handles the wider integer widths correctly.
// Sign + verify roundtrip is the right invariant since ECDSA signatures
// are randomised.
module cose

import crypto.ecdsa
import encoding.base64
import encoding.hex

// ecdsa-sig-02 (P-384) reference message and key.
const p384_x_b64u = 'kTJyP2KSsBBhnb4kjWmMF7WHVsY55xUPgb7k64rDcjatChoZ1nvjKmYmPh5STRKc'
const p384_y_b64u = 'mM0weMVU2DKsYDxDJkEP9hZiRZtB8fPfXbzINZj_fF7YQRynNWedHEyzAJOX2e8s'
const p384_d_b64u = 'ok3Nq97AXlpEusO7jIy1FZATlBP9PNReMU7DWbkLQ5dU90snHuuHVDjEPmtV0fTo'
const p384_sig02_message_hex = 'D28444A1013822A104445033383454546869732069732074686520636F6E74656E742E58605F150ABD1C7D25B32065A14E05D6CB1F665D10769FF455EA9A2E0ADAB5DE63838DB257F0949C41E13330E110EBA7B912F34E1546FB1366A2568FAA91EC3E6C8D42F4A67A0EDF731D88C9AEAD52258B2E2C4740EF614F02E9D91E9B7B59622A3C'

// ecdsa-sig-03 (P-521) — note: the file title says "P-512" but the
// IANA name is P-521 (521-bit curve, hence 66-byte coordinates).
const p521_x_b64u = 'AHKZLLOsCOzz5cY97ewNUajB957y-C-U88c3v13nmGZx6sYl_oJXu9A5RkTKqjqvjyekWF-7ytDyRXYgCF5cj0Kt'
const p521_y_b64u = 'AdymlHvOiLxXkEhayXQnNCvDX4h9htZaCJN34kfmC6pV5OhQHiraVySsUdaQkAgDPrwQrJmbnX9cwlGfP-HqHZR1'
const p521_d_b64u = 'AAhRON2r9cqXX1hg-RoI6R1tX5p2rUAYdmpHZoC1XNM56KtscrX6zbKipQrCW9CGZH3T4ubpnoTKLDYJ_fF3_rJt'
const p521_sig03_message = 'D28444A1013823A104581E62696C626F2E62616767696E7340686F626269746F6E2E6578616D706C6554546869732069732074686520636F6E74656E742E588401664DD6962091B5100D6E1833D503539330EC2BC8FD3E8996950CE9F70259D9A30F73794F603B0D3E7C5E9C4C2A57E10211F76E79DF8FFD1B79D7EF5B9FA7DA109001965FA2D37E093BB13C040399C467B3B9908C09DB2B0F1F4996FE07BB02AAA121A8E1C671F3F997ADE7D651081017057BD3A8A5FBF394972EA71CFDC15E6F8FE2E1'

const p384_x = base64.url_decode(p384_x_b64u)
const p384_y = base64.url_decode(p384_y_b64u)
const p521_x = base64.url_decode(p521_x_b64u)
const p521_y = base64.url_decode(p521_y_b64u)
const p384_sig02_message = hex.decode(p384_sig02_message_hex)!
const sample_payload = 'This is the content.'.bytes()

fn test_verify1_accepts_p384_reference_vector() {
	pub_key := Key.ec2_public(.p_384, p384_x, p384_y)
	msg := p384_sig02_message
	payload := verify1(msg, pub_key)!
	assert payload == sample_payload
}

fn test_sign1_p384_roundtrip() {
	d := base64.url_decode(p384_d_b64u)
	priv_key := Key.ec2_private(.p_384, p384_x, p384_y, d)
	pub_key := Key.ec2_public(.p_384, p384_x, p384_y)
	mut hp := Headers{}
	hp.algorithm = .es384
	signed := sign1('p384'.bytes(), priv_key, protected: hp)!
	got := verify1(signed, pub_key)!
	assert got == 'p384'.bytes()
}

fn test_verify1_accepts_p521_reference_vector() {
	pub_key := Key.ec2_public(.p_521, p521_x, p521_y)
	msg := hex.decode(p521_sig03_message)!
	payload := verify1(msg, pub_key)!
	assert payload == sample_payload
}

fn test_sign1_p521_roundtrip() {
	d := base64.url_decode(p521_d_b64u)
	priv_key := Key.ec2_private(.p_521, p521_x, p521_y, d)
	pub_key := Key.ec2_public(.p_521, p521_x, p521_y)
	mut hp := Headers{}
	hp.algorithm = .es512
	signed := sign1('p521'.bytes(), priv_key, protected: hp)!
	got := verify1(signed, pub_key)!
	assert got == 'p521'.bytes()
}

// A public point that is not on the curve must be refused when the key
// is loaded, not merely produce a signature mismatch. `crypto.ecdsa`
// enforces that on both its backends — mbedTLS through
// `mbedtls_ecp_check_pubkey`, OpenSSL inside the point decoding of
// `EVP_PKEY_fromdata` — so the load is asserted directly here; the
// end-to-end `verify1` call then pins the same boundary as COSE sees
// it. No error string is matched: the wording is backend-specific.
fn test_verify1_rejects_public_point_off_the_curve() {
	msg := p384_sig02_message
	p384 := ecdsa.CurveOptions{
		nid: .secp384r1
	}
	for bad in [u8(0x00), 0x01, 0xff] {
		coord := []u8{len: 48, init: bad}
		mut point := []u8{len: 1, init: 0x04}
		point << coord
		point << coord
		if _ := ecdsa.PublicKey.from_uncompressed_bytes(point, p384) {
			assert false, 'a point off the curve must not load as a public key'
		}
		if _ := verify1(msg, Key.ec2_public(.p_384, coord, coord)) {
			assert false, 'a point off the curve must not verify'
		}
	}
}

// Tests for ec_signature.v — DER ↔ raw R||S conversion. The reference
// values come from RFC 6979 (ECDSA deterministic signatures) and from
// hand-built DER blobs that exercise the leading-zero / MSB-set edge
// cases of the format.

fn test_der_to_raw_p256_roundtrip() {
	// R/S of length exactly 32 bytes, no DER padding needed.
	r := hex.decode('6520BBAF2081D7E0ED0F95F76EB0733D667005F7467CEC4B87B9381A6BA1EDE8')!
	s := hex.decode('00DF29F32A37230F39A842A54821FDD223092819D7728EFB9D3A0080B75380B')!
	mut raw := []u8{}
	raw << r
	raw << s
	assert raw.len == 64

	der := raw_to_der(raw, 32)!
	back := der_to_raw(der, 32)!
	assert back == raw
}

fn test_der_to_raw_strips_sign_byte() {
	// DER integer with leading 0x00 inserted because R's MSB is 1.
	// SEQUENCE (0x30) of two INTEGERs:
	//   0x02 0x21 0x00 R...   (33-byte INTEGER, first content byte 0x00)
	//   0x02 0x20 S...        (32-byte INTEGER)
	r_padded := hex.decode('00FFEEDDCCBBAA99887766554433221100FFEEDDCCBBAA99887766554433221100')!
	s := hex.decode('1122334455667788990011223344556677889900112233445566778899001122')!
	mut der := []u8{}
	der << 0x30
	der << u8(2 + r_padded.len + 2 + s.len)
	der << 0x02
	der << u8(r_padded.len)
	der << r_padded
	der << 0x02
	der << u8(s.len)
	der << s
	raw := der_to_raw(der, 32)!
	assert raw.len == 64
	// R is the original 32 high bytes (sign-disambiguation 0x00 dropped),
	// S is the 32-byte original.
	assert raw[..32] == r_padded[1..]
	assert raw[32..] == s
}

fn test_raw_to_der_inserts_sign_byte_when_msb_set() {
	// Build a raw signature whose R has MSB set; the resulting DER must
	// contain a leading 0x00 to keep the integer positive.
	mut raw := []u8{len: 64}
	raw[0] = 0xff // R[0] MSB set
	raw[32] = 0x01 // S[0] no MSB
	der := raw_to_der(raw, 32)!
	// Find the first INTEGER content byte (after 0x30 LEN 0x02 INTLEN).
	assert der[0] == 0x30
	mut idx := 2 // skip SEQUENCE tag and length
	assert der[idx] == 0x02
	int_len := int(der[idx + 1])
	assert int_len == 33 // 32 bytes + leading 0x00
	assert der[idx + 2] == 0x00
	assert der[idx + 3] == 0xff
}

fn test_raw_to_der_strips_internal_leading_zero() {
	// Raw R that already has a leading 0x00 (the high byte of the
	// curve scalar happens to be zero) must NOT keep it in DER beyond
	// what the sign-disambiguation rule requires.
	mut raw := []u8{len: 64}
	raw[1] = 0x42 // R = 00 42 00 ... — DER should encode as 0x02 0x1F 0x42 ...
	raw[32] = 0x01 // S = 01 00 ...
	der := raw_to_der(raw, 32)!
	assert der[0] == 0x30
	idx := 2
	assert der[idx] == 0x02
	int_len := int(der[idx + 1])
	// R magnitude after stripping leading zeros is 31 bytes: starts at
	// raw[1]=0x42 and ends at raw[31]=0x00.
	assert int_len == 31
	assert der[idx + 2] == 0x42
}

fn test_der_to_raw_left_pads_short_integer() {
	// DER R with 30 effective bytes (leading zeros in scalar) must be
	// left-padded to 32 in the raw form.
	r_short := hex.decode('1122334455667788991122334455667788991122334455667788991122334455')!
	r_short_30 := r_short[2..] // 30 bytes
	s := hex.decode('1122334455667788990011223344556677889900112233445566778899001122')!
	mut der := []u8{}
	der << 0x30
	der << u8(2 + r_short_30.len + 2 + s.len)
	der << 0x02
	der << u8(r_short_30.len)
	der << r_short_30
	der << 0x02
	der << u8(s.len)
	der << s
	raw := der_to_raw(der, 32)!
	assert raw.len == 64
	assert raw[0] == 0x00
	assert raw[1] == 0x00
	assert raw[2..32] == r_short_30
}

fn test_raw_to_der_rejects_wrong_length() {
	bad := []u8{len: 60} // P-256 expects 64
	if _ := raw_to_der(bad, 32) {
		assert false, 'should have rejected wrong-length raw'
	} else {
		assert err is MalformedMessage
	}
}

fn test_der_to_raw_rejects_truncated() {
	bad := [u8(0x30), 0x05, 0x02, 0x01, 0x01]
	if _ := der_to_raw(bad, 32) {
		assert false, 'should have rejected truncated DER'
	} else {
		assert err is MalformedMessage
	}
}

fn test_long_form_length_p521() {
	// P-521 signatures often exceed 0x7f bytes, so the SEQUENCE length
	// uses the long form (0x81 LEN). Build a minimal example and ensure
	// it round-trips.
	mut raw := []u8{len: 132}
	for i in 0 .. 132 {
		raw[i] = u8(i)
	}
	der := raw_to_der(raw, 66)!
	// The DER should start with 0x30 0x81 ... (long form, single byte).
	assert der[0] == 0x30
	assert der[1] == 0x81
	back := der_to_raw(der, 66)!
	assert back == raw
}
