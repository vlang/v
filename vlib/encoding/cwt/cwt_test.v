// Tests for the CWT module. Reference vectors come from RFC 8392
// Appendix A and the matching JSON files in the cose-wg/Examples
// repository (Unlicense). MAC algorithms produce deterministic tags so
// we can match output bytes-exactly; ECDSA-signed vectors are
// verified rather than reproduced.
module cwt

import encoding.cbor
import encoding.hex
import encoding.cose
import json2
import os

// Sample claims from RFC 8392 Appendix A.1.
const a1_payload_hex = 'a70175636f61703a2f2f61732e6578616d706c652e636f6d02656572696b77037818636f61703a2f2f6c696768742e6578616d706c652e636f6d041a5612aeb0051a5610d9f0061a5610d9f007420b71'

const a1_payload = hex.decode(a1_payload_hex)!

fn build_a1_claims() ClaimsSet {
	mut c := ClaimsSet{}
	c.iss = 'coap://as.example.com'
	c.sub = 'erikw'
	c.aud = ['coap://light.example.com']
	c.exp = 1444064944
	c.nbf = 1443944944
	c.iat = 1443944944
	c.cti = [u8(0x0b), 0x71]
	return c
}

fn test_claims_set_encodes_to_rfc_appendix_a1_bytes() {
	c := build_a1_claims()
	got := c.encode()!
	assert got == a1_payload
}

fn test_claims_set_decode_roundtrip() {
	want := build_a1_claims()
	encoded := want.encode()!
	got := ClaimsSet.decode(encoded)!
	assert (got.iss or { '' }) == (want.iss or { '' })
	assert (got.sub or { '' }) == (want.sub or { '' })
	assert got.aud == want.aud
	assert (got.exp or { 0 }) == (want.exp or { 0 })
	assert (got.nbf or { 0 }) == (want.nbf or { 0 })
	assert (got.iat or { 0 }) == (want.iat or { 0 })
	assert (got.cti or { []u8{} }) == (want.cti or { []u8{} })
}

fn test_claims_set_decode_real_appendix_a1_payload() {
	got := ClaimsSet.decode(a1_payload)!
	assert (got.iss or { '' }) == 'coap://as.example.com'
	assert (got.sub or { '' }) == 'erikw'
	assert got.aud == ['coap://light.example.com']
	assert (got.exp or { 0 }) == 1444064944
	assert (got.nbf or { 0 }) == 1443944944
	assert (got.iat or { 0 }) == 1443944944
	assert (got.cti or { []u8{} }) == [u8(0x0b), 0x71]
}

// RFC 8392 Appendix A.3 — Signed CWT (ECDSA P-256). The signature is
// non-deterministic, so we only verify the reference message. Public
// key from A_3.json.
const a3_p256_x_hex = '143329cce7868e416927599cf65a34f3ce2ffda55a7eca69ed8919a394d42f0f'
const a3_p256_y_hex = '60f7f1a780d8a783bfb7a2dd6b2796e8128dbbcef9d3d168db9529971a36e7b9'
const a3_p256_d_hex = '6c1382765aec5358f117733d281c1c7bdc39884d04a45a1e6c67c858bc206c19'
const a3_signed_message_hex = 'D28443A10126A05850A70175636F61703A2F2F61732E6578616D706C652E636F6D02656572696B77037818636F61703A2F2F6C696768742E6578616D706C652E636F6D041A5612AEB0051A5610D9F0061A5610D9F007420B7158405427C1FF28D23FBAD1F29C4C7C6A555E601D6FA29F9179BC3D7438BACACA5ACD08C8D4D4F96131680C429A01F85951ECEE743A52B9B63632C57209120E1C9E30'

const a3_p256_x = hex.decode(a3_p256_x_hex)!
const a3_p256_y = hex.decode(a3_p256_y_hex)!

fn test_verify_signed_cwt_appendix_a3() {
	pub_key := cose.Key.ec2_public(.p_256, a3_p256_x, a3_p256_y)
	// The reference vector is NOT wrapped in tag 61, so verify accepts
	// the raw COSE message.
	token := hex.decode(a3_signed_message_hex)!
	claims := verify(token, pub_key)!
	assert (claims.iss or { '' }) == 'coap://as.example.com'
	assert (claims.sub or { '' }) == 'erikw'
}

fn test_verify_accepts_non_preferred_cwt_tag_encoding() {
	pub_key := cose.Key.ec2_public(.p_256, a3_p256_x, a3_p256_y)
	// Tag 61 encoded with a two-byte argument instead of its preferred
	// one-byte argument: d9 003d rather than d8 3d.
	token := hex.decode('d9003d' + a3_signed_message_hex)!
	claims := verify(token, pub_key)!
	assert (claims.iss or { '' }) == 'coap://as.example.com'
}

fn test_sign_and_verify_cwt_roundtrip_es256() {
	d := hex.decode(a3_p256_d_hex)!
	priv := cose.Key.ec2_private(.p_256, a3_p256_x, a3_p256_y, d)
	pub_key := cose.Key.ec2_public(.p_256, a3_p256_x, a3_p256_y)
	mut hp := cose.Headers{}
	hp.algorithm = .es256
	claims := build_a1_claims()
	token := sign(claims, priv, protected: hp)!
	got := verify(token, pub_key)!
	assert (got.iss or { '' }) == 'coap://as.example.com'
}

// RFC 8392 Appendix A.4 — MACed CWT (HMAC 256/64). The tag is
// deterministic so we can match bytes-exactly.
const a4_key_hex = '403697de87af64611c1d32a05dab0fe1fcb715a86ab435f1ec99192d79569388'
const a4_maced_message_hex = 'D18443A10104A05850A70175636F61703A2F2F61732E6578616D706C652E636F6D02656572696B77037818636F61703A2F2F6C696768742E6578616D706C652E636F6D041A5612AEB0051A5610D9F0061A5610D9F007420B7148093101EF6D789200'

const a4_key = hex.decode(a4_key_hex)!
const a4_maced_message = hex.decode(a4_maced_message_hex)!

fn test_mac_cwt_matches_appendix_a4_vector() {
	key := cose.Key.symmetric(a4_key)
	mut hp := cose.Headers{}
	hp.algorithm = .hmac_256_64
	claims := build_a1_claims()
	got := mac(claims, key, protected: hp, tagged_cwt: false)!
	assert got == a4_maced_message
}

fn test_verify_maced_cwt_appendix_a4() {
	key := cose.Key.symmetric(a4_key)
	claims := verify_mac(a4_maced_message, key)!
	assert (claims.iss or { '' }) == 'coap://as.example.com'
	assert (claims.cti or { []u8{} }) == [u8(0x0b), 0x71]
}

fn test_cwt_outer_tag_61_roundtrip() {
	key := cose.Key.symmetric(a4_key)
	mut hp := cose.Headers{}
	hp.algorithm = .hmac_256_64
	claims := build_a1_claims()
	token := mac(claims, key, protected: hp, tagged_cwt: true)!
	// First two bytes must be the tag 61 wrapper (D8 3D).
	assert token[0] == 0xD8
	assert token[1] == 0x3D
	got := verify_mac(token, key)!
	assert (got.iss or { '' }) == 'coap://as.example.com'
}

fn test_aud_single_string_form_on_wire() {
	// Single-element aud must encode as tstr, not [tstr] — RFC 7519/8392.
	mut c := ClaimsSet{}
	c.aud = ['solo']
	encoded := c.encode()!
	parsed := ClaimsSet.decode(encoded)!
	assert parsed.aud == ['solo']
	// 0xA1 (map(1)) 0x03 (label 3 = aud) 0x64 (tstr len 4) "solo"
	assert encoded == [u8(0xA1), 0x03, 0x64, 0x73, 0x6F, 0x6C, 0x6F]
}

fn test_aud_rejects_multiple_values_and_array_form() {
	mut c := ClaimsSet{}
	c.aud = ['a', 'b']
	if _ := c.encode() {
		assert false, 'CWT audience must be a single text string'
	} else {
		assert err.msg().contains('at most one text value')
	}
	if _ := ClaimsSet.decode([u8(0xA1), 0x03, 0x81, 0x61, 0x61]) {
		assert false, 'CWT audience array form must be rejected'
	} else {
		assert err.msg().contains('aud is not text')
	}
}

fn test_claims_set_rejects_present_empty_audience() {
	if _ := ClaimsSet.decode([u8(0xA1), 0x03, 0x80]) {
		assert false, 'a present audience array must not be empty'
	} else {
		assert err.msg().contains('aud is not text')
	}
}

fn test_validate_time_passes_inside_window() {
	c := ClaimsSet{
		exp: 2_000_000_000
		nbf: 1_000_000_000
	}
	c.validate_time(1_500_000_000)!
}

fn test_validate_time_rejects_expired_token() {
	c := ClaimsSet{
		exp: 1_000_000_000
	}
	if _ := c.validate_time(2_000_000_000) {
		assert false, 'expired token must fail validation'
	} else {
		assert err is ClaimExpired
		assert err.msg().contains('expired')
	}
}

fn test_validate_time_rejects_token_before_nbf() {
	c := ClaimsSet{
		nbf: 2_000_000_000
	}
	if _ := c.validate_time(1_000_000_000) {
		assert false, 'pre-nbf token must fail validation'
	} else {
		assert err is ClaimNotYetValid
		assert err.msg().contains('not yet valid')
	}
}

fn test_validate_time_passes_when_neither_claim_set() {
	c := ClaimsSet{}
	c.validate_time(1_500_000_000)!
}

fn test_expired_helper_returns_false_without_exp() {
	c := ClaimsSet{}
	assert !c.expired(9_999_999_999)
}

fn test_extra_int_claim_preserved_on_roundtrip() {
	mut c := ClaimsSet{}
	c.extra_int_claims << ClaimEntry{
		label: 100
		value: cose.Headers{}.to_value() // any cbor.Value works; use empty map
	}
	encoded := c.encode()!
	parsed := ClaimsSet.decode(encoded)!
	assert parsed.extra_int_claims.len == 1
	assert parsed.extra_int_claims[0].label == 100
}

fn test_claims_set_rejects_duplicate_labels() {
	for encoded in [
		hex.decode('a2016161016162')!,
		hex.decode('a2617800617801')!,
	] {
		if _ := ClaimsSet.decode(encoded) {
			assert false, 'duplicate claim labels must be rejected'
		} else {
			assert err.msg().contains('duplicate claim label')
		}
	}
}

fn test_claims_set_encode_rejects_duplicate_labels() {
	value := cose.Headers{}.to_value()
	for claims in [
		ClaimsSet{
			exp:              1
			extra_int_claims: [ClaimEntry{
				label: 4
				value: value
			}]
		},
		ClaimsSet{
			extra_int_claims: [ClaimEntry{
				label: 100
				value: value
			}, ClaimEntry{
				label: 100
				value: value
			}]
		},
		ClaimsSet{
			extra_text_claims: [TextClaimEntry{
				label: 'private'
				value: value
			}, TextClaimEntry{
				label: 'private'
				value: value
			}]
		},
	] {
		if _ := claims.encode() {
			assert false, 'duplicate claim labels must be rejected before encoding'
		} else {
			assert err.msg().contains('duplicate claim label')
		}
	}
}

fn test_claims_set_rejects_fractional_numeric_date() {
	// {4: 1.5}; the ClaimsSet i64 model cannot retain the fraction.
	encoded := hex.decode('a104fb3ff8000000000000')!
	if _ := ClaimsSet.decode(encoded) {
		assert false, 'fractional NumericDate must not be truncated'
	} else {
		assert err.msg().contains('fractional NumericDate')
	}
}

fn test_claims_set_accepts_integral_float_numeric_date() {
	// {4: 1.0}
	claims := ClaimsSet.decode(hex.decode('a104fb3ff0000000000000')!)!
	assert claims.exp == ?i64(1)
}

fn test_claims_set_rejects_nonfinite_and_out_of_range_numeric_dates() {
	for encoded in [
		hex.decode('a104f97c00')!,
		hex.decode('a104f9fc00')!,
		hex.decode('a104f97e00')!,
		hex.decode('a104fb43e0000000000000')!,
	] {
		if _ := ClaimsSet.decode(encoded) {
			assert false, 'NumericDate float must be finite and fit in i64'
		} else {
			assert err.msg().contains('outside the i64 range')
		}
	}
}

fn test_claims_set_rejects_modelled_labels_in_extra_claims() {
	for label in [i64(1), 2, 3, 4, 5, 6, 7] {
		claims := ClaimsSet{
			extra_int_claims: [
				ClaimEntry{
					label: label
					value: cbor.new_int(1)
				},
			]
		}
		if _ := claims.encode() {
			assert false, 'modelled claim ${label} must not be settable through extra_int_claims'
		} else {
			assert err.msg().contains('must not be set through extra_int_claims')
		}
	}
}

// Runs the RFC 8392 Appendix A vectors bundled under `tests/rfc8392`
// against this module. Every file in that directory must be classified
// in `rfc8392_cases` below, and every entry must name a file that
// exists, so a vector can neither sit unexercised nor leave a stale
// expectation behind.
//
// The encrypted vectors are kept rather than deleted, as refusals with a
// written reason: they mark where this module stops.

// VectorOutcome is what this module must do with one bundled vector.
enum VectorOutcome {
	// verifies: the token verifies and yields the fixture claims.
	verifies
	// unsupported: valid CWT, but built on a COSE message type this
	// module does not implement, so it must be refused.
	unsupported
}

// VectorCase is the expectation attached to one vector file.
struct VectorCase {
	outcome VectorOutcome
	// reason documents an `unsupported` classification.
	reason string
	// error_contains is a fragment the module's own refusal must carry,
	// so that a vector cannot pass on an error this file caused while
	// preparing the fixture.
	error_contains string
}

const rfc8392_cases = {
	'A_3.json': VectorCase{
		outcome: .verifies
	}
	'A_4.json': VectorCase{
		outcome: .verifies
	}
	'A_5.json': VectorCase{
		outcome:        .unsupported
		reason:         'COSE_Encrypt0 (AES-CCM-16-128/64), which encoding.cose does not implement'
		error_contains: 'tag'
	}
	'A_6.json': VectorCase{
		outcome:        .unsupported
		reason:         'a signed CWT wrapped in COSE_Encrypt0, which encoding.cose does not implement'
		error_contains: 'tag'
	}
	'A_7.json': VectorCase{
		outcome:        .unsupported
		reason:         'iat is the fractional NumericDate 1443944944.5; ClaimsSet models time as whole i64 seconds'
		// `verify_mac` authenticates before decoding the claims, so this
		// fragment also proves the refusal is the claim model and not a
		// MAC that failed to check out.
		error_contains: 'fractional NumericDate'
	}
}

fn test_rfc8392_vectors() {
	dir := os.join_path(os.dir(@FILE), 'tests', 'rfc8392')
	mut names := os.ls(dir)!
	names.sort()
	mut ran := map[string]bool{}
	for name in names {
		if !name.ends_with('.json') {
			continue
		}
		expected := rfc8392_cases[name] or {
			assert false, 'vector ${name} is not classified in rfc8392_cases'
			continue
		}
		ran[name] = true
		run_rfc8392_vector(os.join_path(dir, name), expected) or {
			assert false, '${name}: ${err.msg()}'
		}
	}
	for name, _ in rfc8392_cases {
		assert name in ran, 'rfc8392_cases classifies ${name}, which is not in ${dir}'
	}
}

// run_rfc8392_vector verifies one vector and compares the outcome with
// its classification. The claims are checked against the fixture's own
// plaintext, decoded independently, so a token that verifies but decodes
// into different claims still fails.
//
// Reading the fixture and exercising the module are kept apart: a fault
// in this file fails the test outright, and only an error the module
// raised may satisfy an `unsupported` classification.
fn run_rfc8392_vector(path string, expected VectorCase) ! {
	doc := json2.decode[json2.Any](os.read_file(path)!)!.as_map()
	input := vector_field(doc, 'input')!.as_map()
	output := vector_field(doc, 'output')!.as_map()
	token := hex.decode(vector_field(output, 'cbor')!.str())!
	prepared := prepare_rfc8392_vector(input)!

	claims := invoke_rfc8392_vector(prepared, token) or {
		if expected.outcome == .verifies {
			return error('expected to verify, got: ${err.msg()}')
		}
		if !err.msg().contains(expected.error_contains) {
			return error('expected a refusal mentioning "${expected.error_contains}", got: ${err.msg()}')
		}
		return
	}
	if expected.outcome != .verifies {
		return error('expected a refusal (${expected.reason}), but it verified')
	}
	want := ClaimsSet.decode(hex.decode(vector_field(input, 'plaintext_hex')!.str())!)!
	if claims.encode()! != want.encode()! {
		return error('the verified claims do not match the fixture payload')
	}
}

// VectorKind is the COSE message a vector wraps its claims in.
enum VectorKind {
	signed
	maced
	encrypted
}

// VectorInvocation is what the module is called with, read out of the
// fixture before any module call is made.
struct VectorInvocation {
	kind VectorKind
	key  cose.Key
}

// prepare_rfc8392_vector reads a vector into the arguments of a module
// call. Every error it raises is a fault in this file or in the fixture.
fn prepare_rfc8392_vector(input map[string]json2.Any) !VectorInvocation {
	if entry := input['sign0'] {
		k := vector_field(entry.as_map(), 'key')!.as_map()
		return VectorInvocation{
			kind: .signed
			key:  cose.Key.ec2_private(.p_256, vector_bytes(k, 'x')!, vector_bytes(k, 'y')!,
				vector_bytes(k, 'd')!)
		}
	}
	if entry := input['mac0'] {
		return VectorInvocation{
			kind: .maced
			key:  vector_recipient_key(entry.as_map())!
		}
	}
	if entry := input['encrypted'] {
		// The symmetric key is prepared even though no API consumes it:
		// the module must refuse the message, not the key.
		return VectorInvocation{
			kind: .encrypted
			key:  vector_recipient_key(entry.as_map())!
		}
	}
	return error('the vector has no message this file knows how to feed the module')
}

// invoke_rfc8392_vector performs the module call under test and nothing
// else. An encrypted vector is offered to `verify_mac`, which is what a
// consumer holding that symmetric key would reach for, so the refusal is
// the module's.
fn invoke_rfc8392_vector(prepared VectorInvocation, token []u8) !ClaimsSet {
	return match prepared.kind {
		.signed { verify(token, prepared.key)! }
		.maced, .encrypted { verify_mac(token, prepared.key)! }
	}
}

// vector_recipient_key returns the shared symmetric key a vector carries
// on its single direct-mode recipient.
fn vector_recipient_key(m map[string]json2.Any) !cose.Key {
	recipients := vector_field(m, 'recipients')!.as_array()
	if recipients.len != 1 {
		return error('expected exactly one recipient, got ${recipients.len}')
	}
	k := vector_field(recipients[0].as_map(), 'key')!.as_map()
	return cose.Key.symmetric(vector_bytes(k, 'k')!)
}

// vector_bytes reads one key parameter, which the RFC 8392 fixtures
// spell in hex.
fn vector_bytes(k map[string]json2.Any, name string) ![]u8 {
	value := k['${name}_hex'] or { return error('the vector key has no ${name}_hex') }
	return hex.decode(value.str())!
}

// vector_field reads a required member of a fixture object.
fn vector_field(m map[string]json2.Any, name string) !json2.Any {
	return m[name] or { error('the vector has no "${name}" member') }
}
