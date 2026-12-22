module x509

import crypto.ecdsa
import crypto.ed25519
import encoding.base64
import crypto.slh_dsa
import x.crypto.mldsa

// csr_test_key_ecdsa generates a P-256 key and its SPKI + signer pair.
fn csr_test_key_ecdsa() !(CertSigner, []u8) {
	_, priv := ecdsa.generate_key(ecdsa.CurveOptions{})!
	point := priv.public_key()!.bytes()!
	spki := encode_spki(EcdsaP256PublicKey{ point: point })!
	signer := CertSigner{
		kind:       .ecdsa
		ecdsa_priv: priv
	}
	return signer, spki
}

fn test_csr_ecdsa_roundtrip() {
	signer, spki := csr_test_key_ecdsa()!
	opts := CsrOptions{
		common_name: 'csr.example.com'
		dns_names:   ['csr.example.com', 'www.csr.example.com']
	}
	csr, der := generate_csr(opts, spki, signer)!
	assert der.len > 0
	parsed := parse_csr_der(der)!
	assert parsed.common_name == 'csr.example.com'
	assert parsed.dns_names == ['csr.example.com', 'www.csr.example.com']
	assert parsed.spki == spki
	assert parsed.signature == csr.signature
	assert parsed.tbs == csr.tbs
	parsed.verify_self()!
}

fn test_csr_pem_roundtrip() {
	signer, spki := csr_test_key_ecdsa()!
	opts := CsrOptions{
		common_name: 'pem.example.com'
	}
	_, der := generate_csr(opts, spki, signer)!
	block := '-----BEGIN CERTIFICATE REQUEST-----\n' + encode_pem_body(der) + '-----END CERTIFICATE REQUEST-----\n'
	parsed := parse_csr_pem(block)!
	assert parsed.common_name == 'pem.example.com'
	parsed.verify_self()!
}

// encode_pem_body base64-encodes DER with 64-char lines (test helper;
// production PEM writing lives in toolkit.pem_encode).
fn encode_pem_body(der []u8) string {
	b64 := base64.encode(der)
	mut out := ''
	for i := 0; i < b64.len; i += 64 {
		end := if i + 64 < b64.len { i + 64 } else { b64.len }
		out += b64[i..end] + '\n'
	}
	return out
}

fn test_csr_no_san_no_cn() {
	signer, spki := csr_test_key_ecdsa()!
	opts := CsrOptions{}
	parsed, _ := generate_csr(opts, spki, signer)!
	assert parsed.common_name == ''
	assert parsed.dns_names.len == 0
	parsed.verify_self()!
}

fn test_csr_tampered_signature_fails() {
	signer, spki := csr_test_key_ecdsa()!
	opts := CsrOptions{
		common_name: 'tamper.example.com'
	}
	csr, _ := generate_csr(opts, spki, signer)!
	mut bad_sig := csr.signature.clone()
	bad_sig[0] ^= 0x80
	mut bad := csr
	bad.signature = bad_sig
	if _ := bad.verify_self() {
		assert false, 'tampered CSR signature must fail'
	}
}

fn test_csr_tampered_tbs_fails() {
	signer, spki := csr_test_key_ecdsa()!
	opts := CsrOptions{
		common_name: 'tamper.example.com'
	}
	csr, _ := generate_csr(opts, spki, signer)!
	mut bad_tbs := csr.tbs.clone()
	bad_tbs[bad_tbs.len - 1] ^= 0x01
	mut bad := csr
	bad.tbs = bad_tbs
	if _ := bad.verify_self() {
		assert false, 'tampered CSR TBS must fail'
	}
}

fn test_csr_wrong_version_rejected() {
	signer, spki := csr_test_key_ecdsa()!
	opts := CsrOptions{
		common_name: 'version.example.com'
	}
	_, der := generate_csr(opts, spki, signer)!
	// walk to the version INTEGER inside CertificationRequestInfo and
	// flip 0 -> 1: outer SEQ, CRI SEQ, then the INTEGER TLV.
	outer := expect_tag(der, 0, 0x30, 'csr')!
	cri_tlv, _ := split_tlv(outer, 0)!
	cri := expect_tag(cri_tlv, 0, 0x30, 'cri')!
	ver_tlv, _ := split_tlv(cri, 0)!
	mut bad := der.clone()
	// version TLV sits at: outer header + cri header; its last content
	// byte is the INTEGER value.
	outer_hl := der.len - outer.len
	cri_hl := (cri_tlv.len - cri.len)
	ver_pos := outer_hl + cri_hl + ver_tlv.len - 1
	bad[ver_pos] = 1
	if _ := parse_csr_der(bad) {
		assert false, 'CSR version 1 must be rejected'
	}
}

fn test_csr_wrong_key_fails() {
	signer_a, _ := csr_test_key_ecdsa()!
	_, spki_b := csr_test_key_ecdsa()!
	opts := CsrOptions{
		common_name: 'mismatch.example.com'
	}
	// sign TBS-for-B with key A: build manually to force the mismatch
	csr_b, _ := generate_csr(opts, spki_b, signer_a)!
	// signature was made by A over B's TBS: self-verify with B's key fails
	if _ := csr_b.verify_self() {
		assert false, 'cross-key CSR signature must fail'
	}
}

fn test_csr_ed25519_roundtrip() {
	_, priv := ed25519.generate_key() or { panic('ed keygen: ${err}') }
	raw := priv.public_key()
	spki := encode_spki(Ed25519PublicKey{ raw: raw })!
	signer := CertSigner{
		kind:    .ed25519
		ed_priv: priv
	}
	opts := CsrOptions{
		common_name: 'ed.example.com'
	}
	parsed, der := generate_csr(opts, spki, signer)!
	assert parsed.common_name == 'ed.example.com'
	// PEM shape check
	block := '-----BEGIN CERTIFICATE REQUEST-----\n' + encode_pem_body(der) + '-----END CERTIFICATE REQUEST-----\n'
	parsed2 := parse_csr_pem(block)!
	parsed2.verify_self()!
	parsed.verify_self()!
}

fn test_csr_mldsa_roundtrip() {
	priv := mldsa.PrivateKey.generate(.ml_dsa_44)!
	raw := priv.public_key().bytes()
	spki := encode_spki(MlDsa44PublicKey{ raw: raw })!
	signer := CertSigner{
		kind:       .mldsa
		mldsa_priv: priv
		mldsa_kind: .ml_dsa_44
	}
	opts := CsrOptions{
		common_name: 'mldsa.example.com'
		dns_names:   ['mldsa.example.com']
	}
	parsed, _ := generate_csr(opts, spki, signer)!
	parsed.verify_self()!
}

fn test_csr_slh_dsa_roundtrip() {
	priv := slh_dsa.generate(.shake_128s)!
	raw := priv.public_key()!.bytes()
	spki := encode_spki(SlhDsaShake128sPublicKey{ raw: raw })!
	signer := CertSigner{
		kind:       .slh_dsa
		slh_priv:   priv
		slh_params: .shake_128s
	}
	opts := CsrOptions{
		common_name: 'slh.example.com'
	}
	parsed, _ := generate_csr(opts, spki, signer)!
	parsed.verify_self()!
}

fn csr_test_signer() !Signer {
	seed := '0123456789abcdef0123456789abcdef'.bytes()
	return new_ed25519_signer(ed25519.new_key_from_seed(seed))
}

fn csr_parts(der []u8) !([]u8, []u8) {
	body := expect_tag(der, 0, tag_seq, 'csr')!
	cri, pos := split_tlv(body, 0)!
	_ := expect_tag(body, pos, tag_seq, 'algorithm')!
	sig_pos := skip_tlv(body, pos)!
	signature := expect_tag(body, sig_pos, tag_bitstring, 'signature')!
	return cri.clone(), signature[1..].clone()
}

fn assert_bad_csr(der []u8) {
	if _ := parse_certificate_request(der) {
		assert false, 'malformed CSR must error'
	}
}

fn test_create_and_parse_csr() {
	signer := csr_test_signer()!
	opts := CsrOptions{
		common_name:         'iot.example.com'
		organization:        'Example Org'
		organizational_unit: 'Devices'
		country:             'US'
		state:               'California'
		locality:            'San Francisco'
		dns_names:           ['iot.example.com', 'www.example.com']
		ip_addresses:        ['192.0.2.10', '2001:db8::1']
	}
	request := create_certificate_request(opts, signer)!
	assert request.version == 0
	assert request.common_name() == 'iot.example.com'
	assert request.organization() == 'Example Org'
	assert request.subject[oid_country] == 'US'
	assert request.subject[oid_state] == 'California'
	assert request.subject[oid_locality] == 'San Francisco'
	assert request.subject[oid_organizational_unit] == 'Devices'
	assert request.dns_names == ['iot.example.com', 'www.example.com']
	assert request.ip_addresses == ['192.0.2.10', '2001:db8::1']
	assert request.public_key == signer.public_key
	assert request.signature_algorithm == oid_ed25519

	cri, signature := csr_parts(request.raw)!
	valid := ed25519.verify(signer.public_key, cri, signature)!
	assert valid

	// Ed25519 signatures are deterministic, so the whole request is too.
	again := create_certificate_request(opts, signer)!
	assert again.raw == request.raw
}

fn test_pem_round_trip() {
	signer := csr_test_signer()!
	request := create_certificate_request(CsrOptions{
		common_name: 'pem.example.com'
	}, signer)!
	text := request.to_pem()
	assert text.starts_with('-----BEGIN CERTIFICATE REQUEST-----\n')
	assert text.ends_with('-----END CERTIFICATE REQUEST-----')
	parsed := parse_certificate_request_pem(text)!
	assert parsed.common_name() == 'pem.example.com'
	assert parsed.raw == request.raw
	assert parsed.to_der() == request.to_der()
}

fn test_der_structure() {
	signer := csr_test_signer()!
	request := create_certificate_request(CsrOptions{
		common_name: 'der.example.com'
		dns_names:   ['der.example.com']
	}, signer)!
	der := request.to_der()
	assert der[0] == tag_seq
	assert tlv_total_len(der, 0)! == der.len
	body := expect_tag(der, 0, tag_seq, 'csr')!
	cri_tlv, pos := split_tlv(body, 0)!
	cri := expect_tag(cri_tlv, 0, tag_seq, 'cri')!
	assert cri_tlv[0] == tag_seq
	algorithm, pos2 := split_tlv(body, pos)!
	algorithm_body := expect_tag(algorithm, 0, tag_seq, 'algorithm')!
	assert oid_string(expect_tag(algorithm_body, 0, tag_oid, 'algorithm OID')!)! == oid_ed25519
	signature, after := split_tlv(body, pos2)!
	assert signature[0] == tag_bitstring
	assert signature[1] > 0
	assert after == body.len
	// version 0, subject, subjectPublicKeyInfo, attributes [0]
	mut cpos := 0
	version := expect_tag(cri, cpos, tag_integer, 'version')!
	assert version == [u8(0)]
	cpos = skip_tlv(cri, cpos)!
	_ = expect_tag(cri, cpos, tag_seq, 'subject')!
	cpos = skip_tlv(cri, cpos)!
	_ = expect_tag(cri, cpos, tag_seq, 'spki')!
	cpos = skip_tlv(cri, cpos)!
	_ = expect_tag(cri, cpos, 0xa0, 'attributes')!
	cpos = skip_tlv(cri, cpos)!
	assert cpos == cri.len
}

fn test_parse_openssl_fixture() {
	der := $embed_file('testdata/request.der').to_bytes()
	request := parse_certificate_request(der)!
	assert request.version == 0
	assert request.common_name() == 'fixture.example.com'
	assert request.organization() == 'Fixture Org'
	assert request.subject[oid_country] == 'US'
	assert request.subject[oid_state] == 'California'
	assert request.subject[oid_locality] == 'San Francisco'
	assert request.subject[oid_organizational_unit] == 'Devices'
	assert request.dns_names == ['fixture.example.com', 'alt.example.com']
	assert request.ip_addresses == ['192.0.2.1', '2001:db8::2']
	assert request.signature_algorithm == '1.2.840.113549.1.1.11'
	assert request.public_key.len > 0
	pem_text := $embed_file('testdata/request.pem').to_string()
	from_pem := parse_certificate_request_pem(pem_text)!
	assert from_pem.raw == der
	assert from_pem.common_name() == request.common_name()
}

fn test_parse_errors_csr() {
	signer := csr_test_signer()!
	request := create_certificate_request(CsrOptions{
		common_name: 'errors.example.com'
	}, signer)!
	der := request.to_der()
	for n in 0 .. der.len {
		assert_bad_csr(der[..n])
	}
	mut trailing := der.clone()
	trailing << u8(0)
	assert_bad_csr(trailing)

	body := expect_tag(der, 0, tag_seq, 'csr')!
	// Only version 0 is a PKCS#10 request.
	mut cri := expect_tag(body, 0, tag_seq, 'cri')!.clone()
	assert cri[..3] == [u8(0x02), 0x01, 0x00]
	cri[2] = 1
	mut bad_body := encode_tlv(tag_seq, cri)
	bad_body << body[skip_tlv(body, 0)!..]
	assert_bad_csr(encode_tlv(tag_seq, bad_body))

	// Signature BIT STRING must have zero unused bits.
	algorithm, sig_pos := split_tlv(body, skip_tlv(body, 0)!)!
	signature, _ := split_tlv(body, sig_pos)!
	mut bad_signature := signature.clone()
	bad_signature[2] = 1
	assert_bad_csr(encode_tlv(tag_seq, concat_bytes([
		expect_tag(body, 0, tag_seq, 'cri')!,
		algorithm,
		bad_signature,
	])))

	// Attributes are required.
	mut no_attributes := expect_tag(body, 0, tag_seq, 'cri')!.clone()
	mut pos := 0
	for _ in 0 .. 3 {
		pos = skip_tlv(no_attributes, pos)!
	}
	no_attributes[pos] = 0xa1
	mut modified := encode_tlv(tag_seq, no_attributes)
	modified << body[skip_tlv(body, 0)!..]
	assert_bad_csr(encode_tlv(tag_seq, modified))

	for text in ['no blocks here', '-----BEGIN PRIVATE KEY-----\nAAAA\n-----END PRIVATE KEY-----\n'] {
		if _ := parse_certificate_request_pem(text) {
			assert false
		}
	}
}

fn test_ip_address_encoding() {
	for address in ['0.0.0.0', '127.0.0.1', '192.0.2.1', '255.255.255.255'] {
		assert ip_from_bytes(ip_to_bytes(address)!)! == address
	}
	for address, expected in {
		'::':                   '::'
		'::1':                  '::1'
		'2001:db8::1':          '2001:db8::1'
		'fe80::1:2:3:4':        'fe80::1:2:3:4'
		'2001:DB8:0:0:0:0:0:2': '2001:db8::2'
		'::ffff:192.0.2.1':     '::ffff:192.0.2.1'
		'1:2:3:4:5:6:7:8':      '1:2:3:4:5:6:7:8'
	} {
		assert ip_from_bytes(ip_to_bytes(address)!)! == expected
	}
	for invalid in ['1.2.3', '256.1.1.1', '1.2.3.4.5', 'a.b.c.d', '::g', '1::2::3', '1:2:3:4:5:6:7:8:9'] {
		if _ := ip_to_bytes(invalid) {
			assert false, 'invalid IP must error: ${invalid}'
		}
	}
}

fn test_pem_skips_noncertificate_blocks_csr() {
	signer := csr_test_signer()!
	request := create_certificate_request(CsrOptions{
		common_name: 'skip.example.com'
	}, signer)!
	prefix := '-----BEGIN PRIVATE KEY-----\nAAAA\n-----END PRIVATE KEY-----\n'
	parsed := parse_certificate_request_pem(prefix + request.to_pem())!
	assert parsed.common_name() == 'skip.example.com'
}

fn test_san_wildcard_and_ipv6() {
	signer := csr_test_signer()!
	request := create_certificate_request(CsrOptions{
		common_name:  '*.example.com'
		dns_names:    ['*.example.com']
		ip_addresses: ['::1', 'fe80::1:2:3:4']
	}, signer)!
	assert request.dns_names == ['*.example.com']
	assert request.ip_addresses == ['::1', 'fe80::1:2:3:4']
}

fn test_create_errors() {
	signer := csr_test_signer()!
	for opts in [CsrOptions{}, CsrOptions{
		country: 'USA'
	}, CsrOptions{
		common_name: 'bad.example.com'
		dns_names:   ['bad_name.example.com']
	}, CsrOptions{
		common_name:  'bad.example.com'
		ip_addresses: ['300.1.1.1']
	}] {
		if _ := create_certificate_request(opts, signer) {
			assert false, 'invalid options must error: ${opts}'
		}
	}
	if _ := create_certificate_request(CsrOptions{
		common_name: 'x.example.com'
	}, Signer{}) {
		assert false
	}
	if _ := new_ed25519_signer([]u8{len: 3}) {
		assert false
	}
}
