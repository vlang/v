module x509

import crypto.ed25519

// csr_test_signer uses a fixed seed so generated requests are deterministic.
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

fn test_parse_errors() {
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

fn test_pem_skips_noncertificate_blocks() {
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
