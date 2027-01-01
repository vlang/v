module x509

import crypto.ed25519
import time

fn cert_test_signer() !Signer {
	seed := 'fedcba9876543210fedcba9876543210'.bytes()
	return new_ed25519_signer(ed25519.new_key_from_seed(seed))
}

fn certificate_extension_oids(der []u8) ![]string {
	body := expect_tag(der, 0, tag_seq, 'certificate')!
	tbs := expect_tag(body, 0, tag_seq, 'TBSCertificate')!
	mut pos := 0
	for _ in 0 .. 7 {
		pos = skip_tlv(tbs, pos)!
	}
	outer := expect_tag(tbs, pos, tag_ctx3, 'extensions')!
	extensions := expect_tag(outer, 0, tag_seq, 'extensions list')!
	mut oids := []string{}
	mut ext_pos := 0
	for ext_pos < extensions.len {
		extension := expect_tag(extensions, ext_pos, tag_seq, 'extension')!
		ext_pos = skip_tlv(extensions, ext_pos)!
		oids << oid_string(expect_tag(extension, 0, tag_oid, 'extension OID')!)!
	}
	return oids
}

fn test_create_self_signed_certificate() {
	signer := cert_test_signer()!
	opts := CertificateOptions{
		CsrOptions: CsrOptions{
			common_name:  'ca.example.com'
			organization: 'Example Org'
			country:      'US'
			dns_names:    ['ca.example.com', 'www.example.com']
			ip_addresses: ['192.0.2.1']
		}
		serial:     [u8(0x01), 0x02]
		not_before: time.Time{
			year:   2026
			month:  1
			day:    2
			hour:   3
			minute: 4
			second: 5
		}
		not_after:  time.Time{
			year:   2036
			month:  1
			day:    2
			hour:   3
			minute: 4
			second: 5
		}
		is_ca:      true
	}
	cert := create_self_signed_certificate(opts, signer)!
	assert cert.version == 3
	assert cert.common_name() == 'ca.example.com'
	assert cert.organization() == 'Example Org'
	assert cert.dns_names == ['ca.example.com', 'www.example.com']
	assert cert.ip_addresses == [[u8(192), 0, 2, 1]]
	assert cert.subject[oid_country] == 'US'
	assert cert.serial == [u8(0x01), 0x02]
	assert cert.not_before.year == 2026
	assert cert.not_after.year == 2036
	assert cert.has_san
	assert cert.issuer[oid_common_name] == cert.subject[oid_common_name]

	body := expect_tag(cert.raw, 0, tag_seq, 'certificate')!
	tbs, pos := split_tlv(body, 0)!
	_ := expect_tag(body, pos, tag_seq, 'signature algorithm')!
	signature_pos := skip_tlv(body, pos)!
	signature := expect_tag(body, signature_pos, tag_bitstring, 'signature')!
	valid := ed25519.verify(signer.public_key, tbs, signature[1..])!
	assert valid

	oids := certificate_extension_oids(cert.raw)!
	assert oid_basic_constraints in oids
	assert oid_san in oids

	reparsed := parse_der(cert.raw)!
	assert reparsed.common_name() == 'ca.example.com'
	assert reparsed.dns_names == cert.dns_names
}

fn test_certificate_pem_round_trip() {
	signer := cert_test_signer()!
	cert := create_self_signed_certificate(CertificateOptions{
		CsrOptions: CsrOptions{
			common_name: 'pem.example.com'
		}
		serial:     [u8(7)]
	}, signer)!
	text := cert.to_pem()
	assert text.starts_with('-----BEGIN CERTIFICATE-----\n')
	assert text.ends_with('-----END CERTIFICATE-----')
	parsed := parse_pem(text)!
	assert parsed.common_name() == 'pem.example.com'
	assert parsed.raw == cert.raw
}

fn test_certificate_defaults() {
	signer := cert_test_signer()!
	cert := create_self_signed_certificate(CertificateOptions{
		CsrOptions: CsrOptions{
			common_name: 'default.example.com'
		}
	}, signer)!
	assert cert.serial.len > 0
	assert cert.serial.all(it == 0) == false
	assert cert.not_after.unix() > cert.not_before.unix()
	assert !cert.has_san
}

fn test_validity_time_encodings() {
	signer := cert_test_signer()!
	ranges := [
		[
			time.Time{
				year:  2049
				month: 12
				day:   31
			},
			time.Time{
				year:  2050
				month: 1
				day:   1
			},
		],
		[
			time.Time{
				year:  2050
				month: 1
				day:   1
			},
			time.Time{
				year:  2051
				month: 1
				day:   1
			},
		],
	]
	for pair in ranges {
		cert := create_self_signed_certificate(CertificateOptions{
			CsrOptions: CsrOptions{
				common_name: 'time.example.com'
			}
			serial:     [u8(1)]
			not_before: pair[0]
			not_after:  pair[1]
		}, signer)!
		assert cert.not_before.year == pair[0].year
		assert cert.not_after.year == pair[1].year
	}
}

fn test_certificate_errors() {
	signer := cert_test_signer()!
	base := CertificateOptions{
		CsrOptions: CsrOptions{
			common_name: 'bad.example.com'
		}
	}
	mut zero_serial := base
	zero_serial.serial = [u8(0), 0]
	if _ := create_self_signed_certificate(zero_serial, signer) {
		assert false
	}
	mut reversed := base
	reversed.not_before = time.Time{
		year:  2030
		month: 1
		day:   1
	}
	reversed.not_after = time.Time{
		year:  2020
		month: 1
		day:   1
	}
	if _ := create_self_signed_certificate(reversed, signer) {
		assert false
	}
	if _ := create_self_signed_certificate(CertificateOptions{
		CsrOptions: CsrOptions{
			country: 'USA'
		}
	}, signer) {
		assert false
	}
	if _ := create_self_signed_certificate(base, Signer{}) {
		assert false
	}
}

fn test_certificate_serial_limit_counts_sign_padding() ! {
	signer := cert_test_signer()!
	mut opts := CertificateOptions{
		CsrOptions: CsrOptions{ common_name: 'serial.example.com' }
		serial:     []u8{len: 20, init: u8(0x7f)}
	}
	assert create_self_signed_certificate(opts, signer)!.serial.len == 20
	opts.serial[0] = 0x80
	if _ := create_self_signed_certificate(opts, signer) {
		assert false, 'DER sign padding made the serial exceed 20 octets'
	}
	opts.serial = []u8{len: 21, init: u8(1)}
	if _ := create_self_signed_certificate(opts, signer) {
		assert false, 'oversized serial accepted'
	}
	opts.serial[0] = 0
	assert create_self_signed_certificate(opts, signer)!.serial.len == 20
}
