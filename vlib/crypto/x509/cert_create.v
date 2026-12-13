module x509

import crypto.pem
import crypto.rand
import time

// CertificateOptions configures create_self_signed_certificate. The embedded
// CsrOptions supplies the subject and subject alternative names.
pub struct CertificateOptions {
	CsrOptions
pub mut:
	// serial is a positive integer of at most 20 DER content octets, random when empty.
	serial []u8
	// not_before defaults to now, not_after to one year after not_before.
	not_before time.Time
	not_after  time.Time
	// is_ca marks the certificate as a CA in basicConstraints.
	is_ca bool
}

// to_pem returns the certificate as a PEM CERTIFICATE block.
pub fn (cert &Certificate) to_pem() string {
	block := pem.Block{
		block_type: 'CERTIFICATE'
		data:       cert.raw
	}
	return block.encode(pem.EncodeConfig{}) or {
		// encode only fails for an empty block type or header colons; neither exists here.
		panic('x509: ${err}')
	}
}

fn random_serial() ![]u8 {
	mut serial := rand.bytes(16)!
	serial[0] &= 0x7f
	if serial.all(it == 0) {
		serial[serial.len - 1] = 1
	}
	return serial
}

fn encode_basic_constraints(is_ca bool) ![]u8 {
	value := if is_ca {
		encode_sequence([encode_boolean(true)])
	} else {
		encode_sequence([])
	}
	return encode_extension(oid_basic_constraints, true, value)!
}

// create_self_signed_certificate builds, signs, and parses a version 3
// self-signed certificate. The returned Certificate is parsed back from the
// generated DER, so its fields are exactly what parse_der would report.
pub fn create_self_signed_certificate(opts CertificateOptions, signer Signer) !Certificate {
	signer.validate()!
	serial := if opts.serial.len > 0 { opts.serial } else { random_serial()! }
	if serial.all(it == 0) {
		return error('x509: serial must be a positive integer')
	}
	// Count the DER sign octet too (RFC 5280 section 4.1.2.2).
	encoded_serial := encode_integer(serial)
	if encoded_serial.len > 22 {
		return error('x509: serial exceeds 20 DER content octets')
	}
	not_before := if opts.not_before.is_zero() { time.now() } else { opts.not_before }
	not_after := if opts.not_after.is_zero() { not_before.add_days(365) } else { opts.not_after }
	if not_before.unix() >= not_after.unix() {
		return error('x509: not_after must be after not_before')
	}
	for t in [not_before, not_after] {
		if t.year < 0 || t.year > 9999 {
			return error('x509: validity year out of range')
		}
	}
	subject := opts.CsrOptions.subject_der()!
	mut extensions := [][]u8{}
	extensions << encode_basic_constraints(opts.is_ca)!
	if opts.CsrOptions.dns_names.len > 0 || opts.CsrOptions.ip_addresses.len > 0 {
		extensions << encode_san_extension(opts.CsrOptions.dns_names, opts.CsrOptions.ip_addresses)!
	}
	algorithm := signer.encode_signature_algorithm()!
	tbs := encode_tlv(tag_seq, concat_bytes([
		encode_tlv(tag_ctx0, encode_integer([u8(2)])), // version 3
		encoded_serial,
		algorithm,
		subject,
		encode_sequence([encode_time(not_before), encode_time(not_after)]),
		subject,
		signer.encode_spki()!,
		encode_tlv(tag_ctx3, encode_sequence(extensions)),
	]))
	signature := signer.sign_fn(tbs)!
	if signature.len == 0 {
		return error('x509: signer returned an empty signature')
	}
	der := encode_tlv(tag_seq, concat_bytes([
		tbs,
		algorithm,
		encode_bit_string(signature),
	]))
	return parse_der(der)!
}
