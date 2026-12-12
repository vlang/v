module x509

import crypto.pem
import encoding.utf8

// CsrOptions describes the subject distinguished name and subject
// alternative names of a certificate request or a certificate.
pub struct CsrOptions {
pub mut:
	common_name         string
	organization        string
	organizational_unit string
	country             string
	state               string
	locality            string
	dns_names           []string
	ip_addresses        []string
}

fn utf8_name_attribute(oid string, value string) !NameAttribute {
	if !utf8.validate_str(value) {
		return error('x509: subject value for `${oid}` is not valid UTF-8')
	}
	return NameAttribute{
		oid:   oid
		value: value
		tag:   tag_utf8string
	}
}

// name_attributes returns the subject RDNs in conventional order.
fn (opts CsrOptions) name_attributes() ![]NameAttribute {
	mut attributes := []NameAttribute{}
	if opts.country.len > 0 {
		if opts.country.len != 2 {
			return error('x509: country must be a two-letter code')
		}
		for c in opts.country.bytes() {
			if !(c >= `A` && c <= `Z`) && !(c >= `a` && c <= `z`) {
				return error('x509: country must be a two-letter code')
			}
		}
		attributes << NameAttribute{
			oid:   oid_country
			value: opts.country
			tag:   tag_printable
		}
	}
	if opts.state.len > 0 {
		attributes << utf8_name_attribute(oid_state, opts.state)!
	}
	if opts.locality.len > 0 {
		attributes << utf8_name_attribute(oid_locality, opts.locality)!
	}
	if opts.organization.len > 0 {
		attributes << utf8_name_attribute(oid_organization, opts.organization)!
	}
	if opts.organizational_unit.len > 0 {
		attributes << utf8_name_attribute(oid_organizational_unit, opts.organizational_unit)!
	}
	if opts.common_name.len > 0 {
		attributes << utf8_name_attribute(oid_common_name, opts.common_name)!
	}
	return attributes
}

fn (opts CsrOptions) subject_der() ![]u8 {
	attributes := opts.name_attributes()!
	if attributes.len == 0 {
		return error('x509: empty subject')
	}
	return encode_name(attributes)
}

// encode_san_extension encodes the subjectAltName extension value.
fn encode_san_extension(dns_names []string, ip_addresses []string) ![]u8 {
	mut names := [][]u8{}
	for name in dns_names {
		if !valid_dns_name(name, true) {
			return error('x509: invalid DNS name `${name}`')
		}
		names << encode_tlv(tag_dnsname, name.bytes())
	}
	for address in ip_addresses {
		names << encode_tlv(tag_ipaddress, ip_to_bytes(address)!)
	}
	if names.len == 0 {
		return error('x509: no subject alternative names')
	}
	value := encode_tlv(tag_seq, concat_bytes(names))
	return encode_extension(oid_san, false, value)!
}

// attributes_der encodes the [0] IMPLICIT Attributes of a CSR, carrying the
// subject alternative names in a PKCS#9 extensionRequest attribute.
fn (opts CsrOptions) attributes_der() ![]u8 {
	if opts.dns_names.len == 0 && opts.ip_addresses.len == 0 {
		return encode_tlv(0xa0, []u8{})
	}
	extensions := encode_sequence([encode_san_extension(opts.dns_names, opts.ip_addresses)!])
	attribute := encode_sequence([encode_oid(oid_extension_request)!, encode_set([extensions])])
	return encode_tlv(0xa0, attribute)
}

// CertificateRequest is a parsed PKCS#10 certification request. Its
// signature is not verified on parse: use the public key with a signature
// library to do that.
pub struct CertificateRequest {
pub:
	version             int
	subject             map[string]string
	dns_names           []string
	ip_addresses        []string
	public_key          []u8
	signature_algorithm string
	raw                 []u8
}

// common_name returns the subject CN, or '' if absent.
pub fn (request &CertificateRequest) common_name() string {
	return request.subject[oid_common_name] or { '' }
}

// organization returns the subject O, or '' if absent.
pub fn (request &CertificateRequest) organization() string {
	return request.subject[oid_organization] or { '' }
}

// to_der returns the complete DER encoding of the request.
pub fn (request &CertificateRequest) to_der() []u8 {
	return request.raw.clone()
}

// to_pem returns the request as a PEM CERTIFICATE REQUEST block.
pub fn (request &CertificateRequest) to_pem() string {
	block := pem.Block{
		block_type: 'CERTIFICATE REQUEST'
		data:       request.raw
	}
	return block.encode(pem.EncodeConfig{}) or {
		// encode only fails for an empty block type or header colons; neither exists here.
		panic('x509: ${err}')
	}
}

// create_certificate_request builds and signs a PKCS#10 request, returning
// it parsed from its own DER encoding.
pub fn create_certificate_request(opts CsrOptions, signer Signer) !CertificateRequest {
	signer.validate()!
	cri := encode_tlv(tag_seq, concat_bytes([
		encode_integer([u8(0)]),
		opts.subject_der()!,
		signer.encode_spki()!,
		opts.attributes_der()!,
	]))
	signature := signer.sign_fn(cri)!
	if signature.len == 0 {
		return error('x509: signer returned an empty signature')
	}
	der := encode_tlv(tag_seq, concat_bytes([
		cri,
		signer.encode_signature_algorithm()!,
		encode_bit_string(signature),
	]))
	return parse_certificate_request(der)!
}

// parse_certificate_request parses one complete DER PKCS#10 request
// without verifying its signature.
pub fn parse_certificate_request(der []u8) !CertificateRequest {
	body := expect_tag(der, 0, tag_seq, 'certificate request')!
	if tlv_total_len(der, 0)! != der.len {
		return error('x509: trailing certificate request data')
	}
	cri := expect_tag(body, 0, tag_seq, 'certificationRequestInfo')!
	mut pos := skip_tlv(body, 0)!
	algorithm := expect_tag(body, pos, tag_seq, 'signature algorithm')!
	signature_algorithm := parse_algorithm(algorithm)!
	pos = skip_tlv(body, pos)!
	signature := expect_tag(body, pos, tag_bitstring, 'signature')!
	validate_bitstring(signature)!
	if signature.len < 2 || signature[0] != 0 || skip_tlv(body, pos)! != body.len {
		return error('x509: invalid certificate request signature encoding')
	}

	mut cpos := 0
	version := expect_tag(cri, cpos, tag_integer, 'version')!
	if version.len != 1 || version[0] != 0 {
		return error('x509: unsupported certificate request version')
	}
	cpos = skip_tlv(cri, cpos)!
	subject := parse_name(expect_tag(cri, cpos, tag_seq, 'subject')!)!
	cpos = skip_tlv(cri, cpos)!
	spki := expect_tag(cri, cpos, tag_seq, 'subjectPublicKeyInfo')!
	cpos = skip_tlv(cri, cpos)!
	_ := parse_algorithm(expect_tag(spki, 0, tag_seq, 'public key algorithm')!)!
	key_pos := skip_tlv(spki, 0)!
	public_key := expect_tag(spki, key_pos, tag_bitstring, 'public key')!
	validate_bitstring(public_key)!
	if public_key.len < 2 || public_key[0] != 0 {
		return error('x509: invalid public key BIT STRING')
	}
	if skip_tlv(spki, key_pos)! != spki.len {
		return error('x509: trailing public key data')
	}
	attributes := expect_tag(cri, cpos, 0xa0, 'attributes')!
	cpos = skip_tlv(cri, cpos)!
	if cpos != cri.len {
		return error('x509: unexpected certificationRequestInfo field')
	}
	san := parse_csr_attributes(attributes)!
	return CertificateRequest{
		version:             0
		subject:             subject
		dns_names:           san.dns
		ip_addresses:        san.ips
		public_key:          public_key[1..].clone()
		signature_algorithm: signature_algorithm
		raw:                 der.clone()
	}
}

// parse_certificate_request_pem parses the first CERTIFICATE REQUEST block
// of PEM text.
pub fn parse_certificate_request_pem(pem_text string) !CertificateRequest {
	mut rest := pem_text
	mut saw_block := false
	for {
		block, next := pem.decode(rest) or {
			return error(if saw_block {
				'x509: no CERTIFICATE REQUEST PEM block found'
			} else {
				'x509: no PEM block found'
			})
		}
		saw_block = true
		if block.block_type == 'CERTIFICATE REQUEST'
			|| block.block_type == 'NEW CERTIFICATE REQUEST' {
			return parse_certificate_request(block.data)
		}
		rest = next
	}
	return error('x509: no CERTIFICATE REQUEST PEM block found')
}

// parse_csr_attributes validates every attribute and collects SAN names from
// the PKCS#9 extensionRequest attribute.
fn parse_csr_attributes(body []u8) !SanNames {
	mut pos := 0
	mut seen := map[string]bool{}
	mut seen_ext := map[string]bool{}
	mut san := SanNames{}
	for pos < body.len {
		attribute := expect_tag(body, pos, tag_seq, 'attribute')!
		pos = skip_tlv(body, pos)!
		oid := oid_string(expect_tag(attribute, 0, tag_oid, 'attribute OID')!)!
		if oid in seen {
			return error('x509: duplicate attribute `${oid}`')
		}
		seen[oid] = true
		values_pos := skip_tlv(attribute, 0)!
		values := expect_tag(attribute, values_pos, tag_set, 'attribute values')!
		if skip_tlv(attribute, values_pos)! != attribute.len {
			return error('x509: trailing attribute data')
		}
		if values.len == 0 {
			return error('x509: empty attribute values')
		}
		if oid != oid_extension_request {
			validate_tlv_list(values)!
			continue
		}
		mut value_pos := 0
		mut extension_count := 0
		for value_pos < values.len {
			extensions := expect_tag(values, value_pos, tag_seq, 'extensions')!
			value_pos = skip_tlv(values, value_pos)!
			mut ext_pos := 0
			for ext_pos < extensions.len {
				ext_pos = parse_csr_extension(extensions, ext_pos, mut seen_ext,
					mut san)!
				extension_count++
			}
		}
		if extension_count == 0 {
			return error('x509: empty extension request')
		}
	}
	return san
}

fn validate_tlv_list(body []u8) ! {
	mut pos := 0
	for pos < body.len {
		pos = skip_tlv(body, pos)!
	}
}

fn parse_csr_extension(body []u8, pos int, mut seen map[string]bool, mut san SanNames) !int {
	extension := expect_tag(body, pos, tag_seq, 'extension')!
	next := skip_tlv(body, pos)!
	oid := oid_string(expect_tag(extension, 0, tag_oid, 'extension OID')!)!
	if oid in seen {
		return error('x509: duplicate extension `${oid}`')
	}
	seen[oid] = true
	mut value_pos := skip_tlv(extension, 0)!
	if value_pos < extension.len && extension[value_pos] == tag_boolean {
		critical := expect_tag(extension, value_pos, tag_boolean, 'critical BOOLEAN')!
		if critical.len != 1 || critical[0] != 0xff {
			return error('x509: invalid critical BOOLEAN')
		}
		value_pos = skip_tlv(extension, value_pos)!
	}
	value := expect_tag(extension, value_pos, tag_octet_string, 'extension value')!
	if skip_tlv(extension, value_pos)! != extension.len {
		return error('x509: trailing extension data')
	}
	if oid == oid_san {
		san = parse_san(value)!
	}
	return next
}
