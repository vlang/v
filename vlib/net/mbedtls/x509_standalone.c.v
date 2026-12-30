module mbedtls

// Keep the static C shims in the same generated translation unit as these
// standalone wrappers. Module files can be emitted as separate C translation
// units, so the insert in mbedtls.c.v alone is not visible here.
#insert "@VEXEROOT/vlib/net/mbedtls/mbedtls_helpers.h"

import net

// build_certificate_chain parses a list of DER-encoded certificates
// (leaf-first, as TLS 1.3's Certificate message orders them — RFC 8446
// §4.4.2: "The sender's certificate MUST come in the first
// CertificateEntry in the list") into one mbedTLS certificate chain,
// entirely standalone: no mbedtls_ssl_context is constructed or needed
// (confirmed safe in x509_standalone_test.v). This is the call shape
// net.quic needs — QUIC carries the TLS 1.3 handshake over its own CRYPTO
// frames, bypassing mbedTLS's own SSL/record-layer state machine (and
// therefore the net.mbedtls.SSLConn-mediated path net.http's TLS clients
// use) entirely.
//
// The caller owns the returned chain and MUST call free_certificate_chain
// when done — mbedtls_x509_crt holds C-heap-allocated internal buffers
// with no GC visibility.
//
// DER bytes, NOT PEM: unlike this module's PEM-string helpers elsewhere
// (new_sslcerts_in_memory et al.), each `der_certs` entry is passed to
// mbedtls_x509_crt_parse with its EXACT length, no NUL-terminator byte
// appended. Confirmed against mbedTLS's own source (x509_crt.c): the
// PEM-vs-DER format sniff only checks buf[buflen-1]=='\0' combined with a
// "-----BEGIN CERTIFICATE-----" substring match; appending a NUL byte a
// real DER buffer doesn't have would be an out-of-bounds read one byte
// past a V []u8 slice's allocation, not just a harmless extra byte.
//
// This exact-length requirement is verified by SOURCE INSPECTION only, not
// by a passing test: empirically, mbedTLS's DER parser tolerates a
// too-long declared buflen for well-formed input (its ASN.1 SEQUENCE
// length is self-describing, so it simply stops reading where the
// structure says to) — passing der.len+1 here still passes every test in
// this file, because the extra out-of-bounds byte is real undefined
// behavior (adjacent-heap-memory dependent, not a guaranteed crash or
// parse failure) rather than something a functional test can observe.
// Trust the source-level reasoning above, not test results, for this one.
// Also confirmed mbedtls_x509_crt_parse_der always copies the buffer
// (own_buffer=1) rather than retaining a pointer into it, so the parsed
// chain has no dangling reference back into `der_certs` once this
// function returns.
//
// Repeated calls append, they don't overwrite: mbedtls_x509_crt_parse_der
// _internal walks to the existing tail (while crt->version != 0 &&
// crt->next != NULL) and allocates+links a new node there before parsing
// into it, so calling this in a loop on the same `chain` correctly builds
// a multi-certificate chain rather than clobbering earlier entries. This
// is source-verified (x509_crt.c), not test-verified — every test using
// this function so far passes only a single certificate (this codebase
// has one real test cert fixture available); a genuine 2+-certificate
// functional test needs a second cert and is deliberately deferred, not
// silently skipped.
pub fn build_certificate_chain(der_certs [][]u8) !&C.mbedtls_x509_crt {
	if der_certs.len == 0 {
		return error('net.mbedtls: cannot build a certificate chain from an empty list')
	}
	mut chain := &C.mbedtls_x509_crt{}
	C.mbedtls_x509_crt_init(chain)
	for i, der in der_certs {
		ret := C.mbedtls_x509_crt_parse(chain, der.data, uint(der.len))
		if ret != 0 {
			C.mbedtls_x509_crt_free(chain)
			return error_with_code('net.mbedtls: failed to parse certificate ${i} of ${der_certs.len} in the chain, mbedtls ret: ${ret}',
				ret)
		}
	}
	return chain
}

// free_certificate_chain releases a chain returned by
// build_certificate_chain. Like every other mbedTLS resource in this
// module, calling it twice on the same chain is a double-free — callers
// own exactly one matching free_certificate_chain call per
// build_certificate_chain call.
pub fn free_certificate_chain(chain &C.mbedtls_x509_crt) {
	C.mbedtls_x509_crt_free(chain)
}

fn C.v_mbedtls_x509_crt_get_sig_md(&C.mbedtls_x509_crt) int

fn C.v_mbedtls_x509_crt_get_sig_pk(&C.mbedtls_x509_crt) int

fn C.v_mbedtls_x509_crt_get_sig_pss_mgf1_md(&C.mbedtls_x509_crt) int

fn C.v_mbedtls_x509_crt_get_sig_pss_salt_len(&C.mbedtls_x509_crt) int

fn C.v_mbedtls_x509_crt_get_public_key_type(&C.mbedtls_x509_crt) int

fn C.v_mbedtls_x509_crt_get_public_key_curve_id(&C.mbedtls_x509_crt) int

fn C.v_mbedtls_x509_crt_get_next(&C.mbedtls_x509_crt) &C.mbedtls_x509_crt

fn C.v_mbedtls_x509_crt_raw_len(&C.mbedtls_x509_crt) int

fn C.v_mbedtls_x509_crt_is_self_issued(&C.mbedtls_x509_crt) int

// CertificateSignatureInfo describes one parsed X.509 certificate's signature
// and, when the issuer is present in the chain (or the certificate is
// self-issued), the issuer public key that created it. The integer algorithm
// identifiers are the vendored mbedTLS enum values; callers should map only
// combinations they explicitly support.
pub struct CertificateSignatureInfo {
pub:
	signature_public_key_type  int
	signature_digest_type      int
	signature_pss_mgf1_digest  int
	signature_pss_salt_len     int
	issuer_public_key_type     int
	issuer_public_key_curve_id int
	issuer_known               bool
	self_issued                bool
}

// certificate_signature_infos returns signature metadata for every
// certificate in a parsed chain, in the same leaf-first order as the input.
// A terminal non-self-issued certificate has `issuer_known == false`: its
// issuer key was omitted, so an ECDSA curve or RSA-PSS SPKI type cannot be
// inferred safely from that certificate's signature OID alone.
pub fn certificate_signature_infos(chain &C.mbedtls_x509_crt) []CertificateSignatureInfo {
	mut infos := []CertificateSignatureInfo{}
	mut current := unsafe { chain }
	for current != unsafe { nil } {
		next := C.v_mbedtls_x509_crt_get_next(current)
		self_issued := C.v_mbedtls_x509_crt_is_self_issued(current) == 1
		mut issuer_public_key_type := -1
		mut issuer_public_key_curve_id := -1
		mut issuer_known := false
		if next != unsafe { nil } {
			issuer_public_key_type = C.v_mbedtls_x509_crt_get_public_key_type(next)
			issuer_public_key_curve_id = C.v_mbedtls_x509_crt_get_public_key_curve_id(next)
			issuer_known = true
		} else if self_issued {
			issuer_public_key_type = C.v_mbedtls_x509_crt_get_public_key_type(current)
			issuer_public_key_curve_id = C.v_mbedtls_x509_crt_get_public_key_curve_id(current)
			issuer_known = true
		}
		infos << CertificateSignatureInfo{
			signature_public_key_type:  C.v_mbedtls_x509_crt_get_sig_pk(current)
			signature_digest_type:      C.v_mbedtls_x509_crt_get_sig_md(current)
			signature_pss_mgf1_digest:  C.v_mbedtls_x509_crt_get_sig_pss_mgf1_md(current)
			signature_pss_salt_len:     C.v_mbedtls_x509_crt_get_sig_pss_salt_len(current)
			issuer_public_key_type:     issuer_public_key_type
			issuer_public_key_curve_id: issuer_public_key_curve_id
			issuer_known:               issuer_known
			self_issued:                self_issued
		}
		current = unsafe { next }
	}
	return infos
}

// MbedtlsMdType names the subset of mbedtls_md_type_t (md.h) this module's
// signature-verification functions accept, as the exact enum values mbedTLS
// itself defines (confirmed against the vendored header, not assumed) --
// TLS 1.3's three mandatory-to-implement hash algorithms for
// CertificateVerify (RFC 8446 §4.2.3: ecdsa_secp256r1_sha256 and the three
// rsa_pss_rsae_* schemes) and nothing else, since nothing else is used
// anywhere in this codebase yet.
pub enum MbedtlsMdType {
	sha256 = 0x09
	sha384 = 0x0a
	sha512 = 0x0b
}

// mbedtls_pk_type_t values (pk.h) needed to select mbedtls_pk_verify_ext's
// signature-scheme dispatch. Not the full enum -- only these two are ever
// used here (mbedtls_pk_verify_ext independently determines RSA-vs-EC
// compatibility from the key itself via mbedtls_pk_can_do; these values only
// pick which SIGNATURE ALGORITHM to check the key against).
const pk_type_ecdsa = i32(4)
const pk_type_rsassa_pss = i32(6)

// get_leaf_public_key returns the public key of `chain`'s HEAD certificate
// -- the "leaf"/end-entity certificate. build_certificate_chain always
// parses the sender's own certificate first (RFC 8446 §4.4.2's own wire
// order: "The sender's certificate MUST come in the first CertificateEntry
// in the list"), and mbedtls_x509_crt_parse's chain-append walks forward
// from that head node to link subsequent certificates -- so `chain` itself,
// unwalked, already points at the leaf. The returned pointer's lifetime is
// tied to `chain`: do not call this after free_certificate_chain.
pub fn get_leaf_public_key(chain &C.mbedtls_x509_crt) &C.mbedtls_pk_context {
	return C.v_mbedtls_x509_crt_get_pk(chain)
}

// parsed_der_length parses `der` as one certificate and returns the number of its
// bytes that the certificate occupies. mbedTLS accepts bytes after a certificate
// and ignores them, so a result shorter than der.len means der held more than
// the certificate.
pub fn parsed_der_length(der []u8) !int {
	chain := build_certificate_chain([der])!
	defer {
		free_certificate_chain(chain)
	}
	return C.v_mbedtls_x509_crt_raw_len(chain)
}

fn C.v_mbedtls_pk_ec_group_id(pk &C.mbedtls_pk_context) int

// ecp_group_id_secp256r1 is MBEDTLS_ECP_DP_SECP256R1's enum value (ecp.h):
// MBEDTLS_ECP_DP_NONE=0, SECP192R1=1, SECP224R1=2, SECP256R1=3 -- confirmed
// directly against the vendored header's enum declaration order, not
// assumed, since C doesn't otherwise guarantee an unlisted enum's numeric
// value stays stable across versions.
const ecp_group_id_secp256r1 = 3

// public_key_curve_is_secp256r1 reports whether `pk` is an EC key on the
// secp256r1 (P-256, aka prime256v1/NIST P-256) curve specifically --
// distinct from merely being *an* EC key, which mbedtls_pk_verify_ext alone
// confirms. A TLS 1.3 SignatureScheme like ecdsa_secp256r1_sha256 names one
// exact curve (RFC 8446 §4.2.3); a certificate whose EC key is actually
// P-384/P-521/any other curve must not be accepted under that scheme name,
// even though the signature math itself would verify correctly for a
// genuine signature made with that OTHER curve's key (this isn't a broken-
// crypto scenario, it's a protocol-identity mismatch between the claimed
// scheme and the actual key).
pub fn public_key_curve_is_secp256r1(pk &C.mbedtls_pk_context) bool {
	return C.v_mbedtls_pk_ec_group_id(pk) == ecp_group_id_secp256r1
}

// verify_ecdsa_signature checks an ECDSA signature over `hash` -- a digest
// the CALLER has already computed using the algorithm `md_alg` names; this
// function does not hash `hash` itself. `pk` may be an MBEDTLS_PK_ECKEY
// context (the type produced by parsing an EC certificate, not specifically
// MBEDTLS_PK_ECDSA) -- confirmed against pk_wrap.c's eckey_can_do(), which
// explicitly accepts MBEDTLS_PK_ECDSA verification requests against an
// MBEDTLS_PK_ECKEY-typed key, not assumed from the type names alone.
pub fn verify_ecdsa_signature(pk &C.mbedtls_pk_context, md_alg MbedtlsMdType, hash []u8, signature []u8) ! {
	ret := C.mbedtls_pk_verify_ext(pk_type_ecdsa, nil, pk, i32(md_alg), hash.data,
		uint(hash.len), signature.data, uint(signature.len))
	if ret != 0 {
		return error_with_code('net.mbedtls: ECDSA signature verification failed, mbedtls ret: ${ret}',
			ret)
	}
}

// verify_rsa_pss_signature checks an RSASSA-PSS signature the same way,
// with the salt length pinned to exactly `hash.len` (not
// MBEDTLS_RSA_SALT_LEN_ANY) -- RFC 8446 §4.2.3 mandates this for TLS 1.3's
// rsa_pss_rsae_* schemes ("the length of the Salt MUST equal the length of
// the digest algorithm"), and this vendored build enforces it rather than
// silently ignoring it: MBEDTLS_USE_PSA_CRYPTO is disabled (confirmed in
// mbedtls_config.h, not assumed), so mbedtls_pk_verify_ext's documented
// "salt length not verified under PSA crypto" caveat does not apply here.
// The check itself is real, not a no-op: rsa.c's rsa_rsassa_pss_verify_ext
// rejects a mismatch outright ("if (expected_salt_len !=
// MBEDTLS_RSA_SALT_LEN_ANY && observed_salt_len != (size_t)
// expected_salt_len) { ... fail }") whenever a specific length (not
// MBEDTLS_RSA_SALT_LEN_ANY) is supplied -- confirmed by reading rsa.c, not
// assumed from the header comment alone. mbedTLS's own TLS 1.3
// implementation sets expected_salt_len the identical way for the identical
// reason (ssl_tls13_generic.c: `rsassa_pss_options.expected_salt_len =
// PSA_HASH_LENGTH(hash_alg)`), so this isn't a novel usage pattern.
pub fn verify_rsa_pss_signature(pk &C.mbedtls_pk_context, md_alg MbedtlsMdType, hash []u8, signature []u8) ! {
	mut opts := C.mbedtls_pk_rsassa_pss_options{
		mgf1_hash_id:      int(md_alg)
		expected_salt_len: hash.len
	}
	ret := C.mbedtls_pk_verify_ext(pk_type_rsassa_pss, &opts, pk, i32(md_alg), hash.data,
		uint(hash.len), signature.data, uint(signature.len))
	if ret != 0 {
		return error_with_code('net.mbedtls: RSA-PSS signature verification failed, mbedtls ret: ${ret}',
			ret)
	}
}

// parse_default_ca_bundle adds the certificates of the default trust store to
// `chain`. mbedtls_x509_crt_parse returns a positive count when it rejected
// only some certificates of a PEM bundle. Such certificates are skipped: OS
// stores can hold certificates that mbedTLS does not support, and leaving one
// out only narrows the set of trusted roots. A bundle without any usable
// certificate gives a negative result, and is an error.
fn parse_default_ca_bundle(chain &C.mbedtls_x509_crt, pem string) ! {
	ret := C.mbedtls_x509_crt_parse(chain, pem.str, uint(pem.len + 1))
	if ret < 0 {
		return error_with_code('failed to parse the default CA bundle, ret: ${ret}',
			net.err_tls_certificate_invalid_code)
	}
	$if trace_ssl ? {
		if ret > 0 {
			eprintln('net.mbedtls: skipped ${ret} unsupported certificate(s) of the default CA bundle')
		}
	}
}

// verify_certificate_chain validates `chain` (from build_certificate_chain)
// against `ca_bundle_pem`, one or more trusted CA certificates concatenated
// in PEM format, AND that `hostname` matches the leaf certificate's
// SAN/CN. An empty `ca_bundle_pem` selects the default trust store (the OS
// store, or an application-installed fallback when the OS has none); it never
// means "skip verification". An explicitly configured but empty CA input must
// be rejected by the caller before reaching here, so that case stays
// distinguishable from "not configured".
//
// `hostname` is passed straight through as mbedtls_x509_crt_verify's `cn`
// parameter — mbedTLS itself does the SAN/CN matching (DNS names and IP
// addresses fully supported per its own doc comment), the same mechanism
// mbedtls_ssl_set_hostname wires into a full SSL handshake's verification,
// which this standalone call deliberately bypasses. An empty `hostname`
// is intentionally NOT special-cased into "skip the check" (passing nil to
// mbedTLS): it is passed through as an empty C string, which cannot match
// any real certificate's SAN/CN, so a caller that forgets to supply a real
// hostname fails closed instead of silently disabling verification.
pub fn verify_certificate_chain(chain &C.mbedtls_x509_crt, ca_bundle_pem string, hostname string) ! {
	mut ca_chain := C.mbedtls_x509_crt{}
	C.mbedtls_x509_crt_init(&ca_chain)
	defer {
		C.mbedtls_x509_crt_free(&ca_chain)
	}
	if ca_bundle_pem == '' {
		parse_default_ca_bundle(&ca_chain, default_ca_store()!.pem) or {
			return error_with_code('net.mbedtls: ${err.msg()}', err.code())
		}
	} else {
		// ca_bundle_pem.str (not .bytes()): mbedtls_x509_crt_parse's PEM path
		// needs a real NUL-terminated buffer (it scans for
		// "-----BEGIN CERTIFICATE-----" and buf[buflen-1]=='\0'). A V string's
		// own .str buffer is always NUL-terminated internally for C interop,
		// but .bytes() allocates a fresh []u8 of exactly .len bytes with no
		// such trailing byte -- passing pem.len + 1 with a .bytes()-derived
		// buffer reads one byte past the allocation (confirmed via ASan:
		// heap-buffer-overflow in mbedtls_x509_crt_parse). Matches every other
		// PEM-parsing call site's own convention in this module
		// (new_sslcerts_in_memory_with_rng et al., which all pass `<string>.str`).
		parse_ret := C.mbedtls_x509_crt_parse(&ca_chain, ca_bundle_pem.str,
			uint(ca_bundle_pem.len + 1))
		// != 0, not < 0: for a PEM bundle specifically (unlike the DER path in
		// build_certificate_chain), mbedtls_x509_crt_parse can return a
		// POSITIVE count of certificates it failed to parse when others in the
		// same bundle succeeded. Treating that as success would silently trust
		// a caller-supplied CA bundle that's partially malformed/corrupted.
		// Matches every other PEM-parsing call site's own convention in this
		// module (new_sslcerts_in_memory_with_rng et al., all `!= 0`).
		if parse_ret != 0 {
			return error_with_code('net.mbedtls: failed to parse CA bundle, mbedtls ret: ${parse_ret}',
				parse_ret)
		}
	}

	mut flags := u32(0)
	verify_ret := C.mbedtls_x509_crt_verify(chain, &ca_chain, nil, &char(hostname.str),
		&flags, nil, nil)
	if verify_ret != 0 {
		return error_with_code('net.mbedtls: certificate chain verification failed, mbedtls ret: ${verify_ret}, flags: 0x${flags:x}',
			verify_ret)
	}
}

fn C.v_mbedtls_check_server_cert_usage(crt &C.mbedtls_x509_crt) int

// check_server_cert_usage verifies `chain`'s LEAF certificate is actually
// usable as a TLS server signing key: its keyUsage extension (if present)
// permits digitalSignature, and its extendedKeyUsage extension (if
// present) permits serverAuth. mbedtls_x509_crt_verify (verify_certificate_chain
// above) only checks chain-of-trust and hostname/SAN -- a real TLS
// handshake separately enforces this via mbedtls_ssl_check_cert_usage,
// which this standalone (never-constructs-an-SSL-context) call path has no
// equivalent for otherwise. Without this, a certificate that chains to a
// trusted CA and matches the hostname, but was issued restricted to a
// DIFFERENT purpose (e.g. clientAuth-only EKU, or a KeyUsage lacking
// digitalSignature), would still be accepted as a QUIC/TLS 1.3 server
// certificate (Codex P1, vlang/v#27680 pullrequestreview-4783410111).
// `chain` must be the HEAD node of a chain built by build_certificate_chain
// (the leaf), same precondition as get_leaf_public_key.
pub fn check_server_cert_usage(chain &C.mbedtls_x509_crt) ! {
	ret := C.v_mbedtls_check_server_cert_usage(chain)
	if ret != 0 {
		return error_with_code('net.mbedtls: leaf certificate is not usable as a TLS server signing key (missing digitalSignature KeyUsage or serverAuth ExtendedKeyUsage), mbedtls ret: ${ret}',
			ret)
	}
}
