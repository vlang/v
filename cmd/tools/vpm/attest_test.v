module main

import encoding.hex as hexcode
import os

// RFC 8032 section 7.1, test 1.
const attest_test_seed_hex = '9d61b19deffd5a60ba844af492ec2cc44449c5697b326919703bac031cae7f60'

fn attestation_verifies(attestation Attestation) bool {
	verify_attestation(attestation) or { return false }
	return true
}

fn attestation_matches_module(attestation Attestation, path string) bool {
	verify_attestation_for_module(attestation, path) or { return false }
	return true
}

fn with_statement(attestation Attestation, statement AttestationStatement) Attestation {
	return Attestation{
		statement: statement
		signature: attestation.signature
	}
}

fn test_attestation_roundtrip_and_tamper_detection() {
	dir := os.join_path(os.vtmp_dir(), 'vpm_attest_${os.getpid()}')
	os.rmdir_all(dir) or {}
	os.mkdir_all(dir)!
	defer {
		os.rmdir_all(dir) or {}
	}
	os.write_file(os.join_path(dir, 'v.mod'),
		"Module{\n\tname: 'attest_demo'\n\tversion: '1.2.3'\n}\n")!
	seed := hexcode.decode(attest_test_seed_hex)!
	attestation := sign_attestation('attest_demo', dir, seed)!
	assert attestation.statement.module_name == 'attest_demo'
	assert attestation.statement.content_sha256 == dir_sha256(dir)!
	assert attestation_verifies(attestation), 'a freshly signed attestation did not verify'
	assert attestation_matches_module(attestation, dir), 'the attested module did not match'

	os.write_file(os.join_path(dir, 'extra.v'), 'module attest_demo\n')!
	assert !attestation_matches_module(attestation, dir), 'a changed module matched the attestation'

	tampered := with_statement(attestation, AttestationStatement{
		...attestation.statement
		content_sha256: '0'.repeat(64)
	})
	assert !attestation_verifies(tampered), 'a tampered statement verified'

	wrong_schema := with_statement(attestation, AttestationStatement{
		...attestation.statement
		schema: 'v-attestation/v0'
	})
	assert !attestation_verifies(wrong_schema), 'an unknown schema verified'
}
