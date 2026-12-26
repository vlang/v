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

fn test_attestation_files_are_created_exclusively() {
	dir := os.join_path(os.vtmp_dir(), 'vpm_attest_files_${os.getpid()}')
	os.mkdir(dir)!
	defer { os.rmdir_all(dir) or {} }
	path := os.join_path(dir, 'seed')
	write_attestation_file(path, 'original', 0o600)!
	$if !windows {
		info := os.stat(path)!
		assert info.mode & 0o077 == 0
	}
	for mode in [0o600, 0o666] {
		mut rejected := false
		write_attestation_file(path, 'replacement', mode) or { rejected = true }
		assert rejected
		contents := os.read_file(path)!
		assert contents == 'original'
	}
}

fn test_attest_options_do_not_become_module_names() {
	for args in [
		['attest', '-key', 'seed', '-o', 'output.json', 'demo'],
		['attest', '-o', 'output.json', 'demo', '-key', 'seed'],
		['-key', 'registry', 'attest', 'demo', '-o', 'output.json'],
	] {
		assert parse_vpm_command(args) == 'attest'
		assert parse_query_args(args, 'attest') == ['demo']
	}
	assert parse_query_args(['attest', '-o', 'seed', 'keygen'], 'attest') == ['keygen']
}
