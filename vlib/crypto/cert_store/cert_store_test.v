module cert_store

import encoding.base64
import os

// synthetic_der returns a deterministic, non-empty DER-like byte blob. The
// tests only need round-tripping and byte equality, not an ASN.1 parser.
fn synthetic_der(seed u8, len int) []u8 {
	mut der := []u8{len: len}
	for i in 0 .. len {
		der[i] = u8((int(seed) * 31 + i * 7) % 251 + 1)
	}
	der[0] = 0x30 // ASN.1 SEQUENCE tag
	return der
}

fn pem_block(der []u8) string {
	encoded := base64.encode(der)
	mut out := '${pem_begin}\n'
	for start := 0; start < encoded.len; start += 64 {
		end := if start + 64 < encoded.len { start + 64 } else { encoded.len }
		out += encoded[start..end] + '\n'
	}
	return out + '${pem_end}\n'
}

fn temp_dir(name string) !string {
	dir := os.join_path(os.vtmp_dir(), 'cert_store_${name}_${os.getpid()}')
	os.mkdir_all(dir)!
	return dir
}

fn save_env() (string, string) {
	return os.getenv('SSL_CERT_FILE'), os.getenv('SSL_CERT_DIR')
}

fn restore_env(old_file string, old_dir string) {
	os.setenv('SSL_CERT_FILE', old_file, true)
	os.setenv('SSL_CERT_DIR', old_dir, true)
}

fn test_empty_store() {
	mut store := empty_store()
	assert store.roots().len == 0
	assert !store.contains_der(synthetic_der(1, 16))
	if _ := store.append_der([]u8{}) {
		assert false, 'empty DER must be rejected'
	} else {
		assert err.msg().contains('empty DER')
	}
	assert store.roots().len == 0
}

fn test_append_der_and_contains() {
	first := synthetic_der(1, 37)
	second := synthetic_der(2, 73)
	mut store := empty_store()
	store.append_der(first)!
	store.append_der(second)!
	store.append_der(first.clone())! // duplicate is ignored
	roots := store.roots()
	assert roots.len == 2
	assert roots[0] == first
	assert roots[1] == second
	assert store.contains_der(first)
	assert store.contains_der(second)
	assert !store.contains_der(synthetic_der(3, 37))
	assert !store.contains_der([]u8{})
}

fn test_append_pem_roundtrip() {
	first := synthetic_der(4, 96)
	second := synthetic_der(5, 130)
	pem := 'Certificate bag\n' + pem_block(first) + '\r\n' + pem_block(second)
	mut store := empty_store()
	store.append_pem(pem.bytes())!
	assert store.roots().len == 2
	assert store.contains_der(first)
	assert store.contains_der(second)
	// Appending the same PEM again does not create duplicates.
	store.append_pem(pem.bytes())!
	assert store.roots().len == 2
}

fn test_ssl_cert_file() {
	dir := temp_dir('file')!
	defer {
		os.rmdir_all(dir) or {}
	}
	first := synthetic_der(6, 64)
	second := synthetic_der(7, 80)
	path := os.join_path(dir, 'bundle.pem')
	os.write_file(path, pem_block(first) + pem_block(second))!
	old_file, old_dir := save_env()
	os.setenv('SSL_CERT_FILE', path, true)
	os.setenv('SSL_CERT_DIR', '', true)
	defer {
		restore_env(old_file, old_dir)
	}
	store := system_store()!
	assert store.roots().len == 2
	assert store.contains_der(first)
	assert store.contains_der(second)
}

fn test_ssl_cert_dir() {
	dir := temp_dir('dir')!
	defer {
		os.rmdir_all(dir) or {}
	}
	first := synthetic_der(8, 48)
	second := synthetic_der(9, 52)
	os.write_file(os.join_path(dir, 'b.pem'), pem_block(second))!
	os.write_file(os.join_path(dir, 'a.pem'), pem_block(first))!
	os.write_file(os.join_path(dir, 'notes.txt'), 'not a certificate')!
	os.mkdir_all(os.join_path(dir, 'nested'))!
	old_file, old_dir := save_env()
	os.setenv('SSL_CERT_FILE', '', true)
	os.setenv('SSL_CERT_DIR', dir, true)
	defer {
		restore_env(old_file, old_dir)
	}
	store := system_store()!
	assert store.roots().len == 2
	assert store.contains_der(first)
	assert store.contains_der(second)
}

fn test_ssl_cert_file_wins_over_dir() {
	dir := temp_dir('precedence')!
	defer {
		os.rmdir_all(dir) or {}
	}
	file_der := synthetic_der(10, 40)
	dir_der := synthetic_der(11, 40)
	file := os.join_path(dir, 'file.pem')
	cert_dir := os.join_path(dir, 'certs')
	os.mkdir_all(cert_dir)!
	os.write_file(file, pem_block(file_der))!
	os.write_file(os.join_path(cert_dir, 'ca.pem'), pem_block(dir_der))!
	old_file, old_dir := save_env()
	os.setenv('SSL_CERT_FILE', file, true)
	os.setenv('SSL_CERT_DIR', cert_dir, true)
	defer {
		restore_env(old_file, old_dir)
	}
	store := system_store()!
	assert store.roots().len == 1
	assert store.contains_der(file_der)
	assert !store.contains_der(dir_der)
}

fn test_malformed_pem_is_rejected() {
	cases := [
		'no markers at all',
		'-----BEGIN CERTIFICATE-----\nQUJD\n',
		'-----BEGIN CERTIFICATE-----\nQUJD\n-----END PRIVATE KEY-----\n',
		'-----BEGIN CERTIFICATE-----\n@@@@\n-----END CERTIFICATE-----\n',
		'-----BEGIN CERTIFICATE-----\n-----END CERTIFICATE-----\n',
		'junk -----BEGIN CERTIFICATE-----\nQUJD\n-----END CERTIFICATE-----\n',
		'-----BEGIN CERTIFICATE-----\n-----BEGIN CERTIFICATE-----\nQUJD\n-----END CERTIFICATE-----\n',
	]
	for case in cases {
		mut store := empty_store()
		if _ := store.append_pem(case.bytes()) {
			assert false, 'malformed PEM accepted: `${case}`'
		} else {
			assert err.msg().starts_with('cert_store:')
		}
		assert store.roots().len == 0
	}
}

fn test_system_store_rejects_broken_env_overrides() {
	dir := temp_dir('broken_env')!
	defer {
		os.rmdir_all(dir) or {}
	}
	bad_file := os.join_path(dir, 'bad.pem')
	os.write_file(bad_file, '-----BEGIN CERTIFICATE-----\n@@@@\n-----END CERTIFICATE-----\n')!
	old_file, old_dir := save_env()
	defer {
		restore_env(old_file, old_dir)
	}

	os.setenv('SSL_CERT_FILE', os.join_path(dir, 'missing.pem'), true)
	if _ := system_store() {
		assert false, 'missing SSL_CERT_FILE must fail'
	} else {
		assert err.msg().contains('cannot read')
	}

	os.setenv('SSL_CERT_FILE', bad_file, true)
	if _ := system_store() {
		assert false, 'malformed SSL_CERT_FILE must fail'
	} else {
		assert err.msg().contains('invalid base64')
	}

	os.setenv('SSL_CERT_FILE', '', true)
	os.setenv('SSL_CERT_DIR', os.join_path(dir, 'missing_dir'), true)
	if _ := system_store() {
		assert false, 'missing SSL_CERT_DIR must fail'
	} else {
		assert err.msg().contains('CA directory does not exist')
	}

	bad_dir := os.join_path(dir, 'certs')
	os.mkdir_all(bad_dir)!
	os.write_file(os.join_path(bad_dir, 'broken.pem'), '-----BEGIN CERTIFICATE-----\n@@@@\n-----END CERTIFICATE-----\n')!
	os.setenv('SSL_CERT_DIR', bad_dir, true)
	if _ := system_store() {
		assert false, 'malformed file in SSL_CERT_DIR must fail'
	} else {
		assert err.msg().contains('invalid base64')
	}
}

fn test_system_store_without_env_does_not_panic() {
	old_file, old_dir := save_env()
	os.setenv('SSL_CERT_FILE', '', true)
	os.setenv('SSL_CERT_DIR', '', true)
	defer {
		restore_env(old_file, old_dir)
	}
	if store := system_store() {
		assert store.roots().len > 0
	} else {
		assert err.msg().starts_with('cert_store:')
	}
}
