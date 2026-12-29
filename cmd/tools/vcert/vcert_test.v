module main

import json2
import os

const test_hex_len = 64

fn make_test_dir(name string) !string {
	dir := os.join_path(os.vtmp_dir(), 'vcert_${name}_${os.getpid()}')
	os.rmdir_all(dir) or {}
	os.mkdir_all(dir)!
	return dir
}

fn write_fixture(path string, content string) ! {
	parent := os.dir(path)
	if !os.is_dir(parent) {
		os.mkdir_all(parent)!
	}
	os.write_file(path, content)!
}

fn has_line(lines []string, needle string) bool {
	for line in lines {
		if line.contains(needle) {
			return true
		}
	}
	return false
}

fn make_source_tree(root string) !string {
	src := os.join_path(root, 'src')
	write_fixture(os.join_path(src, 'a.v'), 'module main\n\n@[noalloc]\nfn fast() {}\n')!
	write_fixture(os.join_path(src, 'sub', 'b.v'), 'module sub\n\nfn helper() {}\n')!
	write_fixture(os.join_path(src, 'vc', 'generated.v'), 'module vc\n')!
	write_fixture(os.join_path(src, 'thirdparty', 'lib.v'), 'module thirdparty\n')!
	return src
}

fn read_cert(path string) !Certificate {
	return json2.decode[Certificate](os.read_file(path)!)!
}

fn write_cert(path string, cert Certificate) ! {
	os.write_file(path, json2.encode(cert, prettify: true) + '\n')!
}

fn test_keygen_emit_verify_happy_path() {
	root := make_test_dir('happy')!
	key := os.join_path(root, 'vcert.key')
	mut code, mut lines := execute(['keygen', '-o', key])
	assert code == 0, lines.join('\n')
	assert has_line(lines, 'PASS: pubkey')
	seed := os.read_file(key)!.trim_space()
	pub_hex := os.read_file(key + '.pub')!.trim_space()
	assert seed.len == test_hex_len
	assert pub_hex.len == test_hex_len

	src := make_source_tree(root)!
	artifact := os.join_path(src, 'app.bin')
	write_fixture(artifact, 'artifact-bytes')!
	cert_path := os.join_path(root, 'cert.json')
	code, lines = execute([
		'emit',
		'-o',
		cert_path,
		'--key',
		key,
		'--artifact',
		artifact,
		'--memory',
		'none',
		'--target',
		'linux-amd64',
		src,
	])
	assert code == 0, lines.join('\n')
	assert os.read_file(cert_path)!.contains('"version": "vcert.v1"')
	cert := read_cert(cert_path)!
	assert cert.sources.len == 2
	assert cert.memory_model == 'none'
	assert cert.target == 'linux-amd64'
	assert cert.artifact == 'app.bin'
	assert cert.signature.len == sig_hex_len
	assert cert.obligations.len == 2
	assert cert.obligations[0].kind == 'noalloc_decl'
	assert cert.obligations[0].symbol == 'fast'

	code, lines = execute([
		'verify',
		cert_path,
		'--pubkey',
		pub_hex,
		'--require-sig',
		'--artifact',
		artifact,
	])
	assert code == 0, lines.join('\n')
	assert has_line(lines, 'PASS: version vcert.v1')
	assert has_line(lines, 'PASS: sources 2')
	assert has_line(lines, 'PASS: obligations 2')
	assert has_line(lines, 'PASS: artifact app.bin')
	assert has_line(lines, 'PASS: signature')
	assert has_line(lines, 'PASS: verify ' + cert_path)

	// Inline hex seed and inline hex pubkey work as well.
	inline_cert := os.join_path(root, 'inline.json')
	code, lines = execute(['emit', '-o', inline_cert, '--key', seed, src])
	assert code == 0, lines.join('\n')
	code, lines = execute(['verify', inline_cert, '--pubkey', pub_hex])
	assert code == 0, lines.join('\n')
}

fn test_tampered_source_detection() {
	root := make_test_dir('tamper')!
	src := make_source_tree(root)!
	cert_path := os.join_path(root, 'cert.json')
	mut code, mut lines := execute(['emit', '-o', cert_path, src])
	assert code == 0, lines.join('\n')

	write_fixture(os.join_path(src, 'a.v'), 'module main\n\nfn fast() {}\n')!
	code, lines = execute(['verify', cert_path])
	assert code == 1
	assert has_line(lines, 'FAIL: source hash mismatch: a.v')
	assert has_line(lines, 'FAIL: obligations do not match source text')
	assert has_line(lines, 'FAIL: verify')
}

fn test_missing_signature_with_require_sig() {
	root := make_test_dir('unsigned')!
	src := make_source_tree(root)!
	cert_path := os.join_path(root, 'cert.json')
	mut code, mut lines := execute(['emit', '-o', cert_path, src])
	assert code == 0, lines.join('\n')

	code, lines = execute(['verify', cert_path, '--require-sig'])
	assert code == 1
	assert has_line(lines, 'FAIL: certificate is unsigned')

	code, lines = execute(['verify', cert_path])
	assert code == 0, lines.join('\n')
}

fn test_bad_signature_rejection() {
	root := make_test_dir('badsig')!
	key := os.join_path(root, 'vcert.key')
	mut code, mut lines := execute(['keygen', '-o', key])
	assert code == 0, lines.join('\n')
	pub_hex := os.read_file(key + '.pub')!.trim_space()

	src := make_source_tree(root)!
	cert_path := os.join_path(root, 'cert.json')
	code, lines = execute(['emit', '-o', cert_path, '--key', key, src])
	assert code == 0, lines.join('\n')

	cert := read_cert(cert_path)!
	first := if cert.signature[0] == `0` { '1' } else { '0' }
	tampered := Certificate{
		...cert
		signature: first + cert.signature[1..]
	}
	write_cert(cert_path, tampered)!
	code, lines = execute(['verify', cert_path, '--pubkey', pub_hex])
	assert code == 1, lines.join('\n')
	assert has_line(lines, 'FAIL: signature mismatch'), lines.join('\n')

	// A valid signature from a different keypair must also be rejected.
	other_key := os.join_path(root, 'other.key')
	code, _ = execute(['keygen', '-o', other_key])
	assert code == 0
	code, lines = execute(['emit', '-o', cert_path, '--key', other_key, src])
	assert code == 0, lines.join('\n')
	code, lines = execute(['verify', cert_path, '--pubkey', pub_hex])
	assert code == 1, lines.join('\n')
	assert has_line(lines, 'FAIL: signature mismatch'), lines.join('\n')
}

fn test_empty_directory_and_path_confinement() {
	root := make_test_dir('empty')!
	empty := os.join_path(root, 'empty')
	os.mkdir_all(empty)!
	cert_path := os.join_path(root, 'empty.json')
	mut code, mut lines := execute(['emit', '-o', cert_path, empty])
	assert code == 0, lines.join('\n')
	assert read_cert(cert_path)!.sources.len == 0
	code, lines = execute(['verify', cert_path])
	assert code == 0, lines.join('\n')
	assert has_line(lines, 'PASS: sources 0')

	// Reject a certificate that tries to escape its root directory.
	cert := read_cert(cert_path)!
	bad_cert := Certificate{
		...cert
		sources: [SourceEntry{
			path:   '../escape.v'
			sha256: cert.merkle_root
		}]
	}
	write_cert(cert_path, bad_cert)!
	code, lines = execute(['verify', cert_path])
	assert code == 1, lines.join('\n')
	assert has_line(lines, 'FAIL: invalid source entry: ../escape.v'), lines.join('\n')
}
