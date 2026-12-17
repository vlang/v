module fallback

import os

const plain_program = 'import net.http

fn main() {
	http.get("https://example.com") or { return }
}
'

const opt_in_program = 'import net.mbedtls.fallback

fn main() {
	fallback.install()
}
'

fn bundle_hex_prefix() string {
	mut parts := []string{}
	for b in bundle_pem().bytes()[..16] {
		parts << '0x${b:02x}'
	}
	return parts.join(',')
}

fn compile_to_c(dir string, name string, source string) !string {
	src := os.join_path(dir, '${name}.v')
	out := os.join_path(dir, '${name}.c')
	os.write_file(src, source)!
	// -prod makes $embed_file materialize its bytes into the generated C.
	// Checking that output avoids a multi-minute native LTO link, while still
	// verifying exactly the payload the C compiler would put in the binary.
	res := os.exec([@VEXE, '-prod', '-o', out, src])
	assert res.exit_code == 0, 'compiling ${name} failed:\n${res.output}'
	return out
}

fn test_embedded_ca_bundle_is_opt_in_in_production_codegen() {
	dir := os.join_path(os.vtmp_dir(), 'fallback_opt_in_${os.getpid()}')
	os.mkdir_all(dir)!
	defer {
		os.rmdir_all(dir) or {}
	}
	plain_c := compile_to_c(dir, 'plain', plain_program)!
	opt_in_c := compile_to_c(dir, 'opt_in', opt_in_program)!
	plain := os.read_file(plain_c)!
	opt_in := os.read_file(opt_in_c)!
	assert !plain.contains('_v_embed_blob_'), 'an ordinary net.http build must not contain the embedded CA bundle'
	assert !plain.contains('fallback__install')
	assert opt_in.contains('_v_embed_blob_188900_'), 'the opt-in build must embed the 188900-byte CA bundle'
	assert opt_in.contains(bundle_hex_prefix()), 'the embedded bytes must be the reviewed CA bundle'
}

fn test_bundle_looks_like_a_pem_trust_store() {
	pem := bundle_pem()
	assert pem.len > 100_000
	assert pem.contains('-----BEGIN CERTIFICATE-----')
	assert pem.contains('-----END CERTIFICATE-----')
}
