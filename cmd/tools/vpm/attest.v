module main

import crypto.ed25519
import crypto.rand
import encoding.hex as hexcode
import json2
import os
import time

// attestation_schema versions the attestation document, so a verifier can
// refuse a shape it does not understand instead of misreading fields.
const attestation_schema = 'v-attestation/v1'

// AttestationStatement is the claim a rebuilder signs about one installed
// module. It is self-contained: a verifier needs the module only to re-check
// the hash, not to understand what was signed.
pub struct AttestationStatement {
pub:
	schema         string
	module_name    string
	version        string
	revision       string
	content_sha256 string
	created_unix   i64
	public_key     string
}

// Attestation is a statement and the ed25519 signature over its canonical
// JSON encoding.
pub struct Attestation {
pub:
	statement AttestationStatement
	signature string
}

// attestation_statement_bytes returns the exact bytes a signer signs and a
// verifier checks. Both sides encode the same struct, so the signature covers
// the field names and values, not a re-serialization that could differ.
fn attestation_statement_bytes(statement AttestationStatement) []u8 {
	return json2.encode(statement).bytes()
}

// sign_attestation builds a signed attestation for the installed module at
// `path`, using the ed25519 seed `seed`.
pub fn sign_attestation(module_name string, path string, seed []u8) !Attestation {
	if seed.len != ed25519.seed_size {
		return error('invalid ed25519 seed length')
	}
	key := ed25519.new_key_from_seed(seed)
	statement := AttestationStatement{
		schema:         attestation_schema
		module_name:    module_name
		version:        installed_version(path) or { '' }
		revision:       head_revision(path)
		content_sha256: dir_sha256(path)!
		created_unix:   time.now().unix()
		public_key:     key.public_key().hex()
	}
	signature := ed25519.sign(key, attestation_statement_bytes(statement))!
	return Attestation{
		statement: statement
		signature: signature.hex()
	}
}

// verify_attestation checks the schema and the signature with the public key
// embedded in the statement. It says nothing about the module on disk; use
// verify_attestation_for_module for that.
pub fn verify_attestation(attestation Attestation) ! {
	if attestation.statement.schema != attestation_schema {
		return error('unsupported attestation schema `${attestation.statement.schema}`')
	}
	public_key := hexcode.decode(attestation.statement.public_key) or {
		return error('the attestation public key is not hex')
	}
	signature := hexcode.decode(attestation.signature) or {
		return error('the attestation signature is not hex')
	}
	if !(ed25519.verify(public_key, attestation_statement_bytes(attestation.statement),
		signature) or { false }) {
		return error('the attestation statement does not match its signature')
	}
}

// verify_attestation_for_module verifies the attestation and then re-hashes the
// module at `path`, so a valid signature over a different tree is refused.
pub fn verify_attestation_for_module(attestation Attestation, path string) ! {
	verify_attestation(attestation)!
	actual := dir_sha256(path)!
	if actual != attestation.statement.content_sha256 {
		return error('the module at `${path}` hashes to `${actual}`, but the attestation records `${attestation.statement.content_sha256}`')
	}
}

// attest_option returns the value following `name` in the command line, or ''.
fn attest_option(name string) string {
	args := os.args
	for i, arg in args {
		if arg == name && i + 1 < args.len {
			return args[i + 1]
		}
	}
	return ''
}

// vpm_attest implements `v attest`: keygen, verify <file>, or attest a module.
fn vpm_attest(query []string) {
	if query.len == 0 {
		vpm_error('`v attest` needs a module name, `keygen` or `verify <file>`.')
		exit(1)
	}
	out_path := attest_option('-o')
	match query[0] {
		'keygen' {
			attest_keygen(out_path)
		}
		'verify' {
			if query.len < 2 {
				vpm_error('`v attest verify` needs the path of an attestation file.')
				exit(1)
			}
			attest_verify_file(query[1])
		}
		else {
			attest_module(query[0], attest_option('-key'), out_path)
		}
	}
}

// Both outputs must be new files. An exclusive open also rejects hard links
// and symbolic links to the seed. Apply permissions before writing any bytes.
fn write_attestation_file(path string, text string, mode int) ! {
	mut file := os.open_file(path, 'wx', mode)!
	defer {
		file.close()
	}
	// File.close does not return a flush error. Report errors at write time.
	mut buffer := []u8{}
	if file.set_buffer(mut buffer, .not_buffered) != 0 {
		return error('cannot disable output buffering')
	}
	file.write_string(text)!
}

// attest_keygen writes a new ed25519 seed and prints its public key.
fn attest_keygen(out_path string) {
	path := if out_path != '' { out_path } else { os.join_path(os.getwd(), 'v-attest.key') }
	seed := rand.bytes(ed25519.seed_size) or {
		vpm_error('could not read random bytes: ${err.msg()}')
		exit(1)
	}
	write_attestation_file(path, seed.hex() + '\n', 0o600) or {
		vpm_error('failed to write `${path}`: ${err.msg()}')
		exit(1)
	}
	key := ed25519.new_key_from_seed(seed)
	println('wrote `${path}`; its public key is ${key.public_key().hex()}')
}

// attest_module signs the installed module `name` and writes the attestation.
fn attest_module(name string, key_path string, out_path string) {
	if key_path == '' {
		vpm_error('`v attest ${name}` needs -key <file>; create one with `v attest keygen`.')
		exit(1)
	}
	module_name, path := candidate_module_path(settings.vmodules_path, name)
	if !os.is_dir(path) {
		vpm_error('module `${name}` is not installed at `${path}`.')
		exit(1)
	}
	seed_hex := os.read_file(key_path) or {
		vpm_error('failed to read the key `${key_path}`: ${err.msg()}')
		exit(1)
	}
	seed := hexcode.decode(seed_hex.trim_space()) or {
		vpm_error('the key `${key_path}` is not hex.')
		exit(1)
	}
	if seed.len != ed25519.seed_size {
		vpm_error('the key `${key_path}` holds ${seed.len} bytes; an ed25519 seed is ${ed25519.seed_size}.')
		exit(1)
	}
	attestation := sign_attestation(module_name, path, seed) or {
		vpm_error('failed to attest `${module_name}`: ${err.msg()}')
		exit(1)
	}
	dest := if out_path != '' {
		out_path
	} else {
		os.join_path(os.getwd(), '${module_name}.attestation.json')
	}
	write_attestation_file(dest, json2.encode(attestation, prettify: true) + '\n', 0o666) or {
		vpm_error('failed to write `${dest}`: ${err.msg()}')
		exit(1)
	}
	println('wrote `${dest}` for ${module_name} (sha256 ${attestation.statement.content_sha256})')
}

// attest_verify_file verifies an attestation file's signature.
fn attest_verify_file(path string) {
	data := os.read_file(path) or {
		vpm_error('failed to read `${path}`: ${err.msg()}')
		exit(1)
	}
	attestation := json2.decode[Attestation](data) or {
		vpm_error('`${path}` is not an attestation: ${err.msg()}')
		exit(1)
	}
	verify_attestation(attestation) or {
		vpm_error('failed to verify `${path}`: ${err.msg()}')
		exit(1)
	}
	println('Attestation signature is valid for the embedded Ed25519 public key ${attestation.statement.public_key}')
	println('Signed claim for ${attestation.statement.module_name} (sha256 ${attestation.statement.content_sha256})')
	println('Compare this key with the expected signer independently. Module contents were not checked.')
}
