// Signed semantic build certificates for V sources (vcert.v1).
module main

import crypto.ed25519
import crypto.sha256
import encoding.hex
import json2
import os
import time

const cert_version = 'vcert.v1'
const hash_hex_len = sha256.size * 2
const sig_hex_len = ed25519.signature_size * 2
const valid_memory_models = ['gc', 'none', 'freestanding']

// SourceEntry records the SHA-256 hash of one source file under `root`.
struct SourceEntry {
pub:
	path   string
	sha256 string
}

// Obligation is a replayable frontend requirement derived from source text.
struct Obligation {
pub:
	kind   string
	path   string
	symbol string
	detail string
}

// CertPayload is the canonical signed part of a certificate.
// Field order is fixed: it defines the bytes covered by the Ed25519 signature.
struct CertPayload {
pub:
	version         string = cert_version
	root            string
	created_at      string
	toolchain       string
	memory_model    string
	target          string
	artifact        string
	artifact_sha256 string
	sources         []SourceEntry
	merkle_root     string
	obligations     []Obligation
}

// Certificate is the serialized vcert.v1 document.
struct Certificate {
pub:
	version         string = cert_version
	root            string
	created_at      string
	toolchain       string
	memory_model    string
	target          string
	artifact        string
	artifact_sha256 string
	sources         []SourceEntry
	merkle_root     string
	obligations     []Obligation
	signature       string
}

fn payload_from_cert(c Certificate) CertPayload {
	return CertPayload{
		version:         c.version
		root:            c.root
		created_at:      c.created_at
		toolchain:       c.toolchain
		memory_model:    c.memory_model
		target:          c.target
		artifact:        c.artifact
		artifact_sha256: c.artifact_sha256
		sources:         c.sources
		merkle_root:     c.merkle_root
		obligations:     c.obligations
	}
}

fn cert_from_payload(p CertPayload, signature string) Certificate {
	return Certificate{
		version:         p.version
		root:            p.root
		created_at:      p.created_at
		toolchain:       p.toolchain
		memory_model:    p.memory_model
		target:          p.target
		artifact:        p.artifact
		artifact_sha256: p.artifact_sha256
		sources:         p.sources
		merkle_root:     p.merkle_root
		obligations:     p.obligations
		signature:       signature
	}
}

// canonical_payload returns the exact JSON bytes signed by Ed25519.
fn canonical_payload(p CertPayload) []u8 {
	return json2.encode(p).bytes()
}

fn toolchain_version() string {
	hash := @VCURRENTHASH
	if hash != '' {
		return 'V 0.5.3 ${hash}'
	}
	return 'V 0.5.3'
}

fn is_hex_string(s string) bool {
	for c in s {
		if !((c >= `0` && c <= `9`) || (c >= `a` && c <= `f`) || (c >= `A` && c <= `F`)) {
			return false
		}
	}
	return s.len > 0
}

fn decode_hex_of_len(s string, expected_bytes int) ![]u8 {
	cleaned := s.trim_space()
	if cleaned.len != expected_bytes * 2 || !is_hex_string(cleaned) {
		return error('expected ${expected_bytes * 2} hex characters, got ${cleaned.len}')
	}
	return hex.decode(cleaned)
}

// key_seed_from_spec accepts either a 64-hex seed or a file containing one.
fn key_seed_from_spec(spec string) ![]u8 {
	text := if os.is_file(spec) { os.read_file(spec)! } else { spec }
	return decode_hex_of_len(text, ed25519.seed_size)
}

// pubkey_from_spec accepts either a 64-hex public key or a file containing one.
fn pubkey_from_spec(spec string) ![]u8 {
	text := if os.is_file(spec) { os.read_file(spec)! } else { spec }
	return decode_hex_of_len(text, ed25519.public_key_size)
}

fn sign_payload(p CertPayload, key_spec string) !string {
	seed := key_seed_from_spec(key_spec)!
	private_key := ed25519.new_key_from_seed(seed)
	sig := ed25519.sign(private_key, canonical_payload(p))!
	return hex.encode(sig)
}

fn verify_signature(p CertPayload, signature string, pub_spec string) !bool {
	pubkey := pubkey_from_spec(pub_spec)!
	sig := decode_hex_of_len(signature, ed25519.signature_size)!
	return ed25519.verify(pubkey, canonical_payload(p), sig)!
}

fn file_sha256(path string) !string {
	content := os.read_file(path)!
	return sha256.hexhash(content)
}

// compute_merkle_root hashes the sorted `path\0sha256\0` leaves of all sources.
fn compute_merkle_root(entries []SourceEntry) string {
	mut leaves := []string{cap: entries.len}
	for e in entries {
		leaves << '${e.path}\x00${e.sha256}\x00'
	}
	leaves.sort()
	return sha256.hexhash(leaves.join(''))
}

fn is_safe_rel_path(rel string) bool {
	if rel == '' || rel.starts_with('/') || rel.starts_with('\\') || rel.contains('\x00')
		|| rel.contains(':') {
		return false
	}
	for seg in rel.replace('\\', '/').split('/') {
		if seg == '' || seg == '.' || seg == '..' {
			return false
		}
	}
	return true
}

// confined_path resolves a relative path and rejects traversal outside `root`.
fn confined_path(root string, rel string) !string {
	if !is_safe_rel_path(rel) {
		return error('unsafe path rejected: ${rel}')
	}
	root_real := os.real_path(root)
	joined := os.join_path(root_real, rel.replace('/', os.path_separator))
	real := os.real_path(joined)
	prefix := if root_real.ends_with(os.path_separator) {
		root_real
	} else {
		root_real + os.path_separator
	}
	$if windows {
		if !real.to_lower().starts_with(prefix.to_lower()) {
			return error('path escapes root: ${rel}')
		}
	} $else {
		if !real.starts_with(prefix) {
			return error('path escapes root: ${rel}')
		}
	}
	return real
}

fn rel_to_root(root string, abs_path string) string {
	prefix := root.replace('\\', '/').trim_right('/') + '/'
	full := abs_path.replace('\\', '/')
	if !full.starts_with(prefix) {
		return ''
	}
	return full[prefix.len..]
}

fn collect_v_files(dir string, mut files []string) {
	names := os.ls(dir) or { return }
	for name in names {
		if name.starts_with('.') {
			continue
		}
		p := os.join_path(dir, name)
		if os.is_dir(p) && !os.is_link(p) {
			if name == 'vc' || name == 'thirdparty' {
				continue
			}
			collect_v_files(p, mut files)
		} else if name.ends_with('.v') && os.is_file(p) {
			files << p
		}
	}
}

// walk_v_sources returns the sorted real paths of all .v files covered by `path`.
fn walk_v_sources(path string) ![]string {
	real := os.real_path(path)
	if os.is_file(real) {
		if !real.ends_with('.v') {
			return error('expected a .v file: ${path}')
		}
		return [real]
	}
	if !os.is_dir(real) {
		return error('path does not exist: ${path}')
	}
	mut files := []string{}
	collect_v_files(real, mut files)
	files.sort()
	return files
}

fn declaration_symbol(line string) string {
	mut parts := line.fields()
	if parts.len < 2 {
		return ''
	}
	keyword := parts[0]
	if keyword !in ['fn', 'struct', 'enum', 'interface', 'type', 'const', 'pub', 'mut'] {
		return ''
	}
	if keyword == 'pub' || keyword == 'mut' {
		if parts.len < 3 || parts[1] != 'fn' && parts[1] != 'struct' {
			return ''
		}
		parts = parts[1..]
	}
	mut name := parts[1]
	for i, c in name {
		if !((c >= `a` && c <= `z`) || (c >= `A` && c <= `Z`) || (c >= `0` && c <= `9`)
			|| c == `_`) {
			name = name[..i]
			break
		}
	}
	if name == '' || name[0] >= `0` && name[0] <= `9` {
		return ''
	}
	return name
}

// derive_file_obligations extracts replayable frontend obligations from source text.
fn derive_file_obligations(rel string, content string) []Obligation {
	mut obs := []Obligation{}
	lines := content.replace('\r\n', '\n').split('\n')
	mut pending_noalloc := false
	for raw in lines {
		line := raw.trim_space()
		if line == '' || line.starts_with('//') {
			continue
		}
		if line.starts_with('@[') {
			if line.contains('@[noalloc]') {
				pending_noalloc = true
			}
			if line.contains('@[freestanding]') || line.contains('@[no_gc]') {
				obs << Obligation{
					kind:   'memory_intent'
					path:   rel
					detail: 'freestanding attribute'
				}
			}
			continue
		}
		if pending_noalloc {
			symbol := declaration_symbol(line)
			if symbol != '' {
				obs << Obligation{
					kind:   'noalloc_decl'
					path:   rel
					symbol: symbol
					detail: '@[noalloc]'
				}
			}
			pending_noalloc = false
		}
		if line.starts_with('#flag') {
			if line.contains('-gc none') {
				obs << Obligation{
					kind:   'memory_intent'
					path:   rel
					detail: '-gc none'
				}
			} else if line.contains('freestanding') {
				obs << Obligation{
					kind:   'memory_intent'
					path:   rel
					detail: 'freestanding flag'
				}
			}
		}
	}
	return obs
}

// derive_obligations replays obligation extraction over all certificate sources.
fn derive_obligations(root string, sources []SourceEntry, memory_model string) ![]Obligation {
	mut obs := []Obligation{}
	for s in sources {
		full := confined_path(root, s.path)!
		content := os.read_file(full)!
		obs << derive_file_obligations(s.path, content)
	}
	if memory_model != 'gc' {
		obs << Obligation{
			kind:   'memory_model'
			path:   ''
			detail: memory_model
		}
	}
	return obs
}

fn obligation_key(o Obligation) string {
	return '${o.kind}|${o.path}|${o.symbol}|${o.detail}'
}

fn obligations_equal(a []Obligation, b []Obligation) bool {
	if a.len != b.len {
		return false
	}
	for i, o in a {
		if obligation_key(o) != obligation_key(b[i]) {
			return false
		}
	}
	return true
}

fn build_certificate(path string, opts EmitOptions) !Certificate {
	files := walk_v_sources(path)!
	root := if files.len == 1 && os.is_file(os.real_path(path)) {
		os.dir(files[0])
	} else {
		os.real_path(path)
	}
	mut sources := []SourceEntry{cap: files.len}
	for file in files {
		rel := rel_to_root(root, file)
		if !is_safe_rel_path(rel) || !rel.ends_with('.v') {
			return error('source path could not be confined to root: ${file}')
		}
		if confined_path(root, rel)! != file {
			return error('source escapes root: ${file}')
		}
		sources << SourceEntry{
			path:   rel
			sha256: file_sha256(file)!
		}
	}
	mut artifact_rel := ''
	mut artifact_hash := ''
	if opts.artifact != '' {
		full := os.real_path(opts.artifact)
		if !os.is_file(full) {
			return error('artifact does not exist: ${opts.artifact}')
		}
		artifact_rel = rel_to_root(root, full)
		confined := confined_path(root, artifact_rel)!
		if confined != full {
			return error('artifact escapes root: ${opts.artifact}')
		}
		artifact_hash = file_sha256(full)!
	}
	payload := CertPayload{
		version:         cert_version
		root:            root
		created_at:      time.unix(time.now().unix()).format_rfc3339()
		toolchain:       toolchain_version()
		memory_model:    opts.memory
		target:          opts.target
		artifact:        artifact_rel
		artifact_sha256: artifact_hash
		sources:         sources
		merkle_root:     compute_merkle_root(sources)
		obligations:     derive_obligations(root, sources, opts.memory)!
	}
	mut signature := ''
	if opts.key != '' {
		signature = sign_payload(payload, opts.key)!
	}
	return cert_from_payload(payload, signature)
}

// verify_certificate recomputes all hashes and obligations and checks the signature.
fn verify_certificate(cert_path string, opts VerifyOptions) (int, []string) {
	mut lines := []string{}
	mut failed := false
	content := os.read_file(cert_path) or {
		return 1, ['FAIL: cannot read certificate: ${err.msg()}', 'FAIL: verify ${cert_path}']
	}
	cert := json2.decode[Certificate](content) or {
		return 1, ['FAIL: malformed certificate: ${err.msg()}', 'FAIL: verify ${cert_path}']
	}
	if cert.version != cert_version {
		return 1, [
			'FAIL: unsupported version `${cert.version}` (expected `${cert_version}`)',
			'FAIL: verify ${cert_path}',
		]
	}
	if cert.memory_model !in valid_memory_models {
		return 1, ['FAIL: invalid memory_model `${cert.memory_model}`', 'FAIL: verify ${cert_path}']
	}
	mut root := cert.root
	if !os.is_abs_path(root) {
		root = os.join_path(os.dir(os.real_path(cert_path)), root)
	}
	if !os.is_dir(os.real_path(root)) {
		return 1, ['FAIL: root directory does not exist: ${root}', 'FAIL: verify ${cert_path}']
	}
	lines << 'PASS: version ${cert.version}'
	// Check every recorded path before reading any file.
	for s in cert.sources {
		if !is_safe_rel_path(s.path) || !s.path.ends_with('.v') || s.sha256.len != hash_hex_len
			|| !is_hex_string(s.sha256) {
			lines << 'FAIL: invalid source entry: ${s.path}'
			failed = true
		}
	}
	if failed {
		lines << 'FAIL: verify ${cert_path}'
		return 1, lines
	}
	mut seen := map[string]bool{}
	mut sources := []SourceEntry{cap: cert.sources.len}
	for s in cert.sources {
		if seen[s.path] {
			lines << 'FAIL: duplicate source entry: ${s.path}'
			failed = true
			continue
		}
		seen[s.path] = true
		full := confined_path(root, s.path) or {
			lines << 'FAIL: ${err.msg()}'
			failed = true
			continue
		}
		if !os.is_file(full) {
			lines << 'FAIL: source file missing: ${s.path}'
			failed = true
			continue
		}
		actual := file_sha256(full) or {
			lines << 'FAIL: cannot read source ${s.path}: ${err.msg()}'
			failed = true
			continue
		}
		if actual != s.sha256 {
			lines << 'FAIL: source hash mismatch: ${s.path}'
			failed = true
		}
		sources << SourceEntry{
			path:   s.path
			sha256: actual
		}
	}
	if sources.len != cert.sources.len {
		lines << 'FAIL: missing sources (${cert.sources.len - sources.len})'
		failed = true
	}
	actual_root := compute_merkle_root(sources)
	if actual_root != cert.merkle_root {
		lines << 'FAIL: merkle root mismatch'
		failed = true
	} else {
		lines << 'PASS: sources ${sources.len} merkle ${actual_root[..16]}'
	}
	expected_obs := derive_obligations(root, sources, cert.memory_model) or {
		lines << 'FAIL: obligation replay: ${err.msg()}'
		failed = true
		[]Obligation{}
	}
	if obligations_equal(expected_obs, cert.obligations) {
		lines << 'PASS: obligations ${cert.obligations.len}'
	} else {
		lines << 'FAIL: obligations do not match source text'
		for o in cert.obligations {
			if !contains_obligation(expected_obs, o) {
				lines << 'FAIL: obligation no longer holds: ${o.kind} ${o.path} ${o.symbol}'
			}
		}
		for o in expected_obs {
			if !contains_obligation(cert.obligations, o) {
				lines << 'FAIL: unexpected obligation now present: ${o.kind} ${o.path} ${o.symbol}'
			}
		}
		failed = true
	}
	if cert.artifact_sha256 != '' {
		if cert.artifact_sha256.len != hash_hex_len || !is_hex_string(cert.artifact_sha256) {
			lines << 'FAIL: invalid artifact_sha256'
			failed = true
		} else {
			artifact_rel := if opts.artifact != '' {
				rel_to_root(root, os.real_path(opts.artifact))
			} else {
				cert.artifact
			}
			if opts.artifact != '' && artifact_rel == '' {
				lines << 'FAIL: --artifact is outside root: ${opts.artifact}'
				failed = true
			} else if artifact_rel == '' {
				lines << 'FAIL: artifact path missing; pass --artifact'
				failed = true
			} else {
				full := confined_path(root, artifact_rel) or {
					lines << 'FAIL: ${err.msg()}'
					failed = true
					''
				}
				if full != '' {
					actual := file_sha256(full) or {
						lines << 'FAIL: cannot read artifact: ${err.msg()}'
						failed = true
						''
					}
					if actual != '' {
						if actual == cert.artifact_sha256 {
							lines << 'PASS: artifact ${artifact_rel}'
						} else {
							lines << 'FAIL: artifact hash mismatch: ${artifact_rel}'
							failed = true
						}
					}
				}
			}
		}
	} else if opts.artifact != '' {
		lines << 'FAIL: certificate records no artifact hash'
		failed = true
	}
	if opts.pubkey != '' || opts.require_sig {
		if cert.signature == '' {
			lines << 'FAIL: certificate is unsigned'
			failed = true
		} else if cert.signature.len != sig_hex_len || !is_hex_string(cert.signature) {
			lines << 'FAIL: malformed signature'
			failed = true
		} else if opts.pubkey != '' {
			ok := verify_signature(payload_from_cert(cert), cert.signature, opts.pubkey) or {
				lines << 'FAIL: signature verification: ${err.msg()}'
				failed = true
				false
			}
			if ok {
				lines << 'PASS: signature'
			} else {
				lines << 'FAIL: signature mismatch'
				failed = true
			}
		} else {
			lines << 'PASS: signature present'
		}
	} else if cert.signature != '' {
		lines << 'PASS: signature present (not checked)'
	}
	if failed {
		lines << 'FAIL: verify ${cert_path}'
		return 1, lines
	}
	lines << 'PASS: verify ${cert_path}'
	return 0, lines
}

fn contains_obligation(list []Obligation, target Obligation) bool {
	key := obligation_key(target)
	for o in list {
		if obligation_key(o) == key {
			return true
		}
	}
	return false
}
