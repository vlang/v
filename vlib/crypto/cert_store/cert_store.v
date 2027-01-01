// Package cert_store holds DER-encoded X.509 trust anchors, either loaded from
// the operating system's trust store or assembled from PEM/DER certificates.
module cert_store

import encoding.base64
import os

const pem_begin = '-----BEGIN CERTIFICATE-----'
const pem_end = '-----END CERTIFICATE-----'

// OpenSSL-style CA bundle locations, tried in order when no environment
// override or native store is available.
const default_ca_files = [
	'/etc/ssl/certs/ca-certificates.crt',
	'/etc/pki/tls/certs/ca-bundle.crt',
	'/etc/ssl/cert.pem',
]

const cert_dir_separator = $if windows { ';' } $else { ':' }

// Store is a set of DER-encoded trusted root certificates.
pub struct Store {
mut:
	ders [][]u8
}

// empty_store returns a Store containing no trust anchors.
pub fn empty_store() Store {
	return Store{}
}

// append_der adds one DER-encoded certificate to the store. Empty DER is
// rejected, and duplicates are ignored.
pub fn (mut s Store) append_der(der []u8) ! {
	if der.len == 0 {
		return error('cert_store: empty DER certificate')
	}
	if s.contains_der(der) {
		return
	}
	s.ders << der.clone()
}

// append_pem parses all `-----BEGIN CERTIFICATE-----` blocks in `pem` and adds
// their decoded DER certificates to the store. It returns an error if no
// certificate block is present or if any block is malformed.
pub fn (mut s Store) append_pem(pem []u8) ! {
	certs := parse_pem_certs(pem.bytestr())!
	for der in certs {
		s.append_der(der)!
	}
}

// roots returns the DER-encoded certificates held by the store, in insertion
// order. The returned slices must not be modified.
pub fn (s &Store) roots() [][]u8 {
	return s.ders
}

// contains_der reports whether `der` is present in the store.
pub fn (s &Store) contains_der(der []u8) bool {
	if der.len == 0 {
		return false
	}
	for root in s.ders {
		if root.len != der.len {
			continue
		}
		mut equal := true
		for i, b in der {
			if root[i] != b {
				equal = false
				break
			}
		}
		if equal {
			return true
		}
	}
	return false
}

// system_store returns the platform trust store. `SSL_CERT_FILE` (a single PEM
// bundle) takes precedence over `SSL_CERT_DIR` (a platform-separated list of
// directories of PEM certificates). On Windows, with neither variable set,
// the CryptoAPI ROOT store is read; other platforms try well-known CA bundle
// paths. Missing or malformed configured sources return an error.
pub fn system_store() !Store {
	env_file := os.getenv('SSL_CERT_FILE')
	if env_file != '' {
		return load_pem_file(env_file)
	}
	env_dir := os.getenv('SSL_CERT_DIR')
	if env_dir != '' {
		return load_pem_dirs(env_dir)
	}
	$if windows {
		native := windows_system_store() or {
			return error('cert_store: cannot read Windows ROOT store: ${err.msg()}')
		}
		if native.roots().len > 0 {
			return native
		}
	}
	for path in default_ca_files {
		if !os.exists(path) {
			continue
		}
		return load_pem_file(path)
	}
	return error('cert_store: no system trust store found; set SSL_CERT_FILE or SSL_CERT_DIR')
}

fn load_pem_file(path string) !Store {
	content := os.read_file(path) or {
		return error('cert_store: cannot read CA file ${path}: ${err.msg()}')
	}
	mut store := empty_store()
	store.append_pem(content.bytes())!
	return store
}

fn load_pem_dirs(dir_list string) !Store {
	mut store := empty_store()
	for dir in dir_list.split(cert_dir_separator).filter(it != '') {
		if !os.is_dir(dir) {
			return error('cert_store: CA directory does not exist or is not a directory: ${dir}')
		}
		mut names := os.ls(dir) or {
			return error('cert_store: cannot list CA directory ${dir}: ${err.msg()}')
		}
		names.sort()
		for name in names {
			path := os.join_path(dir, name)
			if os.is_dir(path) || !os.exists(path) {
				continue
			}
			content := os.read_file(path) or {
				return error('cert_store: cannot read CA file ${path}: ${err.msg()}')
			}
			if !content.contains(pem_begin) {
				continue
			}
			store.append_pem(content.bytes())!
		}
	}
	if store.roots().len == 0 {
		return error('cert_store: no PEM certificates found in SSL_CERT_DIR: ${dir_list}')
	}
	return store
}

// parse_pem_certs decodes every CERTIFICATE block in `text`, validating the
// surrounding armor and base64 body before accepting a certificate.
fn parse_pem_certs(text string) ![][]u8 {
	mut certs := [][]u8{}
	mut pos := 0
	for pos < text.len {
		begin := text.index_after(pem_begin, pos) or { break }
		if begin > 0 && text[begin - 1] != `\n` {
			return error('cert_store: PEM begin marker is not at the start of a line')
		}
		after_begin := begin + pem_begin.len
		eol := text.index_after('\n', after_begin) or {
			return error('cert_store: missing line ending after PEM begin marker')
		}
		if text[after_begin..eol].trim(' \t\r') != '' {
			return error('cert_store: unexpected data after PEM begin marker')
		}

		body_start := eol + 1
		mut end_pos := -1
		mut line_start := body_start
		for {
			line_end := text.index_after('\n', line_start) or { text.len }
			line := text[line_start..line_end].trim(' \t\r')
			if line.starts_with('-----END ') {
				if line != pem_end {
					return error('cert_store: unexpected PEM end marker `${line}`')
				}
				end_pos = line_start
				break
			}
			if line.starts_with('-----BEGIN ') {
				return error('cert_store: nested PEM begin marker')
			}
			if line_end == text.len {
				break
			}
			line_start = line_end + 1
		}
		if end_pos < 0 {
			return error('cert_store: missing PEM end marker')
		}

		body := text[body_start..end_pos].replace_each(['\r', '', '\n', '', '\t', '', ' ', ''])
		der := base64.decode_strict(body) or {
			return error('cert_store: invalid base64 in PEM certificate: ${err.msg()}')
		}
		if der.len == 0 {
			return error('cert_store: empty PEM certificate body')
		}
		certs << der
		pos = end_pos + pem_end.len
	}
	if certs.len == 0 {
		return error('cert_store: no PEM certificate block found')
	}
	return certs
}
