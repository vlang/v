// Copyright (c) 2026 V language contributors. All rights reserved.
// Use of this source code is governed by an MIT license
// that can be found in the LICENSE file.

import compress.zlib
import crypto.sha256
import encoding.hex
import os
import x.crypto.age

// TestVector is one file of the official age testkit: textual metadata
// followed by a blank line and an age file.
struct TestVector {
	name string
mut:
	expect      string
	payload     string
	identities  []string
	passphrases []string
	compressed  bool
	armored     bool
	data        []u8
}

// parse_vector reads and splits a testkit file.
fn parse_vector(path string) !TestVector {
	raw := os.read_bytes(path)!
	mut separator := -1
	for i in 0 .. raw.len - 1 {
		if raw[i] == `\n` && raw[i + 1] == `\n` {
			separator = i
			break
		}
	}
	if separator < 0 {
		return error('no header separator in ${path}')
	}
	mut vector := TestVector{
		name: os.file_name(path)
		data: raw[separator + 2..].clone()
	}
	for line in raw[..separator].bytestr().split('\n') {
		index := line.index(': ') or { continue }
		key := line[..index]
		value := line[index + 2..]
		match key {
			'expect' { vector.expect = value }
			'payload' { vector.payload = value }
			'identity' { vector.identities << value }
			'passphrase' { vector.passphrases << value }
			'compressed' { vector.compressed = value == 'zlib' }
			'armored' { vector.armored = value == 'yes' }
			else {}
		}
	}
	return vector
}

// expected_kind maps a testkit expectation to the age error kind it should
// produce.
fn expected_kind(expect string) age.ErrorKind {
	return match expect {
		'no match' { .no_match }
		'HMAC failure' { .hmac }
		'header failure' { .header }
		'payload failure' { .payload }
		'armor failure' { .armor }
		else { panic('unknown testkit expectation: ${expect}') }
	}
}

// classify maps an age error message to its kind.
fn classify(message string) age.ErrorKind {
	if message.starts_with('age: header:') {
		return .header
	}
	if message.starts_with('age: hmac:') {
		return .hmac
	}
	if message.starts_with('age: no match:') {
		return .no_match
	}
	if message.starts_with('age: payload:') {
		return .payload
	}
	if message.starts_with('age: armor:') {
		return .armor
	}
	panic('unclassified age error: ${message}')
}

// test_official_testkit_vectors decrypts every committed vector from the
// C2SP/CCTV age testkit and checks its expected outcome.
fn test_official_testkit_vectors() ! {
	dir := os.join_path(os.dir(@FILE), 'testdata')
	files := os.ls(dir)!
	mut checked := 0
	for name in files {
		if name.contains('.') {
			// Skip the provenance README and any non-vector file.
			continue
		}
		vector := parse_vector(os.join_path(dir, name))!
		mut data := vector.data.clone()
		if vector.compressed {
			data = zlib.decompress(data)!
		}
		mut error_message := ''
		if vector.armored {
			data = age.dearmor(data.bytestr()) or {
				error_message = err.msg()
				[]u8{}
			}
		}
		mut plaintext := []u8{}
		if error_message == '' {
			if vector.identities.len > 0 {
				plaintext = age.decrypt(data, vector.identities) or {
					error_message = err.msg()
					[]u8{}
				}
			} else if vector.passphrases.len > 0 {
				for passphrase in vector.passphrases {
					error_message = ''
					plaintext = age.decrypt_with_passphrase(data, passphrase) or {
						error_message = err.msg()
						[]u8{}
					}
					if error_message == '' {
						break
					}
				}
			} else {
				// No key material: parse failures are key-independent, so try a
				// throwaway identity. The only such vectors are malformed.
				plaintext = age.decrypt(data, [age.generate_identity()!]) or {
					error_message = err.msg()
					[]u8{}
				}
			}
		}
		if vector.expect == 'success' {
			assert error_message == '', '${name}: expected success, got: ${error_message}'
			assert hex.encode(sha256.sum256(plaintext)) == vector.payload, '${name}: payload mismatch'
		} else {
			assert error_message != '', '${name}: expected ${vector.expect}, but decryption succeeded'
			assert classify(error_message) == expected_kind(vector.expect), '${name}: expected ${vector.expect}, got: ${error_message}'
			// For payload failures the testkit hashes the plaintext released
			// before the error. This API releases nothing on failure, so there
			// is no partial plaintext to compare.
		}
		checked++
	}
	assert checked >= 128, 'expected the committed testkit vectors, found ${checked}'
}
