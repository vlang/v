// Runs the Wycheproof X25519 vectors. See testdata/README.md for where they come from.
module curve25519

import encoding.hex
import json2
import os

struct WycheproofFile {
	number_of_tests int               @[json: numberOfTests]
	test_groups     []WycheproofGroup @[json: testGroups]
}

struct WycheproofGroup {
	tests []WycheproofCase
}

struct WycheproofCase {
	tc_id   int @[json: tcId]
	comment string
	flags   []string
	public  string
	private string
	shared  string
}

fn test_wycheproof_x25519() ! {
	path := os.join_path(@DIR, 'testdata', 'x25519_test.json')
	vectors := json2.decode[WycheproofFile](os.read_file(path)!)!
	mut matched := 0
	mut refused := 0
	for group in vectors.test_groups {
		for tc in group.tests {
			name := 'tcId ${tc.tc_id} (${tc.comment})'
			point := hex.decode(tc.public)!
			expected := hex.decode(tc.shared)!
			mut scalar := hex.decode(tc.private)!
			mut key := PrivateKey.new_from_seed(scalar)!
			if tc.tc_id == 511 {
				// the private key is -1 modulo the order, so its public key is the base point
				public_key := key.public_key()!
				assert public_key.bytes()! == base_point, name
			}

			if 'ZeroSharedSecret' in tc.flags {
				// RFC 7748, section 6.1 allows aborting on an all-zero shared secret,
				// and this module always does.
				if out := x25519(mut scalar, point) {
					assert false, '${name}: x25519 returned ${out.hex()}'
				}
				if out := key.x25519(point) {
					assert false, '${name}: PrivateKey.x25519 returned ${out.hex()}'
				}
				if peer := PublicKey.new_from_bytes(point) {
					if out := derive_shared_secret(mut key, peer) {
						assert false, '${name}: derive_shared_secret returned ${out.hex()}'
					}
				}
				refused++
				continue
			}

			from_function := x25519(mut scalar, point) or { return error('${name}: ${err}') }
			assert from_function == expected, name
			from_key := key.x25519(point) or { return error('${name}: ${err}') }
			assert from_key == expected, name
			peer := PublicKey.new_from_bytes(point)!
			derived := derive_shared_secret(mut key, peer) or { return error('${name}: ${err}') }
			assert derived == expected, name
			matched++
		}
	}
	// Guards against a decoding change that silently skips vectors.
	assert vectors.number_of_tests == 518
	assert matched == 487
	assert refused == 31
}
