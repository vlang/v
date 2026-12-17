// Copyright (c) 2026 V language contributors. All rights reserved.
// Use of this source code is governed by an MIT license
// that can be found in the LICENSE file.

module hpke

import crypto.hkdf
import crypto.sha256

// hpke_version_label is the version label prefixed to every labeled KDF input.
const hpke_version_label = 'HPKE-v1'

// labeled_extract implements LabeledExtract(salt, label, ikm) from RFC 9180,
// Section 4:
// Extract(salt, "HPKE-v1" || suite_id || label || ikm).
fn labeled_extract(kdf_id KdfId, suite_id []u8, salt []u8, label string, ikm []u8) ![]u8 {
	if kdf_id != .hkdf_sha256 {
		return error('hpke: unsupported KDF: ${kdf_id}')
	}
	mut labeled_ikm := hpke_version_label.bytes()
	labeled_ikm << suite_id
	labeled_ikm << label.bytes()
	labeled_ikm << ikm
	return hkdf.extract(sha256.new, labeled_ikm, salt)
}

// labeled_expand implements LabeledExpand(prk, label, info, L) from RFC 9180,
// Section 4:
// Expand(prk, I2OSP(L, 2) || "HPKE-v1" || suite_id || label || info, L).
fn labeled_expand(kdf_id KdfId, suite_id []u8, prk []u8, label string, info []u8, length int) ![]u8 {
	if kdf_id != .hkdf_sha256 {
		return error('hpke: unsupported KDF: ${kdf_id}')
	}
	mut labeled_info := [u8(length >> 8), u8(length)]
	labeled_info << hpke_version_label.bytes()
	labeled_info << suite_id
	labeled_info << label.bytes()
	labeled_info << info
	return hkdf.expand(sha256.new, prk, labeled_info.bytestr(), length)
}

// kdf_hash_length returns Nh, the output length in bytes of the KDF's hash.
fn kdf_hash_length(kdf_id KdfId) !int {
	if kdf_id == .hkdf_sha256 {
		return 32
	}
	return error('hpke: unsupported KDF: ${kdf_id}')
}
