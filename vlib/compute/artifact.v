module compute

import crypto.sha256
import os

// is_lowercase_hex reports whether `text` is made only of lowercase
// hexadecimal digits.
fn is_lowercase_hex(text string) bool {
	for c in text {
		if !(c >= `0` && c <= `9`) && !(c >= `a` && c <= `f`) {
			return false
		}
	}
	return true
}

// artifact_path resolves the artifact of `target` against `base_dir` and
// returns it after checking that it exists. The artifact path must be
// relative: metadata travels with its artifacts, so an absolute path would
// escape the directory the metadata was loaded from.
pub fn artifact_path(base_dir string, target TargetInfo) !string {
	if os.is_abs_path(target.artifact_path) {
		return error('compute artifact: target ${target.format} artifact path must be relative: ' +
			target.artifact_path)
	}
	path := os.join_path(base_dir, target.artifact_path)
	if !os.exists(path) {
		return error('compute artifact: target ${target.format} artifact does not exist: ${path}')
	}
	return path
}

// verify_artifact checks the artifact of `target` under `base_dir` (or
// `target.artifact_bytes` when provided in memory) against `target.artifact_hash`.
// An empty hash means the hash was not provided, so only the artifact's presence
// is checked. A provided hash must be exactly 64 lowercase hexadecimal characters
// and match the artifact's SHA-256.
pub fn verify_artifact(base_dir string, target TargetInfo) ! {
	if target.artifact_bytes.len > 0 {
		if target.artifact_hash == '' {
			return
		}
		expected := target.artifact_hash
		if expected.len != 64 || !is_lowercase_hex(expected) {
			return error('compute artifact: target ${target.format} artifact hash is not 64 ' +
				'lowercase hex characters: ${expected}')
		}
		actual := sha256.sum(target.artifact_bytes).hex()
		if actual != expected {
			return error('compute artifact: target ${target.format} hash mismatch for in-memory artifact: ' +
				'expected ${expected}, got ${actual}')
		}
		return
	}
	path := artifact_path(base_dir, target)!
	if target.artifact_hash == '' {
		return
	}
	expected := target.artifact_hash
	if expected.len != 64 || !is_lowercase_hex(expected) {
		return error('compute artifact: target ${target.format} artifact hash is not 64 ' +
			'lowercase hex characters: ${expected}')
	}
	actual := sha256.hexhash(os.read_file(path)!)
	if actual != expected {
		return error('compute artifact: target ${target.format} hash mismatch for ${path}: ' +
			'expected ${expected}, got ${actual}')
	}
}

// verify_program validates `metadata` and verifies every target artifact
// (either in-memory via `artifact_bytes` or on disk relative to `base_dir`).
pub fn verify_program(metadata ProgramMetadata) ! {
	metadata.validate()!
	for target in metadata.targets {
		verify_artifact(metadata.base_dir, target)!
	}
}

// load_program reads and validates the metadata at `metadata_path`, verifies
// every target artifact relative to the metadata file's directory, and returns
// the metadata.
pub fn load_program(metadata_path string) !ProgramMetadata {
	metadata := read_metadata(metadata_path)!
	for target in metadata.targets {
		verify_artifact(metadata.base_dir, target)!
	}
	return metadata
}
