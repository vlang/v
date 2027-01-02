module compute

import crypto.sha256
import os

fn artifact_test_dir(tag string) !string {
	dir := os.join_path(os.temp_dir(), 'v_compute_artifact_${tag}_${os.getpid()}')
	os.rmdir_all(dir) or {}
	os.mkdir_all(dir)!
	return dir
}

fn artifact_metadata(artifact_path string, artifact_hash string) ProgramMetadata {
	return ProgramMetadata{
		schema_version: metadata_schema_version
		source:         SourceInfo{
			language: 'wgsl'
			compiler: 'naga'
		}
		targets:        [
			TargetInfo{
				format:        'spirv'
				artifact_path: artifact_path
				artifact_hash: artifact_hash
			},
		]
		entry_points:   [
			EntryPointInfo{
				name:  'main'
				stage: 'compute'
			},
		]
	}
}

fn write_metadata_file(dir string, metadata ProgramMetadata) !string {
	path := os.join_path(dir, 'program.json')
	os.write_file(path, metadata.encode())!
	return path
}

fn test_load_program_verifies_artifacts() ! {
	dir := artifact_test_dir('load')!
	defer { os.rmdir_all(dir) or {} }
	artifact_data := 'compiled shader bytes'
	os.write_file(os.join_path(dir, 'add.spv'), artifact_data)!
	metadata := artifact_metadata('add.spv', sha256.hexhash(artifact_data))
	metadata_path := write_metadata_file(dir, metadata)!
	loaded := load_program(metadata_path)!
	assert loaded.base_dir == dir
	assert loaded.encode() == metadata.encode()
}

fn test_load_program_rejects_wrong_hash() ! {
	dir := artifact_test_dir('wrong_hash')!
	defer { os.rmdir_all(dir) or {} }
	artifact_data := 'real artifact'
	os.write_file(os.join_path(dir, 'add.spv'), artifact_data)!
	wrong := sha256.hexhash('other artifact')
	metadata_path := write_metadata_file(dir, artifact_metadata('add.spv', wrong))!
	if _ := load_program(metadata_path) {
		assert false, 'load_program accepted a wrong artifact hash'
	} else {
		assert err.msg().contains(wrong)
		assert err.msg().contains(sha256.hexhash(artifact_data))
	}
}

fn test_load_program_rejects_missing_artifact() ! {
	dir := artifact_test_dir('missing')!
	defer { os.rmdir_all(dir) or {} }
	metadata_path := write_metadata_file(dir, artifact_metadata('gone.spv', sha256.hexhash('x')))!
	if _ := load_program(metadata_path) {
		assert false, 'load_program accepted a missing artifact'
	} else {
		assert err.msg().contains('does not exist')
		assert err.msg().contains('gone.spv')
	}
}

fn test_load_program_rejects_malformed_hash() ! {
	dir := artifact_test_dir('malformed_hash')!
	defer { os.rmdir_all(dir) or {} }
	os.write_file(os.join_path(dir, 'add.spv'), 'artifact')!
	valid := sha256.hexhash('artifact')
	for bad in ['abc', valid[..63], valid + '0', valid.to_upper(), 'g'.repeat(64)] {
		metadata_path := write_metadata_file(dir, artifact_metadata('add.spv', bad))!
		if _ := load_program(metadata_path) {
			assert false, 'load_program accepted the malformed hash ${bad}'
		} else {
			assert err.msg().contains('not 64 lowercase hex characters')
		}
	}
}

fn test_load_program_rejects_absolute_artifact_path() ! {
	dir := artifact_test_dir('absolute')!
	defer { os.rmdir_all(dir) or {} }
	artifact := os.join_path(dir, 'add.spv')
	os.write_file(artifact, 'artifact')!
	metadata_path := write_metadata_file(dir, artifact_metadata(artifact, ''))!
	if _ := load_program(metadata_path) {
		assert false, 'load_program accepted an absolute artifact path'
	} else {
		assert err.msg().contains('must be relative')
	}
	// artifact_path rejects it on its own, independent of metadata validation.
	if _ := artifact_path(dir, TargetInfo{ format: 'spirv', artifact_path: artifact }) {
		assert false, 'artifact_path accepted an absolute path'
	} else {
		assert err.msg().contains('must be relative')
	}
}

fn test_load_program_reports_missing_metadata() {
	missing := os.join_path(os.temp_dir(), 'v_compute_no_such_metadata_${os.getpid()}.json')
	if _ := load_program(missing) {
		assert false, 'load_program accepted a missing metadata file'
	} else {
		assert err.msg().contains('no_such_metadata')
	}
}

fn test_artifact_path_resolves_existing_file() ! {
	dir := artifact_test_dir('path')!
	defer { os.rmdir_all(dir) or {} }
	os.write_file(os.join_path(dir, 'add.spv'), '')!
	path := artifact_path(dir, TargetInfo{ format: 'spirv', artifact_path: 'add.spv' })!
	assert path == os.join_path(dir, 'add.spv')
}

fn test_artifact_path_reports_missing_file() ! {
	dir := artifact_test_dir('path_missing')!
	defer { os.rmdir_all(dir) or {} }
	if _ := artifact_path(dir, TargetInfo{ format: 'spirv', artifact_path: 'gone.spv' }) {
		assert false, 'artifact_path accepted a missing file'
	} else {
		assert err.msg().contains('gone.spv')
		assert err.msg().contains('does not exist')
	}
}

fn test_verify_artifact_accepts_matching_hash() ! {
	dir := artifact_test_dir('verify')!
	defer { os.rmdir_all(dir) or {} }
	data := 'artifact bytes'
	os.write_file(os.join_path(dir, 'add.spv'), data)!
	// An empty hash is "not provided": the artifact is only checked for presence.
	verify_artifact(dir, TargetInfo{ format: 'spirv', artifact_path: 'add.spv' })!
	verify_artifact(dir, TargetInfo{
		format:        'spirv'
		artifact_path: 'add.spv'
		artifact_hash: sha256.hexhash(data)
	})!
}

fn test_verify_in_memory_artifact_and_program() ! {
	bytes := [u8(0x03), 0x02, 0x23, 0x07, 0x00, 0x00, 0x01, 0x00]
	hash := sha256.sum(bytes).hex()

	// Valid in-memory artifact without hash or with matching hash.
	verify_artifact('', TargetInfo{
		format:         'spirv'
		artifact_bytes: bytes
	})!
	verify_artifact('', TargetInfo{
		format:         'spirv'
		artifact_hash:  hash
		artifact_bytes: bytes
	})!

	// Mismatched hash is rejected.
	wrong := sha256.hexhash('different')
	if _ := verify_artifact('', TargetInfo{
		format:         'spirv'
		artifact_hash:  wrong
		artifact_bytes: bytes
	})
	{
		assert false, 'verify_artifact accepted wrong hash for in-memory bytes'
	} else {
		assert err.msg().contains('hash mismatch')
	}

	// Full in-memory program verifies without any files on disk.
	meta := ProgramMetadata{
		schema_version: metadata_schema_version
		source:         SourceInfo{
			language: 'slang'
			compiler: 'slangc'
		}
		targets:        [
			TargetInfo{
				format:         'spirv'
				artifact_hash:  hash
				artifact_bytes: bytes
			},
		]
		entry_points:   [
			EntryPointInfo{
				name:  'main'
				stage: 'compute'
			},
		]
	}
	verify_program(meta)!
	assert !meta.encode().contains('artifact_bytes')
}
