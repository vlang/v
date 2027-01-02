module compute

import os

// W9-4: buffer range checks must not overflow when offset + size wraps.
fn test_check_range_rejects_offset_size_overflow() {
	// max_int + 2 wraps to a negative value in 32-bit arithmetic.
	if _ := check_range('write', max_int, 2, 16) {
		assert false, 'check_range accepted an overflowing range'
	} else {
		assert err.msg().contains('exceeds buffer size'), err.msg()
	}
	mut backend := new_software_backend()
	id := backend.create_buffer(16, BufferUsage.storage)!
	mut message := ''
	backend.write_buffer(id, max_int, [u8(1), 2]) or { message = err.msg() }
	assert message.contains('exceeds buffer size'), message
	if _ := backend.read_buffer(id, max_int, 2) {
		assert false, 'read_buffer accepted an overflowing range'
	} else {
		assert err.msg().contains('exceeds buffer size'), err.msg()
	}
}

// W9-7: descriptor set indices must be bounded before group_count arithmetic.
fn test_validate_rejects_oversized_descriptor_set() {
	metadata := ProgramMetadata{
		schema_version: metadata_schema_version
		source:         SourceInfo{
			language: 'wgsl'
			compiler: 'naga'
		}
		targets:        [
			TargetInfo{
				format:        'spirv'
				artifact_path: 'add.spv'
			},
		]
		entry_points:   [
			EntryPointInfo{
				name:      'main'
				stage:     'compute'
				resources: [
					ResourceInfo{
						name:         'input'
						group_or_set: max_int
						binding:      0
					},
				]
			},
		]
	}
	if _ := metadata.validate() {
		assert false, 'validate accepted an oversized descriptor set'
	} else {
		assert err.msg().contains('descriptor set'), err.msg()
	}
}

// W9-8: texture byte-size multiplication must not wrap to a small allocation.
fn test_texture_size_rejects_overflow() ! {
	mut backend := new_software_backend()
	// max_i32 * max_i32 * 16 overflows both 32-bit and 64-bit int arithmetic
	// (and u64 multiplication), so it must be rejected before any allocation.
	if _ := backend.create_texture(max_i32, max_i32, TextureFormat.rgba32_float) {
		assert false, 'create_texture accepted an overflowing texture size'
	} else {
		assert err.msg().contains('exceeds limit'), err.msg()
	}
	mut device := new_device(new_software_backend())
	if _ := device.texture(max_i32, max_i32, TextureFormat.rgba32_float) {
		assert false, 'Device.texture accepted an overflowing texture size'
	} else {
		assert err.msg().contains('exceeds limit'), err.msg()
	}
	if _ := checked_texture_size(max_i32, max_i32, TextureFormat.rgba32_float) {
		assert false, 'checked_texture_size accepted an overflowing size'
	} else {
		assert err.msg().contains('exceeds limit'), err.msg()
	}
	// A texture with a valid size still works.
	tiny := backend.create_texture(2, 2, TextureFormat.rgba8_unorm)!
	assert backend.read_texture(tiny)!.len == 16
}

// W9-9: resolved artifact paths must stay inside base_dir.
fn test_artifact_path_confines_resolved_path() ! {
	base := os.join_path(os.temp_dir(), 'v_compute_artifact_confine_${os.getpid()}')
	os.rmdir_all(base) or {}
	os.mkdir_all(base)!
	defer {
		os.rmdir_all(base) or {}
	}
	outside := os.join_path(os.dir(base), 'v_compute_artifact_outside_${os.getpid()}.spv')
	os.write_file(outside, 'secret')!
	defer {
		os.rm(outside) or {}
	}
	// Reject NUL bytes in artifact paths.
	if _ := artifact_path(base, TargetInfo{
		format:        'spirv'
		artifact_path: 'main.spv\x00.txt'
	}) {
		assert false, 'artifact_path accepted a NUL byte'
	} else {
		assert err.msg().contains('NUL'), err.msg()
	}
	// Symlinks require SeCreateSymbolicLinkPrivilege on Windows; skip if unavailable.
	os.symlink(outside, os.join_path(base, 'link.spv')) or { return }
	target := TargetInfo{
		format:        'spirv'
		artifact_path: 'link.spv'
	}
	if _ := artifact_path(base, target) {
		assert false, 'artifact_path accepted a symlink escaping base_dir'
	} else {
		assert err.msg().contains('escapes base directory'), err.msg()
	}
}
