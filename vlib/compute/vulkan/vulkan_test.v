module vulkan

$if vulkan ? {
	import compute
	import crypto.sha256
	import os
}

// test_vulkan_requires_build_flag checks that the module reports how to enable
// the backend when it was compiled without -d vulkan. With the flag it has
// nothing to check.
fn test_vulkan_requires_build_flag() {
	$if vulkan ? {
		return
	} $else {
		new_device() or {
			assert err.msg().contains('-d vulkan')
			return
		}
		assert false, 'the Vulkan backend was available without -d vulkan'
	}
}

$if vulkan ? {
	// compile_write_value_shader compiles the dispatch shader to SPIR-V in
	// `dir` with `slangc` and returns the SPIR-V path.
	fn compile_write_value_shader(slangc string, dir string) !string {
		source := os.join_path(@DIR, 'testdata', 'write_value.slang')
		spirv := os.join_path(dir, 'write_value.spv')
		reflection := os.join_path(dir, 'write_value.reflection.json')
		result := os.exec([slangc, source, '-entry', 'main', '-stage', 'compute', '-target', 'spirv',
			'-o', spirv, '-reflection-json', reflection])
		if result.exit_code != 0 {
			return error('slangc failed (exit ${result.exit_code}): ${result.output}')
		}
		return spirv
	}

	// test_vulkan_device_smoke creates a Vulkan device, checks the advertised
	// capabilities, moves bytes through a buffer, submits an empty pass and
	// releases everything again. It skips only when no Vulkan device can be
	// created at all.
	fn test_vulkan_device_smoke() ! {
		backend := new_backend() or {
			println('compute.vulkan: no Vulkan device available: ${err.msg()}')
			return
		}
		mut device := compute.new_device(backend)
		info := device.info()
		assert info.backend == 'vulkan'
		assert compute.Capability.execute in info.capabilities
		mut buffer := device.buffer(16, compute.BufferUsage.storage)!
		buffer.upload([u8(1), 2, 3, 4])!
		assert buffer.download()! == [u8(1), 2, 3, 4, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0]
		buffer.release()!
		mut commands := device.command_buffer()
		commands.begin_compute_pass()!
		commands.end_compute_pass()!
		mut event := device.submit(mut commands)!
		event.wait()!
		// Device.close releases the backend it wraps.
		device.close()!
	}

	// test_vulkan_dispatch_writes_value compiles a compute shader, dispatches it
	// through the Vulkan backend and checks the value the shader wrote. It
	// skips when slangc is not installed.
	fn test_vulkan_dispatch_writes_value() ! {
		slangc := os.find_abs_path_of_executable('slangc') or {
			println('compute.vulkan: slangc not found; skipping dispatch test')
			return
		}
		dir := os.join_path(os.temp_dir(), 'vulkan_dispatch_${os.getpid()}')
		os.mkdir_all(dir)!
		defer {
			os.rmdir_all(dir) or {}
		}
		spirv := compile_write_value_shader(slangc, dir)!
		metadata := compute.ProgramMetadata{
			schema_version: compute.metadata_schema_version
			source:         compute.SourceInfo{
				language: 'slang'
				compiler: 'slangc'
			}
			targets:        [
				compute.TargetInfo{
					format:        'spirv'
					artifact_path: 'write_value.spv'
					artifact_hash: sha256.hexhash(os.read_file(spirv)!)
				},
			]
			entry_points:   [
				compute.EntryPointInfo{
					name:           'main'
					stage:          'compute'
					workgroup_size: [u32(1), 1, 1]
					resources:      [
						compute.ResourceInfo{
							name:         'values'
							kind:         'structuredBuffer'
							access:       'readWrite'
							group_or_set: 0
							binding:      0
							element_type: 'uint32'
						},
					]
				},
			]
			base_dir:       dir
		}
		mut device := new_device()!
		defer {
			device.close() or {}
		}
		mut program := device.program(metadata)!
		mut pipeline := device.pipeline(program, 'main')!
		mut buffer := device.buffer(4, .storage)!
		mut commands := device.command_buffer()
		commands.begin_compute_pass()!
		commands.set_pipeline(pipeline)!
		commands.bind_buffer('values', buffer)!
		commands.dispatch([u32(1), 1, 1])!
		commands.end_compute_pass()!
		mut event := device.submit(mut commands)!
		event.wait()!
		bytes := buffer.download()!
		value := u32(bytes[0]) | (u32(bytes[1]) << 8) | (u32(bytes[2]) << 16) | (u32(bytes[3]) << 24)
		assert value == 42, 'shader wrote ${value}'
		buffer.release()!
		pipeline.release()!
		program.release()!
	}

	// u32_bytes encodes integers as little-endian bytes for a shader buffer.
	fn u32_bytes(values []u32) []u8 {
		mut bytes := []u8{cap: values.len * 4}
		for value in values {
			bytes << u8(value & 0xff)
			bytes << u8((value >> 8) & 0xff)
			bytes << u8((value >> 16) & 0xff)
			bytes << u8((value >> 24) & 0xff)
		}
		return bytes
	}

	// bytes_u32 decodes little-endian integers written by a shader.
	fn bytes_u32(bytes []u8) []u32 {
		mut values := []u32{cap: bytes.len / 4}
		for i in 0 .. bytes.len / 4 {
			offset := i * 4
			values << u32(bytes[offset]) | (u32(bytes[offset + 1]) << 8) |
				(u32(bytes[offset + 2]) << 16) | (u32(bytes[offset + 3]) << 24)
		}
		return values
	}

	// bytes_f32 decodes a little-endian float written by a shader.
	fn bytes_f32(bytes []u8) f32 {
		mut value := f32(0)
		unsafe {
			vmemcpy(&value, bytes.data, 4)
		}
		return value
	}

	// compile_shader compiles testdata/<name>.slang to SPIR-V in `dir` and
	// returns the SPIR-V path.
	fn compile_shader(slangc string, dir string, name string) !string {
		source := os.join_path(@DIR, 'testdata', name + '.slang')
		spirv := os.join_path(dir, name + '.spv')
		result := os.exec([slangc, source, '-entry', 'main', '-stage', 'compute', '-target', 'spirv',
			'-o', spirv])
		if result.exit_code != 0 {
			return error('slangc failed: ${result.output}')
		}
		return spirv
	}

	// vector_add_metadata describes the three-binding vector_add shader.
	fn vector_add_metadata(dir string, spirv string) !compute.ProgramMetadata {
		return compute.ProgramMetadata{
			schema_version: compute.metadata_schema_version
			source:         compute.SourceInfo{
				language: 'slang'
				compiler: 'slangc'
			}
			targets:        [
				compute.TargetInfo{
					format:        'spirv'
					artifact_path: 'vector_add.spv'
					artifact_hash: sha256.hexhash(os.read_file(spirv)!)
				},
			]
			entry_points:   [
				compute.EntryPointInfo{
					name:           'main'
					stage:          'compute'
					workgroup_size: [u32(64), 1, 1]
					resources:      [
						compute.ResourceInfo{
							name:         'a'
							kind:         'structuredBuffer'
							access:       'readWrite'
							group_or_set: 0
							binding:      0
							element_type: 'uint32'
						},
						compute.ResourceInfo{
							name:         'b'
							kind:         'structuredBuffer'
							access:       'readWrite'
							group_or_set: 0
							binding:      1
							element_type: 'uint32'
						},
						compute.ResourceInfo{
							name:         'result'
							kind:         'structuredBuffer'
							access:       'readWrite'
							group_or_set: 0
							binding:      2
							element_type: 'uint32'
						},
					]
				},
			]
			base_dir:       dir
		}
	}

	// sample_texture_metadata describes the texture, sampler and result
	// bindings of sample_texture.slang.
	fn sample_texture_metadata(dir string, spirv string) !compute.ProgramMetadata {
		return compute.ProgramMetadata{
			schema_version: compute.metadata_schema_version
			source:         compute.SourceInfo{
				language: 'slang'
				compiler: 'slangc'
			}
			targets:        [
				compute.TargetInfo{
					format:        'spirv'
					artifact_path: 'sample_texture.spv'
					artifact_hash: sha256.hexhash(os.read_file(spirv)!)
				},
			]
			entry_points:   [
				compute.EntryPointInfo{
					name:           'main'
					stage:          'compute'
					workgroup_size: [u32(1), 1, 1]
					resources:      [
						compute.ResourceInfo{
							name:         'tex'
							kind:         'texture2D'
							access:       'read'
							group_or_set: 0
							binding:      0
							element_type: 'float32'
						},
						compute.ResourceInfo{
							name:         'samp'
							kind:         'samplerState'
							access:       'read'
							group_or_set: 0
							binding:      1
						},
						compute.ResourceInfo{
							name:         'result'
							kind:         'structuredBuffer'
							access:       'readWrite'
							group_or_set: 0
							binding:      2
							element_type: 'float32'
						},
					]
				},
			]
			base_dir:       dir
		}
	}

	// test_vulkan_samples_texture uploads a red texel, samples it with a
	// nearest sampler and checks the red channel the shader wrote back.
	fn test_vulkan_samples_texture() ! {
		slangc := os.find_abs_path_of_executable('slangc') or {
			println('compute.vulkan: slangc not found; skipping texture sampling test')
			return
		}
		dir := os.join_path(os.temp_dir(), 'vulkan_sample_texture_${os.getpid()}')
		os.mkdir_all(dir)!
		defer {
			os.rmdir_all(dir) or {}
		}
		spirv := compile_shader(slangc, dir, 'sample_texture')!
		mut device := new_device()!
		defer {
			device.close() or {}
		}
		mut program := device.program(sample_texture_metadata(dir, spirv)!)!
		mut pipeline := device.pipeline(program, 'main')!
		mut empty := device.texture(1, 1, .rgba8_unorm)!
		mut empty_commands := device.command_buffer()
		empty_commands.begin_compute_pass()!
		empty_commands.set_pipeline(pipeline)!
		empty_commands.bind_texture('tex', empty)!
		empty_commands.end_compute_pass()!
		if _ := device.submit(mut empty_commands) {
			assert false, 'an unuploaded texture was dispatched'
		} else {
			assert err.msg().contains('has no contents')
		}
		empty.release()!
		mut texture := device.texture(1, 1, .rgba8_unorm)!
		texture.upload([u8(255), 0, 0, 255])!
		assert texture.download()! == [u8(255), 0, 0, 255], 'texture round trip'
		mut sampler := device.sampler(compute.SamplerDesc{
			filter:  .nearest
			address: .clamp_to_edge
		})!
		mut result := device.buffer(4, .storage)!
		mut commands := device.command_buffer()
		commands.begin_compute_pass()!
		commands.set_pipeline(pipeline)!
		commands.bind_texture('tex', texture)!
		commands.bind_sampler('samp', sampler)!
		commands.bind_buffer('result', result)!
		commands.dispatch([u32(1), 1, 1])!
		commands.end_compute_pass()!
		mut event := device.submit(mut commands)!
		event.wait()!
		value := bytes_f32(result.download()!)
		assert value == 1.0, 'shader sampled red channel ${value}'
		result.release()!
		sampler.release()!
		texture.release()!
		pipeline.release()!
		program.release()!
	}

	// test_vulkan_vector_add dispatches a three-binding vector add over several
	// workgroups and checks every result element.
	fn test_vulkan_vector_add() ! {
		slangc := os.find_abs_path_of_executable('slangc') or {
			println('compute.vulkan: slangc not found; skipping vector add test')
			return
		}
		dir := os.join_path(os.temp_dir(), 'vulkan_vector_add_${os.getpid()}')
		os.mkdir_all(dir)!
		defer {
			os.rmdir_all(dir) or {}
		}
		spirv := compile_shader(slangc, dir, 'vector_add')!
		mut device := new_device()!
		defer {
			device.close() or {}
		}
		mut program := device.program(vector_add_metadata(dir, spirv)!)!
		mut pipeline := device.pipeline(program, 'main')!
		mut a := device.buffer(1024, .storage)!
		mut b := device.buffer(1024, .storage)!
		mut out := device.buffer(1024, .storage)!
		mut left := []u32{cap: 256}
		mut right := []u32{cap: 256}
		for i in 0 .. 256 {
			left << u32(i)
			right << u32(i * 2)
		}
		a.upload(u32_bytes(left))!
		b.upload(u32_bytes(right))!
		mut commands := device.command_buffer()
		commands.begin_compute_pass()!
		commands.set_pipeline(pipeline)!
		commands.bind_buffer('a', a)!
		commands.bind_buffer('b', b)!
		commands.bind_buffer('result', out)!
		commands.dispatch([u32(4), 1, 1])!
		commands.end_compute_pass()!
		mut event := device.submit(mut commands)!
		event.wait()!
		got := bytes_u32(out.download()!)
		assert got.len == 256
		for i in 0 .. 256 {
			assert got[i] == left[i] + right[i], 'element ${i}: ${got[i]}'
		}
		a.release()!
		b.release()!
		out.release()!
		pipeline.release()!
		program.release()!
	}

	// test_vulkan_two_dispatches_use_separate_descriptors checks that each
	// dispatch gets its own descriptor set: two dispatches of the same pipeline
	// with different buffers must not overwrite each other's bindings.
	fn test_vulkan_two_dispatches_use_separate_descriptors() ! {
		slangc := os.find_abs_path_of_executable('slangc') or {
			println('compute.vulkan: slangc not found; skipping two-dispatch test')
			return
		}
		dir := os.join_path(os.temp_dir(), 'vulkan_two_dispatches_${os.getpid()}')
		os.mkdir_all(dir)!
		defer {
			os.rmdir_all(dir) or {}
		}
		spirv := compile_shader(slangc, dir, 'vector_add')!
		mut device := new_device()!
		defer {
			device.close() or {}
		}
		mut program := device.program(vector_add_metadata(dir, spirv)!)!
		mut pipeline := device.pipeline(program, 'main')!
		mut first_a := device.buffer(256, .storage)!
		mut first_b := device.buffer(256, .storage)!
		mut first_out := device.buffer(256, .storage)!
		mut second_a := device.buffer(256, .storage)!
		mut second_b := device.buffer(256, .storage)!
		mut second_out := device.buffer(256, .storage)!
		mut first_left := []u32{cap: 64}
		mut first_right := []u32{cap: 64}
		mut second_left := []u32{cap: 64}
		mut second_right := []u32{cap: 64}
		for i in 0 .. 64 {
			first_left << u32(i)
			first_right << u32(1)
			second_left << u32(1000 + i)
			second_right << u32(i)
		}
		first_a.upload(u32_bytes(first_left))!
		first_b.upload(u32_bytes(first_right))!
		second_a.upload(u32_bytes(second_left))!
		second_b.upload(u32_bytes(second_right))!
		mut commands := device.command_buffer()
		commands.begin_compute_pass()!
		commands.set_pipeline(pipeline)!
		commands.bind_buffer('a', first_a)!
		commands.bind_buffer('b', first_b)!
		commands.bind_buffer('result', first_out)!
		commands.dispatch([u32(1), 1, 1])!
		commands.set_pipeline(pipeline)!
		commands.bind_buffer('a', second_a)!
		commands.bind_buffer('b', second_b)!
		commands.bind_buffer('result', second_out)!
		commands.dispatch([u32(1), 1, 1])!
		commands.end_compute_pass()!
		mut event := device.submit(mut commands)!
		if _ := pipeline.release() {
			assert false, 'released a pipeline with pending work'
		} else {
			assert err.msg().contains('pending work')
		}
		event.wait()!
		first := bytes_u32(first_out.download()!)
		second := bytes_u32(second_out.download()!)
		assert first.len == 64
		assert second.len == 64
		for i in 0 .. 64 {
			assert first[i] == first_left[i] + first_right[i], 'first ${i}: ${first[i]}'
			assert second[i] == second_left[i] + second_right[i], 'second ${i}: ${second[i]}'
		}
		first_a.release()!
		first_b.release()!
		first_out.release()!
		second_a.release()!
		second_b.release()!
		second_out.release()!
		pipeline.release()!
		program.release()!
	}

	fn test_vulkan_rejects_metadata_without_base_dir() ! {
		mut device := new_device()!
		defer {
			device.close() or {}
		}
		metadata := compute.ProgramMetadata{
			schema_version: compute.metadata_schema_version
			source:         compute.SourceInfo{
				language: 'slang'
				compiler: 'slangc'
			}
			targets:        [
				compute.TargetInfo{
					format:        'spirv'
					artifact_path: 'missing.spv'
				},
			]
			entry_points:   [
				compute.EntryPointInfo{
					name:  'main'
					stage: 'compute'
				},
			]
		}
		mut program := device.program(metadata)!
		if _ := device.pipeline(program, 'main') {
			assert false, 'metadata without a base directory was accepted'
		} else {
			assert err.msg().contains('base directory')
		}
	}

	// two_sets_metadata describes a shader whose resources live in sets 0 and 1.
	fn two_sets_metadata(dir string, spirv string) !compute.ProgramMetadata {
		return compute.ProgramMetadata{
			schema_version: compute.metadata_schema_version
			source:         compute.SourceInfo{
				language: 'slang'
				compiler: 'slangc'
			}
			targets:        [
				compute.TargetInfo{
					format:        'spirv'
					artifact_path: 'two_sets.spv'
					artifact_hash: sha256.hexhash(os.read_file(spirv)!)
				},
			]
			entry_points:   [
				compute.EntryPointInfo{
					name:           'main'
					stage:          'compute'
					workgroup_size: [u32(1), 1, 1]
					resources:      [
						compute.ResourceInfo{
							name:         'a'
							kind:         'structuredBuffer'
							group_or_set: 0
							binding:      0
						},
						compute.ResourceInfo{
							name:         'b'
							kind:         'structuredBuffer'
							group_or_set: 1
							binding:      0
						},
					]
				},
			]
			base_dir:       dir
		}
	}

	// test_vulkan_two_descriptor_sets dispatches a shader that writes through
	// resources bound in two different descriptor sets.
	fn test_vulkan_two_descriptor_sets() ! {
		slangc := os.find_abs_path_of_executable('slangc') or {
			println('compute.vulkan: slangc not found; skipping two-set test')
			return
		}
		dir := os.join_path(os.temp_dir(), 'vulkan_two_sets_${os.getpid()}')
		os.mkdir_all(dir)!
		defer {
			os.rmdir_all(dir) or {}
		}
		spirv := compile_shader(slangc, dir, 'two_sets')!
		mut device := new_device()!
		defer {
			device.close() or {}
		}
		mut program := device.program(two_sets_metadata(dir, spirv)!)!
		mut pipeline := device.pipeline(program, 'main')!
		mut a := device.buffer(16, .storage)!
		mut b := device.buffer(16, .storage)!
		mut commands := device.command_buffer()
		commands.begin_compute_pass()!
		commands.set_pipeline(pipeline)!
		commands.bind_buffer('a', a)!
		commands.bind_buffer('b', b)!
		commands.dispatch([u32(1), 1, 1])!
		commands.end_compute_pass()!
		mut event := device.submit(mut commands)!
		event.wait()!
		assert bytes_u32(a.download()!)[0] == 1
		assert bytes_u32(b.download()!)[0] == 2
		a.release()!
		b.release()!
		pipeline.release()!
		program.release()!
	}

	// storage_image_metadata describes a shader that writes one storage image.
	fn storage_image_metadata(dir string, spirv string) !compute.ProgramMetadata {
		return compute.ProgramMetadata{
			schema_version: compute.metadata_schema_version
			source:         compute.SourceInfo{
				language: 'slang'
				compiler: 'slangc'
			}
			targets:        [
				compute.TargetInfo{
					format:        'spirv'
					artifact_path: 'storage_image.spv'
					artifact_hash: sha256.hexhash(os.read_file(spirv)!)
				},
			]
			entry_points:   [
				compute.EntryPointInfo{
					name:           'main'
					stage:          'compute'
					workgroup_size: [u32(1), 1, 1]
					resources:      [
						compute.ResourceInfo{
							name:         'img'
							kind:         'texture2D'
							access:       'readWrite'
							group_or_set: 0
							binding:      0
						},
					]
				},
			]
			base_dir:       dir
		}
	}

	// test_vulkan_storage_image_write dispatches a shader that writes a storage
	// image and reads the written value back from the texture.
	fn test_vulkan_storage_image_write() ! {
		slangc := os.find_abs_path_of_executable('slangc') or {
			println('compute.vulkan: slangc not found; skipping storage image test')
			return
		}
		dir := os.join_path(os.temp_dir(), 'vulkan_storage_image_${os.getpid()}')
		os.mkdir_all(dir)!
		defer {
			os.rmdir_all(dir) or {}
		}
		spirv := compile_shader(slangc, dir, 'storage_image')!
		backend := new_backend()!
		mut device := compute.new_device(backend)
		defer {
			device.close() or {}
		}
		mut program := device.program(storage_image_metadata(dir, spirv)!)!
		mut pipeline := device.pipeline(program, 'main')!
		for _, created in backend.pipelines {
			assert created.resources[0].descriptor_type == vk_descriptor_type_storage_image, 'storage image used a sampled descriptor'
		}
		mut texture := device.texture(1, 1, .r32_float)!
		texture.upload([u8(0), 0, 0, 0])!
		mut commands := device.command_buffer()
		commands.begin_compute_pass()!
		commands.set_pipeline(pipeline)!
		commands.bind_texture('img', texture)!
		commands.dispatch([u32(1), 1, 1])!
		commands.end_compute_pass()!
		mut event := device.submit(mut commands)!
		event.wait()!
		value := bytes_f32(texture.download()!)
		assert value == 0.5, 'storage image holds ${value}'
		texture.release()!
		pipeline.release()!
		program.release()!
	}

	// test_vulkan_texture_formats_round_trip uploads and downloads textures in
	// the formats beyond rgba8_unorm.
	fn test_vulkan_texture_formats_round_trip() ! {
		mut device := new_device()!
		defer {
			device.close() or {}
		}
		mut uint_texture := device.texture(1, 1, .r32_uint)!
		uint_texture.upload([u8(7), 0, 0, 0])!
		assert uint_texture.download()! == [u8(7), 0, 0, 0]
		uint_texture.release()!
		mut wide := device.texture(2, 2, .rgba32_float)!
		wide_pixels := []u8{len: 64, init: u8(3)}
		wide.upload(wide_pixels)!
		assert wide.download()! == wide_pixels
		wide.release()!
	}

	// test_vulkan_check_range_rejects_offset_size_overflow covers W9-4.
	fn test_vulkan_check_range_rejects_offset_size_overflow() {
		if _ := check_range('write', max_int, 2, 16) {
			assert false, 'check_range accepted an overflowing range'
		} else {
			assert err.msg().contains('exceeds buffer size'), err.msg()
		}
		if _ := check_range('read', 12, max_int, 16) {
			assert false, 'check_range accepted an overflowing size'
		} else {
			assert err.msg().contains('exceeds buffer size'), err.msg()
		}
	}

	// test_vulkan_register_pipeline_checks_hash_and_sets covers W9-7 and W9-9.
	fn test_vulkan_register_pipeline_checks_hash_and_sets() ! {
		dir := os.join_path(os.temp_dir(), 'vulkan_hash_check_${os.getpid()}')
		defer {
			os.rmdir_all(dir) or {}
		}
		os.mkdir_all(dir)!
		os.write_file(os.join_path(dir, 'main.spv'), 'abcd')!
		mut metadata := compute.ProgramMetadata{
			schema_version: compute.metadata_schema_version
			source:         compute.SourceInfo{
				language: 'wgsl'
				compiler: 'naga'
			}
			targets:        [
				compute.TargetInfo{
					format:        'spirv'
					artifact_path: 'main.spv'
				},
			]
			entry_points:   [
				compute.EntryPointInfo{
					name:  'main'
					stage: 'compute'
				},
			]
			base_dir:       dir
		}
		mut backend := VulkanBackend{
			programs: {
				1: VulkanProgram{ metadata: metadata }
			}
		}
		// Missing hash must be rejected before shader bytes reach the GPU.
		if _ := backend.register_pipeline(1, 'main') {
			assert false, 'register_pipeline accepted an unhashed SPIR-V artifact'
		} else {
			assert err.msg().contains('no artifact hash'), err.msg()
		}
		// A wrong declared hash must be rejected.
		metadata.targets[0].artifact_hash = sha256.hexhash('other bytes')
		backend.programs[1] = VulkanProgram{ metadata: metadata }
		if _ := backend.register_pipeline(1, 'main') {
			assert false, 'register_pipeline accepted a mismatched SPIR-V hash'
		} else {
			assert err.msg().contains('hash mismatch'), err.msg()
		}
		// An oversized descriptor set must be rejected before group_count math.
		metadata.targets[0].artifact_hash = sha256.hexhash(os.read_file(os.join_path(dir, 'main.spv'))!)
		metadata.entry_points[0].resources = [
			compute.ResourceInfo{
				name:         'values'
				group_or_set: max_int
				binding:      0
			},
		]
		backend.programs[1] = VulkanProgram{ metadata: metadata }
		if _ := backend.register_pipeline(1, 'main') {
			assert false, 'register_pipeline accepted an oversized descriptor set'
		} else {
			assert err.msg().contains('descriptor set'), err.msg()
		}
	}
}
