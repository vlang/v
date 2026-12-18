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
}
