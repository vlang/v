module main

import compute
import crypto.sha256
import os

$if vulkan ? {
	import compute.vulkan
}

fn test_check_project_manifest() ! {
	manifest := os.join_path(@DIR, 'testdata', 'project.vcompute')
	count := check_manifest(manifest)!
	assert count == 2
	assert run(['check', manifest]) == 0
}

fn test_check_reports_missing_manifest() {
	missing := os.join_path(@DIR, 'testdata', 'missing.vcompute')
	assert run(['check', missing]) == 1
}

fn test_check_rejects_missing_source() ! {
	dir := os.join_path(os.temp_dir(), 'vcompute_check_missing_${os.getpid()}')
	os.mkdir_all(dir)!
	defer {
		os.rmdir_all(dir) or {}
	}
	manifest := os.join_path(dir, 'project.vcompute')
	os.write_file(manifest, 'version = 1

[[program]]
name = "gone"
source = "gone.slang"
entries = ["main"]
targets = ["spirv"]
')!
	assert run(['check', manifest]) == 1
}

fn test_build_project_manifest() ! {
	_ := os.find_abs_path_of_executable('slangc') or { return }
	_ := os.find_abs_path_of_executable('naga') or { return }
	out_dir := os.join_path(os.temp_dir(), 'vcompute_build_test_${os.getpid()}')
	defer {
		os.rmdir_all(out_dir) or {}
	}
	summary := build_manifest(BuildOptions{
		manifest_path: os.join_path(@DIR, 'testdata', 'project.vcompute')
		out_dir:       out_dir
	})!
	assert summary.built == 2
	assert summary.cached == 0

	slang_meta_path := os.join_path(out_dir, 'vector_add', 'program.vmeta')
	assert os.exists(slang_meta_path)
	slang_meta := compute.read_metadata(slang_meta_path)!
	assert slang_meta.source.language == 'slang'
	assert slang_meta.source.compiler == 'slangc'
	assert slang_meta.source.compiler_version != ''
	assert slang_meta.entry_points.len == 1
	assert slang_meta.entry_points[0].name == 'main'
	assert slang_meta.entry_points[0].workgroup_size == [u32(64), 1, 1]
	assert slang_meta.entry_points[0].resources.len == 2
	assert slang_meta.targets.len == 1
	slang_target := slang_meta.targets[0]
	assert slang_target.format == 'spirv'
	assert slang_target.artifact_path == 'spirv/main.spv'
	slang_artifact := os.join_path(os.dir(slang_meta_path), slang_target.artifact_path)
	assert os.exists(slang_artifact)
	assert sha256.hexhash(os.read_file(slang_artifact)!) == slang_target.artifact_hash

	wgsl_meta_path := os.join_path(out_dir, 'blit', 'program.vmeta')
	assert os.exists(wgsl_meta_path)
	wgsl_meta := compute.read_metadata(wgsl_meta_path)!
	assert wgsl_meta.source.language == 'wgsl'
	assert wgsl_meta.source.compiler == 'naga'
	assert wgsl_meta.entry_points.len == 1
	assert wgsl_meta.entry_points[0].name == 'main'
	assert wgsl_meta.entry_points[0].resources.len == 2
	assert wgsl_meta.entry_points[0].workgroup_size == [u32(64), 1, 1]
	wgsl_target := wgsl_meta.target('wgsl') or { panic('missing wgsl target') }
	assert wgsl_target.artifact_path == 'wgsl/main.wgsl'
	wgsl_artifact := os.join_path(os.dir(wgsl_meta_path), wgsl_target.artifact_path)
	assert os.exists(wgsl_artifact)
	assert sha256.hexhash(os.read_file(wgsl_artifact)!) == wgsl_target.artifact_hash
	spirv_target := wgsl_meta.target('spirv') or { panic('missing spirv target') }
	assert spirv_target.artifact_path == 'spirv/program.spv'
	spirv_artifact := os.join_path(os.dir(wgsl_meta_path), spirv_target.artifact_path)
	assert os.exists(spirv_artifact)
	assert sha256.hexhash(os.read_file(spirv_artifact)!) == spirv_target.artifact_hash
}

fn test_build_reuses_cached_artifacts() ! {
	_ := os.find_abs_path_of_executable('slangc') or { return }
	_ := os.find_abs_path_of_executable('naga') or { return }
	out_dir := os.join_path(os.temp_dir(), 'vcompute_cache_${os.getpid()}')
	defer {
		os.rmdir_all(out_dir) or {}
	}
	opts := BuildOptions{
		manifest_path: os.join_path(@DIR, 'testdata', 'project.vcompute')
		out_dir:       out_dir
	}
	first := build_manifest(opts)!
	assert first.built == 2
	assert first.cached == 0
	assert os.is_dir(os.join_path(out_dir, '.cache'))
	second := build_manifest(opts)!
	assert second.built == 0, 'a second build recompiled instead of using the cache'
	assert second.cached == 2
}

fn test_build_ignores_damaged_cache() ! {
	_ := os.find_abs_path_of_executable('slangc') or { return }
	_ := os.find_abs_path_of_executable('naga') or { return }
	out_dir := os.join_path(os.temp_dir(), 'vcompute_bad_cache_${os.getpid()}')
	defer {
		os.rmdir_all(out_dir) or {}
	}
	opts := BuildOptions{
		manifest_path: os.join_path(@DIR, 'testdata', 'project.vcompute')
		out_dir:       out_dir
	}
	first := build_manifest(opts)!
	assert first.built == 2
	metas := os.walk_ext(os.join_path(out_dir, '.cache'), '.vmeta')
	assert metas.len == 2
	for path in metas {
		os.write_file(path, 'not metadata')!
	}
	second := build_manifest(opts)!
	assert second.built == 2, 'a damaged cache entry was trusted'
	assert second.cached == 0
}

$if vulkan ? {
	// f32_bytes encodes floats as little-endian bytes for a shader buffer.
	fn f32_bytes(values []f32) []u8 {
		mut bits := []u32{len: values.len}
		unsafe {
			vmemcpy(bits.data, values.data, values.len * 4)
		}
		mut bytes := []u8{cap: bits.len * 4}
		for value in bits {
			bytes << u8(value & 0xff)
			bytes << u8((value >> 8) & 0xff)
			bytes << u8((value >> 16) & 0xff)
			bytes << u8((value >> 24) & 0xff)
		}
		return bytes
	}

	// test_build_then_dispatch_on_vulkan builds the Slang fixture with the
	// vcompute build code, loads the generated metadata and dispatches it on a
	// real Vulkan device. It skips when slangc is not installed.
	fn test_build_then_dispatch_on_vulkan() ! {
		_ := os.find_abs_path_of_executable('slangc') or {
			println('vcompute: slangc not found; skipping Vulkan pipeline test')
			return
		}
		out_dir := os.join_path(os.temp_dir(), 'vcompute_vulkan_${os.getpid()}')
		os.mkdir_all(out_dir)!
		defer {
			os.rmdir_all(out_dir) or {}
		}
		manifest := compute.read_manifest(os.join_path(@DIR, 'testdata', 'project.vcompute'))!
		spec := manifest.program_named('vector_add') or {
			return error('.vcompute fixture has no vector_add program')
		}
		program_dir := os.join_path(out_dir, spec.name)
		os.mkdir_all(program_dir)!
		metadata := build_slang_program(spec, os.join_path(@DIR, 'testdata', spec.source),
			program_dir, BuildOptions{})!
		meta_path := os.join_path(program_dir, 'program.vmeta')
		os.write_file(meta_path, metadata.encode_pretty())!
		loaded := compute.read_metadata(meta_path)!
		assert loaded.entry_points[0].resources.len == 2
		mut device := vulkan.new_device()!
		defer {
			device.close() or {}
		}
		mut program := device.program(loaded)!
		mut pipeline := device.pipeline(program, 'main')!
		mut a := device.buffer(1024, .storage)!
		mut b := device.buffer(1024, .storage)!
		mut left := []f32{cap: 256}
		mut right := []f32{cap: 256}
		for i in 0 .. 256 {
			left << f32(i) * 0.5
			right << f32(i) * 0.25
		}
		a.upload(f32_bytes(left))!
		b.upload(f32_bytes(right))!
		mut commands := device.command_buffer()
		commands.begin_compute_pass()!
		commands.set_pipeline(pipeline)!
		commands.bind_buffer('a', a)!
		commands.bind_buffer('b', b)!
		commands.dispatch([u32(4), 1, 1])!
		commands.end_compute_pass()!
		mut event := device.submit(mut commands)!
		event.wait()!
		mut expected := []f32{cap: 256}
		for i in 0 .. 256 {
			expected << left[i] + right[i]
		}
		got := a.download()!
		assert got == f32_bytes(expected)
		a.release()!
		b.release()!
		pipeline.release()!
		program.release()!
	}

	// test_wgsl_dispatch_on_vulkan builds the WGSL fixture, translates it with
	// naga and dispatches it on Vulkan. It skips when naga is not installed.
	fn test_wgsl_dispatch_on_vulkan() ! {
		_ := os.find_abs_path_of_executable('naga') or {
			println('vcompute: naga not found; skipping WGSL Vulkan test')
			return
		}
		out_dir := os.join_path(os.temp_dir(), 'vcompute_wgsl_vulkan_${os.getpid()}')
		os.mkdir_all(out_dir)!
		defer {
			os.rmdir_all(out_dir) or {}
		}
		manifest := compute.read_manifest(os.join_path(@DIR, 'testdata', 'project.vcompute'))!
		spec := manifest.program_named('blit') or {
			return error('.vcompute fixture has no blit program')
		}
		program_dir := os.join_path(out_dir, spec.name)
		os.mkdir_all(program_dir)!
		metadata := build_wgsl_program(spec, os.join_path(@DIR, 'testdata', spec.source),
			program_dir, BuildOptions{})!
		meta_path := os.join_path(program_dir, 'program.vmeta')
		os.write_file(meta_path, metadata.encode_pretty())!
		loaded := compute.read_metadata(meta_path)!
		mut device := vulkan.new_device()!
		defer {
			device.close() or {}
		}
		mut program := device.program(loaded)!
		mut pipeline := device.pipeline(program, 'main')!
		mut src := device.buffer(256, .storage)!
		mut dst := device.buffer(256, .storage)!
		mut values := []f32{cap: 64}
		for i in 0 .. 64 {
			values << f32(i) + 0.5
		}
		src.upload(f32_bytes(values))!
		mut commands := device.command_buffer()
		commands.begin_compute_pass()!
		commands.set_pipeline(pipeline)!
		commands.bind_buffer('src', src)!
		commands.bind_buffer('dst', dst)!
		commands.dispatch([u32(1), 1, 1])!
		commands.end_compute_pass()!
		mut event := device.submit(mut commands)!
		event.wait()!
		assert dst.download()! == f32_bytes(values)
		src.release()!
		dst.release()!
		pipeline.release()!
		program.release()!
	}
}
