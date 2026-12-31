module main

import compute
import crypto.sha256
import os

fn test_target_extension() {
	assert target_extension('spirv') == '.spv'
	assert target_extension('wgsl') == '.wgsl'
	assert target_extension('hlsl') == '.hlsl'
	assert target_extension('glsl') == '.glsl'
	assert target_extension('metal') == '.metal'
	assert target_extension('cuda') == '.cu'
	assert target_extension('ptx') == '.ptx'
	assert target_extension('dxil') == '.dxil'
	assert target_extension('dxbc') == '.dxbc'
	assert target_extension('other') == '.other'
}

fn test_output_root() {
	manifest := os.join_path(@DIR, 'testdata', 'project.vcompute')
	assert output_root(manifest, '') == os.join_path(@DIR, 'testdata', 'build', 'compute')
	explicit := os.join_path(@DIR, 'testdata', 'out')
	assert output_root(manifest, explicit) == explicit
}

fn test_parse_args_accepts_flags() ! {
	opts := parse_args(['build', 'project.vcompute', '--out', 'out', '--slangc', 'slangc.exe',
		'--wgsl-validator', 'naga.exe'])!
	assert opts.command == 'build'
	assert opts.manifest == 'project.vcompute'
	assert opts.out_dir == 'out'
	assert opts.slangc == 'slangc.exe'
	assert opts.wgsl_validator == 'naga.exe'
}

fn test_parse_args_rejects_missing_manifest() {
	_ := parse_args(['build']) or {
		assert err.msg().contains('missing manifest')
		return
	}
	assert false
}

fn test_parse_args_rejects_unknown_flag() {
	_ := parse_args(['build', 'project.vcompute', '--bogus']) or {
		assert err.msg().contains('unknown flag')
		return
	}
	assert false
}

fn test_parse_args_rejects_flag_without_value() {
	_ := parse_args(['build', 'project.vcompute', '--out']) or {
		assert err.msg().contains('requires a value')
		return
	}
	assert false
}

fn test_target_info_path_is_relative_and_hashed() ! {
	dir := os.join_path(os.temp_dir(), 'vcompute_target_info_${os.getpid()}')
	os.mkdir_all(dir)!
	defer {
		os.rmdir_all(dir) or {}
	}
	artifact := os.join_path(dir, 'main.spv')
	os.write_file(artifact, 'artifact bytes')!
	info := target_info('spirv', 'main.spv', artifact)!
	assert info.format == 'spirv'
	assert info.artifact_path == 'spirv/main.spv'
	assert !os.is_abs_path(info.artifact_path)
	assert info.artifact_hash == sha256.hexhash('artifact bytes')
	assert info.artifact_hash.len == 64
	assert info.artifact_hash == info.artifact_hash.to_lower_ascii()
}

fn test_source_info_hashes_source() ! {
	dir := os.join_path(os.temp_dir(), 'vcompute_source_info_${os.getpid()}')
	os.mkdir_all(dir)!
	defer {
		os.rmdir_all(dir) or {}
	}
	source := os.join_path(dir, 'shader.slang')
	os.write_file(source, 'shader text')!
	info := source_info('slang', 'slangc', '1.2.3', source)!
	assert info.language == 'slang'
	assert info.compiler == 'slangc'
	assert info.compiler_version == '1.2.3'
	assert info.source_hash == sha256.hexhash('shader text')
}

fn test_cache_directory_changes_with_source() ! {
	dir := os.join_path(os.temp_dir(), 'vcompute_cache_key_${os.getpid()}')
	os.mkdir_all(dir)!
	defer {
		os.rmdir_all(dir) or {}
	}
	source := os.join_path(dir, 'add.slang')
	os.write_file(source, 'one')!
	spec := compute.ProgramSpec{
		name:    'add'
		source:  'add.slang'
		entries: ['main']
		targets: ['spirv']
	}
	opts := BuildOptions{
		cache_dir: os.join_path(dir, 'cache')
	}
	first := cache_directory(spec, source, dir, opts)
	assert first.starts_with(os.join_path(dir, 'cache'))
	os.write_file(source, 'two')!
	second := cache_directory(spec, source, dir, opts)
	assert first != second, 'the cache key ignored the source contents'
	disabled := cache_directory(spec, source, dir, BuildOptions{
		use_cache: false
	})
	assert disabled == ''
}

fn test_slang_program_rejects_multiple_entry_points() {
	spec := compute.ProgramSpec{
		name:    'add'
		source:  'add.slang'
		entries: ['main', 'helper']
		targets: ['spirv']
	}
	if _ := build_slang_program(spec, 'add.slang', '.', BuildOptions{}) {
		assert false, 'a multi-entry Slang program was accepted'
	} else {
		assert err.msg().contains('supports one entry point')
	}
}
