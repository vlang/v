module main

import compute
import os

fn test_slang_cache_tracks_deps_from_every_target() ! {
	dir := os.join_path(os.temp_dir(), 'vcompute_deps_${os.getpid()}')
	os.mkdir_all(dir)!
	defer {
		os.rmdir_all(dir) or {}
	}
	source := os.join_path(dir, 'main.slang')
	helper := os.join_path(dir, 'helper file.slang')
	os.write_file(source, '#include "helper file.slang"')!
	os.write_file(helper, 'one')!
	spec := compute.ProgramSpec{
		name:    'demo'
		source:  'main.slang'
		entries: ['main']
		targets: ['spirv', 'hlsl']
	}
	main_dep := source.replace(' ', r'\ ')
	helper_dep := helper.replace(' ', r'\ ')
	os.write_file(os.join_path(dir, '0.d'), 'main.spv: ${main_dep}\n')!
	assert artifact_cache_directory(dir, spec, source) == ''
	other := os.join_path(dir, '1.d')
	os.write_file(other, 'main.hlsl: ${main_dep} \\\n ${helper_dep}\n')!
	first := artifact_cache_directory(dir, spec, source)
	assert first != ''
	assert artifact_cache_directory(dir, spec, source) == first
	os.write_file(helper, 'two')!
	second := artifact_cache_directory(dir, spec, source)
	assert second != '' && second != first
	os.write_file(other, 'main.hlsl: ${helper_dep}\n')!
	assert artifact_cache_directory(dir, spec, source) == ''
	os.write_file(other, 'main.hlsl: ${main_dep} ${helper_dep}\n')!
	os.rm(helper)!
	assert artifact_cache_directory(dir, spec, source) == ''
}

fn test_slang_build_recompiles_when_include_changes() ! {
	_ := os.find_abs_path_of_executable('slangc') or { return }
	dir := os.join_path(os.temp_dir(), 'vcompute_include_${os.getpid()}')
	os.mkdir_all(dir)!
	defer {
		os.rmdir_all(dir) or {}
	}
	shader := os.read_file(os.join_path(@DIR, 'testdata', 'vector_add.slang'))!
	source := os.join_path(dir, 'vector_add.slang')
	helper := os.join_path(dir, 'helper.slang')
	os.write_file(source, '#include "helper.slang"\n')!
	os.write_file(helper, shader)!
	manifest := compute.read_manifest(os.join_path(@DIR, 'testdata', 'project.vcompute'))!
	spec := manifest.program_named('vector_add') or { return error('missing vector_add') }
	out := os.join_path(dir, 'out')
	assert build_program(spec, dir, out, BuildOptions{})!
	rebuilt := build_program(spec, dir, out, BuildOptions{})!
	assert !rebuilt
	os.write_file(helper, shader.replace(' + ', ' - '))!
	assert build_program(spec, dir, out, BuildOptions{})!
}
