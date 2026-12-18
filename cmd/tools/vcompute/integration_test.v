module main

import compute
import crypto.sha256
import os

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

fn test_build_project_manifest() ! {
	_ := os.find_abs_path_of_executable('slangc') or { return }
	_ := os.find_abs_path_of_executable('naga') or { return }
	out_dir := os.join_path(os.temp_dir(), 'vcompute_build_test_${os.getpid()}')
	defer {
		os.rmdir_all(out_dir) or {}
	}
	count := build_manifest(BuildOptions{
		manifest_path: os.join_path(@DIR, 'testdata', 'project.vcompute')
		out_dir:       out_dir
	})!
	assert count == 2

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
	assert wgsl_meta.targets.len == 1
	wgsl_target := wgsl_meta.targets[0]
	assert wgsl_target.format == 'wgsl'
	assert wgsl_target.artifact_path == 'wgsl/main.wgsl'
	wgsl_artifact := os.join_path(os.dir(wgsl_meta_path), wgsl_target.artifact_path)
	assert os.exists(wgsl_artifact)
	assert sha256.hexhash(os.read_file(wgsl_artifact)!) == wgsl_target.artifact_hash
}
