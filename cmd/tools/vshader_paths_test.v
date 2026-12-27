import os
import v.cmdexec

const root = os.join_path(os.vtmp_dir(), 'shader_paths_${os.getpid()}')
const tool = os.join_path(root, $if windows { 'vshader.exe' } $else { 'vshader' })
const cache = os.join_path(root, 'cache')

fn testsuite_begin() {
	// Use a local stand-in for sokol-shdc that copies --input to --output.
	bin := os.join_path(cache, 'v', os.file_name(tool))
	os.mkdir_all(bin)!
	source := os.read_file(os.join_path(@VEXEROOT, 'cmd', 'tools', 'vshader.v'))!
	pin := source.all_after("const shdc_full_hash = '").all_before("'")
	assert pin.len == 40
	os.write_file(os.join_path(bin, 'sokol-shdc.version'), pin[..8])!
	stub := os.join_path(root, 'stub.v')
	os.write_file(stub, 'import os\nfn main() { os.cp(os.args[2], os.args[4])! }\n')!
	shdc := os.join_path(bin, $if linux && arm64 {
		'sokol-shdc-arm64.exe'
	} $else {
		'sokol-shdc.exe'
	})
	build_stub := os.exec([@VEXE, '-o', shdc, stub])
	assert build_stub.exit_code == 0 && os.is_executable(shdc), build_stub.output
	build := os.exec([@VEXE, '-o', tool, os.join_path(@VEXEROOT, 'cmd', 'tools', 'vshader.v')])
	assert build.exit_code == 0, build.output
}

fn testsuite_end() {
	os.rmdir_all(root) or {}
}

fn shader(paths ...string) os.Result {
	return cmdexec.run_in_merged_with_env(tool, ['shader', ...paths], root, {
		'XDG_CACHE_HOME': cache
	})
}

fn test_shader_rejects_missing_path_before_tool_setup() {
	res := shader('-v', 'missing.glsl')
	assert res.exit_code == 1 && res.output.contains('missing.glsl'), res.output
	assert !res.output.contains('reading version'), res.output
}

fn test_shader_single_file_skips_siblings() {
	dir := os.join_path(root, 'single')
	os.mkdir_all(dir)!
	input := os.join_path(dir, 'one.glsl')
	os.write_file(input, '@program one vs fs')!
	os.write_file(os.join_path(dir, 'two.glsl'), '@program two vs fs')!
	res := shader(input)
	assert res.exit_code == 0, res.output
	assert os.is_file(os.join_path(dir, 'one.h'))
	assert !os.exists(os.join_path(dir, 'two.h'))
}

fn test_shader_directory_preserves_nested_headers() {
	dir := os.join_path(root, 'tree')
	for name in ['a', 'b'] {
		os.mkdir_all(os.join_path(dir, name))!
		os.write_file(os.join_path(dir, name, 'quad.glsl'), '@program ${name} vs fs')!
	}
	res := shader(dir)
	assert res.exit_code == 0, res.output
	assert !os.exists(os.join_path(dir, 'quad.h'))
	for name in ['a', 'b'] {
		assert os.read_file(os.join_path(dir, name, 'quad.h'))! == '@program ${name} vs fs'
	}
}

fn test_shader_resolves_symlink_before_parent_directory() {
	$if windows {
		return
	}
	assets := os.join_path(root, 'assets')
	sub := os.join_path(assets, 'sub')
	os.mkdir_all(sub)!
	os.symlink(sub, os.join_path(root, 'link'))!
	os.write_file(os.join_path(root, 'quad.glsl'), '@program sibling vs fs')!
	os.write_file(os.join_path(assets, 'quad.glsl'), '@program target vs fs')!
	res := shader('link/../quad.glsl')
	assert res.exit_code == 0, res.output
	assert !os.exists(os.join_path(root, 'quad.h'))
	assert os.read_file(os.join_path(assets, 'quad.h'))! == '@program target vs fs'
}

fn test_shader_help_lists_the_defaults_and_extra_dialects() {
	res := shader('--help')
	assert res.exit_code == 0, res.output
	assert res.output.contains("Defaults: ['glsl410', 'glsl300es', 'hlsl5', 'metal_macos', 'metal_ios', 'metal_sim', 'wgsl']")
	assert res.output.contains('glsl430') && res.output.contains('hlsl4')
}

fn test_shader_ignores_legacy_x64_cache_on_linux_arm64() ! {
	$if linux && arm64 {
		bin := os.join_path(cache, 'v', os.file_name(tool))
		native := os.join_path(bin, 'sokol-shdc-arm64.exe')
		legacy := os.join_path(bin, 'sokol-shdc.exe')
		os.rename(native, legacy)!
		defer { os.rename(legacy, native) or {} }
		res := shader(root)
		assert res.exit_code != 0 && res.output.contains('no Linux arm64 download'), res.output
	}
}
