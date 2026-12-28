module driver

import os
import v.pref
import v.target as target_spec

const target_platform_vexe = @VEXE

// target_platform_root returns a clean per-test directory under the temporary
// directory. The caller removes it with a defer.
fn target_platform_root(name string) string {
	root := os.join_path(os.vtmp_dir(), 'v_target_platform_${name}_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root) or { panic(err) }
	return root
}

// target_platform_module writes a minimal platform module into `root/<name>`,
// with a marker that survives dead-code elimination, and returns its directory.
fn target_platform_module(root string, name string, marker string) !string {
	dir := os.join_path(root, name)
	os.mkdir_all(dir)!
	os.write_file(os.join_path(dir, 'hooks.v'), 'module builtin

@[markused]
pub fn ${marker}() {}
')!
	return dir
}

// target_platform_program writes an ordinary V program and returns its path.
fn target_platform_program(root string) !string {
	path := os.join_path(root, 'main.v')
	os.write_file(path, "fn main() {
	println('target platform')
}
")!
	return path
}

// target_platform_manifest writes a manifest with an OS and architecture this
// compiler does not know, carrying the fields of `spec`, and returns its path.
fn target_platform_manifest(root string, name string, spec target_spec.TargetSpec) !string {
	path := os.join_path(root, '${name}.target.json')
	mut manifest := spec
	manifest.schema = 1
	manifest.name = name
	manifest.os = 'noos'
	manifest.arch = 'arm32'
	os.write_file(path, manifest.to_json())!
	return path
}

fn test_manifest_target_canonicalizes_architecture_aliases() {
	resolved := v_manifest_target(target_spec.TargetSpec{
		schema: 1
		name:   'board'
		os:     'noos'
		arch:   'aarch64'
	}, pref.host_target())
	assert resolved.os == 'noos'
	assert resolved.arch == 'arm64'
}

fn test_manifest_with_platform_dir_compiles_an_unknown_target_to_c() ! {
	root := target_platform_root('unknown')
	defer { os.rmdir_all(root) or {} }
	target_platform_module(root, 'platform', 'target_platform_marker')!
	program := target_platform_program(root)!
	manifest := target_platform_manifest(root, 'board', target_spec.TargetSpec{
		libc:         'none'
		platform_dir: 'platform'
	})!
	out := os.join_path(root, 'main.c')
	res := os.exec([target_platform_vexe, '-cc', 'gcc', '-target', manifest, '-o', out, program])
	assert res.exit_code == 0, res.output
	c_source := os.read_file(out)!
	assert c_source.contains('target_platform_marker'), 'the platform module was not compiled'
}

fn test_manifest_without_platform_dir_is_still_refused() ! {
	root := target_platform_root('no_platform')
	defer { os.rmdir_all(root) or {} }
	program := target_platform_program(root)!
	manifest := target_platform_manifest(root, 'board', target_spec.TargetSpec{
		libc: 'none'
	})!
	res := os.exec([target_platform_vexe, '-cc', 'gcc', '-target', manifest, '-o',
		os.join_path(root, 'main.c'), program])
	assert res.exit_code != 0, 'an unknown target without a platform module must be refused'
	assert res.output.contains('is not known to this compiler'), res.output
	assert res.output.contains('platform contract'), res.output
}

fn test_libc_none_enables_the_freestanding_profile() ! {
	root := target_platform_root('profile')
	defer { os.rmdir_all(root) or {} }
	platform := target_platform_module(root, 'platform', 'target_platform_marker')!
	manifest := target_platform_manifest(root, 'board', target_spec.TargetSpec{
		libc:         'none'
		platform_dir: 'platform'
	})!
	res := os.exec([target_platform_vexe, '-target', manifest, '-dump-target'])
	assert res.exit_code == 0, res.output
	assert res.output.contains('"libc": "none"'), res.output
	assert res.output.contains('"profile": "freestanding"'), res.output
	assert res.output.contains(platform.replace('\\', '\\\\')), res.output
}

fn test_cli_platform_overrides_manifest_platform_dir() ! {
	root := target_platform_root('override')
	defer { os.rmdir_all(root) or {} }
	target_platform_module(root, 'manifest_platform', 'target_platform_manifest_marker')!
	cli_platform := target_platform_module(root, 'cli_platform', 'target_platform_cli_marker')!
	program := target_platform_program(root)!
	manifest := target_platform_manifest(root, 'board', target_spec.TargetSpec{
		libc:         'none'
		platform_dir: 'manifest_platform'
	})!
	out := os.join_path(root, 'main.c')
	res := os.exec([target_platform_vexe, '-cc', 'gcc', '-target', manifest, '-platform', cli_platform,
		'-o', out, program])
	assert res.exit_code == 0, res.output
	c_source := os.read_file(out)!
	assert c_source.contains('target_platform_cli_marker'), 'the CLI platform module was not compiled'
	assert !c_source.contains('target_platform_manifest_marker'), 'the manifest platform module must be overridden'
	// -dump-target reports the same resolution, with and without a manifest.
	dump_res := os.exec([target_platform_vexe, '-target', manifest, '-platform', cli_platform,
		'-dump-target'])
	assert dump_res.exit_code == 0, dump_res.output
	assert dump_res.output.contains(cli_platform.replace('\\', '\\\\')), dump_res.output
	assert !dump_res.output.contains('manifest_platform'), dump_res.output
	plain_dump_res := os.exec([target_platform_vexe, '-platform', cli_platform, '-dump-target'])
	assert plain_dump_res.exit_code == 0, plain_dump_res.output
	assert plain_dump_res.output.contains(cli_platform.replace('\\', '\\\\')), plain_dump_res.output
}

fn test_manifest_defines_preludes_and_threads_reach_the_build() ! {
	root := target_platform_root('defines')
	defer { os.rmdir_all(root) or {} }
	target_platform_module(root, 'platform', 'target_platform_marker')!
	os.write_file(os.join_path(root, 'prelude.v'), 'fn target_platform_prelude_value() int {
	return 7
}
')!
	program := os.join_path(root, 'main.v')
	os.write_file(program, "fn main() {
	println(target_platform_prelude_value())
	\$if target_platform_define ? {
		println('target platform define')
	}
}
")!
	manifest := target_platform_manifest(root, 'board', target_spec.TargetSpec{
		libc:         'none'
		platform_dir: 'platform'
		threads:      false
		defines:      ['target_platform_define']
		preludes:     ['prelude.v']
	})!
	defines_out := os.join_path(root, 'defines.txt')
	out := os.join_path(root, 'main.c')
	res := os.exec([target_platform_vexe, '-cc', 'gcc', '-target', manifest, '-dump-defines',
		defines_out, '-o', out, program])
	assert res.exit_code == 0, res.output
	defines := os.read_file(defines_out)!
	assert defines.contains('user,target_platform_define,true'), defines
	assert defines.contains('user,no_threads,true'), defines
	c_source := os.read_file(out)!
	assert c_source.contains('target_platform_prelude_value'), 'the manifest prelude was not parsed'
	assert c_source.contains('target platform define'), 'the manifest define did not reach the code'
}

fn test_target_link_flags_only_apply_to_a_link() ! {
	root := target_platform_root('link')
	defer { os.rmdir_all(root) or {} }
	target_platform_module(root, 'platform', 'target_platform_marker')!
	program := target_platform_program(root)!
	os.write_file(os.join_path(root, 'link.ld'), 'ENTRY(_start)
SECTIONS { . = 0x10000; .text : { *(.text*) } }
')!
	manifest := target_platform_manifest(root, 'board', target_spec.TargetSpec{
		libc:          'none'
		platform_dir:  'platform'
		linker_script: 'link.ld'
		entry:         '_start'
	})!
	link_script := os.join_path(root, 'link.ld')
	// The link of a foreign target cannot succeed with the host toolchain, but
	// -showcc prints the command before it runs.
	link_res := os.exec([target_platform_vexe, '-cc', 'gcc', '-target', manifest, '-showcc', '-o',
		os.join_path(root, 'board.exe'), program])
	assert link_res.output.contains('-Wl,-T,${link_script}'), link_res.output
	assert link_res.output.contains('-Wl,-e,_start'), link_res.output
	// C output never reaches a linker: neither flag may appear.
	c_out := os.join_path(root, 'main.c')
	c_res := os.exec([target_platform_vexe, '-cc', 'gcc', '-target', manifest, '-showcc', '-o',
		c_out, program])
	assert c_res.exit_code == 0, c_res.output
	assert !c_res.output.contains('-Wl,-T'), c_res.output
	assert !c_res.output.contains('-Wl,-e'), c_res.output
}

fn test_manifest_infers_known_architecture_defaults_on_a_different_host() ! {
	host := pref.target_from('linux', 'amd64')!
	board := target_spec.TargetSpec{
		schema: 1
		name:   'board'
		os:     'noos'
		arch:   'arm32'
	}
	assert v_manifest_target(board, host).pointer_bits == 32
	assert v_resolved_manifest(board, host).data_model.pointer == 4
	power := target_spec.TargetSpec{
		...board
		arch: 'ppc'
	}
	assert v_manifest_target(power, host).endian == 'big'
	custom := target_spec.TargetSpec{
		...power
		endian: 'little'
	}
	assert v_manifest_target(custom, host).endian == 'little'
	windows := target_spec.TargetSpec{
		...board
		os:   'windows'
		arch: 'amd64'
	}
	assert v_resolved_manifest(windows, host).object_format == 'coff'
}

fn test_external_link_rejects_manifest_linker_options() ! {
	root := target_platform_root('external_link')
	defer { os.rmdir_all(root) or {} }
	target_platform_module(root, 'platform', 'target_platform_marker')!
	program := target_platform_program(root)!
	manifest := target_platform_manifest(root, 'board', target_spec.TargetSpec{
		libc:         'none'
		platform_dir: 'platform'
		entry:        '_start'
	})!
	res := os.exec([target_platform_vexe, '-cc', 'gcc', '-target', manifest, '-b', 'ext:missing',
		'-o', os.join_path(root, 'firmware.elf'), program])
	assert res.exit_code != 0, res.output
	assert res.output.contains('external backends do not support a target manifest'), res.output
}

fn test_manifest_rejects_known_target_abi_conflicts_before_dump_or_build() ! {
	root := target_platform_root('abi')
	defer { os.rmdir_all(root) or {} }
	path := os.join_path(root, 'linux.target.json')
	program := target_platform_program(root)!
	for field in ['"data_model":{"pointer":4,"long":4,"int":4}', '"endian":"big"'] {
		os.write_file(path, '{"schema":1,"name":"linux","os":"linux","arch":"amd64",${field}}')!
		for mode in ['-dump-target', '-check'] {
			res := os.exec([target_platform_vexe, '-target', path, mode, program])
			assert res.exit_code != 0, res.output
			assert res.output.contains('conflicts with linux/amd64'), res.output
		}
	}
}
