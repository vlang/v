import os

const platform_contract_vexe = @VEXE

// platform_contract_root returns a clean per-test directory under the
// temporary directory. The caller removes it with a defer.
fn platform_contract_root(name string) string {
	root := os.join_path(os.vtmp_dir(), 'v_platform_contract_${name}_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root) or { panic(err) }
	return root
}

// platform_contract_module writes a minimal platform module: a builtin hook
// with a marker that survives dead-code elimination.
fn platform_contract_module(root string) !string {
	dir := os.join_path(root, 'platform')
	os.mkdir_all(dir)!
	os.write_file(os.join_path(dir, 'hooks.v'), 'module builtin

@[markused]
pub fn platform_contract_marker() {}
')!
	return dir
}

// platform_contract_program writes an ordinary V program.
fn platform_contract_program(root string, name string) !string {
	path := os.join_path(root, name)
	os.write_file(path, "fn main() {
	println('platform contract')
}
")!
	return path
}

fn test_platform_dir_with_freestanding_compiles_to_c() ! {
	root := platform_contract_root('freestanding')
	defer { os.rmdir_all(root) or {} }
	platform := platform_contract_module(root)!
	program := platform_contract_program(root, 'main.v')!
	out := os.join_path(root, 'main.c')
	res := os.exec([platform_contract_vexe, '-cc', 'gcc', '-os', 'linux', '-arch', 'arm32',
		'-freestanding', '-platform', platform, '-o', out, program])
	assert res.exit_code == 0, res.output
	c_source := os.read_file(out)!
	assert c_source.contains('platform_contract_marker'), 'the platform module was not compiled'
}

fn test_platform_dir_with_syscalls_compiles_to_c() ! {
	root := platform_contract_root('syscalls')
	defer { os.rmdir_all(root) or {} }
	platform := platform_contract_module(root)!
	program := platform_contract_program(root, 'main.v')!
	out := os.join_path(root, 'main.c')
	res := os.exec([platform_contract_vexe, '-cc', 'gcc', '-os', 'linux', '-arch', 'arm32',
		'-syscalls', '-platform', platform, '-o', out, program])
	assert res.exit_code == 0, res.output
	c_source := os.read_file(out)!
	assert c_source.contains('platform_contract_marker'), 'the platform module was not compiled'
}

// A platform directory may also contain the program it supports: an explicit
// input is not compiled a second time as platform source.
fn test_platform_dir_does_not_recompile_its_input() ! {
	root := platform_contract_root('input')
	defer { os.rmdir_all(root) or {} }
	platform := platform_contract_module(root)!
	program := os.join_path(platform, 'main.v')
	os.write_file(program, "fn main() {
	println('platform contract')
}
")!
	out := os.join_path(root, 'main.c')
	res := os.exec([platform_contract_vexe, '-cc', 'gcc', '-os', 'linux', '-arch', 'arm32',
		'-freestanding', '-platform', platform, '-o', out, program])
	assert res.exit_code == 0, res.output
}

fn test_platform_without_a_profile_is_an_error() ! {
	root := platform_contract_root('no_profile')
	defer { os.rmdir_all(root) or {} }
	platform := platform_contract_module(root)!
	program := platform_contract_program(root, 'main.v')!
	res := os.exec([platform_contract_vexe, '-cc', 'gcc', '-platform', platform, '-o',
		os.join_path(root, 'main.c'), program])
	assert res.exit_code != 0, '`-platform` alone must not build'
	assert res.output.contains('`-platform`'), res.output
	assert res.output.contains('`-bare-builtin-dir`'), res.output
	assert res.output.contains('-freestanding'), res.output
	assert res.output.contains('-syscalls'), res.output
}

fn test_platform_and_bare_builtin_dir_conflict() ! {
	root := platform_contract_root('conflict')
	defer { os.rmdir_all(root) or {} }
	platform := platform_contract_module(root)!
	program := platform_contract_program(root, 'main.v')!
	res := os.exec([platform_contract_vexe, '-cc', 'gcc', '-freestanding', '-platform', platform,
		'-bare-builtin-dir', platform, '-o', os.join_path(root, 'main.c'), program])
	assert res.exit_code != 0, '`-platform` and `-bare-builtin-dir` must not combine'
	assert res.output.contains('`-platform` (or a manifest `platform_dir`) and `-bare-builtin-dir`'), res.output
}

fn test_bare_builtin_dir_still_selects_a_custom_runtime() ! {
	root := platform_contract_root('bare')
	defer { os.rmdir_all(root) or {} }
	bare := platform_contract_module(root)!
	program := platform_contract_program(root, 'main.v')!
	out := os.join_path(root, 'main.c')
	res := os.exec([platform_contract_vexe, '-cc', 'gcc', '-os', 'linux', '-arch', 'arm32',
		'-freestanding', '-bare-builtin-dir', bare, '-o', out, program])
	assert res.exit_code == 0, res.output
	c_source := os.read_file(out)!
	assert c_source.contains('platform_contract_marker'), 'the bare directory was not compiled'
}

fn test_platform_requires_a_directory_argument() {
	res := os.exec([platform_contract_vexe, '-freestanding', '-platform', '-o', 'unused.c'])
	assert res.exit_code != 0, res.output
	assert res.output.contains('option `-platform` requires a value'), res.output
}

fn test_platform_rejects_missing_directory() ! {
	root := platform_contract_root('missing')
	defer { os.rmdir_all(root) or {} }
	program := platform_contract_program(root, 'main.v')!
	missing := os.join_path(root, 'missing')
	res := os.exec([platform_contract_vexe, '-freestanding', '-platform', missing, '-o',
		os.join_path(root, 'main.c'), program])
	assert res.exit_code != 0, res.output
	assert res.output.contains('option `-platform` requires a directory'), res.output
	assert res.output.contains(missing), res.output
}
