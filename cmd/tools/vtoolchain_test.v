import compress.gzip
import compress.szip
import crypto.sha256
import encoding.hex
import os

const vexe = @VEXE
const vroot = os.dir(vexe)
const vtoolchain_test_tools_dir = os.join_path(os.abs_path(os.vtmp_dir()), 'vtoolchain_test_tools_${os.getpid()}')

fn testsuite_begin() {
	os.rmdir_all(vtoolchain_test_tools_dir) or {}
}

fn testsuite_end() {
	os.rmdir_all(vtoolchain_test_tools_dir) or {}
}

fn vtoolchain_test_tool() !string {
	tool := os.join_path(vtoolchain_test_tools_dir, 'vtoolchain')
	if !os.is_executable(tool) {
		os.mkdir_all(vtoolchain_test_tools_dir)!
		build := os.exec([vexe, '-o', tool, os.join_path(vroot, 'cmd', 'tools', 'vtoolchain.v')])
		if build.exit_code != 0 {
			os.rm(tool) or {}
			return error('could not build vtoolchain: ${build.output}')
		}
	}
	return tool
}

struct SavedEnv {
	name    string
	value   string
	was_set bool
}

// run_with_env runs `cmd` with the `NAME=value` entries of `env` set, restoring
// the previous environment afterwards. Windows has no `env` executable.
fn run_with_env(env []string, cmd []string) os.Result {
	mut saved := []SavedEnv{}
	for pair in env {
		name := pair.all_before('=')
		value := pair.all_after('=')
		old := os.getenv_opt(name)
		saved << SavedEnv{
			name:    name
			value:   old or { '' }
			was_set: old != none
		}
		os.setenv(name, value, true)
	}
	defer {
		for i := saved.len - 1; i >= 0; i-- {
			if saved[i].was_set {
				os.setenv(saved[i].name, saved[i].value, true)
			} else {
				os.unsetenv(saved[i].name)
			}
		}
	}
	return os.exec(cmd)
}

// exec_env runs `cmd` with its leading `NAME=value` entries set as environment
// variables for the child process. It replaces the `env` executable, which
// Windows does not provide.
fn exec_env(cmd []string) os.Result {
	mut env := []string{}
	mut i := 0
	for i < cmd.len && cmd[i].contains('=') {
		env << cmd[i]
		i++
	}
	return run_with_env(env, cmd[i..])
}

fn run_toolchain(root string, upstream string, extra ...string) !os.Result {
	tool := vtoolchain_test_tool()!
	mut env := ['V_TOOLCHAINS_DIR=${root}', 'V_TOOLCHAIN_UPSTREAM=${upstream}',
		'V_TOOLCHAIN_SETTINGS=${os.join_path(root, 'settings.toml')}', 'V_TOOLCHAIN_PROJECT=${root}']
	// Keep HOME stable; toolchains_root prefers the override above.
	env << 'HOME=${os.home_dir()}'
	mut cmd := [tool, 'toolchain']
	for e in extra {
		cmd << e
	}
	return run_with_env(env, cmd)
}

fn test_toolchain_help_lists_commands() ! {
	tool := vtoolchain_test_tool()!
	for help in [['-h'], ['--help'], ['help']] {
		mut cmd := [tool, 'toolchain']
		for h in help {
			cmd << h
		}
		result := os.exec(cmd)
		assert result.exit_code == 0, result.output
		assert result.output.contains('Usage: v toolchain'), result.output
		assert result.output.contains('install <version>'), result.output
		assert result.output.contains('list'), result.output
	}
}

fn test_toolchain_rejects_unknown_options_before_running() ! {
	tool := vtoolchain_test_tool()!
	root := os.join_path(os.vtmp_dir(), 'vtoolchain_unknown_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root)!
	defer {
		os.rmdir_all(root) or {}
	}
	result := exec_env(['V_TOOLCHAINS_DIR=${root}', tool, 'toolchain', 'list', '--hlep'])
	assert result.exit_code == 1, result.output
	assert result.output.contains('unknown option'), result.output
}

fn test_toolchain_list_empty_reports_hint() ! {
	tool := vtoolchain_test_tool()!
	root := os.join_path(os.vtmp_dir(), 'vtoolchain_empty_${os.getpid()}')
	os.rmdir_all(root) or {}
	defer {
		os.rmdir_all(root) or {}
	}
	result := exec_env(['V_TOOLCHAINS_DIR=${root}', tool, 'toolchain', 'list'])
	assert result.exit_code == 0, result.output
	assert result.output.contains('No toolchains installed'), result.output
}

fn test_toolchain_install_rejects_invalid_version() ! {
	tool := vtoolchain_test_tool()!
	root := os.join_path(os.vtmp_dir(), 'vtoolchain_invalid_${os.getpid()}')
	os.rmdir_all(root) or {}
	defer {
		os.rmdir_all(root) or {}
	}
	result := exec_env(['V_TOOLCHAINS_DIR=${root}', tool, 'toolchain', 'install', 'not-a-version'])
	assert result.exit_code == 1, result.output
	assert result.output.contains('invalid version'), result.output
	assert !os.exists(os.join_path(root, 'vnot-a-version'))
}

fn make_local_v_repo() !(string, string) {
	if os.find_abs_path_of_executable('git') == none {
		return error('git not found')
	}
	base := os.join_path(os.vtmp_dir(), 'vtoolchain_upstream_${os.getpid()}')
	os.rmdir_all(base) or {}
	os.mkdir_all(os.join_path(base, 'vlib'))!
	os.mkdir_all(os.join_path(base, 'cmd'))!
	os.write_file(os.join_path(base, 'vlib', 'README'), 'fake vlib')!
	os.write_file(os.join_path(base, 'cmd', 'README'), 'fake cmd')!
	os.write_file(os.join_path(base, 'README.md'), 'fake v')!
	for git_args in [['init'], ['add', '.'], ['-c', 'user.name=V test', '-c',
		'user.email=test@example.invalid', 'commit', '-qm', 'fixture'], ['tag', 'v0.0.99']] {
		mut cmd := ['git', '-C', base]
		cmd << git_args
		res := os.exec(cmd)
		if res.exit_code != 0 {
			os.rmdir_all(base) or {}
			return error('could not prepare local repo: ${res.output}')
		}
	}
	return base, 'v0.0.99'
}

fn test_toolchain_install_from_local_git_tag() ! {
	upstream, tag := make_local_v_repo() or {
		// No git in this environment; nothing to install from.
		return
	}
	defer {
		os.rmdir_all(upstream) or {}
	}
	root := os.join_path(os.vtmp_dir(), 'vtoolchain_home_${os.getpid()}')
	os.rmdir_all(root) or {}
	defer {
		os.rmdir_all(root) or {}
	}
	// 0.0.99 normalizes to v0.0.99 and clones branch v0.0.99.
	result := run_toolchain(root, upstream, 'install', '0.0.99')!
	assert result.exit_code == 0, result.output
	assert result.output.contains('Installed `v0.0.99`'), result.output
	dest := os.join_path(root, 'v0.0.99')
	assert os.is_dir(os.join_path(dest, '.git'))
	assert os.is_dir(os.join_path(dest, 'vlib'))
	// Second install is idempotent.
	again := run_toolchain(root, upstream, 'install', tag)!
	assert again.exit_code == 0, again.output
	assert again.output.contains('already installed'), again.output
	listed := run_toolchain(root, upstream, 'list')!
	assert listed.exit_code == 0, listed.output
	assert listed.output.contains('v0.0.99'), listed.output
}

fn test_toolchain_default_and_use_write_config() ! {
	tool := vtoolchain_test_tool()!
	root := os.join_path(os.vtmp_dir(), 'vtoolchain_config_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root)!
	defer {
		os.rmdir_all(root) or {}
	}
	settings := os.join_path(root, 'settings.toml')
	pin := os.join_path(root, 'v-toolchain.toml')
	set_default := exec_env(['V_TOOLCHAIN_SETTINGS=${settings}', tool, 'toolchain', 'default',
		'0.4.11'])
	assert set_default.exit_code == 0, set_default.output
	assert (os.read_file(settings)!).contains('default_toolchain = "v0.4.11"'), settings
	set_use := exec_env(['V_TOOLCHAIN_PROJECT=${root}', tool, 'toolchain', 'use', 'master'])
	assert set_use.exit_code == 0, set_use.output
	assert (os.read_file(pin)!).contains('toolchain = "master"'), pin
	show_default := exec_env(['V_TOOLCHAIN_SETTINGS=${settings}', tool, 'toolchain', 'default'])
	assert show_default.exit_code == 0, show_default.output
	assert show_default.output.contains('v0.4.11'), show_default.output
	show_use := exec_env(['V_TOOLCHAIN_PROJECT=${root}', tool, 'toolchain', 'use'])
	assert show_use.exit_code == 0, show_use.output
	assert show_use.output.contains('master'), show_use.output
}

fn test_toolchain_run_uses_requested_version() ! {
	tool := vtoolchain_test_tool()!
	root := os.join_path(os.vtmp_dir(), 'vtoolchain_run_${os.getpid()}')
	os.rmdir_all(root) or {}
	defer {
		os.rmdir_all(root) or {}
	}
	dir := os.join_path(root, 'v1.2.3')
	os.mkdir_all(dir)!
	exe_name := if os.user_os() == 'windows' { 'v.exe' } else { 'v' }
	os.cp(vexe, os.join_path(dir, exe_name))!
	// The copied compiler is this test's own V, so derive its version banner
	// instead of pinning a release number that changes with the tree.
	version_output := os.exec([vexe, 'version']).output.trim_space()
	assert version_output.starts_with('V '), version_output
	result := exec_env(['V_TOOLCHAINS_DIR=${root}', tool, 'toolchain', 'run', '1.2.3', '--', 'version'])
	assert result.exit_code == 0, result.output
	assert result.output.contains(version_output), result.output
	// The documented `run <version> [--] [args...]` form also works without
	// the separator: everything after the version belongs to the compiler.
	without_separator := exec_env(['V_TOOLCHAINS_DIR=${root}', tool, 'toolchain', 'run', '1.2.3',
		'version'])
	assert without_separator.exit_code == 0, without_separator.output
	assert without_separator.output.contains(version_output), without_separator.output
	// A compiler flag after the version must reach the compiler, not the
	// manager: the manager rejects `-version` as an unknown option.
	child_flag := exec_env(['V_TOOLCHAINS_DIR=${root}', tool, 'toolchain', 'run', '1.2.3', '-version'])
	assert child_flag.exit_code == 0, child_flag.output
	assert child_flag.output.contains(version_output), child_flag.output
	missing := exec_env(['V_TOOLCHAINS_DIR=${root}', tool, 'toolchain', 'run', '9.9.9', '--', 'version'])
	assert missing.exit_code == 1, missing.output
	assert missing.output.contains('not installed'), missing.output
}

fn test_toolchain_install_from_manifest_directory() ! {
	tool := vtoolchain_test_tool()!
	root := os.join_path(os.vtmp_dir(), 'vtoolchain_manifest_${os.getpid()}')
	os.rmdir_all(root) or {}
	defer {
		os.rmdir_all(root) or {}
	}
	bundle := os.join_path(root, 'bundle')
	os.mkdir_all(os.join_path(bundle, 'vlib'))!
	os.mkdir_all(os.join_path(bundle, 'cmd'))!
	manifest := os.join_path(root, 'versions.json')
	os.write_file(manifest, '{"v1.2.3":{"url":"${bundle.replace('\\', '/')}","sha256":""}}')!
	result := exec_env(['V_TOOLCHAINS_DIR=${root}', 'V_TOOLCHAIN_MANIFEST=${manifest}', tool,
		'toolchain', 'install', '1.2.3'])
	assert result.exit_code == 0, result.output
	assert result.output.contains('prebuilt'), result.output
	assert os.is_dir(os.join_path(root, 'v1.2.3', 'vlib')), result.output
}

fn test_toolchain_remove_and_gc() ! {
	root := os.join_path(os.vtmp_dir(), 'vtoolchain_remove_${os.getpid()}')
	os.rmdir_all(root) or {}
	defer {
		os.rmdir_all(root) or {}
	}
	checkout := os.join_path(root, 'v1.2.3')
	os.mkdir_all(os.join_path(checkout, '.git'))!
	for leftover in ['v1.2.3_old', 'v9.9.9_removing', 'v0.0.1.stage', 'partial'] {
		os.mkdir_all(os.join_path(root, leftover))!
	}
	prebuilt := os.join_path(root, 'v7.7.7')
	os.mkdir_all(os.join_path(prebuilt, 'vlib'))!
	os.mkdir_all(os.join_path(prebuilt, 'cmd'))!
	removed := run_toolchain(root, 'unused', 'remove', '1.2.3')!
	assert removed.exit_code == 0, removed.output
	assert removed.output.contains('Removed `v1.2.3`'), removed.output
	assert !os.exists(checkout)
	cleaned := run_toolchain(root, 'unused', 'gc')!
	assert cleaned.exit_code == 0, cleaned.output
	assert !os.exists(os.join_path(root, 'v1.2.3_old'))
	assert !os.exists(os.join_path(root, 'v9.9.9_removing'))
	assert !os.exists(os.join_path(root, 'v0.0.1.stage'))
	assert !os.exists(os.join_path(root, 'partial'))
	// A prebuilt toolchain has no .git but must survive gc.
	assert os.is_dir(prebuilt)
}

fn test_toolchain_update_requires_built_checkout() ! {
	root := os.join_path(os.vtmp_dir(), 'vtoolchain_update_${os.getpid()}')
	os.rmdir_all(root) or {}
	defer {
		os.rmdir_all(root) or {}
	}
	checkout := os.join_path(root, 'v1.2.3')
	os.mkdir_all(os.join_path(checkout, '.git'))!
	result := run_toolchain(root, 'unused', 'update', '1.2.3')!
	assert result.exit_code == 1, result.output
	assert result.output.contains('not an installed and built toolchain'), result.output
	assert os.is_dir(checkout)
	// v up options are forwarded rather than rejected as tool options.
	with_option := run_toolchain(root, 'unused', 'update', '1.2.3', '-v')!
	assert with_option.exit_code == 1, with_option.output
	assert with_option.output.contains('not an installed and built toolchain'), with_option.output
	assert !with_option.output.contains('unknown option'), with_option.output
}

fn test_toolchain_update_failure_keeps_original_checkout() ! {
	root := os.join_path(os.vtmp_dir(), 'vtoolchain_rollback_${os.getpid()}')
	os.rmdir_all(root) or {}
	defer {
		os.rmdir_all(root) or {}
	}
	checkout := os.join_path(root, 'v1.2.3')
	os.mkdir_all(os.join_path(checkout, '.git'))!
	os.write_file(os.join_path(checkout, 'marker'), 'original')!
	// When git is available, commit the checkout so the rollback can be
	// verified by revision as well as by file content.
	mut original_head := ''
	if os.find_abs_path_of_executable('git') != none {
		for git_args in [['init'], ['add', '.'], ['-c', 'user.name=V test', '-c',
			'user.email=test@example.invalid', 'commit', '-qm', 'fixture']] {
			mut cmd := ['git', '-C', checkout]
			cmd << git_args
			res := os.exec(cmd)
			assert res.exit_code == 0, res.output
		}
		head := os.exec(['git', '-C', checkout, 'rev-parse', 'HEAD'])
		assert head.exit_code == 0, head.output
		original_head = head.output.trim_space()
		assert original_head != ''
	}
	fake_source := "import os\n\nfn main() {\n\troot := os.getenv('VEXEROOT')\n\tos.write_file(os.join_path(root, 'mutated'), 'yes') or {}\n\texit(1)\n}\n"
	fake_program := os.join_path(root, 'fake_up.v')
	os.write_file(fake_program, fake_source)!
	exe_name := if os.user_os() == 'windows' { 'v.exe' } else { 'v' }
	build := os.exec([vexe, '-o', os.join_path(checkout, exe_name), fake_program])
	assert build.exit_code == 0, build.output
	result := run_toolchain(root, 'unused', 'update', '1.2.3')!
	assert result.exit_code == 1, result.output
	assert result.output.contains('unchanged'), result.output
	assert !result.output.contains('restor'), result.output
	// The staging tree was mutated and failed, but the original is intact.
	assert (os.read_file(os.join_path(checkout, 'marker'))!) == 'original'
	assert !os.exists(os.join_path(checkout, 'mutated'))
	assert !os.exists(checkout + '_stage')
	assert !os.exists(checkout + '_old')
	if original_head != '' {
		head := os.exec(['git', '-C', checkout, 'rev-parse', 'HEAD'])
		assert head.exit_code == 0, head.output
		assert head.output.trim_space() == original_head
	}
}

fn test_toolchain_update_success_flips_staging() ! {
	root := os.join_path(os.vtmp_dir(), 'vtoolchain_update_ok_${os.getpid()}')
	os.rmdir_all(root) or {}
	defer {
		os.rmdir_all(root) or {}
	}
	checkout := os.join_path(root, 'v1.2.3')
	os.mkdir_all(os.join_path(checkout, '.git'))!
	os.write_file(os.join_path(checkout, 'marker'), 'original')!
	fake_source := "import os\n\nfn main() {\n\troot := os.getenv('VEXEROOT')\n\tos.write_file(os.join_path(root, 'updated'), 'yes') or {}\n}\n"
	fake_program := os.join_path(root, 'fake_up_ok.v')
	os.write_file(fake_program, fake_source)!
	exe_name := if os.user_os() == 'windows' { 'v.exe' } else { 'v' }
	build := os.exec([vexe, '-o', os.join_path(checkout, exe_name), fake_program])
	assert build.exit_code == 0, build.output
	result := run_toolchain(root, 'unused', 'update', '1.2.3')!
	assert result.exit_code == 0, result.output
	assert result.output.contains('Updated'), result.output
	assert os.is_file(os.join_path(checkout, 'updated')), result.output
	assert !os.exists(checkout + '_stage')
	assert !os.exists(checkout + '_old')
}

fn test_toolchain_prebuilt_requires_checksum() ! {
	tool := vtoolchain_test_tool()!
	root := os.join_path(os.vtmp_dir(), 'vtoolchain_nochecksum_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root)!
	defer {
		os.rmdir_all(root) or {}
	}
	manifest := os.join_path(root, 'versions.json')
	os.write_file(manifest, '{"v1.2.3":{"url":"https://example.invalid/toolchain.zip","sha256":""}}')!
	result := exec_env(['V_TOOLCHAINS_DIR=${root}', 'V_TOOLCHAIN_MANIFEST=${manifest}', tool,
		'toolchain', 'install', '1.2.3'])
	assert result.exit_code == 1, result.output
	assert result.output.contains('no sha256'), result.output
}

fn test_toolchain_install_preserves_symlinks() ! {
	$if windows {
		return
	}
	tool := vtoolchain_test_tool()!
	root := os.join_path(os.vtmp_dir(), 'vtoolchain_links_${os.getpid()}')
	os.rmdir_all(root) or {}
	bundle := os.join_path(root, 'bundle')
	os.mkdir_all(os.join_path(bundle, 'vlib'))!
	os.mkdir_all(os.join_path(bundle, 'cmd'))!
	os.write_file(os.join_path(bundle, 'vlib', 'real'), 'x')!
	os.symlink('real', os.join_path(bundle, 'vlib', 'link')) or {
		return
	}
	defer {
		os.rmdir_all(root) or {}
	}
	manifest := os.join_path(root, 'versions.json')
	os.write_file(manifest, '{"v1.2.3":{"url":"${bundle.replace('\\', '/')}","sha256":""}}')!
	result := exec_env(['V_TOOLCHAINS_DIR=${root}', 'V_TOOLCHAIN_MANIFEST=${manifest}', tool,
		'toolchain', 'install', '1.2.3'])
	assert result.exit_code == 0, result.output
	assert os.is_link(os.join_path(root, 'v1.2.3', 'vlib', 'link')), result.output
}

fn test_toolchain_update_prebuilt_uses_manifest() ! {
	tool := vtoolchain_test_tool()!
	root := os.join_path(os.vtmp_dir(), 'vtoolchain_prebuilt_update_${os.getpid()}')
	os.rmdir_all(root) or {}
	bundle := os.join_path(root, 'bundle')
	os.mkdir_all(os.join_path(bundle, 'vlib'))!
	os.mkdir_all(os.join_path(bundle, 'cmd'))!
	dir := os.join_path(root, 'v1.2.3')
	os.mkdir_all(os.join_path(dir, 'vlib'))!
	os.mkdir_all(os.join_path(dir, 'cmd'))!
	exe_name := if os.user_os() == 'windows' { 'v.exe' } else { 'v' }
	os.cp(vexe, os.join_path(dir, exe_name))!
	// The replacement must be runnable too: a source-only bundle cannot
	// replace a working built toolchain.
	os.cp(vexe, os.join_path(bundle, exe_name))!
	defer {
		os.rmdir_all(root) or {}
	}
	manifest := os.join_path(root, 'versions.json')
	os.write_file(manifest, '{"v1.2.3":{"url":"${bundle.replace('\\', '/')}","sha256":""}}')!
	result := exec_env(['V_TOOLCHAINS_DIR=${root}', 'V_TOOLCHAIN_MANIFEST=${manifest}', tool,
		'toolchain', 'update', '1.2.3'])
	assert result.exit_code == 0, result.output
	assert result.output.contains('Updated prebuilt'), result.output
	assert os.is_dir(os.join_path(dir, 'vlib'))
	assert !os.exists(dir + '_old')
}

fn test_toolchain_update_prebuilt_without_executable_restores_original() ! {
	tool := vtoolchain_test_tool()!
	root := os.join_path(os.vtmp_dir(), 'vtoolchain_prebuilt_noexe_${os.getpid()}')
	os.rmdir_all(root) or {}
	bundle := os.join_path(root, 'bundle')
	os.mkdir_all(os.join_path(bundle, 'vlib'))!
	os.mkdir_all(os.join_path(bundle, 'cmd'))!
	dir := os.join_path(root, 'v1.2.3')
	os.mkdir_all(os.join_path(dir, 'vlib'))!
	os.mkdir_all(os.join_path(dir, 'cmd'))!
	exe_name := if os.user_os() == 'windows' { 'v.exe' } else { 'v' }
	os.cp(vexe, os.join_path(dir, exe_name))!
	os.write_file(os.join_path(dir, 'marker'), 'original')!
	defer {
		os.rmdir_all(root) or {}
	}
	manifest := os.join_path(root, 'versions.json')
	os.write_file(manifest, '{"v1.2.3":{"url":"${bundle.replace('\\', '/')}","sha256":""}}')!
	result := exec_env(['V_TOOLCHAINS_DIR=${root}', 'V_TOOLCHAIN_MANIFEST=${manifest}', tool,
		'toolchain', 'update', '1.2.3'])
	assert result.exit_code == 1, result.output
	assert result.output.contains('no built compiler'), result.output
	// The working checkout is restored, not deleted with the backup.
	assert os.is_file(os.join_path(dir, exe_name)), result.output
	assert (os.read_file(os.join_path(dir, 'marker'))!) == 'original'
	assert !os.exists(dir + '_old')
}

fn test_toolchain_install_from_zip_bundle() ! {
	tool := vtoolchain_test_tool()!
	root := os.join_path(os.vtmp_dir(), 'vtoolchain_zip_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root)!
	defer {
		os.rmdir_all(root) or {}
	}
	zip_name := 'toolchain_bundle.zip'
	os.cp(os.join_path(vroot, 'cmd', 'tools', 'testdata', zip_name), os.join_path(root, zip_name))!
	zip_path := os.join_path(root, zip_name)
	digest := hex.encode(sha256.sum(os.read_bytes(zip_path)!))
	manifest := os.join_path(root, 'versions.json')
	os.write_file(manifest, '{"v1.2.3":{"url":"${zip_path.replace('\\', '/')}","sha256":"${digest}"}}')!
	result := exec_env(['V_TOOLCHAINS_DIR=${root}', 'V_TOOLCHAIN_MANIFEST=${manifest}', tool,
		'toolchain', 'install', '1.2.3'])
	assert result.exit_code == 0, result.output
	assert result.output.contains('prebuilt'), result.output
	assert os.is_file(os.join_path(root, 'v1.2.3', 'vlib', 'README')), result.output
	assert os.is_file(os.join_path(root, 'v1.2.3', 'cmd', 'README')), result.output
}

fn test_toolchain_install_from_zip_with_top_level_dir() ! {
	tool := vtoolchain_test_tool()!
	root := os.join_path(os.vtmp_dir(), 'vtoolchain_zip_nested_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root)!
	defer {
		os.rmdir_all(root) or {}
	}
	// Official release zips keep the checkout under a single `v/` directory:
	// v/v.exe, v/vlib/, v/cmd/.
	source := os.join_path(root, 'source')
	os.mkdir_all(os.join_path(source, 'v', 'vlib'))!
	os.mkdir_all(os.join_path(source, 'v', 'cmd'))!
	os.write_file(os.join_path(source, 'v', 'vlib', 'README'), 'fake vlib')!
	os.write_file(os.join_path(source, 'v', 'cmd', 'README'), 'fake cmd')!
	zip_path := os.join_path(root, 'nested_bundle.zip')
	szip.zip_folder(source, zip_path)!
	digest := hex.encode(sha256.sum(os.read_bytes(zip_path)!))
	manifest := os.join_path(root, 'versions.json')
	os.write_file(manifest, '{"v1.2.3":{"url":"${zip_path.replace('\\', '/')}","sha256":"${digest}"}}')!
	result := exec_env(['V_TOOLCHAINS_DIR=${root}', 'V_TOOLCHAIN_MANIFEST=${manifest}', tool,
		'toolchain', 'install', '1.2.3'])
	assert result.exit_code == 0, result.output
	assert os.is_file(os.join_path(root, 'v1.2.3', 'vlib', 'README')), result.output
	assert os.is_file(os.join_path(root, 'v1.2.3', 'cmd', 'README')), result.output
	// The wrapper directory itself is not installed.
	assert !os.exists(os.join_path(root, 'v1.2.3', 'v')), result.output
}

// put_octal writes `value` as a zero-padded octal field with a trailing NUL.
fn put_octal(mut b []u8, pos int, digits int, value u64) {
	mut n := value
	for i := digits - 2; i >= 0; i-- {
		b[pos + i] = u8(`0` + n % 8)
		n /= 8
		if n == 0 {
			break
		}
	}
}

// write_tar builds a minimal ustar archive so the tar extraction path can be
// tested without an external tar executable.
fn write_tar(files map[string]string) []u8 {
	mut names := files.keys()
	names.sort()
	mut out := []u8{}
	for name in names {
		content := files[name]
		assert name.len <= 100, name
		assert content.len <= 512, name
		mut header := []u8{len: 512}
		for i, c in name {
			header[i] = c
		}
		put_octal(mut header, 100, 8, 0o644) // mode
		put_octal(mut header, 108, 8, 0) // uid
		put_octal(mut header, 116, 8, 0) // gid
		put_octal(mut header, 124, 12, u64(content.len)) // size
		put_octal(mut header, 136, 12, 0) // mtime
		header[156] = `0` // regular file
		header[257] = `u`
		header[258] = `s`
		header[259] = `t`
		header[260] = `a`
		header[261] = `r`
		header[263] = `0`
		header[264] = `0`
		for i in 148 .. 156 {
			header[i] = ` ` // checksum placeholder
		}
		mut checksum := u64(0)
		for b in header {
			checksum += b
		}
		put_octal(mut header, 148, 8, checksum)
		out << header
		mut data := []u8{len: 512}
		for i, c in content {
			data[i] = c
		}
		out << data
	}
	out << []u8{len: 1024} // end-of-archive marker
	return out
}

fn test_toolchain_install_from_tar_gz_bundle() ! {
	tool := vtoolchain_test_tool()!
	root := os.join_path(os.vtmp_dir(), 'vtoolchain_targz_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root)!
	defer {
		os.rmdir_all(root) or {}
	}
	tar_bytes := write_tar({
		'v/vlib/README': 'fake vlib'
		'v/cmd/README':  'fake cmd'
	})
	gz := gzip.compress(tar_bytes)!
	tar_gz_path := os.join_path(root, 'bundle.tar.gz')
	os.write_file_array(tar_gz_path, gz)!
	digest := hex.encode(sha256.sum(gz))
	manifest := os.join_path(root, 'versions.json')
	os.write_file(manifest, '{"v1.2.3":{"url":"${tar_gz_path.replace('\\', '/')}","sha256":"${digest}"}}')!
	result := exec_env(['V_TOOLCHAINS_DIR=${root}', 'V_TOOLCHAIN_MANIFEST=${manifest}', tool,
		'toolchain', 'install', '1.2.3'])
	assert result.exit_code == 0, result.output
	assert os.is_file(os.join_path(root, 'v1.2.3', 'vlib', 'README')), result.output
	assert os.is_file(os.join_path(root, 'v1.2.3', 'cmd', 'README')), result.output
}
