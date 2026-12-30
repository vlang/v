import os
import v.pref

const vexe = @VEXE
const vroot = os.dir(vexe)
const vself_fixture_dir = os.join_path(os.vtmp_dir(), 'vself_fixture_${os.getpid()}')

fn testsuite_begin() {
	os.rmdir_all(vself_fixture_dir) or {}
}

fn testsuite_end() {
	os.rmdir_all(vself_fixture_dir) or {}
}

// The argument tests can run the same vself executable with different compiler stubs.
fn vself_test_tool() string {
	tool := os.join_path(vself_fixture_dir, 'vself' + $if windows { '.exe' } $else { '' })
	if !os.is_executable(tool) {
		os.mkdir_all(vself_fixture_dir) or { panic(err) }
		build := os.exec([vexe, '-nocache', '-o', tool, os.join_path(vroot, 'cmd', 'tools', 'vself.v')])
		assert build.exit_code == 0, build.output
	}
	return tool
}

fn assert_vself_preserves_full_cli(output string) {
	assert !output.contains('-selfhost'), output
	assert !output.contains('vlib/v/v.v'), output
	assert output.contains('cmd/v'), output
}

fn assert_vself_preserves_prod_options(output string) {
	assert output.contains('-no-memory-limit'), output
	assert output.contains('-prealloc'), output
	assert_vself_preserves_full_cli(output)
}

fn vself_mock_compiler() !string {
	compiler := os.join_path(vself_fixture_dir, 'mock_compiler')
	if os.is_executable(compiler) {
		return compiler
	}
	os.mkdir_all(vself_fixture_dir)!
	source := os.join_path(vself_fixture_dir, 'mock_compiler.v')
	os.write_file(source, "module main

import os

fn main() {
	if os.args.last() != 'cmd/v' {
		eprintln('expected cmd/v, got ' + os.args.last())
		exit(1)
	}
	mut output := ''
	for i, arg in os.args {
		if arg == '-o' && i + 1 < os.args.len {
			output = os.args[i + 1]
		}
	}
	if output == '' {
		eprintln('missing -o')
		exit(1)
	}
	os.cp(os.getenv('VSELF_TEST_FULL_CLI'), output) or {
		eprintln(err)
		exit(1)
	}
	os.chmod(output, 0o755) or { panic(err) }
	os.write_file(output + '.manifest', 'replacement manifest') or { panic(err) }
	println(os.args.last())
}
")!
	build := os.exec([vexe, '-o', compiler, source])
	if build.exit_code != 0 {
		os.rm(compiler) or {}
		return error(build.output)
	}
	return compiler
}

fn test_linux_tinyc_self_build_does_not_enable_prealloc() {
	$if !linux {
		return
	}
	noop := os.find_abs_path_of_executable('echo') or { return }
	tool := vself_test_tool()
	for compiler in ['tcc', 'tinyc'] {
		result :=
			os.exec(['env', 'VEXE=' + '${noop}', '${tool}', 'self', '-cc', compiler, '-o',
				'/tmp/vself_' + '${compiler}' + '_test'])
		assert result.exit_code == 0, result.output
		assert !result.output.contains('-b fastc'), result.output
		assert !result.output.contains('-prealloc'), result.output
		assert_vself_preserves_full_cli(result.output)
	}
	for compiler in ['tcc', 'tinyc'] {
		result :=
			os.exec(['env', 'VEXE=' + '${noop}',
				'VFLAGS=-cc ' + '${compiler}' + ' -no-retry-compilation', '${tool}', 'self', '-o',
				'/tmp/vself_vflags_' + '${compiler}' + '_test'])
		assert result.exit_code == 0, result.output
		assert !result.output.contains('-b fastc'), result.output
		assert !result.output.contains('-prealloc'), result.output
		assert !result.output.contains('-cc'), result.output
		assert_vself_preserves_full_cli(result.output)
	}
	clang_result :=
		os.exec(['env', 'VEXE=' + '${noop}', '${tool}', 'self', '-cc', 'clang', '-o',
			'/tmp/vself_clang_test'])
	assert clang_result.exit_code == 0, clang_result.output
	assert !clang_result.output.contains('-b fastc'), clang_result.output
	assert clang_result.output.contains('-prealloc'), clang_result.output
	assert_vself_preserves_full_cli(clang_result.output)
	clang_override_result :=
		os.exec(['env', 'VEXE=' + '${noop}', 'VFLAGS=-cc tcc', '${tool}', 'self', '-cc', 'clang',
			'-o', '/tmp/vself_vflags_clang_test'])
	assert clang_override_result.exit_code == 0, clang_override_result.output
	assert !clang_override_result.output.contains('-b fastc'), clang_override_result.output
	assert clang_override_result.output.contains('-prealloc'), clang_override_result.output
	assert_vself_preserves_full_cli(clang_override_result.output)
}

fn test_linux_default_self_build_preserves_full_cli() {
	$if !linux {
		return
	}
	noop := os.find_abs_path_of_executable('echo') or { return }
	tool := vself_test_tool()
	result :=
		os.exec(['env', '-u', 'CC', 'VFLAGS=', 'VEXE=' + '${noop}', '${tool}', 'self', '-o',
			'/tmp/vself_v_c_backend_test'])
	assert result.exit_code == 0, result.output
	assert !result.output.contains('-b fastc'), result.output
	assert result.output.contains('-prealloc'), result.output
	assert_vself_preserves_full_cli(result.output)
	prod_result :=
		os.exec(['env', '-u', 'CC', 'VFLAGS=', 'VEXE=' + '${noop}', '${tool}', 'self', '-prod',
			'-o', '/tmp/vself_linux_prod_test'])
	assert prod_result.exit_code == 0, prod_result.output
	assert !prod_result.output.contains('-parallel-cc'), prod_result.output
	assert_vself_preserves_prod_options(prod_result.output)
	vflags_parallel_result :=
		os.exec(['env', '-u', 'CC', 'VFLAGS=-parallel-cc', 'VEXE=' + '${noop}', '${tool}', 'self',
			'-prod', '-o', '/tmp/vself_linux_prod_vflags_test'])
	assert vflags_parallel_result.exit_code == 0, vflags_parallel_result.output
	assert_vself_preserves_prod_options(vflags_parallel_result.output)
	assert !vflags_parallel_result.output.contains('-fprofile'), vflags_parallel_result.output
	assert vflags_parallel_result.output.count('cmd/v') == 1, vflags_parallel_result.output
}

fn test_macos_default_self_build_compiler_selection() {
	$if !macos {
		return
	}
	noop := os.find_abs_path_of_executable('echo') or { return }
	tool := vself_test_tool()
	default_result :=
		os.exec(['env', '-u', 'CC', 'VFLAGS=', 'VEXE=' + '${noop}', '${tool}', 'self', '-o',
			'/tmp/vself_macos_prealloc_test'])
	assert default_result.exit_code == 0, default_result.output
	assert !default_result.output.contains('-b fastc'), default_result.output
	assert default_result.output.contains('-cc tcc'), default_result.output
	assert default_result.output.contains('-prealloc'), default_result.output
	assert_vself_preserves_full_cli(default_result.output)
	override_result :=
		os.exec(['env', 'CC=cc', 'VFLAGS=', 'VEXE=' + '${noop}', '${tool}', 'self', '-o',
			'/tmp/vself_macos_prealloc_test'])
	assert override_result.exit_code == 0, override_result.output
	assert !override_result.output.contains('-b fastc'), override_result.output
	assert override_result.output.contains('-cc cc'), override_result.output
	assert override_result.output.contains('-prealloc'), override_result.output
	assert_vself_preserves_full_cli(override_result.output)
	prod_result :=
		os.exec(['env', 'CC=clang', 'VEXE=' + '${noop}', '${tool}', 'self', '-prod', '-o',
			'/tmp/vself_macos_prod_test'])
	assert prod_result.exit_code == 0, prod_result.output
	assert !prod_result.output.contains('-parallel-cc'), prod_result.output
	assert_vself_preserves_prod_options(prod_result.output)
}

fn test_failed_ftlc_self_build_preserves_output() {
	$if !macos || !arm64 {
		return
	}
	tool := vself_test_tool()
	noop := os.find_abs_path_of_executable('echo')!
	compiler := os.join_path(vself_fixture_dir, 'ftlc')
	os.write_file(compiler, '#!/bin/sh\necho "FTLC failed" >&2\nexit 1\n')!
	os.chmod(compiler, 0o755)!
	output := os.join_path(vself_fixture_dir, 'working compiler')
	os.write_file(output, 'original')!
	result := os.exec(['env', 'VFLAGS=', 'VEXE=' + noop, tool, 'self', '-prod', '-cc', compiler,
		'-o', output])
	assert result.exit_code != 0, result.output
	assert result.output.contains('FTLC self-build failed'), result.output
	assert result.output.contains('FTLC failed'), result.output
	assert result.output.contains('-cross'), result.output
	assert result.output.contains('-d skip_fastc'), result.output
	assert os.read_file(output)! == 'original'
}

fn test_bsd_self_build_uses_system_cc_and_v_safeguards() {
	$if windows {
		return
	}
	noop := os.find_abs_path_of_executable('echo') or { return }
	tool := os.join_path(os.vtmp_dir(), 'vself_bsd_defaults_test')
	defer {
		os.rm(tool) or {}
	}
	build := os.exec([vexe, '-d', 'vself_test_bsd_transition', '-o', '${tool}',
		os.join_path(vroot, 'cmd', 'tools', 'vself.v')])
	assert build.exit_code == 0, build.output
	default_result :=
		os.exec(['env', '-u', 'CC', 'VFLAGS=', 'VEXE=' + '${noop}', '${tool}', 'self', '-o',
			'/tmp/vself_bsd_defaults_test'])
	assert default_result.exit_code == 0, default_result.output
	assert default_result.output.contains('-cc cc'), default_result.output
	assert default_result.output.contains('-prealloc'), default_result.output
	assert_vself_preserves_full_cli(default_result.output)
	prod_result :=
		os.exec(['env', '-u', 'CC', 'VFLAGS=', 'VEXE=' + '${noop}', '${tool}', 'self', '-prod',
			'-o', '/tmp/vself_bsd_prod_test'])
	assert prod_result.exit_code == 0, prod_result.output
	assert !prod_result.output.contains('-parallel-cc'), prod_result.output
	assert_vself_preserves_prod_options(prod_result.output)
	tinyc_result :=
		os.exec(['env', 'VFLAGS=', 'VEXE=' + '${noop}', '${tool}', 'self', '-cc', 'tcc', '-o',
			'/tmp/vself_bsd_tinyc_test'])
	assert tinyc_result.exit_code == 0, tinyc_result.output
	assert tinyc_result.output.contains('-prealloc'), tinyc_result.output
	assert_vself_preserves_full_cli(tinyc_result.output)
}

fn test_other_native_host_self_replacement_preserves_cli() {
	$if windows {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'vself_full_cli_replacement_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	for directory in ['vlib', 'thirdparty'] {
		os.symlink(os.join_path(vroot, directory), os.join_path(root, directory)) or { panic(err) }
	}

	// The stub keeps this test fast, but only emits a replacement when vself asks
	// for cmd/v. Targeting standalone v.v makes the replacement fail.
	isolated_vexe := os.join_path(root, 'v')
	os.cp(vself_mock_compiler()!, isolated_vexe)!
	os.write_file('${isolated_vexe}.manifest', 'previous manifest')!
	vself_tool := os.join_path(root, 'vself')
	vself_build := os.exec([vexe, '-nocache', '-d', 'vself_test_other_transition', '-o',
		'${vself_tool}', os.join_path(vroot, 'cmd', 'tools', 'vself.v')])
	assert vself_build.exit_code == 0, vself_build.output

	self_result :=
		os.exec(['env', '-u', 'CC', 'VFLAGS=', 'VOSARGS=', 'VSELF_TEST_FULL_CLI=' + '${vexe}',
			'VEXE=' + '${isolated_vexe}', '${vself_tool}', 'self', '-silent'])
	assert self_result.exit_code == 0, self_result.output
	assert self_result.output.contains('cmd/v'), self_result.output
	assert !self_result.output.contains('vlib/v/v.v'), self_result.output
	assert os.is_executable(isolated_vexe)
	assert os.is_executable(os.join_path(root, 'v_old'))
	assert os.read_file('${isolated_vexe}.manifest')! == 'replacement manifest'
	assert os.read_file(os.join_path(root, 'v_old.manifest'))! == 'previous manifest'
	assert !os.exists(os.join_path(root, 'v2.manifest'))

	version_result :=
		os.exec(['env', 'VFLAGS=', 'VOSARGS=', 'VEXE=' + '${isolated_vexe}', isolated_vexe, 'version'])
	assert version_result.exit_code == 0, version_result.output
	assert version_result.output.starts_with('V '), version_result.output
	help_result :=
		os.exec(['env', 'VFLAGS=', 'VOSARGS=', 'VEXE=' + '${isolated_vexe}', isolated_vexe, 'help',
			'self'])
	assert help_result.exit_code == 0, help_result.output
	assert help_result.output.contains('Rebuild V with the passed options.'), help_result.output

	program_source := os.join_path(root, 'main.v')
	os.write_file(program_source, 'fn main() { println(42) }\n') or { panic(err) }
	program := os.join_path(root, 'program')
	v_build :=
		os.exec(['env', 'VFLAGS=', 'VOSARGS=', 'VEXE=' + '${isolated_vexe}', isolated_vexe, '-gc',
			'none', '-silent', '-o', '${program}', program_source])
	assert v_build.exit_code == 0, v_build.output
	program_result := os.exec([program])
	assert program_result.exit_code == 0, program_result.output
	assert program_result.output.trim_space() == '42', program_result.output
}

fn test_windows_plain_self_transition_does_not_install_fallback() {
	$if windows {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'vself_windows_transition_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	for directory in ['vlib', 'thirdparty'] {
		os.symlink(os.join_path(vroot, directory), os.join_path(root, directory)) or { panic(err) }
	}

	isolated_vexe := os.join_path(root, 'v')
	os.cp(vself_mock_compiler()!, isolated_vexe)!
	vself_tool := os.join_path(root, 'vself')
	vself_build := os.exec([vexe, '-nocache', '-d', 'vself_test_windows_transition', '-o',
		'${vself_tool}', os.join_path(vroot, 'cmd', 'tools', 'vself.v')])
	assert vself_build.exit_code == 0, vself_build.output

	self_result :=
		os.exec(['env', '-u', 'CC', 'VFLAGS=', 'VOSARGS=', 'VSELF_TEST_FULL_CLI=' + '${vexe}',
			'VEXE=' + '${isolated_vexe}', '${vself_tool}', 'self', '-silent'])
	assert self_result.exit_code == 0, self_result.output
	assert !self_result.output.contains('-prealloc'), self_result.output
}

fn test_self_build_defaults_to_c_backend() {
	$if windows {
		return
	}
	noop := os.find_abs_path_of_executable('echo') or { return }
	tool := vself_test_tool()
	// Ordinary rebuilds stay small; production builds optimize and train FastC.
	default_result :=
		os.exec(['env', 'VFLAGS=', 'VEXE=' + '${noop}', '${tool}', 'self', '-o',
			'/tmp/vself_fastc_default_test'])
	assert default_result.exit_code == 0, default_result.output
	assert default_result.output.contains('-nocache'), default_result.output
	assert !default_result.output.contains('-compile-backend'), default_result.output
	for backend in ['fastc', 'arm64', 'amd64', 'x64', 'wasm', 'eval', 'ssa'] {
		assert default_result.output.contains('-d skip_${backend}'), default_result.output
	}
	assert_vself_preserves_full_cli(default_result.output)
	prod_result :=
		os.exec(['env', 'VFLAGS=', 'VEXE=' + '${noop}', '${tool}', 'self', '-prod', '-o',
			'/tmp/vself_fastc_prod_test'])
	assert prod_result.exit_code == 0, prod_result.output
	assert prod_result.output.contains('-compile-backend fastc'), prod_result.output
	assert !prod_result.output.contains('-d skip_fastc'), prod_result.output
	for backend in ['arm64', 'amd64', 'x64', 'wasm', 'eval', 'ssa'] {
		assert prod_result.output.contains('-d skip_${backend}'), prod_result.output
	}
	assert_vself_preserves_full_cli(prod_result.output)
	prod_vflags_result := os.exec(['env', 'VFLAGS=-prod', 'VEXE=${noop}', tool, 'self', '-o',
		'/tmp/vself_fastc_prod_vflags_test'])
	assert prod_vflags_result.exit_code == 0, prod_vflags_result.output
	assert prod_vflags_result.output.contains('-compile-backend fastc'), prod_vflags_result.output
	assert !prod_vflags_result.output.contains('-d skip_fastc'), prod_vflags_result.output
	for opt_in in [['-compile-backend', 'fastc'], ['-all-backends']] {
		result := os.exec(['env', 'VFLAGS=', 'VEXE=${noop}', tool, 'self', ...opt_in, '-o',
			'/tmp/vself_backend_opt_in_test'])
		assert result.exit_code == 0, result.output
		assert result.output.contains(opt_in.join(' ')), result.output
		assert !result.output.contains('-d skip_fastc'), result.output
	}
	wasm_result := os.exec(['env', 'VFLAGS=-compile-backend wasm', 'VEXE=${noop}', tool, 'self',
		'-o', '/tmp/vself_wasm_opt_in_test'])
	assert wasm_result.exit_code == 0, wasm_result.output
	assert !wasm_result.output.contains('-d skip_wasm'), wasm_result.output
	assert !wasm_result.output.contains('-d skip_ssa'), wasm_result.output
	assert wasm_result.output.contains('-d skip_fastc'), wasm_result.output
	for backend in ['amd64', 'x64', 'x86_64', 'x86-64'] {
		result := os.exec(['env', 'VFLAGS=', 'VEXE=${noop}', tool, 'self', '-compile-backend',
			backend, '-o', '/tmp/vself_amd64_opt_in_test'])
		assert result.exit_code == 0, result.output
		assert !result.output.contains('-d skip_amd64'), result.output
		assert !result.output.contains('-d skip_x64'), result.output
		assert !result.output.contains('-d skip_ssa'), result.output
	}
	for opt_out in [['-d', 'skip_fastc'], ['-dskip_fastc']] {
		mut args := ['env', 'VFLAGS=', 'VEXE=' + '${noop}', '${tool}', 'self']
		args << opt_out
		args << ['-o', '/tmp/vself_fastc_opt_out_test']
		result := os.exec(args)
		assert result.exit_code == 0, result.output
		assert !result.output.contains('-compile-backend'), result.output
		prod_opt_out := os.exec(['env', 'VFLAGS=', 'VEXE=${noop}', tool, 'self', '-prod', ...opt_out,
			'-o', '/tmp/vself_fastc_prod_opt_out_test'])
		assert prod_opt_out.exit_code == 0, prod_opt_out.output
		assert !prod_opt_out.output.contains('-compile-backend'), prod_opt_out.output
	}
	vflags_result :=
		os.exec(['env', 'VFLAGS=-d skip_fastc', 'VEXE=' + '${noop}', '${tool}', 'self', '-o',
			'/tmp/vself_fastc_vflags_test'])
	assert vflags_result.exit_code == 0, vflags_result.output
	assert !vflags_result.output.contains('-compile-backend'), vflags_result.output
	prod_skip_result := os.exec(['env', 'VFLAGS=-d skip_fastc', 'VEXE=${noop}', tool, 'self', '-prod',
		'-o', '/tmp/vself_fastc_prod_skip_test'])
	assert prod_skip_result.exit_code == 0, prod_skip_result.output
	assert !prod_skip_result.output.contains('-compile-backend'), prod_skip_result.output
}

fn test_self_bootstrap_handles_the_old_peak_rss_return_type() ! {
	$if windows {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'vself_bootstrap_${os.getpid()}')
	os.mkdir_all(os.join_path(root, 'vc'))!
	defer { os.rmdir_all(root) or {} }
	os.symlink(os.join_path(vroot, 'cmd'), os.join_path(root, 'cmd'))!
	mock := vself_mock_compiler()!
	tool := vself_test_tool()
	// Force the first self-build to fail and exercise the C bootstrap fallback.
	broken := os.join_path(root, 'v')
	os.write_file(broken, '#!/bin/sh\nexit 1\n')!
	os.chmod(broken, 0o755)!
	os.write_file(os.join_path(root, 'vc', 'v.c'), '#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <sys/stat.h>
typedef long i64;
#define V_PEAK_RSS_SCOPE
V_PEAK_RSS_SCOPE long long v_bench_peak_rss_kb(void) { return 42; }
i64 v_bench_peak_rss_kb(void);
int main(int argc, char **argv) {
    const char *output = NULL;
    for (int i = 1; i + 1 < argc; i++) {
        if (strcmp(argv[i], "-o") == 0) output = argv[i + 1];
    }
    if (!output || v_bench_peak_rss_kb() != 42) return 1;
    FILE *input = fopen(getenv("VSELF_TEST_STAGE2"), "rb");
    FILE *dest = fopen(output, "wb");
    if (!input || !dest) return 1;
    int byte;
    while ((byte = fgetc(input)) != EOF) fputc(byte, dest);
    fclose(input);
    if (fclose(dest) != 0 || chmod(output, 0755) != 0) return 1;
    return 0;
}
')!
	output := os.join_path(root, 'replacement')
	// Make any attempt to launch Bash fail while leaving the system tools available.
	no_bash := os.join_path(root, 'no_bash')
	os.mkdir_all(no_bash)!
	bash := os.join_path(no_bash, 'bash')
	os.write_file(bash, '#!/bin/sh\nexit 127\n')!
	os.chmod(bash, 0o755)!
	result := os.exec(['env', 'PATH=${no_bash}:${os.getenv('PATH')}', 'VFLAGS=', 'VEXE=${broken}',
		'VSELF_TEST_STAGE2=${mock}', 'VSELF_TEST_FULL_CLI=${vexe}', tool, 'self', '-o', output])
	assert result.exit_code == 0, result.output
	assert os.is_executable(output), result.output
	assert !os.exists(os.join_path(root, '.vself_bootstrap_v1'))
	assert !os.exists(os.join_path(root, '.vself_bootstrap_v2'))
}

// The stand-in PowerShell reports its own path and arguments and then fails, which ends the
// bootstrap before it needs a C compiler.
fn test_windows_self_bootstrap_falls_back_to_pwsh() ! {
	$if !windows {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'vself pwsh ${os.getpid()}')
	defer { os.rmdir_all(root) or {} }
	os.mkdir_all(os.join_path(root, 'vc'))!
	os.write_file(os.join_path(root, 'vc', 'v_win.c'), '')!
	source := os.join_path(root, 'shell.v')
	os.write_file(source, "import os

println('ran ' + os.file_name(os.executable()) + ' with ' + os.args[1..].join('|'))
exit(3)
")!
	pwsh := os.join_path(root, 'powershell 7', 'pwsh.exe')
	powershell := os.join_path(root, 'windows powershell', 'powershell.exe')
	empty := os.join_path(root, 'empty')
	for folder in [os.dir(pwsh), os.dir(powershell), empty] {
		os.mkdir_all(folder)!
	}
	build := os.exec([vexe, '-o', pwsh, source])
	assert build.exit_code == 0, build.output
	os.cp(pwsh, powershell)!
	tool := vself_test_tool()
	old_env := os.environ()
	defer {
		for name in ['PATH', 'VEXE', 'VFLAGS'] {
			if name in old_env {
				os.setenv(name, old_env[name], true)
			} else {
				os.unsetenv(name)
			}
		}
	}
	// No compiler is there, so the first self-build fails and the bootstrap starts.
	os.setenv('VEXE', os.join_path(root, 'v.exe'), true)
	os.setenv('VFLAGS', '', true)
	filter := os.join_path(root, 'cmd', 'tools', 'vc_compat_uint.ps1')
	arguments := 'with -NoProfile|-ExecutionPolicy|Bypass|-File|${filter}|-Source|'
	mut cases := {
		os.dir(pwsh):                            'ran pwsh.exe ${arguments}'
		'${os.dir(pwsh)};${os.dir(powershell)}': 'ran powershell.exe ${arguments}'
		empty:                                   'neither powershell.exe nor pwsh.exe'
	}
	// Both start with two backslashes, like a network path. Only some accounts can open the share.
	cases[r'\\?\' + os.dir(pwsh)] = 'ran pwsh.exe ${arguments}'
	share := r'\\localhost\' + os.dir(pwsh).replace_once(':', '$')
	if os.is_dir(share) {
		cases[share] = 'ran pwsh.exe ${arguments}'
	}
	for path, expected in cases {
		os.setenv('PATH', path, true)
		result := os.exec([tool, 'self', '-o', os.join_path(root, 'replacement.exe')])
		assert result.exit_code != 0, result.output
		assert result.output.contains(expected), result.output
	}
}

fn test_arm64_self_build_preserves_native_options_and_full_cli() {
	$if windows {
		return
	}
	noop := os.find_abs_path_of_executable('echo') or { return }
	tool := vself_test_tool()
	for backend_args in [['-b', 'arm64'], ['-backend', 'arm64'], ['-b', 'fastc', '-b', 'arm64']] {
		mut args := ['env', 'VFLAGS=', 'VEXE=${noop}', tool, 'self']
		args << backend_args
		args << ['x2', '-o', '/tmp/vself_arm64_options_test']
		result := os.exec(args)
		assert result.exit_code == 0, result.output
		assert result.output.count('cmd/v') == 2, result.output
		assert !result.output.contains('-cc'), result.output
		assert !result.output.contains('-prealloc'), result.output
		assert !result.output.contains('-compile-backend fastc'), result.output
		assert result.output.contains('-gc none'), result.output
		assert result.output.contains('-nocache'), result.output
		assert result.output.contains('-no-memory-limit'), result.output
		assert_vself_preserves_full_cli(result.output)
	}
	for limit_flag in ['-memory-limit', '--memory-limit'] {
		for extra in [[]string{}, ['-prod']] {
			mut limited_args := ['env', 'VFLAGS=', 'VEXE=${noop}', tool, 'self', '-b', 'arm64',
				limit_flag, '16384', '-o', '/tmp/vself_arm64_limited_test']
			limited_args << extra
			limited := os.exec(limited_args)
			assert limited.exit_code == 0, limited.output
			assert limited.output.contains('${limit_flag} 16384'), limited.output
			assert !limited.output.contains('-no-memory-limit'), limited.output
			mut inherited_args := ['env', 'VFLAGS=-b arm64 ${limit_flag} 16384', 'VEXE=${noop}',
				tool, 'self', '-o', '/tmp/vself_arm64_inherited_limit_test']
			inherited_args << extra
			inherited := os.exec(inherited_args)
			assert inherited.exit_code == 0, inherited.output
			assert !inherited.output.contains('-no-memory-limit'), inherited.output
		}
	}
	vflags_result := os.exec(['env', 'VFLAGS=-b arm64', 'VEXE=${noop}', tool, 'self', '-o',
		'/tmp/vself_arm64_vflags_test'])
	assert vflags_result.exit_code == 0, vflags_result.output
	assert !vflags_result.output.contains('-cc'), vflags_result.output
	assert !vflags_result.output.contains('-prealloc'), vflags_result.output
	assert !vflags_result.output.contains('-compile-backend fastc'), vflags_result.output
	assert_vself_preserves_full_cli(vflags_result.output)
	c_override_result := os.exec(['env', 'VFLAGS=-b arm64', 'VEXE=${noop}', tool, 'self', '-b',
		'c', '-o', '/tmp/vself_arm64_c_override_test'])
	assert c_override_result.exit_code == 0, c_override_result.output
	assert c_override_result.output.contains('-prealloc'), c_override_result.output
	assert !c_override_result.output.contains('-compile-backend'), c_override_result.output
	assert_vself_preserves_full_cli(c_override_result.output)

	failing_compiler := os.find_abs_path_of_executable('false') or { return }
	failure := os.exec(['env', 'VFLAGS=', 'VEXE=${failing_compiler}', tool, 'self', '-b', 'arm64',
		'-o', '/tmp/vself_arm64_failed_test'])
	assert failure.exit_code != 0, failure.output
	assert !failure.output.contains('bootstrap fallback'), failure.output
}

fn test_amd64_self_build_uses_serial_helpers_and_reports_native_failure() {
	$if windows {
		return
	}
	noop := os.find_abs_path_of_executable('echo') or { return }
	failing := os.find_abs_path_of_executable('false') or { return }
	tool := vself_test_tool()
	output := os.join_path(os.vtmp_dir(), 'vself_amd64_output_${os.getpid()}')
	for backend in ['amd64', 'x64', 'x86_64', 'x86-64', 'native'] {
		args := [tool, 'self', '-b', backend, '-arch', 'amd64', '-o', output]
		result := os.exec(['env', 'VFLAGS=', 'VEXE=${noop}', ...args])
		assert result.exit_code == 0, result.output
		assert result.output.contains('-d v3_no_parallel'), result.output
		assert_vself_preserves_full_cli(result.output)
		failure := os.exec(['env', 'VFLAGS=', 'VEXE=${failing}', ...args])
		assert failure.exit_code != 0, failure.output
		assert failure.output.contains('cannot compile to'), failure.output
		assert !failure.output.contains('bootstrap fallback'), failure.output
	}
}

fn test_amd64_linux_self_build_child_stack() {
	$if linux {
		tool := vself_test_tool()
		compiler := os.join_path(vself_fixture_dir, 'stack probe')
		os.write_file(compiler, '#!/bin/sh\necho stack=\$(ulimit -Ss)\necho "\$@"\n')!
		os.chmod(compiler, 0o755)!
		hard := os.exec(['/bin/sh', '-c', 'ulimit -Hs'])
		assert hard.exit_code == 0, hard.output
		limit := hard.output.trim_space()
		mut cases := {
			'ulimit -Ss 8192; ulimit -Hs 65536': '65536'
			'ulimit -Ss 8192; ulimit -Hs 16384': '16384'
			'ulimit -Ss 98304':                  '98304'
		}
		// A container may cap the stack below every fixture. Exercise the inherited cap too.
		if limit != 'unlimited' && limit.int() < 16384 {
			cases[':'] = limit
		}
		for limits, expected in cases {
			if limit != 'unlimited' && expected.int() > limit.int() {
				continue
			}
			setup := 'set -e; ${limits}; exec "\$@"'
			result := os.exec(['env', 'VFLAGS=', 'VEXE=${compiler}', '/bin/sh', '-c', setup, 'test',
				tool, 'self', '-b', 'amd64', '-o', 'output with spaces'])
			assert result.exit_code == 0, result.output
			assert result.output.contains('stack=${expected}'), result.output
			assert result.output.contains('output with spaces'), result.output
		}
	}
}

fn test_native_self_build_aliases_follow_host_backend() {
	$if windows {
		return
	}
	if pref.host_arch() !in ['amd64', 'arm64'] {
		return
	}
	noop := os.find_abs_path_of_executable('echo') or { return }
	tool := vself_test_tool()
	output := os.join_path(os.vtmp_dir(), 'vself_native_output_${os.getpid()}')
	for backend_args in [
		['-native'],
		['-b', 'native'],
		['-backend', 'native'],
		['-b=native'],
		['-backend=native'],
	] {
		for prefix in [[]string{}, ['-b', 'c']] {
			result := os.exec(['env', '-u', 'CC', 'VFLAGS=', 'VEXE=${noop}', tool, 'self', ...prefix,
				...backend_args, '-o', output])
			assert result.exit_code == 0, result.output
			assert !result.output.contains('-prealloc'), result.output
			assert !result.output.contains('-d skip_'), result.output
			assert result.output.contains('-no-memory-limit') == (pref.host_arch() == 'arm64'), result.output
			assert_vself_preserves_full_cli(result.output)
		}
		inherited := os.exec(['env', '-u', 'CC', 'VFLAGS=${backend_args.join(' ')}', 'VEXE=${noop}',
			tool, 'self', '-o', output])
		assert inherited.exit_code == 0, inherited.output
		assert !inherited.output.contains('-prealloc'), inherited.output
		assert !inherited.output.contains('-d skip_'), inherited.output
		assert inherited.output.contains('-no-memory-limit') == (pref.host_arch() == 'arm64'), inherited.output
		for arch in ['amd64', 'arm64'] {
			other_arch := if arch == 'amd64' { 'arm64' } else { 'amd64' }
			for options in [
				['-arch', arch, ...backend_args],
				[...backend_args, '-arch', arch],
				['-arch', other_arch, ...backend_args, '-arch', arch],
			] {
				// ARM64 self-builds need a different memory policy even when the
				// compiler that launches the build runs on AMD64, and vice versa.
				target_result := os.exec(['env', '-u', 'CC', 'VFLAGS=', 'VEXE=${noop}', tool, 'self',
					...options, '-o', output])
				assert target_result.exit_code == 0, target_result.output
				assert target_result.output.contains('-no-memory-limit') == (arch == 'arm64'), '${options}: ${target_result.output}'
				assert target_result.output.contains('-d v3_no_parallel') == (arch == 'amd64'), target_result.output
				assert !target_result.output.contains('-prealloc'), target_result.output
				assert !target_result.output.contains('-d skip_'), target_result.output
				assert_vself_preserves_full_cli(target_result.output)
			}
			inherited_target := os.exec(['env', '-u', 'CC',
				'VFLAGS=${backend_args.join(' ')} -arch ${other_arch}', 'VEXE=${noop}', tool, 'self',
				'-arch', arch, '-o', output])
			assert inherited_target.exit_code == 0, inherited_target.output
			assert inherited_target.output.contains('-no-memory-limit') == (arch == 'arm64'), inherited_target.output
			assert_vself_preserves_full_cli(inherited_target.output)
		}
		for c_backend in [['-b', 'c'], ['-backend=c']] {
			overridden := os.exec(['env', '-u', 'CC', 'VFLAGS=', 'VEXE=${noop}', tool, 'self',
				...backend_args, ...c_backend, '-o', output])
			assert overridden.exit_code == 0, overridden.output
			assert overridden.output.contains('-d skip_amd64'), overridden.output
			assert overridden.output.contains('-d skip_arm64'), overridden.output
			assert_vself_preserves_full_cli(overridden.output)
		}
	}
	for value in ['-native', '-b=native', '-backend=native'] {
		literal := os.exec(['env', '-u', 'CC', 'VFLAGS=', 'VEXE=${noop}', tool, 'self', '-cflags',
			value, '-o', output])
		assert literal.exit_code == 0, literal.output
		assert literal.output.contains('-d skip_amd64'), literal.output
		assert literal.output.contains('-d skip_arm64'), literal.output
	}
}

fn test_native_self_aliases_overridden_by_fastc_repeat() {
	$if windows {
		return
	}
	failing_compiler := os.find_abs_path_of_executable('false') or { return }
	tool := vself_test_tool()
	for backend_args in [
		['-b', 'amd64'],
		['-native'],
		['-b', 'native'],
		['-backend', 'native'],
		['-b=native'],
		['-backend=native'],
	] {
		// Reaching the mock compiler proves that repeat validation accepted the
		// selected FastC backend, without replacing any compiler executable.
		result := os.exec(['env', 'VFLAGS=', 'VEXE=${failing_compiler}', tool, 'self', ...backend_args,
			'-b', 'fastc', 'x2'])
		assert result.exit_code != 0, result.output
		assert result.output.contains('cannot compile to'), result.output
		assert !result.output.contains('cannot preserve these options'), result.output
	}
	for value in ['-native', '-b=native', '-backend=native'] {
		result := os.exec(['env', 'VFLAGS=', 'VEXE=${failing_compiler}', tool, 'self', '-cflags',
			value, '-b', 'fastc', 'x2'])
		assert result.exit_code != 0, result.output
		assert result.output.contains('cannot preserve these options'), result.output
		assert result.output.contains('-cflags ${value}'), result.output
	}
}

fn assert_no_preprocessor_includes(code string) {
	for line in code.split_into_lines() {
		text := line.trim_space()
		if text.starts_with('#') {
			directive := text[1..].trim_left(' \t')
			assert !directive.starts_with('include') && !directive.starts_with('import'), line
		}
	}
}

fn test_self_generated_compiler_c_needs_no_headers() {
	$if !macos && !linux {
		return
	}
	clang := os.find_abs_path_of_executable('clang') or { return }
	root := os.join_path(os.vtmp_dir(), 'vself_no_headers_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	compiler := os.join_path(root, 'compiler')
	build := os.exec(['env', '-u', 'VFLAGS', '-u', 'VEXE', '-u', 'CC', '-u', 'CFLAGS', '-u', 'LDFLAGS',
		'VTMP=${root}', vexe, '-cc', clang, '-gc', 'none', '-keepc', '-no-retry-compilation', '-o',
		compiler, 'self'])
	assert build.exit_code == 0, build.output
	files := os.walk_ext(root, '.tmp.c').filter(os.file_name(it).starts_with('compiler.'))
	assert files.len == 1, os.walk_ext(root, '.c').str()
	code := os.read_file(files[0])!
	assert_no_preprocessor_includes(code)
	checked := os.exec([clang, '-std=gnu11', '-nostdinc', '-fsyntax-only', '-Wno-everything',
		'-Wno-incompatible-function-pointer-types', '-Wno-int-conversion',
		'-Werror=implicit-function-declaration', '-x', 'c', files[0]])
	assert checked.exit_code == 0, checked.output
	version := os.exec([compiler, 'version'])
	assert version.exit_code == 0 && version.output.starts_with('V '), version.output
}

fn test_track_heap_guards_need_no_header() {
	$if !macos && !linux {
		return
	}
	clang := os.find_abs_path_of_executable('clang') or { return }
	root := os.join_path(os.vtmp_dir(), 'vself_heap_guards_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	generated := os.join_path(root, 'main.c')
	os.write_file(source, 'fn main() {}\n')!
	built := os.exec([vexe, '-nocache', '-gc', 'none', '-d', 'track_heap', '-o', generated, source])
	assert built.exit_code == 0, built.output
	assert_no_preprocessor_includes(os.read_file(generated)!)
	checked := os.exec([clang, '-std=gnu11', '-nostdinc', '-fsyntax-only', '-Wno-everything',
		'-Wno-incompatible-function-pointer-types', '-Wno-int-conversion', '-x', 'c', generated])
	assert checked.exit_code == 0, checked.output

	// Keep the generated C from each failed native build to check both stages.
	// `-gc none -prealloc` is accepted: track_heap reports prealloc blocks (#32653).
	for i, mode in [['-gc', 'boehm'], ['-gc', 'vgc']] {
		name := 'invalid_${i}'
		rejected := os.exec(['env', 'VTMP=${root}', vexe, '-nocache', '-no-retry-compilation',
			'-keepc', '-cc', clang, ...mode, '-d', 'track_heap', '-o', os.join_path(root, name),
			source])
		assert rejected.exit_code != 0, mode.str()
		assert rejected.output.contains('error: "-d track_heap requires manual memory management'), rejected.output
		assert os.walk_ext(root, '.tmp.c').any(os.file_name(it).starts_with('${name}.')), mode.str()
	}
}
