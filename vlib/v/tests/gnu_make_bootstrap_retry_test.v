import os
import v.cmdexec
import v.tempname

const bootstrap_retry_makefile = os.join_path(@VEXEROOT, 'GNUmakefile')
const bootstrap_retry_remotes = os.join_path(os.vtmp_dir(), 'v_make_bootstrap_retry_remotes_${tempname.unique_token()}')

struct BootstrapRetryFixture {
	root   string
	remote string
	git    string
	trace  string
}

fn bootstrap_retry_checked(args []string) string {
	result := os.exec(args)
	assert result.exit_code == 0, result.output
	return result.output.trim_space()
}

fn bootstrap_retry_remote(native_branch bool) string {
	fallback := os.join_path(bootstrap_retry_remotes, 'fallback')
	if !os.is_dir(fallback) {
		staging := '${fallback}.tmp'
		os.mkdir_all(staging) or { panic(err) }
		defer { os.rmdir_all(staging) or {} }
		// The Ubuntu musl image uses Git 2.25, before git init --initial-branch.
		bootstrap_retry_checked(['git', '-C', staging, 'init', '--quiet', '--template='])
		bootstrap_retry_checked(['git', '-C', staging, 'symbolic-ref', 'HEAD',
			'refs/heads/thirdparty-unknown-unknown'])
		tcc := os.join_path(staging, 'tcc.exe')
		os.write_file(tcc, '#!/bin/sh\necho test-tcc\n') or { panic(err) }
		os.chmod(tcc, 0o755) or { panic(err) }
		os.write_file(os.join_path(staging, 'v.c'), '/* bootstrap test */\n') or { panic(err) }
		bootstrap_retry_checked(['git', '-C', staging, 'add', '.'])
		bootstrap_retry_checked(['git', '-C', staging, '-c', 'user.name=V Test', '-c',
			'user.email=v-test@example.invalid', 'commit', '--quiet', '-m', 'fixture'])
		os.rename_dir(staging, fallback) or { panic(err) }
	}
	if !native_branch {
		return fallback
	}
	native := os.join_path(bootstrap_retry_remotes, 'native')
	if !os.is_dir(native) {
		staging := '${native}.tmp'
		defer { os.rmdir_all(staging) or {} }
		os.cp_all(fallback, staging, false) or { panic(err) }
		bootstrap_retry_checked(['git', '-C', staging, 'branch', 'thirdparty-macos-arm64'])
		os.rename_dir(staging, native) or { panic(err) }
	}
	return native
}

fn testsuite_end() {
	os.rmdir_all(bootstrap_retry_remotes) or {}
}

fn bootstrap_retry_git_fixture(fail_lookup int, fail_clone int, native_branch bool, partial_lookup bool) BootstrapRetryFixture {
	root := os.join_path(os.vtmp_dir(), 'v_make_bootstrap_retry_${tempname.unique_token()}')
	// Git only lists refs and clones from these shared sources.
	remote := bootstrap_retry_remote(native_branch)
	trace := os.join_path(root, 'trace')
	wrapper := os.join_path(root, 'git-wrapper')
	os.mkdir_all(root) or { panic(err) }
	os.symlink(bootstrap_retry_makefile, os.join_path(root, 'GNUmakefile')) or { panic(err) }
	real_git := os.find_abs_path_of_executable('git') or { panic(err) }
	os.write_file(wrapper, '#!/bin/sh
set -eu
printf "%s\\n" "\$1" >> ${os.quoted_path(trace)}
count=0
while IFS= read -r event; do
  if [ "\$event" = "\$1" ]; then
    count=\$((count + 1))
  fi
done < ${os.quoted_path(trace)}
case "\$1" in
ls-remote) failures=${fail_lookup} ;;
clone) failures=${fail_clone} ;;
*) failures=0 ;;
esac
if [ "\$count" -le "\$failures" ]; then
  if [ "\$1" = ls-remote ] && [ "${partial_lookup}" = true ]; then
    printf "deadbeef\\trefs/heads/thirdparty-macos-arm64\\n"
  fi
  echo "fatal: expected flush after ref listing" >&2
  exit 128
fi
exec ${os.quoted_path(real_git)} "\$@"
') or { panic(err) }
	os.chmod(wrapper, 0o755) or { panic(err) }
	// Log each requested delay alongside the Git attempts.
	bin_dir := os.join_path(root, 'bin')
	sleep := os.join_path(bin_dir, 'sleep')
	os.mkdir(bin_dir) or { panic(err) }
	os.write_file(sleep, '#!/bin/sh
set -eu
test "\$#" -eq 1
printf "sleep %s\\n" "\$1" >> ${os.quoted_path(trace)}
') or { panic(err) }
	os.chmod(sleep, 0o755) or { panic(err) }
	return BootstrapRetryFixture{
		root:   root
		remote: remote
		git:    wrapper
		trace:  trace
	}
}

fn (f BootstrapRetryFixture) run(target string) os.Result {
	return cmdexec.run_in_merged_with_env('make', ['-C', f.root, '--no-print-directory', target,
		'TCCOS=macos', 'TCCARCH=arm64', 'LINUX=0', 'VROOT=.', 'VCREPO=file://${f.remote}',
		'TCCREPO=file://${f.remote}', 'GIT=${f.git}'], '', {
		'PATH': os.join_path(f.root, 'bin') + os.path_delimiter + os.getenv('PATH')
	})
}

fn test_nonlinux_fresh_vc_retries_git_transport_failure() {
	if os.user_os() !in ['linux', 'macos'] {
		return
	}
	f := bootstrap_retry_git_fixture(0, 1, true, false)
	defer {
		os.rmdir_all(f.root) or {}
	}
	result := f.run('fresh_vc')
	assert result.exit_code == 0, result.output
	assert result.output.contains('fatal: expected flush after ref listing'), result.output
	assert os.read_file(f.trace)! == 'clone\nsleep 1\nclone\n'
	assert os.read_file(os.join_path(f.root, 'vc', 'v.c'))! == '/* bootstrap test */\n'
}

fn test_nonlinux_fresh_tcc_retries_lookup_and_clone() {
	if os.user_os() !in ['linux', 'macos'] {
		return
	}
	f := bootstrap_retry_git_fixture(1, 1, true, false)
	defer {
		os.rmdir_all(f.root) or {}
	}
	result := f.run('fresh_tcc')
	assert result.exit_code == 0, result.output
	assert result.output.contains('fatal: expected flush after ref listing'), result.output
	assert !result.output.contains('Pre-built TCC not available'), result.output
	assert os.read_file(f.trace)! == 'ls-remote\nsleep 1\nls-remote\nclone\nsleep 1\nclone\n'
	tcc := os.join_path(f.root, 'thirdparty', 'tcc')
	assert bootstrap_retry_checked(['git', '-C', tcc, 'branch', '--show-current']) == 'thirdparty-macos-arm64'
	assert bootstrap_retry_checked([os.join_path(tcc, 'tcc.exe'), '--version']) == 'test-tcc'
}

fn test_nonlinux_fresh_tcc_failed_lookup_does_not_select_fallback() {
	if os.user_os() !in ['linux', 'macos'] {
		return
	}
	f := bootstrap_retry_git_fixture(3, 0, true, false)
	defer {
		os.rmdir_all(f.root) or {}
	}
	result := f.run('fresh_tcc')
	assert result.exit_code != 0, result.output
	assert result.output.contains('fatal: expected flush after ref listing'), result.output
	assert !result.output.contains('Pre-built TCC not available'), result.output
	assert os.read_file(f.trace)! == 'ls-remote\nsleep 1\nls-remote\nsleep 2\nls-remote\n'
	assert !os.exists(os.join_path(f.root, 'thirdparty', 'tcc'))
}

fn test_nonlinux_fresh_tcc_successful_missing_branch_keeps_fallback() {
	if os.user_os() !in ['linux', 'macos'] {
		return
	}
	f := bootstrap_retry_git_fixture(1, 0, false, true)
	defer {
		os.rmdir_all(f.root) or {}
	}
	result := f.run('fresh_tcc')
	assert result.exit_code == 0, result.output
	assert result.output.contains('Pre-built TCC not available'), result.output
	assert os.read_file(f.trace)! == 'ls-remote\nsleep 1\nls-remote\nclone\n'
	assert bootstrap_retry_checked(['git', '-C', os.join_path(f.root, 'thirdparty', 'tcc'), 'branch',
		'--show-current']) == 'thirdparty-unknown-unknown'
}

fn test_nonlinux_fresh_vc_permanent_clone_failure_is_bounded() {
	if os.user_os() !in ['linux', 'macos'] {
		return
	}
	f := bootstrap_retry_git_fixture(0, 3, true, false)
	defer {
		os.rmdir_all(f.root) or {}
	}
	result := f.run('fresh_vc')
	assert result.exit_code != 0, result.output
	assert result.output.contains('fatal: expected flush after ref listing'), result.output
	assert os.read_file(f.trace)! == 'clone\nsleep 1\nclone\nsleep 2\nclone\n'
	assert !os.exists(os.join_path(f.root, 'vc'))
}

fn test_nonlinux_fresh_tcc_failed_partial_refs_are_not_accepted() {
	if os.user_os() !in ['linux', 'macos'] {
		return
	}
	f := bootstrap_retry_git_fixture(3, 0, true, true)
	defer {
		os.rmdir_all(f.root) or {}
	}
	result := f.run('fresh_tcc')
	assert result.exit_code != 0, result.output
	assert result.output.contains('fatal: expected flush after ref listing'), result.output
	assert !result.output.contains('Pre-built TCC not available'), result.output
	assert os.read_file(f.trace)! == 'ls-remote\nsleep 1\nls-remote\nsleep 2\nls-remote\n'
	assert !os.exists(os.join_path(f.root, 'thirdparty', 'tcc'))
}
