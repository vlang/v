module native_fixture

import crypto.sha256
import os
import os.filelock
import time

const exe_suffix = $if windows { '.exe' } $else { '' }

// run executes a native backend probe using one backend-specific build per test session.
pub fn run(backend string, compiler string, local_fallback string, args []string) os.Result {
	local_path := local_fallback.trim_string_right(exe_suffix) + exe_suffix
	defer {
		if local_path != local_fallback {
			os.rm(local_path) or {}
		}
	}
	mut command := args.clone()
	index := command.index(compiler)
	assert index >= 0
	command[index] = compiler_path(backend, compiler, local_path)
	return os.exec(command)
}

// compiler_path resolves the backend compiler before launching concurrent probes.
// Callers own the fallback executable at local_path, including its platform suffix.
pub fn compiler_path(backend string, compiler string, local_path string) string {
	session := os.vtmp_dir()
	mut shared_path := ''
	// The test runner cleans up the entire session once its workers finish.
	if os.base(session).starts_with('tsession_') {
		path := os.real_path(compiler)
		key := sha256.hexhash([path, backend, os.file_last_mod_unix(path).str(),
			os.file_size(path).str(), os.getenv('VFLAGS'), os.getenv('VOSARGS')].join('\n'))
		shared_path = os.join_path(session, 'native_fixture_${backend}_${key}${exe_suffix}')
	}
	if shared_path != '' && os.is_executable(shared_path) {
		return shared_path
	}
	if os.is_executable(local_path) {
		return local_path
	}
	// Asking the launcher for the backend first can trigger a full production build.
	return shared_native_fixture_compiler(backend, compiler, shared_path) or {
		build(backend, compiler, local_path)
		local_path
	}
}

fn shared_native_fixture_compiler(backend string, compiler string, shared_path string) ?string {
	if shared_path == '' {
		return none
	}
	// Lock a stable inode so waiting workers always synchronize with the publisher.
	mut lock_file := os.open_file('${shared_path}.lock', 'a') or {
		return none
	}
	lock_file.close()
	mut compiler_lock := filelock.new_file('${shared_path}.lock')
	if !compiler_lock.wait_acquire(5 * time.minute) {
		return none
	}
	stage := '${shared_path.trim_string_right(exe_suffix)}.stage.${os.getpid()}${exe_suffix}'
	defer {
		os.rm(stage) or {}
		compiler_lock.release()
	}
	if !os.is_executable(shared_path) {
		build(backend, compiler, stage)
		os.mv(stage, shared_path) or { panic(err) }
	}
	return shared_path
}

// build creates a test compiler with the requested backends at output.
pub fn build(backend string, compiler string, output string) {
	result := os.exec([compiler, '-gc', 'none', '-d', 'skip_fastc', '-compile-backend', backend,
		'-o', output, os.join_path(@VEXEROOT, 'cmd', 'v')])
	assert result.exit_code == 0, result.output
	assert os.is_executable(output), 'missing native fixture compiler ${output}'
}

// remove_stale_outputs removes the files named `<prefix><pid>` (with `.exe` on Windows) in
// `folder` whose process has ended. A test that names its output after its own pid calls it
// before it builds, because a run that `v test` kills at its time limit never reaches its
// cleanup. Folders, links, other names and files of processes that may still run are kept, and
// so is a file it cannot remove.
pub fn remove_stale_outputs(folder string, prefix string) {
	names := os.ls(folder) or { return }
	for name in names {
		if !name.starts_with(prefix) {
			continue
		}
		rest := name[prefix.len..]
		if !rest.ends_with(exe_suffix) {
			continue
		}
		digits := rest[..rest.len - exe_suffix.len]
		pid := digits.int()
		if pid.str() != digits {
			continue
		}
		path := os.join_path(folder, name)
		if os.is_link(path) || !os.is_file(path) {
			continue
		}
		if process_has_ended(pid) {
			os.rm(path) or {}
		}
	}
}
