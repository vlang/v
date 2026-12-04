module native_fixture

import crypto.sha256
import os
import os.filelock
import time

const exe_suffix = $if windows { '.exe' } $else { '' }

// run executes a native backend probe with the supplied compiler.
// Reduced bootstrap compilers build a fallback once per test session.
pub fn run(backend string, compiler string, local_fallback string, args []string) os.Result {
	session := os.vtmp_dir()
	mut shared_path := ''
	local_path := local_fallback.trim_string_right(exe_suffix) + exe_suffix
	defer {
		if local_path != local_fallback {
			os.rm(local_path) or {}
		}
	}
	// The test runner cleans up the entire session once its workers finish.
	if os.base(session).starts_with('tsession_') {
		path := os.real_path(compiler)
		key := sha256.hexhash([path, backend, os.file_last_mod_unix(path).str(),
			os.file_size(path).str(), os.getenv('VFLAGS'), os.getenv('VOSARGS')].join('\n'))
		shared_path = os.join_path(session, 'native_fixture_${backend}_${key}${exe_suffix}')
	}
	mut command := args.clone()
	index := command.index(compiler)
	assert index >= 0
	if shared_path != '' && os.is_executable(shared_path) {
		command[index] = shared_path
	} else if os.is_executable(local_path) {
		command[index] = local_path
	} else {
		result := os.exec(command)
		message := result.output.to_lower()
		missing := message.contains('${backend} support is not compiled into this executable')
			|| (backend == 'amd64' && message.contains('x64 support is not compiled into this executable'))
		if result.exit_code == 0 || !missing {
			return result
		}
		command[index] = shared_native_fixture_compiler(backend, compiler, shared_path) or {
			build_native_fixture_compiler(backend, compiler, local_path)
			local_path
		}
	}
	return os.exec(command)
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
		build_native_fixture_compiler(backend, compiler, stage)
		os.mv(stage, shared_path) or { panic(err) }
	}
	return shared_path
}

fn build_native_fixture_compiler(backend string, compiler string, output string) {
	build := os.exec([compiler, '-gc', 'none', '-d', 'skip_fastc', '-compile-backend', backend,
		'-o', output, os.join_path(@VEXEROOT, 'cmd', 'v')])
	assert build.exit_code == 0, build.output
	assert os.is_executable(output), 'missing native fixture compiler ${output}'
}
