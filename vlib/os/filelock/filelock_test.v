import os
import os.filelock
import time

const test_dir = os.join_path(os.vtmp_dir(), 'filelock_tests')

const helper_mode_env = 'V_FILELOCK_HELPER_MODE'
const helper_path_env = 'V_FILELOCK_HELPER_PATH'
const helper_lock_mode_env = 'V_FILELOCK_LOCK_MODE'
const helper_start_env = 'V_FILELOCK_START'
const helper_len_env = 'V_FILELOCK_LEN'
const helper_target_env = 'V_FILELOCK_TARGET'

fn testsuite_begin() {
	if os.getenv(helper_mode_env) != '' {
		run_helper_process()
	}
	os.mkdir_all(test_dir) or {}
}

fn testsuite_end() {
	os.rmdir_all(test_dir) or {}
}

fn run_helper_process() {
	path := os.getenv(helper_path_env)
	lock_mode := if os.getenv(helper_lock_mode_env) == 'shared' {
		filelock.LockMode.shared
	} else {
		filelock.LockMode.exclusive
	}
	start := os.getenv(helper_start_env).u64()
	len := os.getenv(helper_len_env).u64()
	sidecar := os.getenv(helper_target_env) == 'sidecar'
	mut file_lock := if sidecar {
		filelock.new(path)
	} else {
		filelock.new_file(path, filelock.LockOptions{
			mode:  lock_mode
			start: start
			len:   len
		})
	}
	match os.getenv(helper_mode_env) {
		'hold' {
			if sidecar {
				println('waiting')
				os.flush()
			}
			file_lock.acquire() or {
				eprintln(err.msg())
				exit(2)
			}
			println('locked')
			os.flush()
			// Keep the lock until the parent finishes its probes or closes stdin.
			_ = os.get_line()
			file_lock.release()
			exit(0)
		}
		'try' {
			exit(if file_lock.try_acquire() {
				file_lock.release()
				0
			} else {
				1
			})
		}
		else {
			exit(3)
		}
	}
}

fn helper_path(name string) string {
	return os.join_path(test_dir, name)
}

fn new_helper_process(path string, lock_mode filelock.LockMode, start u64, len u64, mode string, sidecar bool) &os.Process {
	mut p := os.new_process(os.executable())
	mut env := os.environ()
	env[helper_mode_env] = mode
	env[helper_path_env] = path
	env[helper_lock_mode_env] = lock_mode.str()
	env[helper_start_env] = start.str()
	env[helper_len_env] = len.str()
	env[helper_target_env] = if sidecar { 'sidecar' } else { 'file' }
	p.set_environment(env)
	p.set_redirect_stdio()
	return p
}

fn wait_for_output(mut p os.Process, marker string) {
	mut output := ''
	timer := time.new_stopwatch()
	for {
		if p.is_pending(.stdout) {
			output += p.stdout_read()
			if output.contains(marker) {
				return
			}
		}
		if !p.is_alive() || timer.elapsed() >= 500 * time.millisecond {
			break
		}
		time.sleep(time.millisecond)
	}
	if p.is_alive() {
		p.signal_kill()
	}
	p.wait()
	stderr := p.stderr_slurp().trim_space()
	p.close()
	assert false, 'helper failed to print `${marker}`; exit=${p.code} stdout="${output.trim_space()}" stderr="${stderr}"'
}

fn wait_for_lock(mut p os.Process) {
	wait_for_output(mut p, 'locked')
}

fn finish_holder(mut p os.Process) {
	if p.is_alive() {
		p.stdin_write('release\n')
	}
	p.wait()
	p.close()
}

fn try_lock_from_helper(path string, lock_mode filelock.LockMode, start u64, len u64) os.Result {
	mut p := new_helper_process(path, lock_mode, start, len, 'try', false)
	p.run()
	p.wait()
	stderr := p.stderr_slurp().trim_space()
	code := p.code
	p.close()
	return os.Result{
		exit_code: code
		output:    stderr
	}
}

fn test_flock() {
	lockfile := helper_path('test.lock')
	os.rm(lockfile) or {}
	mut l := filelock.new(lockfile)
	assert !os.exists(lockfile)
	l.acquire() or { panic(err) }
	assert os.exists(lockfile)
	l.release()
	assert !os.exists(lockfile)
}

fn test_flock_try() {
	lockfile := helper_path('test-try.lock')
	os.rm(lockfile) or {}
	mut l := filelock.new(lockfile)
	assert l.try_acquire()
	l.release()
	assert !os.exists(lockfile)
	assert l.try_acquire()
	assert os.exists(lockfile)
	l.release()
	assert l.try_acquire()
	l.release()
	assert !os.exists(lockfile)
}

fn test_existing_file_lock_range() {
	target := helper_path('existing-range.txt')
	os.write_file(target, '0123456789abcdef')!
	mut holder := new_helper_process(target, .exclusive, 0, 5, 'hold', false)
	holder.run()
	defer {
		finish_holder(mut holder)
	}
	wait_for_lock(mut holder)
	overlapping_probe := try_lock_from_helper(target, .exclusive, 0, 5)
	assert overlapping_probe.output == ''
	assert overlapping_probe.exit_code == 1
	disjoint_probe := try_lock_from_helper(target, .exclusive, 6, 5)
	assert disjoint_probe.output == ''
	assert disjoint_probe.exit_code == 0
	finish_holder(mut holder)
	assert holder.code == 0
	assert os.exists(target)
	assert os.read_file(target)! == '0123456789abcdef'
}

fn test_existing_file_lock_shared_mode() {
	target := helper_path('existing-shared.txt')
	os.write_file(target, '0123456789abcdef')!
	mut holder := new_helper_process(target, .shared, 0, 5, 'hold', false)
	holder.run()
	defer {
		finish_holder(mut holder)
	}
	wait_for_lock(mut holder)
	shared_probe := try_lock_from_helper(target, .shared, 0, 5)
	assert shared_probe.output == ''
	assert shared_probe.exit_code == 0
	exclusive_probe := try_lock_from_helper(target, .exclusive, 0, 5)
	assert exclusive_probe.output == ''
	assert exclusive_probe.exit_code == 1
	finish_holder(mut holder)
	assert holder.code == 0
	assert os.exists(target)
}

fn test_sidecar_waiter_does_not_lock_recreated_file() {
	$if windows {
		return
	}
	lockfile := helper_path('sidecar-race.lock')
	os.rm(lockfile) or {}
	mut holder := new_helper_process(lockfile, .exclusive, 0, 0, 'hold', true)
	holder.run()
	defer {
		finish_holder(mut holder)
	}
	wait_for_lock(mut holder)
	mut waiter := new_helper_process(lockfile, .exclusive, 0, 0, 'hold', true)
	waiter.run()
	defer {
		finish_holder(mut waiter)
	}
	wait_for_output(mut waiter, 'waiting')
	// The waiter is blocked on the current lock file. Releasing removes the name
	// before closing, so the waiter must reopen the path and take the new file.
	finish_holder(mut holder)
	assert holder.code == 0
	wait_for_lock(mut waiter)
	mut competitor := filelock.new(lockfile)
	assert !competitor.try_acquire(), 'two processes held the sidecar lock at once'
	assert os.exists(lockfile)
	finish_holder(mut waiter)
	assert waiter.code == 0
	assert !os.exists(lockfile)
	assert competitor.try_acquire()
	competitor.release()
}

fn test_sidecar_release_keeps_a_recreated_file() {
	$if windows {
		return
	}
	lockfile := helper_path('sidecar-replaced.lock')
	os.rm(lockfile) or {}
	mut held := filelock.new(lockfile)
	held.acquire() or { panic(err) }
	os.rm(lockfile)!
	os.write_file(lockfile, 'new owner')!
	assert held.release()
	assert os.read_file(lockfile)! == 'new owner'
}
