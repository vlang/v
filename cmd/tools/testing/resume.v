module testing

import crypto.sha256
import os
import sync

// A resume is a continuation of a CI run, not a cache valid across arbitrary
// source changes. The caller owns this directory and clears it on reset/success.
struct TestResume {
	path     string
	contents string
	passed   bool
}

// Claim the opt-in directory for this process. Test programs inherit the owner,
// so nested `v test` invocations cannot consume their parent's success records.
fn test_resume_dir() string {
	dir := os.getenv('VTEST_RESUME_DIR')
	if dir == '' {
		return ''
	}
	owner := os.getenv('VTEST_RESUME_OWNER')
	pid := os.getpid().str()
	if owner != '' && owner != pid {
		return ''
	}
	os.setenv('VTEST_RESUME_OWNER', pid, true)
	return os.abs_path(dir)
}

fn (ts &TestSession) prepare_test_resume_dir() ! {
	// Workers share this directory, so finish creating all components under one lock.
	ts.benchmark_mu.lock()
	defer {
		ts.benchmark_mu.unlock()
	}
	os.mkdir_all(ts.resume_dir)!
}

fn (ts &TestSession) can_resume_file(file string) bool {
	if ts.resume_dir == '' {
		return false
	}
	is_test_file := ts.will_compile && ts.exec_mode == .compile_and_run
		&& (file.ends_with('_test.v') || file.ends_with('_test.c.v')
			|| file.ends_with('_test.js.v'))
	return is_test_file || ts.vargs.split(' ').any(it in ['vet', 'fmt'])
}

fn (ts &TestSession) test_resume(file string) !TestResume {
	if !ts.can_resume_file(file) {
		return TestResume{}
	}
	ts.prepare_test_resume_dir()!
	return ts.read_test_resume(file, os.read_file(file)!)
}

// already_passed reports whether the progress of an earlier run has a success record for `file`.
// It writes nothing. The worker reports the records that cannot be read.
fn (ts &TestSession) already_passed(file string) bool {
	if !ts.can_resume_file(file) {
		return false
	}
	source := os.read_file(file) or { return false }
	resume := ts.read_test_resume(file, source) or { return false }
	return resume.passed
}

fn (ts &TestSession) read_test_resume(file string, source string) !TestResume {
	// Separate files and compiler options, including function filters. Hash the
	// test source too, so editing a previously successful test makes it pending.
	// A seeded session is a separate context: its records must not mark a run with
	// another seed as passed.
	mut context := [
		os.real_path(ts.vexe),
		ts.vargs,
		ts.custom_defines.str(),
		os.getenv('VFLAGS'),
		os.getenv('VTEST_ONLY_FN'),
		file,
	].str()
	seed_record := if ts.seed != 0 { 'seed: ${ts.seed}\n' } else { '' }
	if ts.seed != 0 {
		context += '\nseed: ${ts.seed}'
	}
	path := os.join_path(ts.resume_dir, sha256.hexhash(context) + '.ok')
	contents := 'vtest-resume-v1\n${file}\n${sha256.hexhash(source)}\n${seed_record}'
	mut passed := false
	if os.exists(path) {
		if !os.is_file(path) {
			return error('test progress path is not a file: ${path}')
		}
		passed = os.read_file(path)! == contents
	}
	return TestResume{
		path:     path
		contents: contents
		passed:   passed
	}
}

fn (r TestResume) save() ! {
	if r.path == '' {
		return
	}
	os.mkdir_all(os.dir(r.path))!
	// Each worker owns a different temporary directory. Replace the record only after
	// the complete success record is written, keeping interrupted writes harmless.
	tmp_dir := '${r.path}.${os.getpid()}.${sync.thread_id().hex()}.tmp'
	os.mkdir(tmp_dir, mode: 0o700)!
	defer {
		os.rmdir_all(tmp_dir) or {}
	}
	tmp_path := os.join_path(tmp_dir, 'progress')
	os.write_file(tmp_path, r.contents)!
	// An edited test rewrites its record at the same path. A refused replacement leaves
	// the previous record in place, so a failed save never removes a record.
	replace_record(tmp_path, r.path)!
}

fn (mut ts TestSession) fail_test_resume(err IError, cmd string, mtc MessageThreadContext) {
	ts.benchmark_fail()
	ts.add_failed_test(mtc.file, cmd)
	ts.append_message(.fail, 'Could not update test progress for ${mtc.file}: ${err}', mtc)
}
