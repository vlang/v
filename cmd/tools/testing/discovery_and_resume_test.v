module testing

import os
import rand
import runtime
import sync.pool
import time
import v.build_constraint
import v.pref

fn test_shared_v_preparation_excludes_matching_resume_records() ! {
	root := os.join_path(os.temp_dir(), 'vtest-resume-shared-${rand.ulid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	const_source := "const compiler_args = ['-gc', 'none', '-d', 'ownership', 'v.v']\n"
	mut files := []string{}
	for name in ['a_test.v', 'b_test.v', 'c_test.v'] {
		file := os.join_path(root, name)
		os.write_file(file, const_source)!
		files << os.real_path(file)
	}
	ts := TestSession{
		vexe:         os.executable()
		vroot:        root
		will_compile: true
		exec_mode:    .compile_and_run
		resume_dir:   os.join_path(root, 'progress')
	}
	initial_plain, initial_ownership := ts.shared_v_compilers_to_build(files, true, true)
	assert initial_plain && initial_ownership
	assert !os.exists(ts.resume_dir)
	for file in files[..2] {
		resume := ts.test_resume(file)!
		resume.save()!
	}
	resumed_plain, resumed_ownership := ts.shared_v_compilers_to_build(files, true, true)
	assert !resumed_plain && !resumed_ownership

	os.write_file(files[0], const_source + '// edited since the success record was saved\n')!
	edited_plain, edited_ownership := ts.shared_v_compilers_to_build(files, true, true)
	assert edited_plain && edited_ownership
}

fn test_resume_records_only_matching_files_and_options() ! {
	root := os.join_path(os.temp_dir(), 'vtest-resume-${rand.ulid()}')
	os.mkdir_all(root)!
	defer {
		os.rmdir_all(root) or {}
	}
	mut ts := TestSession{
		vexe:         os.executable()
		will_compile: true
		exec_mode:    .compile_and_run
		resume_dir:   os.join_path(root, 'progress')
	}
	for name in ['a_test.v', 'b_test.c.v', 'c_test.js.v'] {
		file := os.join_path(root, name)
		os.write_file(file, 'fn test_ok() {}\n')!
		pending := ts.test_resume(file)!
		assert !pending.passed
		pending.save()!
		passed := ts.test_resume(file)!
		assert passed.passed
		assert os.read_file(passed.path)!.contains(file)
		os.write_file(file, 'fn test_changed() {}\n')!
		changed := ts.test_resume(file)!
		assert !changed.passed
		changed.save()!
		ts.vargs = '-d other_configuration'
		other_options := ts.test_resume(file)!
		assert !other_options.passed
		assert other_options.path != changed.path
		ts.vargs = ''
	}
	file := os.join_path(root, 'a_test.v')
	ts.exec_mode = .compile
	compile_only := ts.test_resume(file)!
	assert compile_only.path == ''
	ts.exec_mode = .compile_and_run
	ts.resume_dir = ''
	disabled := ts.test_resume(file)!
	assert disabled.path == ''
}

fn test_resume_records_vet_and_fmt_source_checks() ! {
	root := os.join_path(os.temp_dir(), 'vtest-resume-source-${rand.ulid()}')
	os.mkdir_all(root)!
	defer {
		os.rmdir_all(root) or {}
	}
	file := os.join_path(root, 'source.v')
	os.write_file(file, 'fn main() {}\n')!
	mut ts := TestSession{
		vexe:       os.executable()
		resume_dir: os.join_path(root, 'progress')
		vargs:      'vet'
	}
	vet := ts.test_resume(file)!
	assert vet.path != ''
	assert !vet.passed
	vet.save()!
	assert ts.test_resume(file)!.passed

	ts.vargs = 'fmt -inprocess -verify'
	fmt := ts.test_resume(file)!
	assert fmt.path != vet.path
	assert !fmt.passed
	fmt.save()!
	assert ts.test_resume(file)!.passed

	os.write_file(file, 'fn changed() {}\n')!
	assert !ts.test_resume(file)!.passed
}

fn test_resume_invalid_records_and_write_errors() ! {
	root := os.join_path(os.temp_dir(), 'vtest-resume-${rand.ulid()}')
	os.mkdir_all(root)!
	defer {
		os.rmdir_all(root) or {}
	}
	file := os.join_path(root, 'a_test.v')
	os.write_file(file, 'fn test_ok() {}\n')!
	ts := TestSession{
		vexe:         os.executable()
		will_compile: true
		exec_mode:    .compile_and_run
		resume_dir:   root
	}
	pending := ts.test_resume(file)!
	os.write_file(pending.path, 'vtest-resume-v1\n')!
	invalid := ts.test_resume(file)!
	assert !invalid.passed
	invalid.save()!
	passed := ts.test_resume(file)!
	assert passed.passed
	os.rm(pending.path)!
	// A directory at the marker path must be an error, not a successful test.
	os.mkdir(pending.path)!
	if _ := ts.test_resume(file) {
		assert false, 'checkpoint read errors must propagate'
	}
	bad := TestResume{
		path:     os.join_path(file, 'cannot-write.ok')
		contents: 'success'
	}
	bad.save() or { return }
	assert false, 'checkpoint write errors must propagate'
}

fn test_resume_owner_excludes_nested_test_runners() {
	old_dir := os.getenv_opt('VTEST_RESUME_DIR')
	old_owner := os.getenv_opt('VTEST_RESUME_OWNER')
	defer {
		if value := old_dir {
			os.setenv('VTEST_RESUME_DIR', value, true)
		} else {
			os.unsetenv('VTEST_RESUME_DIR')
		}
		if value := old_owner {
			os.setenv('VTEST_RESUME_OWNER', value, true)
		} else {
			os.unsetenv('VTEST_RESUME_OWNER')
		}
	}
	os.setenv('VTEST_RESUME_DIR', os.temp_dir(), true)
	os.setenv('VTEST_RESUME_OWNER', 'another-process', true)
	assert test_resume_dir() == ''
	os.unsetenv('VTEST_RESUME_OWNER')
	assert test_resume_dir() == os.abs_path(os.temp_dir())
	assert os.getenv('VTEST_RESUME_OWNER') == os.getpid().str()
	// A second session in the same process may use the same directory.
	assert test_resume_dir() == os.abs_path(os.temp_dir())
}

fn test_resume_failed_replacement_keeps_the_previous_contents() ! {
	root := os.join_path(os.temp_dir(), 'vtest-resume-missing-${rand.ulid()}')
	os.mkdir_all(root)!
	defer {
		os.rmdir_all(root) or {}
	}
	destination := os.join_path(root, 'progress')
	os.write_file(destination, 'previous record')!
	mut refused := false
	replace_record(os.join_path(root, 'missing'), destination) or { refused = true }
	assert refused
	assert os.read_file(destination)! == 'previous record'
}

fn save_resume_after_release(ts &TestSession, file string, ready chan bool, start chan bool) string {
	ready <- true
	_ = <-start
	resume := ts.test_resume(file) or { return err.msg() }
	resume.save() or { return err.msg() }
	return ''
}

fn test_resume_parallel_workers_create_shared_progress_directory() ! {
	root := os.join_path(os.temp_dir(), 'vtest-resume-parallel-${rand.ulid()}')
	os.mkdir_all(root)!
	defer {
		os.rmdir_all(root) or {}
	}
	mut files := []string{}
	for worker in 0 .. 16 {
		file := os.join_path(root, '${worker}_test.v')
		os.write_file(file, 'fn test_ok() {}\n')!
		files << file
	}
	for round in 0 .. 8 {
		ts := TestSession{
			vexe:         os.executable()
			will_compile: true
			exec_mode:    .compile_and_run
			resume_dir:   os.join_path(root, '${round}', 'nested', 'progress')
		}
		ready := chan bool{cap: 16}
		start := chan bool{}
		mut workers := []thread string{}
		for file in files {
			workers << spawn save_resume_after_release(&ts, file, ready, start)
		}
		for _ in files {
			assert <-ready
		}
		start.close()
		for result in workers.wait() {
			assert result == '', result
		}
		for file in files {
			resume := ts.test_resume(file)!
			assert resume.passed
			assert os.read_file(resume.path)! == resume.contents
		}
	}
}

fn test_resume_directory_setup_errors_keep_the_existing_file() ! {
	root := os.join_path(os.temp_dir(), 'vtest-resume-blocked-${rand.ulid()}')
	os.mkdir_all(root)!
	defer {
		os.rmdir_all(root) or {}
	}
	file := os.join_path(root, 'a_test.v')
	os.write_file(file, 'fn test_ok() {}\n')!
	blocker := os.join_path(root, 'blocked')
	os.write_file(blocker, 'keep this file')!
	ts := TestSession{
		vexe:         os.executable()
		will_compile: true
		exec_mode:    .compile_and_run
		resume_dir:   os.join_path(blocker, 'progress')
	}
	mut rejected := false
	if resume := ts.test_resume(file) {
		resume.save() or { rejected = true }
	} else {
		rejected = true
	}
	assert rejected, 'a file blocking the progress directory must remain an error'
	assert os.read_file(blocker)! == 'keep this file'
}

// hold_record_open opens `path` as a reader does, reports on `opened` whether it could,
// and releases the record after `delay`. The handle is owned by this thread alone.
fn hold_record_open(path string, delay time.Duration, opened chan bool) {
	mut held := os.open(path) or {
		opened <- false
		return
	}
	opened <- true
	time.sleep(delay)
	held.close()
}

// A reader that holds the record open only briefly must not fail the save on Windows.
fn test_resume_replacement_waits_out_a_brief_reader() ! {
	$if windows {
		root := os.join_path(os.temp_dir(), 'vtest-resume-brief-${rand.ulid()}')
		os.mkdir_all(root)!
		defer {
			os.rmdir_all(root) or {}
		}
		file := os.join_path(root, 'a_test.v')
		os.write_file(file, 'fn test_ok() {}\n')!
		ts := TestSession{
			vexe:         os.executable()
			will_compile: true
			exec_mode:    .compile_and_run
			resume_dir:   os.join_path(root, 'progress')
		}
		first := ts.test_resume(file)!
		first.save()!
		os.write_file(file, 'fn test_changed() {}\n')!
		changed := ts.test_resume(file)!
		opened := chan bool{cap: 1}
		reader := spawn hold_record_open(first.path, 100 * time.millisecond, opened)
		assert <-opened, 'the brief reader could not open the record'
		changed.save()!
		reader.wait()
		assert os.read_file(first.path)! == changed.contents
	}
}

// On Windows a record that another process holds open without delete sharing cannot be
// replaced. The save must fail and leave the previous record exactly as it was.
fn test_resume_refused_replacement_keeps_the_previous_record() ! {
	$if windows {
		root := os.join_path(os.temp_dir(), 'vtest-resume-replace-${rand.ulid()}')
		os.mkdir_all(root)!
		defer {
			os.rmdir_all(root) or {}
		}
		file := os.join_path(root, 'a_test.v')
		os.write_file(file, 'fn test_ok() {}\n')!
		ts := TestSession{
			vexe:         os.executable()
			will_compile: true
			exec_mode:    .compile_and_run
			resume_dir:   os.join_path(root, 'progress')
		}
		first := ts.test_resume(file)!
		first.save()!
		previous := os.read_file(first.path)!
		os.write_file(file, 'fn test_changed() {}\n')!
		changed := ts.test_resume(file)!
		mut held := os.open(first.path)!
		mut refused := false
		changed.save() or { refused = true }
		held.close()
		assert refused, 'a replacement of a record held open must be refused'
		assert os.read_file(first.path)! == previous
		changed.save()!
		assert os.read_file(first.path)! == changed.contents
	}
}

fn test_details_preserve_directives_and_cache_settings() {
	cases := {
		'':                                                     TestDetails{}
		'fn test_plain() {}':                                   TestDetails{}
		' // vtest retry: 3':                                   TestDetails{}
		"args := ['-nocache']":                                 TestDetails{ own_cache: true }
		"os.getenv('V3CACHE')":                                 TestDetails{ own_cache: true }
		'// vtest retry: 2\n// vtest retry: 4':                 TestDetails{ retry: 4 }
		'// vtest flaky: true\r// vtest hide_retries':          TestDetails{ flaky: true, hide_retries: true }
		'// vtest vflags: -w\n// vtest vflags:':                TestDetails{}
		'\r\n// vtest build: linux\r\n\r// vtest build: macos': TestDetails{ vbuild: 'macos', vbuild_line: 4 }
		'// vtest vflags: -nocache':                            TestDetails{ vflags: '-nocache', own_cache: true }
	}
	for source, expected in cases {
		assert test_details_from_source(source) == expected, source
	}
}

fn test_unit_details_use_only_the_first_file_of_each_planned_unit() {
	mut ts := TestSession{}
	mut files := []string{}
	mut sources := map[string]string{}
	for i in 0 .. 10 {
		file := 'case_${i}_test.v'
		files << file
		sources[file] = '// vtest vflags: -w\n// vtest retry: ${i + 1}\n'
	}
	ts.plan_unit_details([files.join('\n')], sources)
	assert ts.unit_details.len == 1
	assert ts.unit_details[files[0]].vflags == '-w'
	assert ts.unit_details[files[0]].retry == 1
	ts.plan_unit_details(files, sources)
	for i, file in files {
		assert ts.unit_details[file].retry == i + 1
	}
	ts.plan_unit_details(files, {
		files[1]: ''
	})
	assert ts.unit_details.len == 1
	assert files[1] in ts.unit_details
	assert ts.unit_details[files[1]] == TestDetails{}
	ts.plan_unit_details(files, map[string]string{})
	assert ts.unit_details.len == 0
}

fn test_scan_test_build_inputs_finds_only_possible_shared_compiler_users() {
	root := os.join_path(os.vtmp_dir(), 'test_build_inputs_${os.getpid()}')
	os.mkdir(root)!
	defer { os.rmdir_all(root) or {} }
	ordinary := os.join_path(root, 'ordinary_test.v')
	builder := os.join_path(root, 'builder_test.v')
	missing := os.join_path(root, 'missing_test.v')
	os.write_file(ordinary, '// vtest build: present_python?\nfn test_ordinary() {}\n')!
	os.write_file(builder, "// vtest build: linux\nconst entry = 'v.v'\n")!
	files := [ordinary, missing, builder]
	inputs := scan_test_build_inputs(files, find_shared_v3: true, remember_sources: true)
	assert inputs.constraints == ['present_python?', 'linux']
	assert inputs.shared_v_candidates == [builder]
	assert inputs.sources.len == 2
	assert inputs.sources[ordinary].contains('test_ordinary')
	assert missing !in inputs.sources
	constraints_only := scan_test_build_inputs(files)
	assert constraints_only.constraints == inputs.constraints
	assert constraints_only.shared_v_candidates.len == 0
	assert constraints_only.sources.len == 0
	reused := scan_test_build_inputs(files,
		find_shared_v3:   true
		remember_sources: true
		sources:          {
			ordinary: '// vtest build: present_node?\n'
			builder:  ''
		}
	)
	assert reused.constraints == ['present_node?']
	assert reused.shared_v_candidates.len == 0
	assert reused.sources[builder] == ''
	assert missing !in reused.sources
}

fn test_ownership_flags_trigger_the_same_compiler_warmup_as_autofree() {
	// The json2 document test passes -ownership after its GC flags.
	for flag in ['-ownership', '--ownership', '-downership', '-autofree'] {
		assert test_file_starts_autofree_compiler("fn test_doc() { _ = os.exec([@VEXE, '-gc', 'none', '${flag}', 'run', source]) }")
		assert test_file_starts_autofree_compiler('fn test_doc() { _ = os.exec([@VEXE, "${flag}", "run", source]) }')
	}
	assert !test_file_starts_autofree_compiler("fn test_flag() { assert flag == '-ownership' }")
}

fn test_autofree_warmup_uses_only_selected_runnable_files() {
	probe := "fn test_probe() { _ = os.exec([@VEXE, '-autofree', 'probe.v']) }"
	sources := {
		'ordinary_test.v': 'fn test_ordinary() {}'
		'skipped_test.v':  probe
		'disabled_test.v': '// vtest build: true\n// vtest build: false\n' + probe
		'optional_test.v': '// vtest build: enabled?\n' + probe
		'selected_test.v': probe
	}
	mut session := TestSession{
		skip_files:        [os.real_path('skipped_test.v')]
		build_environment: build_constraint.new_environment([], [])
	}
	// Shard sources can include files that VTEST_ONLY removed from the run.
	files := ['ordinary_test.v', 'skipped_test.v', 'disabled_test.v', 'optional_test.v']
	inputs := scan_test_build_inputs(files, find_autofree: true, sources: sources)
	assert inputs.autofree_candidates.len == 3
	assert !session.needs_autofree_compiler(inputs.autofree_candidates)
	session.build_environment = build_constraint.new_environment([], ['enabled'])
	assert session.needs_autofree_compiler(inputs.autofree_candidates)
	selected := scan_test_build_inputs(['selected_test.v'], find_autofree: true, sources: sources)
	assert session.needs_autofree_compiler(selected.autofree_candidates)
	assert scan_test_build_inputs(files, sources: sources).autofree_candidates.len == 0
}

fn test_shared_v_preparation_requires_two_unskipped_candidates() {
	root := os.join_path(os.vtmp_dir(), 'shared_v_builders_${os.getpid()}')
	os.mkdir(root)!
	defer { os.rmdir_all(root) or {} }
	plain := os.join_path(root, 'plain_test.v')
	first_ownership := os.join_path(root, 'first_ownership_test.v')
	second_ownership := os.join_path(root, 'second_ownership_test.v')
	os.write_file(plain, "const compiler_args = ['-gc', 'none', 'v.v']")!
	for path in [first_ownership, second_ownership] {
		os.write_file(path, "const compiler_args = ['-gc', 'none', '-d', 'ownership', 'v.v']")!
	}
	files := [plain, first_ownership, second_ownership]
	mut session := TestSession{
		vroot: root
	}
	build_plain, build_ownership := session.shared_v_compilers_to_build(files, true, true)
	assert build_plain
	assert build_ownership
	plain_when_supplied, only_ownership := session.shared_v_compilers_to_build(files, false, true)
	assert !plain_when_supplied
	assert only_ownership
	only_plain, ownership_when_supplied := session.shared_v_compilers_to_build(files, true, false)
	assert only_plain
	assert !ownership_when_supplied
	session.skip_files = [os.real_path(first_ownership), os.real_path(second_ownership)]
	plain_after_skips, ownership_after_skips := session.shared_v_compilers_to_build(files, true, true)
	assert !plain_after_skips
	assert !ownership_after_skips
}

fn test_shared_v_preparation_respects_build_constraints() {
	root := os.join_path(os.vtmp_dir(), 'shared_v_constraints_${os.getpid()}')
	os.mkdir(root)!
	defer { os.rmdir_all(root) or {} }
	mut files := []string{}
	for name, constraints in {
		'optional':  '// vtest build: false\n// vtest build: sharing_enabled?'
		'disabled':  '// vtest build: sharing_enabled?\n// vtest build: false'
		'malformed': '// vtest build: ('
		'cleared':   '// vtest build: false\n// vtest build:'
	} {
		path := os.join_path(root, '${name}_test.v')
		os.write_file(path, "${constraints}\nconst compiler_args = ['-gc', 'none', '-d', 'ownership', 'v.v']\n")!
		files << path
	}
	mut session := TestSession{
		vroot:             root
		build_environment: build_constraint.new_environment([], [])
	}
	default_plain, default_ownership := session.shared_v_compilers_to_build(files, true, true)
	assert !default_plain
	assert !default_ownership
	session.build_environment = build_constraint.new_environment([], ['sharing_enabled'])
	enabled_plain, enabled_ownership := session.shared_v_compilers_to_build(files, true, true)
	assert enabled_plain
	assert enabled_ownership
}

fn test_should_retry_execution() {
	assert should_retry_execution(os.Result{
		exit_code: -1
		output:    'exec("test") failed'
	})
	assert should_retry_execution(os.Result{
		exit_code: 8
		output:    'exec failed (CreateProcess) with code 8: Not enough memory resources.'
	})
	assert should_retry_execution(os.Result{
		exit_code: 1
	})
	assert !should_retry_execution(os.Result{
		exit_code: 1
		output:    'test assertion failed'
	})
	assert !should_retry_execution(os.Result{
		exit_code: -1
		output:    'child crashed'
	})
}

fn test_add_automatic_execution_retry() {
	mut details := TestDetails{
		retry: 2
	}
	add_automatic_execution_retry(mut details, os.Result{
		exit_code: -1
		output:    'exec("test") failed'
	})
	assert details.retry == 3
	add_automatic_execution_retry(mut details, os.Result{
		exit_code: 1
		output:    'test assertion failed'
	})
	assert details.retry == 3
}

fn test_automatic_test_jobs_respects_memory_and_cpu_limits() {
	assert automatic_test_jobs(18, u64(128) * 1024 * 1024 * 1024, 0) == 18
	assert automatic_test_jobs(18, u64(32) * 1024 * 1024 * 1024, 0) == 16
	assert automatic_test_jobs(10, u64(16) * 1024 * 1024 * 1024, 0) == 8
	assert automatic_test_jobs(18, u64(8) * 1024 * 1024 * 1024, 0) == 4
	assert automatic_test_jobs(18, u64(3) * 1024 * 1024 * 1024, 0) == 1
	assert automatic_test_jobs(2, u64(128) * 1024 * 1024 * 1024, 0) == 2
	assert automatic_test_jobs(0, 0, 0) == 1
}

fn test_automatic_test_jobs_preserves_vjobs_override() {
	assert automatic_test_jobs(18, u64(16) * 1024 * 1024 * 1024, 7) == 7
}

fn test_noncompiling_test_sessions_use_cpu_jobs() {
	assert test_session_jobs(false, 18, u64(8) * 1024 * 1024 * 1024, 0) == 18
	assert test_session_jobs(false, 7, u64(8) * 1024 * 1024 * 1024, 7) == 7
	assert test_session_jobs(true, 18, u64(8) * 1024 * 1024 * 1024, 0) == 4
}

fn test_decode_mountinfo_path() {
	assert decode_mountinfo_path(r'/docker/my\040container') == '/docker/my container'
	assert decode_mountinfo_path(r'/docker/my\134container') == r'/docker/my\container'
}

fn test_cgroup_v2_memory_limit_uses_parent_limit() {
	mount_point := os.join_path(os.vtmp_dir(), 'testing_cgroup_memory_limit_${os.getpid()}')
	defer {
		os.rmdir_all(mount_point) or {}
	}
	os.mkdir_all(os.join_path(mount_point, 'container', 'work'))!
	os.write_file(os.join_path(mount_point, 'container', 'memory.max'), '8589934592')!
	os.write_file(os.join_path(mount_point, 'container', 'work', 'memory.max'), 'max')!
	cgroups := '0::/container/work'
	mountinfo := '36 25 0:32 / ${mount_point} rw,nosuid,nodev,noexec,relatime - cgroup2 cgroup rw'
	assert cgroup_memory_limit_from_contents(cgroups, mountinfo)! == u64(8) * 1024 * 1024 * 1024
}

fn test_cgroup_memory_limit_preserves_colons_in_paths() {
	$if windows {
		// Colons are reserved in Windows file names, so this Unix cgroup path cannot be created.
		return
	}
	mount_point := os.join_path(os.vtmp_dir(), 'testing_cgroup_memory_limit_${os.getpid()}')
	defer {
		os.rmdir_all(mount_point) or {}
	}
	os.mkdir_all(os.join_path(mount_point, 'container:team'))!
	os.write_file(os.join_path(mount_point, 'container:team', 'memory.max'), '8589934592')!
	cgroups := '0::/container:team'
	mountinfo := '36 25 0:32 / ${mount_point} rw,nosuid,nodev,noexec,relatime - cgroup2 cgroup rw'
	assert cgroup_memory_limit_from_contents(cgroups, mountinfo)! == u64(8) * 1024 * 1024 * 1024
}

fn test_cgroup_v1_memory_limit_is_used() {
	mount_point := os.join_path(os.vtmp_dir(), 'testing_cgroup_memory_limit_${os.getpid()}')
	defer {
		os.rmdir_all(mount_point) or {}
	}
	os.mkdir_all(os.join_path(mount_point, 'docker', 'container'))!
	os.write_file(os.join_path(mount_point, 'docker', 'container', 'memory.limit_in_bytes'), '8589934592')!
	cgroups := '5:memory:/docker/container'
	mountinfo := '29 23 0:26 / ${mount_point} rw,relatime - cgroup cgroup rw,memory'
	assert cgroup_memory_limit_from_contents(cgroups, mountinfo)! == u64(8) * 1024 * 1024 * 1024
}

fn test_cgroup_v1_memory_limit_is_preferred_on_hybrid_hosts() {
	test_root := os.join_path(os.vtmp_dir(), 'testing_cgroup_memory_limit_${os.getpid()}')
	v1_mount_point := os.join_path(test_root, 'v1')
	v2_mount_point := os.join_path(test_root, 'v2')
	defer {
		os.rmdir_all(test_root) or {}
	}
	os.mkdir_all(os.join_path(v1_mount_point, 'container'))!
	os.mkdir_all(os.join_path(v2_mount_point, 'container'))!
	os.write_file(os.join_path(v1_mount_point, 'container', 'memory.limit_in_bytes'), '8589934592')!
	cgroups := '0::/container\n5:memory:/container'
	v2_mount := '36 25 0:32 / ${v2_mount_point} rw,nosuid,nodev,noexec,relatime'
	v1_mount := '29 23 0:26 / ${v1_mount_point} rw,relatime'
	mountinfo := '${v2_mount} - cgroup2 cgroup rw\n${v1_mount} - cgroup cgroup rw,memory'
	assert cgroup_memory_limit_from_contents(cgroups, mountinfo)! == u64(8) * 1024 * 1024 * 1024
}

fn test_cgroup_namespace_relative_path_uses_non_root_mount() {
	mount_point := os.join_path(os.vtmp_dir(), 'testing_cgroup_memory_limit_${os.getpid()}')
	defer {
		os.rmdir_all(mount_point) or {}
	}
	os.mkdir_all(mount_point)!
	os.write_file(os.join_path(mount_point, 'memory.max'), '8589934592')!
	cgroups := '0::/'
	mountinfo := '36 25 0:32 /docker/container ${mount_point} rw,nosuid,nodev,noexec,relatime - cgroup2 cgroup rw'
	assert cgroup_memory_limit_from_contents(cgroups, mountinfo)! == u64(8) * 1024 * 1024 * 1024
}

fn test_cgroup_memory_limit_decodes_mountinfo_paths() {
	mount_point := os.join_path(os.vtmp_dir(), 'testing cgroup memory limit ${os.getpid()}')
	defer {
		os.rmdir_all(mount_point) or {}
	}
	os.mkdir_all(os.join_path(mount_point, 'work'))!
	os.write_file(os.join_path(mount_point, 'work', 'memory.max'), '8589934592')!
	cgroups := '0::/docker container/work'
	escaped_mount_root := r'/docker\040container'
	escaped_mount_point := mount_point.replace(' ', r'\040')
	mountinfo := '36 25 0:32 ${escaped_mount_root} ${escaped_mount_point} rw,nosuid,nodev,noexec,relatime - cgroup2 cgroup rw'
	assert cgroup_memory_limit_from_contents(cgroups, mountinfo)! == u64(8) * 1024 * 1024 * 1024
}

fn test_effective_test_memory_uses_lower_cgroup_limit() {
	physical_memory := u64(32) * 1024 * 1024 * 1024
	cgroup_memory_limit := u64(8) * 1024 * 1024 * 1024
	assert effective_test_memory(physical_memory, cgroup_memory_limit) == cgroup_memory_limit
	assert effective_test_memory(cgroup_memory_limit, physical_memory) == cgroup_memory_limit
}

fn test_mem_available_bytes_from_meminfo_reads_linux_available_memory() {
	contents := 'MemTotal:       32000000 kB\nMemFree:         4000000 kB\nMemAvailable:    8000000 kB\n'
	available := mem_available_bytes_from_meminfo(contents) or { panic('MemAvailable missing') }
	assert available == u64(8000000) * 1024
	zero := mem_available_bytes_from_meminfo('MemAvailable: 0 kB\n') or { panic('MemAvailable zero missing') }
	assert zero == 0
	assert mem_available_bytes_from_meminfo('MemTotal: 1000 kB\n') == none
	assert mem_available_bytes_from_meminfo('MemAvailable: nope kB\n') == none
}

fn test_capped_test_memory_uses_available_memory_when_it_is_lower() {
	total := u64(32) * 1024 * 1024 * 1024
	available := u64(8) * 1024 * 1024 * 1024
	cgroup := u64(16) * 1024 * 1024 * 1024
	assert capped_test_memory(total, available) == available
	assert capped_test_memory(total, total + available) == total
	assert capped_test_memory(total, none) == total
	assert capped_test_memory(total, u64(0)) == 0
	assert capped_test_memory(effective_test_memory(total, cgroup), available) == available
	assert automatic_test_jobs(18, capped_test_memory(total, available), 0) == 4
	assert automatic_test_jobs(18, capped_test_memory(total, u64(0)), 0) == 1
	assert automatic_test_jobs(18, total, 0) == 16
}

fn test_memory_budget_uses_the_lowest_of_physical_cgroup_and_available_memory() {
	physical := 32 * gib
	assert test_memory_budget(physical, none, none) == physical
	assert test_memory_budget(physical, 16 * gib, none) == 16 * gib
	assert test_memory_budget(physical, none, 8 * gib) == 8 * gib
	assert test_memory_budget(physical, 16 * gib, 8 * gib) == 8 * gib
	assert test_memory_budget(physical, 4 * gib, 8 * gib) == 4 * gib
	assert test_memory_budget(physical, 64 * gib, 64 * gib) == physical
	assert test_memory_budget(physical, none, u64(0)) == 0
}

fn test_test_runner_memory_stays_within_physical_memory() ! {
	physical := u64(runtime.total_memory()!)
	budget := test_runner_memory()!
	assert budget <= physical
	// The readings can differ between calls, but memory in use, which includes that of
	// this process, always keeps the available memory below the physical memory.
	if available := test_runner_available_memory() {
		if available < physical {
			assert budget < physical
		}
	}
}

fn test_cgroup_v2_cpu_limit_uses_lowest_quota_in_parents() {
	mount_point := os.join_path(os.vtmp_dir(), 'testing_cgroup_cpu_limit_${os.getpid()}')
	defer {
		os.rmdir_all(mount_point) or {}
	}
	os.mkdir_all(os.join_path(mount_point, 'container', 'work'))!
	os.write_file(os.join_path(mount_point, 'container', 'cpu.max'), '150000 100000\n')!
	os.write_file(os.join_path(mount_point, 'container', 'work', 'cpu.max'), 'max 100000\n')!
	cgroups := '0::/container/work'
	mountinfo := '36 25 0:32 / ${mount_point} rw,nosuid,nodev,noexec,relatime - cgroup2 cgroup rw'
	// 1.5 CPUs of quota allow 2 workers.
	assert cgroup_cpu_limit_from_contents(cgroups, mountinfo)! == 2
	os.write_file(os.join_path(mount_point, 'container', 'cpu.max'), 'max 100000\n')!
	assert cgroup_cpu_limit_from_contents(cgroups, mountinfo) or { -1 } == -1
}

fn test_cgroup_v1_cpu_limit_reads_cfs_quota() {
	mount_point := os.join_path(os.vtmp_dir(), 'testing_cgroup_cpu_limit_${os.getpid()}')
	defer {
		os.rmdir_all(mount_point) or {}
	}
	container := os.join_path(mount_point, 'docker', 'container')
	os.mkdir_all(container)!
	os.write_file(os.join_path(container, 'cpu.cfs_quota_us'), '200000\n')!
	os.write_file(os.join_path(container, 'cpu.cfs_period_us'), '100000\n')!
	cgroups := '4:cpu,cpuacct:/docker/container\n5:memory:/docker/container'
	mountinfo := '29 23 0:26 / ${mount_point} rw,relatime - cgroup cgroup rw,cpu,cpuacct'
	assert cgroup_cpu_limit_from_contents(cgroups, mountinfo)! == 2
	// The memory controller is not mounted there, so it has no memory limit.
	assert cgroup_memory_limit_from_contents(cgroups, mountinfo) or { u64(0) } == 0
	os.write_file(os.join_path(container, 'cpu.cfs_quota_us'), '-1\n')!
	assert cgroup_cpu_limit_from_contents(cgroups, mountinfo) or { -1 } == -1
}

fn test_effective_test_cpus_uses_lower_cgroup_limit() {
	assert effective_test_cpus(64, 2) == 2
	assert effective_test_cpus(4, 8) == 4
	assert effective_test_cpus(10, 0) == 10
	// A 2-CPU container on a 64-CPU host with 64 GiB runs 2 workers, not 32.
	assert automatic_test_jobs(effective_test_cpus(64, 2), u64(64) * 1024 * 1024 * 1024, 0) == 2
}

fn test_os_suffix_selection_preserves_android_outside_termux() {
	for suffix in ['_test.v', '_test.c.v'] {
		file := 'fixture_android_outside_termux' + suffix
		assert test_file_is_target_of('android', file)
		for host in ['termux', 'linux', 'macos', 'windows'] {
			assert !test_file_is_target_of(host, file), 'host=${host}, file=${file}'
		}
	}
}

fn test_os_suffix_selection_preserves_simple_and_unspecified_targets() {
	for suffix in ['_test.v', '_test.c.v'] {
		assert test_file_is_target_of('termux', 'fixture_termux' + suffix)
		assert !test_file_is_target_of('android', 'fixture_termux' + suffix)
		assert test_file_is_target_of('windows', 'fixture_windows' + suffix)
		assert !test_file_is_target_of('linux', 'fixture_windows' + suffix)
		assert test_file_is_target_of('linux', 'fixture_nix' + suffix)
		assert !test_file_is_target_of('windows', 'fixture_nix' + suffix)
		for host in ['android', 'termux', 'linux', 'macos', 'windows'] {
			assert test_file_is_target_of(host, 'fixture' + suffix)
		}
	}
}

fn test_build_v_args_failed_accepts_literal_arguments() {
	assert !build_v_args_failed([@VEXE, 'version'])
	assert build_v_args_failed([]string{})
}

// On a CI runner that reports a little less than 16 GB, GCC makes all the builds side by side, but
// two production builds of Clang need more memory than that leaves.
fn test_v_binaries_run_side_by_side_within_the_memory_budget() {
	prod_g := v_binary_build_memory(['-o', 'v_prod_g', '-prod', '-g'], .other)
	prod := v_binary_build_memory(['-o', 'v_prod', '-prod'], .other)
	debug := v_binary_build_memory(['-o', 'v_g', '-g'], .other)
	limit := (16 * gib - gib / 2) / 4 * 3
	assert prod_g + prod > limit
	assert prod_g + debug <= limit
	gcc_prod_g := v_binary_build_memory(['-o', 'v_prod_g', '-prod', '-g'], .gcc)
	gcc_prod := v_binary_build_memory(['-o', 'v_prod', '-prod'], .gcc)
	assert gcc_prod_g + gcc_prod + debug + debug <= limit
	msvc_prod_g := v_binary_build_memory(['-o', 'v_prod_g', '-prod', '-g'], .msvc)
	msvc_prod := v_binary_build_memory(['-o', 'v_prod', '-prod'], .msvc)
	assert msvc_prod_g + msvc_prod <= limit
	mut budget := &VBinaryMemoryBudget{
		limit: limit
	}
	budget.acquire(gcc_prod_g)
	budget.acquire(gcc_prod)
	assert budget.in_use == gcc_prod_g + gcc_prod
	budget.release(gcc_prod_g)
	budget.release(gcc_prod)
	assert budget.in_use == 0
	// A build bigger than the whole budget still starts when nothing else runs.
	mut small := &VBinaryMemoryBudget{}
	small.acquire(prod_g)
	assert small.in_use == prod_g
}

fn test_v_binaries_least_free_memory_stops_when_the_builds_are_done() {
	done := chan bool{cap: 1}
	least := spawn least_free_memory(done)
	time.sleep(1200 * time.millisecond)
	done <- true
	assert least.wait() <= u64(runtime.total_memory()!)
}

fn test_v_binaries_production_compiler_reads_the_version_and_not_the_name() {
	assert ccompiler_version_is_gcc('gcc.exe (x86_64-posix-seh-rev0, Built by MinGW-Builds project) 14.2.0\nCopyright (C) 2024 Free Software Foundation, Inc.')
	assert !ccompiler_version_is_gcc('Apple clang version 21.0.0 (clang-2100.0.1)')
	assert v_binaries_production_compiler([], '') == .other
	assert v_binaries_production_compiler(['-cc', 'a-missing-c-compiler'], '') == .other
	assert v_binaries_production_compiler(['-cc', 'gcc', '-cc', 'msvc'], '') == .msvc
}

fn test_find_started_redis_on_default_port_accepts_an_unrewritten_process_title() {
	// `set-proc-title no` keeps the original command line, which does not show the port.
	lines := [
		'  PID TTY      STAT   TIME COMMAND',
		' 1234 ?        Ssl    0:10 redis-server /tmp/redis.conf',
	]
	assert find_started_redis_on_default_port(lines)! == lines[1]
}

fn test_find_started_redis_on_default_port_matches_the_whole_port() {
	other_port := ' 1234 ?        Ssl    0:10 redis-server *:63790'
	default_port := ' 5678 ?        Ssl    0:10 redis-server *:6379'
	if _ := find_started_redis_on_default_port([other_port]) {
		assert false, 'a redis-server on port 63790 does not serve the default port'
	}
	if _ := find_started_redis_on_default_port([]string{}) {
		assert false, 'no process is not a started redis-server'
	}
	assert find_started_redis_on_default_port([other_port, default_port])! == default_port
}

fn test_run_timeout_kills_a_test_program_that_does_not_finish() {
	$if windows {
		return
	}
	keys := ['VTEST_TIMEOUT', 'VTEST_RUN_TIMEOUT']
	old := keys.map(os.getenv_opt(it))
	defer {
		for i, key in keys {
			if value := old[i] {
				os.setenv(key, value, true)
			} else {
				os.unsetenv(key)
			}
		}
	}
	os.unsetenv('VTEST_TIMEOUT')
	mut ts := TestSession{
		vexe: os.executable()
	}
	mtc := MessageThreadContext{
		file:    'a_test.v'
		flow_id: '0'
	}
	os.setenv('VTEST_RUN_TIMEOUT', '0', true)
	ts.timeout_s = get_test_timeout_s()
	assert ts.timeout_s == 0
	finished, finished_timed_out := ts.exec_timed(['sh', '-c', 'echo finished'], {}, mtc)
	assert !finished_timed_out
	assert finished.output == 'finished\n'
	os.setenv('VTEST_RUN_TIMEOUT', '1', true)
	ts.timeout_s = get_test_timeout_s()
	assert ts.timeout_s == 1
	sw := time.new_stopwatch()
	result, timed_out := ts.exec_timed(['sh', '-c', 'echo started; sleep 100; echo finished'], {},
		mtc)
	assert timed_out
	assert sw.elapsed() < 60 * time.second
	assert result.exit_code != 0
	assert result.output.starts_with('started\n'), result.output
	assert !result.output.contains('finished'), result.output
}

fn test_compiler_jobs_shares_available_cpus_between_tests() {
	assert test_compiler_jobs(3, 3, 3) == 1
	assert test_compiler_jobs(4, 2, 4) == 2
	assert test_compiler_jobs(8, 3, 8) == 2
	// Fewer selected tests and memory-limited sessions can use the spare CPUs.
	assert test_compiler_jobs(8, 1, 8) == 8
	assert test_compiler_jobs(18, 4, 18) == 4
	// Explicit VJOBS still limits both test workers and compiler workers.
	assert test_compiler_jobs(18, 3, 3) == 3
	assert test_compiler_jobs(18, 1, 1) == 1
	// The budget uses the cgroup quota rather than the host CPU count.
	assert test_compiler_jobs(effective_test_cpus(64, 3), 3, 64) == 1
	assert test_compiler_jobs(3, 7, 7) == 1
	assert test_compiler_jobs(0, 0, 0) == 1
}

fn test_compiler_jobs_preserves_test_program_environment() {
	previous_jobs := os.getenv_opt('VJOBS')
	os.setenv('VJOBS', '3', true)
	defer {
		if jobs := previous_jobs {
			os.setenv('VJOBS', jobs, true)
		} else {
			os.unsetenv('VJOBS')
		}
	}
	root := os.join_path(os.vtmp_dir(), 'compiler jobs ${rand.ulid()}')
	os.mkdir_all(root)!
	defer {
		os.rmdir_all(root) or { panic(err) }
	}
	for stats in [false, true] {
		file := os.join_path(root, 'budget_${stats}_test.v')
		compiled_jobs := if stats { '3' } else { '1' }
		os.write_file(file, 'import os
import runtime
fn test_environment() {
	assert \$env("VJOBS") == "${compiled_jobs}"
	assert os.getenv("VJOBS") == "3"
	assert runtime.nr_jobs() == 3
	os.write_file(@FILE + ".executed", "passed")!
}
')!
		mut session := TestSession{
			files:         [file]
			will_compile:  true
			vexe:          @VEXE
			vroot:         @VEXEROOT
			vtmp_dir:      os.join_path(root, 'session_${stats}')
			vargs:         if stats { '-stats' } else { '' }
			show_stats:    stats
			exec_mode:     .compile_and_run
			nmessages:     chan LogMessage{cap: 100}
			compiler_jobs: 1
		}
		session.init()
		session.benchmark.set_total_expected_steps(1)
		mut workers := pool.new_pool_processor(callback: worker_trunner, maxjobs: 1)
		workers.set_shared_context(&session)
		workers.work_on_items([file])
		mut output := []string{}
		for session.nmessages.len > 0 {
			message := <-session.nmessages
			output << message.message
		}
		assert !session.has_failures(), output.join('\n')
		assert session.benchmark.nok == 1, output.join('\n')
		assert os.read_file(file + '.executed')! == 'passed'
		assert os.getenv('VJOBS') == '3'
	}
	// A formatting/tool session must also keep the original compiler environment.
	// With VTEST_SHOW_CMD=1 the command is logged first: the channel needs room,
	// as nothing reads it here.
	mut session := TestSession{
		compiler_jobs: 1
		nmessages:     chan LogMessage{cap: 100}
	}
	result := session.exec_compiler([@VEXE, os.join_path(root, 'budget_true_test.v')], {},
		MessageThreadContext{})
	assert result.exit_code == 0, result.output
	assert os.getenv('VJOBS') == '3'
}

fn test_build_discovery_recognizes_modules_after_complete_comment_headers() {
	header := '// ${'explanation '.repeat(100)}\n'
	for source in [
		'fn main() {}',
		"println('module helper')",
		'import mymodules.submodule { value }\nfn main() {}',
		'module main\nfn main() {}',
		'module\tmain // program\nfn main() {}',
		header + 'module main\nfn main() {}',
		'// module helper is imported below\nmodule main\nfn main() {}',
		'/* module helper */\nmodule no_main\n',
		'#!/usr/bin/env v\nmodule main\nfn main() {}',
		'@[has_globals]\nmodule main\nfn main() {}',
		'@[translated]\nmodule main\nfn main() {}',
		'[has_globals]\nmodule main\nfn main() {}',
	] {
		assert build_source_is_program(source), source
	}
	for source in [
		'module helper\npub fn value() int { return 1 }',
		header + 'module helper\npub fn value() int { return 1 }',
		'/* ${'module main\n'.repeat(100)} */\nmodule helper\n',
		'module\thelper // support code\n',
		'module main_helper\n',
		'module main.helper\n',
		'#!/usr/bin/env v\nmodule helper\n',
		'@[has_globals]\nmodule helper\n',
		'@[translated]\nmodule helper\n',
		'[has_globals]\nmodule helper\n',
	] {
		assert !build_source_is_program(source), source
	}
	assert build_source_is_program('module {'), 'malformed sources must reach the compiler'
}

fn test_build_discovery_recognizes_modules_after_directive_prefixes() {
	for prefix in [
		'#flag -lm\n',
		'#include <stdio.h>\n',
		'#define VALUE 1\n',
		'#define COMMENT "module helper"\n',
		'#include "module main.h"\n',
		'#flag -lm\n#define COMMENT "module main"\n#include <stdio.h>\n',
		'#!/usr/bin/env v\n#flag -lm\n@[has_globals]\n',
	] {
		assert build_source_is_program(prefix + 'fn main() {}'), prefix
		assert build_source_is_program(prefix + 'module main\nfn main() {}'), prefix
		assert build_source_is_program(prefix + 'module no_main\n'), prefix
		assert !build_source_is_program(prefix + 'module helper\n'), prefix
		assert build_source_is_program(prefix + 'module {'), 'malformed sources must reach the compiler'
	}
}

fn test_prepare_build_session_keeps_grpc_programs_and_project_folder_selection() {
	root := os.dir(pref.vexe_path())
	project := os.real_path(os.join_path(root, 'examples', 'viewer')).replace('\\', '/')
	mut session := prepare_test_session('', 'examples', [project], 'Discovering example programs')
	defer {
		os.rmdir_all(session.vtmp_dir) or {}
	}
	for program in ['client.v', 'server.v'] {
		path := os.join_path(root, 'examples', 'grpc', program).replace('\\', '/')
		assert path in session.files, path
	}
	for program in ['log.v', 'submodule/main.v'] {
		path := os.join_path(root, 'examples', program).replace('\\', '/')
		assert path in session.files, path
	}
	for support in ['codec.v', 'codec_test.v', 'service.v'] {
		path := os.join_path(root, 'examples', 'grpc', 'kv', support).replace('\\', '/')
		assert path !in session.files, path
	}
	assert session.files.all(!it.starts_with(project + '/'))
	session.add(project)
	assert project in session.files
}

fn test_modern_openssl_version_output() {
	for output in [
		'OpenSSL 3.5.0 1 Jan 2026',
		'OpenSSL 3.5.0-beta1 1 Jan 2026',
		'OpenSSL 3.6.0 10 Feb 2026',
		'OpenSSL 4.0.0 1 Jan 2027',
		'  OpenSSL\t3.5.0\t1 Jan 2026\n',
	] {
		assert has_modern_openssl_version(output), output
	}
	for output in [
		'OpenSSL 3.0.2 15 Mar 2022',
		'OpenSSL 1.1.1k 25 Mar 2021',
		'OpenSSL 3.4.9 1 Jan 2026',
		'LibreSSL 3.5.0',
		'OpenSSL invalid',
		'OpenSSL',
		'',
	] {
		assert !has_modern_openssl_version(output), output
	}
}

fn test_oracle_client_present_requires_the_client_library() {
	root := os.join_path(os.vtmp_dir(), 'oracle_client_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	assert !oracle_client_present('', 'macos')
	assert !oracle_client_present(os.join_path(root, 'missing'), 'linux')
	assert !oracle_client_present(root, 'linux')
	os.write_file(os.join_path(root, 'libclntsh.so.23.1'), '')!
	assert oracle_client_present(root, 'linux')
	assert !oracle_client_present(root, 'windows')
	msvc_dir := os.join_path(root, 'sdk', 'lib', 'msvc')
	os.mkdir_all(msvc_dir)!
	os.write_file(os.join_path(msvc_dir, 'oci.lib'), '')!
	assert oracle_client_present(root, 'windows')
}
