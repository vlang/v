module testing

import os
import rand
import sync.pool
import time
import v.build_constraint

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
	assert inputs.shared_v3_candidates == [builder]
	assert inputs.sources.len == 2
	assert inputs.sources[ordinary].contains('test_ordinary')
	assert missing !in inputs.sources
	constraints_only := scan_test_build_inputs(files)
	assert constraints_only.constraints == inputs.constraints
	assert constraints_only.shared_v3_candidates.len == 0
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
	assert reused.shared_v3_candidates.len == 0
	assert reused.sources[builder] == ''
	assert missing !in reused.sources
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

fn test_shared_v3_preparation_requires_two_unskipped_candidates() {
	root := os.join_path(os.vtmp_dir(), 'shared_v3_builders_${os.getpid()}')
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
	build_plain, build_ownership := session.shared_v3_compilers_to_build(files, true, true)
	assert build_plain
	assert build_ownership
	plain_when_supplied, only_ownership := session.shared_v3_compilers_to_build(files, false, true)
	assert !plain_when_supplied
	assert only_ownership
	only_plain, ownership_when_supplied := session.shared_v3_compilers_to_build(files, true, false)
	assert only_plain
	assert !ownership_when_supplied
	session.skip_files = [os.real_path(first_ownership), os.real_path(second_ownership)]
	plain_after_skips, ownership_after_skips := session.shared_v3_compilers_to_build(files, true, true)
	assert !plain_after_skips
	assert !ownership_after_skips
}

fn test_shared_v3_preparation_respects_build_constraints() {
	root := os.join_path(os.vtmp_dir(), 'shared_v3_constraints_${os.getpid()}')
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
	default_plain, default_ownership := session.shared_v3_compilers_to_build(files, true, true)
	assert !default_plain
	assert !default_ownership
	session.build_environment = build_constraint.new_environment([], ['sharing_enabled'])
	enabled_plain, enabled_ownership := session.shared_v3_compilers_to_build(files, true, true)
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

// Two production builds of cmd/v, one with and one without debug information, must fit in the
// memory budget of a 16 GB CI runner, but two with debug information must not.
fn test_v_binaries_run_side_by_side_within_the_memory_budget() {
	prod_g := v_binary_build_memory(['-o', 'v_prod_g', '-prod', '-g'])
	prod := v_binary_build_memory(['-o', 'v_prod', '-prod'])
	prod_cg := v_binary_build_memory(['-o', 'v_prod_cg', '-prod', '-cg'])
	debug := v_binary_build_memory(['-o', 'v_g', '-g'])
	limit := 16 * gib / 4 * 3
	assert prod_g + prod <= limit
	assert prod_g + prod_cg > limit
	assert prod_g + debug + debug <= limit
	mut budget := &VBinaryMemoryBudget{
		limit: limit
	}
	budget.acquire(prod_g)
	budget.acquire(prod)
	assert budget.in_use == prod_g + prod
	budget.release(prod_g)
	budget.release(prod)
	assert budget.in_use == 0
	// A build bigger than the whole budget still starts when nothing else runs.
	mut small := &VBinaryMemoryBudget{}
	small.acquire(prod_g)
	assert small.in_use == prod_g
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
