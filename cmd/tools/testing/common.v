module testing

import os
import os.cmdline
import semver
import time
import term
import benchmark
import sync
import sync.pool
import sync.stdatomic
import v.pref
import v.scanner
import v.token
import v.util.testsession
import v.util.vtest
import v.cmdexec
import runtime
import rand
import strings
import v.build_constraint

pub const max_header_len = get_max_header_len()

pub const host_os = pref.host_os_name()

pub const github_job = os.getenv('GITHUB_JOB')

pub const runner_os = os.getenv('RUNNER_OS') // GitHub runner OS

pub const keep_session = os.getenv('VTEST_KEEP_SESSION') == '1'

pub const show_cmd = os.getenv('VTEST_SHOW_CMD') == '1'

pub const show_start = os.getenv('VTEST_SHOW_START') == '1'

pub const show_longest_by_runtime = os.getenv('VTEST_SHOW_LONGEST_BY_RUNTIME').int()
pub const show_longest_by_comptime = os.getenv('VTEST_SHOW_LONGEST_BY_COMPTIME').int()
pub const show_longest_by_totaltime = os.getenv('VTEST_SHOW_LONGEST_BY_TOTALTIME').int()

pub const is_ci = os.getenv('CI') != '' || os.getenv('GITHUB_JOB') != ''

pub const hide_skips = os.getenv('VTEST_HIDE_SKIP') == '1'
	|| (is_ci && os.getenv('VTEST_HIDE_SKIP') != '0')

pub const hide_oks = os.getenv('VTEST_HIDE_OK') == '1'
	|| (is_ci && os.getenv('VTEST_HIDE_OK') != '0')

pub const fail_fast = os.getenv('VTEST_FAIL_FAST') == '1'

pub const fail_flaky = os.getenv('VTEST_FAIL_FLAKY') == '1'

pub const test_only = os.getenv('VTEST_ONLY').split_any(',')

pub const test_only_fn = os.getenv('VTEST_ONLY_FN').split_any(',')

// TODO: this !!!*reliably*!!! fails compilation of `v cmd/tools/vbuild-examples.v` with a cgen error, without `-no-parallel`:
// pub const fail_retry_delay_ms = os.getenv_opt('VTEST_FAIL_RETRY_DELAY_MS') or { '500' }.int() * time.millisecond
// Note, it works with `-no-parallel`, and it works when that whole expr is inside a function, like below:
pub const fail_retry_delay_ms = get_fail_retry_delay_ms()

// The probes below start other programs (node, pkg-config, ps ...), which together take
// about a tenth of a second. They run only for the `// vtest build:` constraints of the
// selected test files that name their defines, not on every start of the test runner.

// is_node_present reports whether `node` can run, which the JS backend tests need.
pub fn is_node_present() bool {
	return os.exec(['node', '--version']).exit_code == 0
}

fn is_go_present() bool {
	return os.exec(['go', 'version']).exit_code == 0
}

fn is_ruby_present() bool {
	return os.exec(['ruby', '--version']).exit_code == 0
		&& os.exec(['${get_pkgcmd()}', 'ruby', '--libs']).exit_code == 0
}

fn is_python_present() bool {
	return os.exec(['python', '--version']).exit_code == 0
		&& os.exec(['${get_pkgcmd()}', 'python3', '--libs']).exit_code == 0
}

pub const header_bytes_to_search_for_module_main = 500

pub const separator = '-'.repeat(max_header_len) + '\n'

pub const max_compilation_retries = get_max_compilation_retries()

// default_test_timeout_s is how long one test program may run, in seconds, before `v test` kills
// it and its child processes and reports `timed out`. Without a bound, a test that hangs holds a
// worker for as long as the CI job lasts (121 minutes), and the empty output of a hang then
// triggers an automatic retry that hangs as long again. The longest test in vlib runs for about
// two minutes on a CI runner, so five minutes leaves room; a suite with slower tests raises it
// with `-timeout <seconds>` or `VTEST_TIMEOUT`, and `0` turns the bound off.
pub const default_test_timeout_s = 300

pub const test_timeout_env = 'VTEST_TIMEOUT'

// VTEST_RETRY_TIMEOUT=1 makes a timed out test run again like any other failed run.
pub const retry_timeout_env = 'VTEST_RETRY_TIMEOUT'

// Each worker compiles a separate test program, so bound automatic parallelism
// by a memory budget per worker, and by the CPU count. On Linux and Windows
// the budget uses memory available now, not installed RAM: a desktop with most
// of its memory already in use cannot host one worker per 2 GiB of total
// memory. Test builds of the compiler's own modules peak at 0.4-1.5 GiB of RSS,
// a median of 0.6 GiB, and the test programs at under 0.7 GiB (`/usr/bin/time -l`
// on macOS arm64, for `vlib/v/{types,transform,gen/c,modulecache,driver}`), so
// 2 GiB leaves room for the occasional larger build. VJOBS remains an explicit
// override.
const test_job_memory_budget = u64(2) * 1024 * 1024 * 1024

// get_test_timeout_s returns the per-test wall limit in seconds. It reads VTEST_TIMEOUT,
// falls back to VTEST_RUN_TIMEOUT, and uses the default when there is no numeric setting.
pub fn get_test_timeout_s() int {
	mut text := os.getenv(test_timeout_env)
	if text == '' {
		text = os.getenv('VTEST_RUN_TIMEOUT')
	}
	if text == '' || !text.bytes().all(it.is_digit()) {
		return default_test_timeout_s
	}
	return text.int()
}

fn get_max_compilation_retries() int {
	return os.getenv_opt('VTEST_MAX_COMPILATION_RETRIES') or { '3' }.int()
}

// draw_test_seed returns the random seed of a session that asked for one.
fn draw_test_seed() u64 {
	return rand.u64()
}

fn automatic_test_jobs(cpu_jobs int, total_memory u64, configured_jobs int) int {
	if configured_jobs > 0 {
		return configured_jobs
	}
	mut jobs := if cpu_jobs > 0 { cpu_jobs } else { 1 }
	mut memory_jobs := int(total_memory / test_job_memory_budget)
	if memory_jobs < 1 {
		memory_jobs = 1
	}
	if jobs > memory_jobs {
		jobs = memory_jobs
	}
	return jobs
}

// CgroupLimit is a limit that the test runner reads from the directories of a cgroup.
enum CgroupLimit {
	memory_v1 // memory.limit_in_bytes, in bytes
	memory_v2 // memory.max, in bytes
	cpu_v1    // cpu.cfs_quota_us / cpu.cfs_period_us, in CPUs
	cpu_v2    // cpu.max, in CPUs
}

fn (limit CgroupLimit) fs_type() string {
	return if limit in [.memory_v1, .cpu_v1] { 'cgroup' } else { 'cgroup2' }
}

fn (limit CgroupLimit) controller() string {
	return if limit in [.memory_v1, .memory_v2] { 'memory' } else { 'cpu' }
}

// cgroup_paths returns the unified (v2) cgroup path of /proc/self/cgroup, and the
// v1 path of each controller.
fn cgroup_paths(cgroups string) (string, map[string]string) {
	mut v2_path := ''
	mut v1_paths := map[string]string{}
	for line in cgroups.split_into_lines() {
		first_separator := line.index(':') or { continue }
		second_separator := line.index_after(':', first_separator + 1) or { continue }
		controllers := line[first_separator + 1..second_separator]
		cgroup_path := line[second_separator + 1..]
		if controllers == '' {
			v2_path = cgroup_path
			continue
		}
		for controller in controllers.split(',') {
			v1_paths[controller] = cgroup_path
		}
	}
	return v2_path, v1_paths
}

fn cgroup_limit_from_contents(cgroups string, mountinfo string, v1 CgroupLimit, v2 CgroupLimit) !u64 {
	v2_path, v1_paths := cgroup_paths(cgroups)
	v1_path := v1_paths[v1.controller()] or { '' }
	if v1_path != '' {
		if limit := cgroup_limit_for_hierarchy(mountinfo, v1_path, v1) {
			return limit
		}
	}
	if v2_path != '' {
		return cgroup_limit_for_hierarchy(mountinfo, v2_path, v2)
	}
	return error('no cgroup ${v2.controller()} limit found')
}

@[markused]
fn cgroup_memory_limit_from_contents(cgroups string, mountinfo string) !u64 {
	return cgroup_limit_from_contents(cgroups, mountinfo, .memory_v1, .memory_v2)
}

// cgroup_cpu_limit_from_contents returns the CPU quota of the cgroup, rounded up
// to whole CPUs. `sysconf` reports the CPUs of the host, not this quota.
@[markused]
fn cgroup_cpu_limit_from_contents(cgroups string, mountinfo string) !int {
	return int(cgroup_limit_from_contents(cgroups, mountinfo, .cpu_v1, .cpu_v2)!)
}

fn cgroup_limit_for_hierarchy(mountinfo string, cgroup_path string, kind CgroupLimit) !u64 {
	fs_type := kind.fs_type()
	for line in mountinfo.split_into_lines() {
		parts := line.split(' - ')
		if parts.len != 2 {
			continue
		}
		mount_parts := parts[0].fields()
		fs_parts := parts[1].fields()
		if mount_parts.len < 5 || fs_parts.len < 3 {
			continue
		}
		mount_root := decode_mountinfo_path(mount_parts[3])
		mount_point := decode_mountinfo_path(mount_parts[4])
		if fs_parts[0] != fs_type
			|| (fs_type == 'cgroup' && kind.controller() !in fs_parts[2].split(',')) {
			continue
		}
		if limit := cgroup_limit_in_hierarchy(mount_root, mount_point, cgroup_path, kind) {
			return limit
		}
	}
	return error('no cgroup ${kind.controller()} limit found')
}

fn decode_mountinfo_path(path string) string {
	mut result := strings.new_builder(path.len)
	mut i := 0
	for i < path.len {
		if path[i] == `\\` && i + 3 < path.len && path[i + 1] >= `0` && path[i + 1] <= `7`
			&& path[i + 2] >= `0` && path[i + 2] <= `7` && path[i + 3] >= `0` && path[i + 3] <= `7` {
			value := (path[i + 1] - `0`) * 64 + (path[i + 2] - `0`) * 8 + path[i + 3] - `0`
			result.write_u8(value)
			i += 4
			continue
		}
		result.write_u8(path[i])
		i++
	}
	return result.str()
}

fn cgroup_limit_in_hierarchy(mount_root string, mount_point string, cgroup_path string, kind CgroupLimit) !u64 {
	mut relative_path := cgroup_path.trim_left('/')
	trimmed_root := mount_root.trim_right('/')
	if trimmed_root != '' {
		if cgroup_path == trimmed_root {
			relative_path = ''
		} else if cgroup_path.starts_with(trimmed_root + '/') {
			relative_path = cgroup_path[trimmed_root.len..].trim_left('/')
		}
		// Otherwise cgroup_path is relative to a cgroup namespace rooted at
		// mount_root, so relative_path already maps from the visible mount point.
	}
	mut current_path := os.join_path(mount_point, relative_path)
	mut lowest_limit := u64(0)
	for {
		// The effective limit of a cgroup is the lowest one along its ancestors.
		if limit := cgroup_directory_limit(current_path, kind) {
			if lowest_limit == 0 || limit < lowest_limit {
				lowest_limit = limit
			}
		}
		if current_path == mount_point {
			break
		}
		parent_path := os.dir(current_path)
		if parent_path == current_path || !parent_path.starts_with(mount_point) {
			break
		}
		current_path = parent_path
	}
	if lowest_limit == 0 {
		return error('cgroup ${kind.controller()} limit is unlimited')
	}
	return lowest_limit
}

fn cgroup_directory_limit(dir string, kind CgroupLimit) !u64 {
	return match kind {
		.memory_v1 {
			cgroup_memory_limit_value(os.read_file(os.join_path(dir, 'memory.limit_in_bytes'))!)!
		}
		.memory_v2 {
			cgroup_memory_limit_value(os.read_file(os.join_path(dir, 'memory.max'))!)!
		}
		.cpu_v1 {
			cgroup_cpu_limit_value(os.read_file(os.join_path(dir, 'cpu.cfs_quota_us'))!,
				os.read_file(os.join_path(dir, 'cpu.cfs_period_us'))!)!
		}
		.cpu_v2 {
			fields := os.read_file(os.join_path(dir, 'cpu.max'))!.fields()
			if fields.len != 2 {
				return error('invalid cgroup cpu.max')
			}
			cgroup_cpu_limit_value(fields[0], fields[1])!
		}
	}
}

fn cgroup_memory_limit_value(content string) !u64 {
	value := content.trim_space()
	if value == '' || value == 'max' {
		return error('cgroup memory limit is unlimited')
	}
	limit := value.u64()
	if limit == 0 {
		return error('invalid cgroup memory limit')
	}
	return limit
}

// cgroup_cpu_limit_value rounds a CPU quota up to whole CPUs: a quota of 150000 per
// period of 100000 allows 2 workers. A quota of `max` (v2) or -1 (v1) is unlimited.
fn cgroup_cpu_limit_value(quota_text string, period_text string) !u64 {
	quota := quota_text.trim_space()
	if quota == 'max' || quota.starts_with('-') {
		return error('cgroup cpu limit is unlimited')
	}
	quota_us := quota.u64()
	period_us := period_text.trim_space().u64()
	if quota_us == 0 || period_us == 0 {
		return error('invalid cgroup cpu limit')
	}
	return (quota_us + period_us - 1) / period_us
}

@[markused]
fn effective_test_memory(physical_memory u64, cgroup_memory_limit u64) u64 {
	if cgroup_memory_limit > 0 && cgroup_memory_limit < physical_memory {
		return cgroup_memory_limit
	}
	return physical_memory
}

fn test_runner_memory() !u64 {
	physical_memory := u64(runtime.total_memory()!)
	mut cgroup_memory_limit := ?u64(none)
	$if linux {
		cgroup_contents := os.read_file('/proc/self/cgroup')!
		mountinfo_contents := os.read_file('/proc/self/mountinfo')!
		if limit := cgroup_memory_limit_from_contents(cgroup_contents, mountinfo_contents) {
			cgroup_memory_limit = limit
		}
	}
	return test_memory_budget(physical_memory, cgroup_memory_limit, test_runner_available_memory())
}

// test_memory_budget is the lowest of the physical memory, the cgroup memory limit,
// and the memory available now. A missing limit or reading does not lower the budget.
fn test_memory_budget(physical_memory u64, cgroup_memory_limit ?u64, available_memory ?u64) u64 {
	mut budget := physical_memory
	if limit := cgroup_memory_limit {
		budget = effective_test_memory(physical_memory, limit)
	}
	return capped_test_memory(budget, available_memory)
}

// capped_test_memory lowers a total-memory budget to memory available now.
// A missing available reading leaves the budget unchanged. Zero available
// memory is kept, so the worker count falls back to one.
fn capped_test_memory(budget u64, available_memory ?u64) u64 {
	if available := available_memory {
		if available < budget {
			return available
		}
	}
	return budget
}

// test_runner_available_memory is the memory a new worker can still take.
// Linux reports that as MemAvailable. Windows reports available physical
// memory. macOS and the BSDs report only free pages, which stay low while
// reclaimable cache is still usable, so those hosts keep the total-memory
// budget. A failed read also leaves that budget unchanged.
fn test_runner_available_memory() ?u64 {
	$if linux {
		contents := os.read_file('/proc/meminfo') or { return none }
		return mem_available_bytes_from_meminfo(contents)
	}
	$if windows {
		free_bytes := runtime.free_memory() or { return none }
		return u64(free_bytes)
	}
	return none
}

// mem_available_bytes_from_meminfo reads Linux MemAvailable, in bytes.
fn mem_available_bytes_from_meminfo(contents string) ?u64 {
	for line in contents.split_into_lines() {
		if !line.starts_with('MemAvailable:') {
			continue
		}
		fields := line.fields()
		if fields.len < 2 {
			return none
		}
		if !fields[1].bytes().all(it.is_digit()) {
			return none
		}
		return fields[1].u64() * 1024
	}
	return none
}

fn test_session_jobs(will_compile bool, cpu_jobs int, total_memory u64, configured_jobs int) int {
	if !will_compile {
		return cpu_jobs
	}
	return automatic_test_jobs(cpu_jobs, total_memory, configured_jobs)
}

@[markused]
fn effective_test_cpus(cpu_jobs int, cgroup_cpu_limit int) int {
	if cgroup_cpu_limit > 0 && cgroup_cpu_limit < cpu_jobs {
		return cgroup_cpu_limit
	}
	return cpu_jobs
}

fn test_runner_cpus(cpu_jobs int) int {
	$if linux {
		cgroup_cpu_limit := cgroup_cpu_limit_from_contents(os.read_file('/proc/self/cgroup') or {
			return cpu_jobs
		}, os.read_file('/proc/self/mountinfo') or { return cpu_jobs }) or { return cpu_jobs }
		return effective_test_cpus(cpu_jobs, cgroup_cpu_limit)
	}
	return cpu_jobs
}

fn test_runner_jobs(will_compile bool) int {
	mut cpu_jobs := runtime.nr_jobs()
	if !will_compile {
		return test_session_jobs(false, cpu_jobs, 0, 0)
	}
	// In a container, the CPU quota of its cgroup bounds the workers that can run.
	cpu_jobs = test_runner_cpus(cpu_jobs)
	configured_jobs := os.getenv('VJOBS').int()
	total_memory := test_runner_memory() or {
		return test_session_jobs(true, cpu_jobs, 0, configured_jobs)
	}
	return test_session_jobs(true, cpu_jobs, total_memory, configured_jobs)
}

fn test_compiler_jobs(available_cpus int, test_jobs int, configured_jobs int) int {
	// Concurrent tests share the CPU budget instead of each starting a full pool.
	return int_max(1, int_min(configured_jobs, available_cpus / int_max(1, test_jobs)))
}

fn get_fail_retry_delay_ms() time.Duration {
	return os.getenv_opt('VTEST_FAIL_RETRY_DELAY_MS') or { '500' }.int() * time.millisecond
}

fn get_pkgcmd() string {
	for cmd in ['pkgconf', 'pkg-config'] {
		if os.exec(['${cmd}', '--version']).exit_code == 0 {
			return cmd
		}
	}
	return 'false'
}

fn get_present_sqlite() bool {
	if os.user_os() == 'windows' {
		return os.exists(@VEXEROOT + '/thirdparty/sqlite/sqlite3.c')
	}
	return os.exec(['sqlite3', '--version']).exit_code == 0
		&& os.exec(['${get_pkgcmd()}', 'sqlite3', '--libs']).exit_code == 0
}

// oracle_client_present reports whether `client_dir` holds the Oracle Instant Client
// library that db.oracle links against on the `target_os` platform.
fn oracle_client_present(client_dir string, target_os string) bool {
	if client_dir == '' || !os.is_dir(client_dir) {
		return false
	}
	if target_os == 'windows' {
		return os.is_file(os.join_path(client_dir, 'sdk', 'lib', 'msvc', 'oci.lib'))
	}
	entries := os.ls(client_dir) or { return false }
	return entries.any(it.starts_with('libclntsh.'))
}

fn get_all_processes() []string {
	$if windows {
		// TODO
		return []
	} $else {
		return os.exec(['ps', 'ax']).output.split_any('\r\n')
	}
}

pub enum ActionMode {
	compile
	compile_and_run
}

pub struct TestSession {
pub mut:
	files         []string
	skip_files    []string
	will_compile  bool
	vexe          string
	vroot         string
	vtmp_dir      string
	vargs         string
	fail_fast     bool
	benchmark     benchmark.Benchmark
	rm_binaries   bool = true
	build_tools   bool // builds only executables in cmd/tools; used by `v build-tools'
	nocache       bool // VTEST_NOCACHE=1: compile every test from scratch, with `-nocache`
	silent_mode   bool
	show_stats    bool
	show_asserts  bool
	progress_mode bool
	root_relative bool            // used by CI runs, so that the output is stable everywhere
	nmessages     chan LogMessage // many publishers, single consumer/printer
	nmessage_idx  int             // currently printed message index
	failed_cmds   shared []string
	failed_files  shared []string // the test files of failed_cmds, for VTEST_FAILED_LIST
	reporter      Reporter = Reporter(NormalReporter{})
	hash          string // used as part of the name of the temporary directory created for tests, to ease cleanup

	exec_mode ActionMode = .compile // .compile_and_run only for `v test`

	timeout_s      int = default_test_timeout_s // wall limit of one test run; 0 means no limit
	retry_timeouts bool // retry a test that timed out, as for any other failure
	seed           u64  // VTEST_SEED of the session; 0 when no seed was requested

	// Only cache verdicts for files the workers actually ran successfully.
	track_verdicts  bool
	passed_verdicts map[string]bool

	build_environment build_constraint.Environment // see the documentation in v.build_constraint
	custom_defines    []string                     // for adding custom defines, known only to the individual runners
mut:
	benchmark_mu       &sync.Mutex = sync.new_mutex()
	resume_dir         string
	compiler_jobs      int
	batch_sizes        map[string]int // the number of files of each batch, by the path of its first file
	session_lock       testsession.Lock
	session_cleanup_mu &sync.Mutex = sync.new_mutex()
	// The VTMP that the session replaced; it is restored when the session ends, so that a
	// later session of the same process does not nest inside this one.
	parent_vtmp_dir string
	// Workers share the parsed session arguments. Single files append their own options to a copy.
	worker_args []string
	batch_args  []string
	batch_tools bool
	// Batch planning and workers use the same targets, including on retries.
	resolved_paths map[string]string
	unit_details   map[string]TestDetails
	// Vet workers only read the paths and options recorded by tool_units before launch.
	vet_batch_files map[string]VetBatchFile
	// shared_v_env holds the values that prepare_shared_v3 replaced.
	shared_v_env map[string]?string
}

pub fn (mut ts TestSession) add_failed_cmd(cmd string) {
	lock ts.failed_cmds {
		ts.failed_cmds << cmd
	}
}

// add_failed_test records that the test file `file` failed, with the command `cmd` that
// reproduces the failure.
pub fn (mut ts TestSession) add_failed_test(file string, cmd string) {
	ts.add_failed_cmd(cmd)
	lock ts.failed_files {
		ts.failed_files << file
	}
}

// write_failed_files_list writes the failed test files, one per line, to `path` (the value
// of VTEST_FAILED_LIST, which vtest takes out of the environment of the tests it runs).
// vlib/v/test_all.vsh reads it to tell the files of a group apart.
pub fn (mut ts TestSession) write_failed_files_list(path string) {
	if path == '' {
		return
	}
	rlock ts.failed_files {
		os.write_file(path, ts.failed_files.map(it + '\n').join('')) or {
			eprintln('cannot write VTEST_FAILED_LIST ${path}: ${err}')
		}
	}
}

pub fn (ts &TestSession) has_failures() bool {
	rlock ts.failed_cmds {
		return ts.failed_cmds.len > 0
	}
}

fn (mut ts TestSession) benchmark_step() {
	ts.benchmark_mu.lock()
	defer {
		ts.benchmark_mu.unlock()
	}
	ts.benchmark.step()
}

fn (mut ts TestSession) benchmark_step_restart() {
	ts.benchmark_mu.lock()
	defer {
		ts.benchmark_mu.unlock()
	}
	ts.benchmark.step_restart()
}

fn (mut ts TestSession) benchmark_fail() {
	ts.benchmark_mu.lock()
	defer {
		ts.benchmark_mu.unlock()
	}
	ts.benchmark.fail()
}

fn (mut ts TestSession) record_verdict_pass(file string) {
	if !ts.track_verdicts {
		return
	}
	ts.benchmark_mu.lock()
	defer {
		ts.benchmark_mu.unlock()
	}
	ts.passed_verdicts[file] = true
}

fn (mut ts TestSession) benchmark_ok() {
	ts.benchmark_mu.lock()
	defer {
		ts.benchmark_mu.unlock()
	}
	ts.benchmark.ok()
}

fn (mut ts TestSession) benchmark_skip() {
	ts.benchmark_mu.lock()
	defer {
		ts.benchmark_mu.unlock()
	}
	ts.benchmark.skip()
}

fn (mut ts TestSession) benchmark_stop() {
	ts.benchmark_mu.lock()
	defer {
		ts.benchmark_mu.unlock()
	}
	ts.benchmark.stop()
}

pub fn (mut ts TestSession) show_list_of_failed_tests() {
	rlock ts.failed_cmds {
		ts.reporter.list_of_failed_commands(ts.failed_cmds)
	}
}

struct MessageThreadContext {
mut:
	file    string
	flow_id string
}

fn (mut ts TestSession) append_message(kind MessageKind, msg string, mtc MessageThreadContext) {
	mut message := msg
	if kind == .fail && ts.seed != 0 {
		// Every failure can be repeated with the seed that produced it.
		message += '\n' + test_seed_message(ts.seed)
	}
	ts.nmessages <- LogMessage{
		file:    mtc.file
		flow_id: mtc.flow_id
		message: message
		kind:    kind
		when:    time.now()
	}
}

fn (mut ts TestSession) append_message_with_duration(kind MessageKind, msg string, d time.Duration, mtc MessageThreadContext) {
	ts.nmessages <- LogMessage{
		file:    mtc.file
		flow_id: mtc.flow_id
		message: msg
		kind:    kind
		when:    time.now()
		took:    d
	}
}

pub fn (mut ts TestSession) session_start(message string) {
	ts.reporter.session_start(message, mut ts)
}

pub fn (mut ts TestSession) session_stop(message string) {
	ts.reporter.session_stop(message, mut ts)
}

pub fn (mut ts TestSession) print_messages() {
	mut test_idx := 0
	mut print_msg_time := time.new_stopwatch()
	for {
		// get a message from the channel of messages to be printed:
		mut rmessage := <-ts.nmessages
		ts.nmessage_idx++

		// first sent *all events* to the output reporter, so it can then process them however it wants:
		ts.reporter.report(ts.nmessage_idx, rmessage)

		if rmessage.kind in [.cmd_begin, .cmd_end, .compile_begin] {
			// The following events, are sent before the test framework has determined,
			// what the full completion status is. They can also be repeated multiple times,
			// for tests that are flaky and need repeating.
			continue
		}
		if rmessage.kind == .compile_end {
			if rmessage.message.trim_space().len == 0 {
				continue
			}
			if ts.progress_mode {
				ts.reporter.update_last_line_and_move_to_next(ts.nmessage_idx, '')
			}
			if rmessage.message.ends_with('\n') {
				eprint(rmessage.message)
			} else {
				eprintln(rmessage.message)
			}
			continue
		}
		if rmessage.kind == .sentinel {
			// a sentinel for stopping the printing thread
			if !ts.silent_mode && ts.progress_mode {
				ts.reporter.report_stop()
			}
			return
		}
		if rmessage.kind in [.stats_output, .stats_error] {
			mut msg := rmessage.message
			if msg != '' && !msg.ends_with('\n') {
				msg += '\n'
			}
			if rmessage.kind == .stats_error {
				eprint(msg)
				flush_stderr()
			} else {
				print(msg)
				flush_stdout()
			}
			continue
		}
		if rmessage.kind != .info {
			// info events can also be repeated, and should be ignored when determining
			// the total order of the current test file, in the following replacements:
			test_idx++
		}
		msg := rmessage.message.replace_each([
			'TMP1',
			'${test_idx:1d}',
			'TMP2',
			'${test_idx:2d}',
			'TMP3',
			'${test_idx:3d}',
			'TMP4',
			'${test_idx:4d}',
		])
		is_ok := rmessage.kind == .ok
		//
		time_passed := print_msg_time.elapsed().seconds()
		if time_passed > 10 && ts.silent_mode && is_ok {
			// Even if OK tests are suppressed,
			// show *at least* 1 result every 10 seconds,
			// otherwise the CI can seem stuck ...
			ts.reporter.progress(ts.nmessage_idx, msg)
			print_msg_time.restart()
			continue
		}
		if ts.progress_mode {
			if is_ok && !ts.silent_mode {
				ts.reporter.update_last_line(ts.nmessage_idx, msg)
			} else {
				ts.reporter.update_last_line_and_move_to_next(ts.nmessage_idx, msg)
			}
			continue
		}
		if !ts.silent_mode || !is_ok {
			// normal expanded mode, or failures in -silent mode
			ts.reporter.message(ts.nmessage_idx, msg)
			continue
		}
	}
}

// execute runs a legacy command string.
@[deprecated: 'use TestSession.exec with an argument array to avoid shell injection']
pub fn (mut ts TestSession) execute(cmd string, mtc MessageThreadContext) os.Result {
	if show_cmd {
		ts.append_message(.info, '> execute cmd: ${cmd}', mtc)
	}
	return os.exec(os.split_args(cmd) or { panic(err) })
}

// exec runs literal arguments without invoking a shell.
pub fn (mut ts TestSession) exec(args []string, mtc MessageThreadContext) os.Result {
	cmd := args.join(' ')
	if show_cmd {
		ts.append_message(.info, '> execute cmd: ${cmd}', mtc)
	}
	return os.exec(args)
}

// exec_env runs a command with the variables of `env` added to the runner's environment.
// It captures both stdout and stderr.
pub fn (mut ts TestSession) exec_env(args []string, env map[string]string, mtc MessageThreadContext) os.Result {
	if env.len == 0 || args.len == 0 {
		return ts.exec(args, mtc)
	}
	if show_cmd {
		ts.append_message(.info, '> execute cmd: ${env} ${args.join(' ')}', mtc)
	}
	return cmdexec.run_in_merged_with_env(args[0], args[1..], '', env)
}

// exec_timed is exec_env for the run of a test: after `ts.timeout_s` seconds the process and the
// processes it started are killed, and the second result is true. The output of a killed run is
// what it had written until then. The child gets the variables of `env` with or without a limit.
pub fn (mut ts TestSession) exec_timed(args []string, env map[string]string, mtc MessageThreadContext) (os.Result, bool) {
	return ts.exec_with_limit(args, env, ts.timeout_s, mtc)
}

// exec_with_limit is exec_timed with a limit of `timeout_s` seconds; 0 means no limit.
fn (mut ts TestSession) exec_with_limit(args []string, env map[string]string, timeout_s int, mtc MessageThreadContext) (os.Result, bool) {
	mut test_env := env.clone()
	// This also reaches child compiler invocations and tests run as one batch.
	test_env['V_C_ERROR_BUG_REPORT_DISABLED'] = '1'
	if timeout_s <= 0 {
		return ts.exec_env(args, test_env, mtc), false
	}
	if show_cmd {
		shown_env := '${test_env} '
		ts.append_message(.info, '> execute cmd: ${shown_env}${args.join(' ')} (limit ${timeout_s} s)',
			mtc)
	}
	return cmdexec.run_merged_timed_with_env(args[0], args[1..], i64(timeout_s) * 1000,
		test_env, false)
}

// timed_out_message is the line that names a test that was killed for running too long.
pub fn timed_out_message(timeout_s int) string {
	return 'timed out after ${timeout_s} s: the test and its child processes were killed'
}

fn (mut ts TestSession) exec_compiler(args []string, env map[string]string, mtc MessageThreadContext) os.Result {
	// Stats also launches the test program; preserve its environment.
	if !ts.will_compile || ts.show_stats || ts.compiler_jobs < 1
		|| ts.compiler_jobs == runtime.nr_jobs() || args.len == 0 {
		return ts.exec_env(args, env, mtc)
	}
	mut build_env := env.clone()
	build_env['VJOBS'] = ts.compiler_jobs.str()
	return ts.exec_env(args, build_env, mtc)
}

// system runs a legacy command string.
@[deprecated: 'use TestSession.system_args with an argument array to avoid shell injection']
pub fn (mut ts TestSession) system(cmd string, mtc MessageThreadContext) int {
	if show_cmd {
		ts.append_message(.info, '> system cmd: ${cmd}', mtc)
	}
	return os.system_args(os.split_args(cmd) or { panic(err) })
}

// system_args runs literal arguments without invoking a shell.
pub fn (mut ts TestSession) system_args(args []string, mtc MessageThreadContext) int {
	cmd := args.join(' ')
	if show_cmd {
		ts.append_message(.info, '> system cmd: ${cmd}', mtc)
	}
	return os.system_args(args)
}

fn should_retry_execution(result os.Result) bool {
	output := result.output.trim_space()
	return output.len == 0 || output.starts_with('exec failed')
		|| output.starts_with('os: failed to find executable')
		|| (output.starts_with('exec(') && output.ends_with(') failed'))
}

fn add_automatic_execution_retry(mut details TestDetails, result os.Result) {
	if should_retry_execution(result) {
		// Empty output and process-start failures can both be transient under load on CI runners.
		details.retry++
	}
}

@[params]
pub struct TestSessionParams {
pub:
	dry_run bool // the caller only lists files: stdout is for their paths, and notes go to stderr
}

// print_note prints a note about a session to stdout, or to stderr for a dry run.
pub fn print_note(message string, dry_run bool) {
	if dry_run {
		eprintln(message)
	} else {
		println(message)
	}
}

// new_test_session prepares a session with the compiler arguments `_vargs` and a VTMP of its own.
pub fn new_test_session(_vargs string, will_compile bool, params TestSessionParams) TestSession {
	mut skip_files := []string{}
	vexe := pref.vexe_path()
	vroot := os.dir(vexe)
	if will_compile {
		if runner_os != 'Linux' || !github_job.starts_with('tcc-') {
			if !os.exists('/usr/local/include/wkhtmltox/pdf.h') {
				skip_files << 'examples/c_interop_wkhtmltopdf.v' // needs installation of wkhtmltopdf from https://github.com/wkhtmltopdf/packaging/releases
			}
		}
	}
	if os.user_os() == 'windows' {
		skip_files << windows_disabled_fasthttp_veb_tests(vroot)
	}
	skip_files = skip_files.map(os.abs_path)
	vargs := _vargs.replace('-progress', '')
	hash := '${sync.thread_id().hex()}_${rand.ulid()}'
	parent_vtmp_dir := os.vtmp_dir()
	testsession.remove_stale(parent_vtmp_dir)
	new_vtmp_dir := setup_new_vtmp_folder(hash)
	if term.can_show_color_on_stderr() {
		os.setenv('VCOLORS', 'always', true)
	}
	mut ts := TestSession{
		will_compile:  will_compile
		vexe:          vexe
		vroot:         vroot
		skip_files:    skip_files
		fail_fast:     fail_fast
		show_stats:    '-stats' in vargs.split(' ')
		show_asserts:  '-show-asserts' in vargs.split(' ')
		vargs:         vargs
		vtmp_dir:      new_vtmp_dir
		hash:          hash
		silent_mode:   _vargs.contains('-silent')
		progress_mode: _vargs.contains('-progress')
		resume_dir:    test_resume_dir()
		nocache:       os.getenv('VTEST_NOCACHE') == '1'
		session_lock:  testsession.acquire(new_vtmp_dir, keep_session)
	}
	ts.parent_vtmp_dir = parent_vtmp_dir
	ts.timeout_s = get_test_timeout_s()
	ts.retry_timeouts = os.getenv(retry_timeout_env) == '1'
	ts.setup_test_seed(cmdline.option(os.args, '-seed', ''), os.getenv(test_seed_env),
		draw_test_seed) or {
		eprintln('v test: ${err}')
		exit(2)
	}
	if ts.seed != 0 && ts.show_stats {
		eprintln(test_seed_message(ts.seed))
	}
	if keep_session {
		ts.rm_binaries = false
		print_note('> vtmp_dir: ${new_vtmp_dir}', params.dry_run)
	}

	ts.handle_test_runner_option()
	return ts
}

fn windows_disabled_fasthttp_veb_tests(vroot string) []string {
	mut files := []string{}
	for dir in [
		os.join_path(vroot, 'vlib', 'fasthttp'),
		os.join_path(vroot, 'vlib', 'veb'),
	] {
		if !os.is_dir(dir) {
			continue
		}
		os.walk(dir, fn [mut files] (path string) {
			if path.ends_with('_test.v') || path.ends_with('_test.c.v')
				|| path.ends_with('_test.js.v') {
				files << path
			}
		})
	}
	session_app_test := os.join_path(vroot, 'vlib', 'x', 'sessions', 'tests', 'session_app_test.v')
	if os.exists(session_app_test) {
		files << session_app_test
	}
	return files
}

fn (mut ts TestSession) handle_test_runner_option() {
	test_runner := cmdline.option(os.args, '-test-runner', 'normal')
	if test_runner !in pref.supported_test_runners {
		eprintln('v test: `-test-runner ${test_runner}` is not using one of the supported test runners: ${pref.supported_test_runners_list()}')
	}
	test_runner_implementation_file := os.join_path(ts.vroot, 'cmd/tools/testing/output_${test_runner}.v')
	if !os.exists(test_runner_implementation_file) {
		eprintln('v test: using `-test-runner ${test_runner}` needs ${test_runner_implementation_file} to exist, and contain a valid testing.Reporter implementation for that runner. See `cmd/tools/testing/output_dump.v` for an example.')
		exit(1)
	}
	match test_runner {
		'normal' {
			// default, nothing to do
		}
		'dump' {
			ts.reporter = DumpReporter{}
		}
		'teamcity' {
			ts.reporter = TeamcityReporter{}
		}
		else {
			dump('just set ts.reporter to an instance of your own struct here')
		}
	}
}

// init prepares the session arguments, file order and benchmark before workers start.
pub fn (mut ts TestSession) init() {
	ts.prepare_worker_args()
	ts.files.sort()
	ts.benchmark = benchmark.new_benchmark_no_cstep()
}

pub fn (mut ts TestSession) add(file string) {
	ts.files << file
}

fn test_file_is_target_of(this_os string, file string) bool {
	test_stem := if file.ends_with('_test.c.v') {
		file.all_before_last('_test.c.v')
	} else {
		file.all_before_last('_test.v')
	}
	// Keep the compound Android target intact instead of selecting Termux.
	os_target := if test_stem.ends_with('_android_outside_termux') {
		'android_outside_termux'
	} else {
		test_stem.all_after_last('_')
	}
	return pref.os_is_target_of(this_os, os_target)
}

// cancel_tests is the runner's handler of SIGINT and SIGTERM. A test under a limit is in a
// process group of its own, so the signal that ends the runner (Ctrl-C in a terminal goes to
// the runner's group) does not reach it: left alone, the test and what it started would go on
// with nobody to enforce the limit. The handler only says that the runs are cancelled; a test
// can be between its fork and its first read at that moment, on another thread, and nothing
// that is safe in a signal handler could wait for that. Once the tests are over, the same
// call ends the runner at once, with the signal's status (see cmdexec.cancel_bounded_runs).
fn cancel_tests(sig os.Signal) {
	cmdexec.cancel_bounded_runs(int(sig))
}

// exit_when_tests_are_cancelled is the thread that ends the runner after cancel_tests, while
// tests are running: every test that has an owner is ended by that owner first. When the
// tests were over before the signal was seen here, the thread that finished them ends the
// runner (see the end of the testing in TestSession.test), and this one stands back.
fn (mut ts TestSession) exit_when_tests_are_cancelled() {
	for cmdexec.bounded_runs_cancelled() == 0 {
		time.sleep(20 * time.millisecond)
	}
	if !cmdexec.begin_cancelled_exit() {
		return
	}
	cmdexec.end_cancelled_bounded_runs(10 * time.second)
	ts.clean_up_interrupted_session()
	exit(128 + cmdexec.bounded_runs_cancelled())
}

// select_files prepares the session, reduces its files to the ones that VTEST_ONLY selects, and
// adds those for another OS to skip_files, which then holds resolved paths.
fn (mut ts TestSession) select_files(remember_paths bool) {
	ts.skip_files = ts.skip_files.map(os.real_path)
	ts.init()
	ts.resolved_paths.clear()
	mut remaining_files := []string{}
	for dot_relative_file in ts.files {
		if ts.build_tools && dot_relative_file.ends_with('_test.v') {
			continue
		}
		if ts.will_compile {
			file := os.real_path(dot_relative_file)
			if remember_paths {
				ts.resolved_paths[dot_relative_file] = file
			}
			if !test_file_is_target_of(host_os, file) {
				ts.skip_files << file
			}
		}
		remaining_files << dot_relative_file
	}
	ts.files = vtest.filter_vtest_only(remaining_files, fix_slashes: false)
}

// files_to_run returns the files that `test` would build and run, in order. It leaves out the
// ones that `test` reports as skipped, and builds, runs and writes nothing.
pub fn (mut ts TestSession) files_to_run() []string {
	ts.select_files(false)
	ts.setup_build_environment(ts.files)
	mut files := []string{}
	for item in ts.files {
		file := os.real_path(item)
		if !ts.skips_file(file, get_test_details(file)) && !ts.already_passed(file) {
			files << item
		}
	}
	return files
}

// test processes the selected files and matches compiler exclusions by resolved path.
pub fn (mut ts TestSession) test() {
	ts.test_with_sources(map[string]string{})
}

// test_with_sources runs the test session using already scanned source text during planning.
// Paths absent from sources are read from disk.
pub fn (mut ts TestSession) test_with_sources(sources map[string]string) {
	unbuffer_stdout()
	if ts.timeout_s > 0 {
		cmdexec.begin_cancellable_work()
		for signal in [os.Signal.int, .term, .hup] {
			previous := os.signal_opt(signal, cancel_tests) or { continue }
			if voidptr(previous) == voidptr(1) {
				os.signal_opt(signal, previous) or {}
			}
		}
		spawn ts.exit_when_tests_are_cancelled()
	} else {
		ts.clean_up_when_interrupted()
	}
	// Ensure that .tmp.c files generated from compiling _test.v files,
	// are easy to delete at the end, *without* affecting the existing ones.
	current_wd := os.getwd()
	if current_wd == os.wd_at_startup && current_wd == ts.vroot {
		ts.root_relative = true
	}

	remember_paths := ts.can_batch_tests()
	ts.select_files(remember_paths)
	remaining_files := ts.files.clone()
	ts.benchmark.set_total_expected_steps(remaining_files.len)
	list := os.getenv_opt(test_list_units_env)
	mut build_inputs := if ts.will_compile {
		find_shared_v3 := list == none && os.getenv('VTEST_NO_SHARED_V3') != '1'
			&& (os.getenv(shared_v_env) == '' || os.getenv(shared_v3_ownership_env) == '')
		inputs := scan_test_build_inputs(remaining_files,
			find_shared_v3:   find_shared_v3
			find_autofree:    list == none && 'self_msan_compiler' in ts.custom_defines
			remember_sources: remember_paths
			sources:          sources
		)
		ts.setup_build_environment_from_constraints(inputs.constraints)
		inputs
	} else {
		TestBuildInputs{}
	}
	if list_path := list {
		ts.write_units(list_path, remaining_files,
			sources:        build_inputs.sources
			resolved_paths: ts.resolved_paths
		) or {
			eprintln('cannot write the test units to `${list_path}`: ${err}')
			exit(1)
		}
		os.rmdir_all(ts.vtmp_dir) or {}
		exit(0)
	}
	if ts.needs_autofree_compiler(build_inputs.autofree_candidates) {
		warm_autofree_compiler(ts.vexe)
	}
	ts.prepare_shared_v3(build_inputs.shared_v_candidates)
	// The pool works on units: a single file, or a batch of the tests of one module.
	mut units := ts.test_units(remaining_files,
		sources:        build_inputs.sources
		resolved_paths: ts.resolved_paths
	)
	mut njobs := test_runner_jobs(ts.will_compile)
	if units.len < njobs {
		njobs = units.len
	}
	if njobs > 1 {
		units = if ts.batch_tools {
			ts.tool_units_largest_first(units)
		} else {
			test_units_longest_first(units, 'self_msan_compiler' in ts.custom_defines,
				sources: build_inputs.sources
			)
		}
	}
	ts.plan_unit_details(units, build_inputs.sources)
	ts.batch_sizes = ts.unit_batch_sizes(units)
	build_inputs.sources.clear()
	ts.compiler_jobs = test_compiler_jobs(test_runner_cpus(runtime.nr_cpus()), njobs,
		runtime.nr_jobs())
	ts.benchmark.njobs = njobs
	mut pool_of_test_runners := pool.new_pool_processor(
		callback: worker_trunner
		maxjobs:  njobs
	)
	// ensure that the nmessages queue/channel, has enough capacity for handling many messages across threads, without blocking
	ts.nmessages = chan LogMessage{cap: 10000}
	ts.nmessage_idx = 0
	printing_thread := spawn ts.print_messages()
	pool_of_test_runners.set_shared_context(&ts)
	ts.reporter.worker_threads_start(remaining_files, mut ts)

	// all the testing happens here:
	pool_of_test_runners.work_on_pointers(unsafe { units.pointers() })
	ts.resolved_paths.clear()
	ts.unit_details.clear()

	ts.benchmark_stop()
	ts.append_message(.sentinel, '', MessageThreadContext{ flow_id: '-1' }) // send the sentinel
	printing_thread.wait()
	ts.reporter.worker_threads_finish(mut ts)
	ts.reporter.divider()
	ts.show_list_of_failed_tests()

	for name, value in ts.shared_v_env {
		if previous := value {
			os.setenv(name, previous, true)
		} else {
			os.unsetenv(name)
		}
	}
	if ts.shared_v_env.len > 0 {
		for name in shared_v_names {
			shared_v3 := os.join_path(ts.vtmp_dir, name + $if windows { '.exe' } $else { '' })
			os.rm(shared_v3) or {}
			os.rm(shared_v3 + '.reused') or {}
		}
	}
	// Keep normal completion and the cancellation watcher from closing the same lock twice.
	ts.session_cleanup_mu.@lock()
	// cleanup the session folder, if everything was ok:
	if ts.benchmark.nfail == 0 {
		if ts.rm_binaries {
			testsession.remove_tree(ts.vtmp_dir) or {}
		}
	}
	ts.session_lock.release()
	os.rm(os.join_path(ts.vtmp_dir, '.v.mod.stop')) or {}
	shared_objects := os.join_path(ts.vtmp_dir, session_shared_object_cache)
	if os.is_link(shared_objects) {
		os.rm(shared_objects) or {}
	}
	os.rm(os.join_path(ts.vtmp_dir, testsession.shared_object_cache_pointer)) or {}
	// A failed session is left for the test artifacts in it, but not for what the tests, or the
	// compiler, built there. `v build-tools` installs its executables from the session later.
	ts.remove_session_binaries()
	if ts.rm_binaries {
		testsession.remove_empty_folders(ts.vtmp_dir)
	}
	// The compiler's own `v3_*` caches and `v_*` probe results are not test artifacts; unless
	// VTEST_KEEP_SESSION=1 asked to keep the session, one holding only them goes as well.
	entries := os.ls(ts.vtmp_dir) or { [] }
	if entries.len == 0 || (ts.rm_binaries && entries.all(it.starts_with('v3_') || it.starts_with('v_'))) {
		os.rmdir_all(ts.vtmp_dir) or {}
	}
	ts.session_cleanup_mu.unlock()
	ts.restore_parent_vtmp()
	if ts.timeout_s > 0 {
		// Keep cancellation owned until session cleanup is complete. After this call a
		// later signal exits immediately and no longer needs a cleanup watcher.
		cancelled_by := cmdexec.finish_bounded_runs()
		if cancelled_by != 0 {
			// The workers can finish before the cancellation watcher claims exit.
			ts.clean_up_interrupted_session()
			exit(128 + cancelled_by)
		}
	}
}

// discard removes the folder of a session that will run no tests.
pub fn (mut ts TestSession) discard() {
	ts.session_lock.release()
	testsession.remove(ts.vtmp_dir)
	ts.restore_parent_vtmp()
}

// restore_parent_vtmp resets VTMP to the folder that was current before the session. Without
// it, consecutive sessions of one process nest ever deeper, until the path exceeds the
// Windows limit for folders.
fn (ts &TestSession) restore_parent_vtmp() {
	if ts.parent_vtmp_dir != '' && os.getenv('VTMP') == ts.vtmp_dir {
		os.setenv('VTMP', ts.parent_vtmp_dir, true)
	}
}

fn (ts &TestSession) remove_session_binaries() {
	if !ts.build_tools && (ts.rm_binaries || ts.exec_mode == .compile_and_run) {
		testsession.remove_binaries(ts.vtmp_dir)
	}
}

const interrupt_signal = stdatomic.new_atomic(i64(0))

fn note_interrupt(signal os.Signal) {
	interrupt_signal.store(i64(signal))
}

// clean_up_when_interrupted removes the session folder when the runner is told to stop. The
// cleanup is done by a thread, because a signal handler can not safely allocate memory.
fn (mut ts TestSession) clean_up_when_interrupted() {
	for signal in [os.Signal.int, .term, .hup] {
		previous := os.signal_opt(signal, note_interrupt) or { continue }
		// Keep inherited ignores (SIG_IGN is 1), as with nohup.
		if voidptr(previous) == voidptr(1) {
			os.signal_opt(signal, previous) or {}
		}
	}
	spawn ts.wait_for_interrupt()
}

fn (mut ts TestSession) wait_for_interrupt() {
	for interrupt_signal.load() == 0 {
		time.sleep(50 * time.millisecond)
	}
	ts.clean_up_interrupted_session()
	exit(128 + int(interrupt_signal.load()))
}

// clean_up_interrupted_session removes session artifacts after the runner's child cleanup.
fn (mut ts TestSession) clean_up_interrupted_session() {
	ts.session_cleanup_mu.@lock()
	defer { ts.session_cleanup_mu.unlock() }
	ts.session_lock.release()
	if keep_session {
		ts.remove_session_binaries()
	} else {
		testsession.remove(ts.vtmp_dir)
	}
}

fn (mut ts TestSession) prepare_worker_args() {
	ts.worker_args = os.split_args(ts.vargs) or { panic(err) }
	ts.batch_args = ts.worker_args.filter(it != '-silent')
}

// session_vargs_select_js_backend reports whether the session explicitly
// targets the JS backend (`v -b js test`). Only then are JS tests compiled;
// file-driven `*.js.v` handling alone must not opt whole sessions (including
// `v test-self`) into compiling JS tests.
fn session_vargs_select_js_backend(vargs string) bool {
	args := os.split_args(vargs) or { return false }
	for i, opt in args {
		clean := opt.trim_space()
		if clean in ['-b', '-backend'] && i + 1 < args.len {
			if args[i + 1].trim_space() in ['js', 'js_node', 'js_browser'] {
				return true
			}
		}
		if clean in ['-b=js', '-backend=js', '--backend=js', '-b=js_node', '-b=js_browser'] {
			return true
		}
	}
	return false
}

fn worker_trunner(mut p pool.PoolProcessor, idx int, thread_id int) voidptr {
	mut ts := unsafe { &TestSession(p.get_shared_context()) }
	if ts.fail_fast {
		if ts.has_failures() {
			return pool.no_result
		}
	}
	// tls_bench is used to format the step messages/timings
	mut tls_bench := unsafe { &benchmark.Benchmark(p.get_thread_context(idx)) }
	if isnil(tls_bench) {
		tls_bench = benchmark.new_benchmark_pointer()
		tls_bench.set_total_expected_steps(ts.benchmark.nexpected_steps)
		p.set_thread_context(idx, tls_bench)
	}
	tls_bench.no_cstep = true
	tls_bench.njobs = ts.benchmark.njobs
	item := p.get_item[string](idx)
	if item.contains('\n') {
		if ts.batch_tools {
			return ts.run_tool_batch(item.split('\n'), '${idx}_${thread_id}', thread_id, mut
				tls_bench)
		}
		return ts.run_test_batch(item.split('\n'), '${idx}_${thread_id}', thread_id, mut
			tls_bench)
	}
	return ts.run_test_file(item, '${idx}_${thread_id}', thread_id, mut tls_bench)
}

fn (ts &TestSession) resolved_test_path(file string) string {
	return ts.resolved_paths[file] or { os.real_path(file) }
}

// skips_file reports whether the session leaves out the file at the resolved path `file`: one
// that is in skip_files, one whose `// vtest build:` constraint does not hold, or a JS test.
// Formatting, vetting and building tools process every file.
fn (ts &TestSession) skips_file(file string, details TestDetails) bool {
	if ts.build_tools || ts.vargs.contains('fmt') || ts.vargs.contains('vet') {
		return false
	}
	if ts.will_compile && details.vbuild != '' {
		should_be_built := ts.build_environment.eval(details.vbuild) or {
			eprintln('${file}:${details.vbuild_line}:17: error during parsing the `// v test build` expression `${details.vbuild}`: ${err}')
			false
		}
		$if trace_should_be_built ? {
			eprintln('${file} has specific build constraint: `${details.vbuild}` => should_be_built: `${should_be_built}`')
			eprintln('>          env   facts: ${ts.build_environment.facts}')
			eprintln('>          env defines: ${ts.build_environment.defines}')
		}
		if !should_be_built {
			return true
		}
	}
	// Keep JS tests disabled unless the session explicitly targets the JS
	// backend (`v -b js test`).
	return file in ts.skip_files
		|| (file.ends_with('_test.js.v') && !session_vargs_select_js_backend(ts.vargs))
}

// run_test_file compiles and runs one test file, in the folder `test_id` of the session.
fn (mut ts TestSession) run_test_file(item string, test_id string, thread_id int, mut tls_bench benchmark.Benchmark) voidptr {
	abs_path := ts.resolved_test_path(item)
	mut relative_file := abs_path
	mut cmd_options := ts.worker_args.clone()
	mut run_js := false

	is_fmt := ts.vargs.contains('fmt')
	is_vet := ts.vargs.contains('vet')
	produces_file_output := !(is_fmt || is_vet)

	if relative_file.ends_with('.js.v') {
		if produces_file_output {
			cmd_options << ['-b', 'js']
			run_js = true
		}
	}

	if relative_file.ends_with('.c.v') {
		if produces_file_output {
			cmd_options << ['-b', 'c']
			run_js = false
		}
	}

	// test_path_enables_globals in batch.v applies the same rule to batches.
	if relative_file.contains('global') && !is_fmt {
		cmd_options << '-enable-globals'
	}
	if ts.root_relative {
		relative_file = relative_file.replace_once(ts.vroot + os.path_separator, '')
	}
	normalised_relative_file := relative_file.replace('\\', '/')

	file := abs_path
	mtc := MessageThreadContext{
		file:    file
		flow_id: thread_id.str()
	}

	// Ensure that the generated binaries will be stored in an *unique*, fresh, and per test folder,
	// inside the common session temporary folder, used for all the tests.
	// This is done to provide a clean working environment, for each test, that will not contain
	// files from other tests, and will make sure that tests with the same name, can be compiled
	// inside their own folders, without name conflicts (and without locking issues on windows,
	// where an executable is not writable, if it is running).
	// Note, that the common session temporary folder ts.vtmp_dir,
	// will be removed after all tests are done.
	mut test_folder_path := os.join_path(ts.vtmp_dir, test_id)
	if ts.build_tools {
		// `v build-tools`, produce all executables in the same session folder, so that they can be copied later:
		test_folder_path = ts.vtmp_dir
	}
	fname := os.file_name(file)
	// There are test files ending with `_test.v`, `_test.c.v` and `_test.js.v`.
	mut fname_without_extension := fname.all_before_last('.v')
	if fname_without_extension.ends_with('.c') {
		fname_without_extension = fname_without_extension.all_before_last('.c')
	}
	generated_binary_fname := if os.user_os() == 'windows' && !run_js {
		fname_without_extension + '.exe'
	} else {
		fname_without_extension
	}
	mut details := ts.unit_details[item] or { get_test_details(file) }
	if details.vflags != '' && !is_fmt {
		cmd_options << os.split_args(details.vflags) or { panic(err) }
	}
	// Tests of the module cache, and tests that choose their own cache, build from
	// scratch and run with a cache of their own: they must neither see the modules
	// of the shared cache of the session nor publish theirs to it.
	isolated_cache := produces_file_output && test_uses_own_module_cache(abs_path, details)
	if produces_file_output && (ts.nocache || isolated_cache || test_builds_without_cache(abs_path))
		&& '-nocache' !in cmd_options {
		cmd_options << '-nocache'
	}

	mut reproduce_options := cmd_options.clone()
	generated_binary_fpath := os.join_path_single(test_folder_path, generated_binary_fname)
	if produces_file_output {
		if ts.rm_binaries {
			os.rm(generated_binary_fpath) or {}
		}
		cmd_options << ['-o', generated_binary_fpath]
	}
	compile_options := cmd_options.filter(it != '-silent')
	mut compile_argv := [ts.vexe]
	if !ts.show_stats {
		compile_argv << '-skip-running'
	}
	compile_argv << compile_options
	compile_argv << file
	reproduce_options << file
	reproduce_cmd := cmdexec.display(ts.vexe, reproduce_options)
	cmd := cmdexec.display(ts.vexe, compile_argv[1..])

	run_cmd := if run_js {
		'node ${os.quoted_path(generated_binary_fpath)}'
	} else {
		os.quoted_path(generated_binary_fpath)
	}
	mut exec_env := map[string]string{}
	if isolated_cache {
		exec_env['V3CACHE'] = os.join_path(test_folder_path, 'v3cache')
	}
	ts.benchmark_step()
	tls_bench.step()
	if ts.skips_file(file, details) {
		ts.benchmark_skip()
		tls_bench.skip()
		if !hide_skips {
			ts.append_message(.skip, tls_bench.step_message_with_label_and_duration(benchmark.b_skip,
				normalised_relative_file, 0,
				preparation: 1 * time.microsecond
			), mtc)
		}
		return pool.no_result
	}
	resume := ts.test_resume(file) or {
		tls_bench.fail()
		ts.fail_test_resume(err, reproduce_cmd, mtc)
		return pool.no_result
	}
	if resume.passed {
		ts.benchmark_skip()
		tls_bench.skip()
		if !hide_skips {
			ts.append_message(.skip, tls_bench.step_message_with_label_and_duration(benchmark.b_skip,
				'${normalised_relative_file} (already passed)', 0,
				preparation: 1 * time.microsecond
			), mtc)
		}
		return pool.no_result
	}
	if produces_file_output && !ts.build_tools {
		os.mkdir_all(test_folder_path) or {
			ts.benchmark_fail()
			tls_bench.fail()
			ts.add_failed_test(file, reproduce_cmd)
			ts.append_message(.fail, tls_bench.step_message_with_label(benchmark.b_fail,
				'${normalised_relative_file}\n>> could not create test folder ${test_folder_path}: ${err}'),
				mtc)
			return pool.no_result
		}
	}
	defer {
		if produces_file_output {
			if ts.rm_binaries {
				os.rmdir_all(test_folder_path) or {}
			} else if ts.exec_mode == .compile_and_run {
				os.rm(generated_binary_fpath) or {}
				$if macos {
					os.rmdir_all(generated_binary_fpath + '.dSYM') or {}
				}
			}
		}
	}
	mut test_succeeded := true
	mut compile_cmd_duration := time.Duration(0)
	mut cmd_duration := time.Duration(0)
	// With statistics, the compiler runs the test too, but it only writes the script of a JS one.
	if ts.show_stats && !run_js {
		ts.append_message(.cmd_begin, cmd, mtc)
		d_cmd := time.new_stopwatch()
		mut res, stats_run_timed_out := ts.exec_timed(compile_argv, exec_env, mtc)
		mut status := res.exit_code
		if res.output != '' {
			output_kind := if status == 0 { MessageKind.stats_output } else { .stats_error }
			ts.append_message(output_kind, res.output, mtc)
		}

		cmd_duration = d_cmd.elapsed()
		ts.append_message_with_duration(.cmd_end, '', cmd_duration, mtc)

		if stats_run_timed_out && !ts.retry_timeouts {
			ts.benchmark_fail()
			tls_bench.fail()
			ts.append_message_with_duration(.fail, tls_bench.step_message_with_label_and_duration(benchmark.b_fail,
				'${normalised_relative_file}\n>> ${timed_out_message(ts.timeout_s)}', cmd_duration),
				cmd_duration, mtc)
			ts.add_failed_test(file, reproduce_cmd)
			return pool.no_result
		}
		if status != 0 {
			add_automatic_execution_retry(mut details, res)
			if stats_run_timed_out && details.retry == 0 {
				details.retry = 1
			}
			// Every retry runs under the limit too: an unbounded one would turn a test that
			// timed out into a pass, or hold this worker for as long as the test hangs.
			mut last_run_timed_out := stats_run_timed_out
			os.setenv('VTEST_RETRY_MAX', '${details.retry}', true)
			for retry := 1; retry <= details.retry; retry++ {
				if !details.hide_retries {
					ts.append_message(.info, '  [stats]        retrying ${retry}/${details.retry} of ${relative_file} ; known flaky: ${details.flaky} ...', mtc)
				}
				os.setenv('VTEST_RETRY', '${retry}', true)
				ts.append_message(.cmd_begin, cmd, mtc)
				d_cmd_2 := time.new_stopwatch()
				retry_res, retry_timed_out := ts.exec_timed(compile_argv, exec_env, mtc)
				last_run_timed_out = retry_timed_out
				status = retry_res.exit_code
				if retry_res.output != '' {
					output_kind := if status == 0 { MessageKind.stats_output } else { .stats_error }
					ts.append_message(output_kind, retry_res.output, mtc)
				}
				cmd_duration = d_cmd_2.elapsed()
				ts.append_message_with_duration(.cmd_end, '', cmd_duration, mtc)

				if retry_timed_out && !ts.retry_timeouts {
					// A timeout is one on whichever run it happens: fail the test by name here.
					// The retries left would let a later run turn it into a pass.
					ts.benchmark_fail()
					tls_bench.fail()
					ts.append_message_with_duration(.fail, tls_bench.step_message_with_label_and_duration(benchmark.b_fail,
						'${normalised_relative_file}\n>> ${timed_out_message(ts.timeout_s)}', cmd_duration),
						cmd_duration, mtc)
					ts.add_failed_test(file, reproduce_cmd)
					return pool.no_result
				}
				if status == 0 {
					unsafe {
						goto test_passed_system
					}
				}
				time.sleep(fail_retry_delay_ms)
			}
			if details.flaky && !fail_flaky {
				test_succeeded = false
				ts.append_message(.info, '   *FAILURE* of the known flaky test file ${relative_file} is ignored, since VTEST_FAIL_FLAKY is 0 . Retry count: ${details.retry} .\ncmd: ${cmd}', mtc)
				unsafe {
					goto test_passed_system
				}
			}
			// most probably compiler error
			if res.output.contains(': error: ') {
				ts.append_message(.cannot_compile, 'Cannot compile file ${file}', mtc)
			}
			ts.benchmark_fail()
			tls_bench.fail()
			if last_run_timed_out {
				ts.append_message_with_duration(.fail, tls_bench.step_message_with_label_and_duration(benchmark.b_fail,
					'${normalised_relative_file}\n>> ${timed_out_message(ts.timeout_s)}', cmd_duration),
					cmd_duration, mtc)
			}
			ts.add_failed_test(file, reproduce_cmd)
			return pool.no_result
		}
	} else {
		if show_start {
			ts.append_message(.info, '                 starting ${relative_file} ...', mtc)
		}
		ts.append_message(.compile_begin, cmd, mtc)
		compile_d_cmd := time.new_stopwatch()
		mut compile_r := os.Result{}
		for cretry in 0 .. max_compilation_retries {
			compile_r = ts.exec_compiler(compile_argv, exec_env, mtc)
			compile_cmd_duration = compile_d_cmd.elapsed()
			// eprintln('>>>> cretry: ${cretry} | compile_r.exit_code: ${compile_r.exit_code} | compile_cmd_duration: ${compile_cmd_duration:8} | file: ${normalised_relative_file}')
			if compile_r.exit_code == 0 {
				break
			}
			random_sleep_ms(50, 100 * cretry)
		}
		ts.append_message_with_duration(.compile_end, compile_r.output, compile_cmd_duration, mtc)
		if compile_r.exit_code != 0 {
			ts.benchmark_fail()
			tls_bench.fail()
			ts.append_message_with_duration(.fail, tls_bench.step_message_with_label_and_duration(benchmark.b_fail,
				'${normalised_relative_file}\n>> compilation failed:\n${compile_r.output}',
				cmd_duration,
				preparation: compile_cmd_duration
			), cmd_duration, mtc)
			ts.add_failed_test(file, reproduce_cmd)
			return pool.no_result
		}
		tls_bench.step_restart()
		ts.benchmark_step_restart()
		if ts.exec_mode == .compile {
			unsafe {
				goto test_passed_execute
			}
		}
		//
		mut retry := 1
		mut failure_output := strings.new_builder(1024)
		ts.append_message(.cmd_begin, run_cmd, mtc)
		d_cmd := time.new_stopwatch()
		mut r, first_run_timed_out := ts.exec_timed(os.split_args(run_cmd) or { panic(err) },
			exec_env, mtc)
		mut run_timed_out := first_run_timed_out
		cmd_duration = d_cmd.elapsed()
		ts.append_message_with_duration(.cmd_end, r.output, cmd_duration, mtc)
		if run_timed_out && !ts.retry_timeouts {
			// A test that hangs would hang again: fail it by name, and do not run it a second time.
			ts.benchmark_fail()
			tls_bench.fail()
			ts.append_message_with_duration(.fail, tls_bench.step_message_with_label_and_duration(benchmark.b_fail,
				'${normalised_relative_file}\n>> ${timed_out_message(ts.timeout_s)}\n${r.output.trim_space()}',
				cmd_duration,
				preparation: compile_cmd_duration
			), cmd_duration, mtc)
			ts.add_failed_test(file, reproduce_cmd)
			return pool.no_result
		}
		if ts.show_asserts && r.exit_code == 0 {
			println(r.output.split_into_lines().filter(it.contains(' assert')).join('\n'))
		}
		if r.exit_code != 0 {
			mut trimmed_output := r.output.trim_space()
			add_automatic_execution_retry(mut details, r)
			if run_timed_out && details.retry == 0 {
				details.retry = 1 // -retry-timeouts: a killed run has output, so it is not retried by default
			}
			if details.retry != 0 {
				failure_output.write_string(separator)
				failure_output.writeln(' retry: 0 ; max_retry: ${details.retry} ; r.exit_code: ${r.exit_code} ; trimmed_output.len: ${trimmed_output.len}')
			}
			failure_output.writeln(trimmed_output)
			os.setenv('VTEST_RETRY_MAX', '${details.retry}', true)
			for retry = 1; retry <= details.retry; retry++ {
				if !details.hide_retries {
					ts.append_message(.info, '                 retrying ${retry}/${details.retry} of ${relative_file} ; known flaky: ${details.flaky} ...', mtc)
				}
				os.setenv('VTEST_RETRY', '${retry}', true)
				ts.append_message(.cmd_begin, run_cmd, mtc)
				d_cmd_2 := time.new_stopwatch()
				r, run_timed_out = ts.exec_timed(os.split_args(run_cmd) or { panic(err) },
					exec_env, mtc)
				cmd_duration = d_cmd_2.elapsed()
				ts.append_message_with_duration(.cmd_end, r.output, cmd_duration, mtc)

				if run_timed_out && !ts.retry_timeouts {
					// A timeout is one on whichever run it happens: fail the test by name here.
					// The retries left would let a later run turn it into a pass.
					failure_output.write_string(separator)
					failure_output.writeln(' retry: ${retry} ; max_retry: ${details.retry} ; r.exit_code: ${r.exit_code} ; trimmed_output.len: ${r.output.trim_space().len}')
					failure_output.writeln(r.output.trim_space())
					ts.benchmark_fail()
					tls_bench.fail()
					ts.append_message_with_duration(.fail, tls_bench.step_message_with_label_and_duration(benchmark.b_fail,
						'${normalised_relative_file}\n>> ${timed_out_message(ts.timeout_s)}\n${failure_output.str().trim_space()}',
						cmd_duration,
						preparation: compile_cmd_duration
					), cmd_duration, mtc)
					ts.add_failed_test(file, reproduce_cmd)
					return pool.no_result
				}
				if r.exit_code == 0 {
					unsafe {
						goto test_passed_execute
					}
				}
				trimmed_output = r.output.trim_space()
				failure_output.write_string(separator)
				failure_output.writeln(' retry: ${retry} ; max_retry: ${details.retry} ; r.exit_code: ${r.exit_code} ; trimmed_output.len: ${trimmed_output.len}')
				failure_output.writeln(trimmed_output)
				if run_timed_out {
					failure_output.writeln(timed_out_message(ts.timeout_s))
				}
				time.sleep(fail_retry_delay_ms)
			}
			full_failure_output := failure_output.str().trim_space()
			if details.flaky && !fail_flaky {
				test_succeeded = false
				ts.append_message(.info, '>>> flaky failures so far:', mtc)
				for line in full_failure_output.split_into_lines() {
					ts.append_message(.info, '>>>>>> ${line}', mtc)
				}
				ts.append_message(.info, '   *FAILURE* of the known flaky test file ${relative_file} is ignored, since VTEST_FAIL_FLAKY is 0 . Retry count: ${details.retry} .\n    comp_cmd: ${cmd}\n     run_cmd: ${run_cmd}', mtc)
				unsafe {
					goto test_passed_execute
				}
			}
			ts.benchmark_fail()
			tls_bench.fail()
			cmd_duration = d_cmd.elapsed() - (fail_retry_delay_ms * details.retry)
			ts.append_message_with_duration(.fail, tls_bench.step_message_with_label_and_duration(benchmark.b_fail,
				'${normalised_relative_file}\n${full_failure_output}', cmd_duration,
				preparation: compile_cmd_duration
			), cmd_duration, mtc)
			ts.add_failed_test(file, reproduce_cmd)
			return pool.no_result
		}
	}
	test_passed_system:
	test_passed_execute:
	if test_succeeded {
		resume.save() or {
			tls_bench.fail()
			ts.fail_test_resume(err, reproduce_cmd, mtc)
			return pool.no_result
		}
		ts.record_verdict_pass(file)
	}
	ts.benchmark_ok()
	tls_bench.ok()
	if !hide_oks {
		ts.append_message_with_duration(.ok, tls_bench.step_message_with_label_and_duration(benchmark.b_ok,
			normalised_relative_file, cmd_duration,
			preparation: compile_cmd_duration
		), cmd_duration, mtc)
	}
	return pool.no_result
}

pub fn vlib_should_be_present(parent_dir string) {
	vlib_dir := os.join_path_single(parent_dir, 'vlib')
	if !os.is_dir(vlib_dir) {
		eprintln('${vlib_dir} is missing, it must be next to the V executable')
		exit(1)
	}
}

fn build_source_is_program(source string) bool {
	mut files := token.FileSet.new()
	file := files.add_file('build-source.v', source.len)
	mut lexer := scanner.new_scanner(pref.new_preferences(), .normal)
	lexer.init(file, source)
	mut kind := lexer.scan()
	for {
		if kind in [.semicolon, .hash] {
			// A hash token contains the complete directive line, including shebangs.
			kind = lexer.scan()
			continue
		}
		if kind in [.attribute, .lsbr] {
			mut depth := 1
			for depth > 0 {
				kind = lexer.scan()
				if kind == .eof {
					return true
				} else if kind in [.attribute, .lsbr] {
					depth++
				} else if kind == .rsbr {
					depth--
				}
			}
			kind = lexer.scan()
			continue
		}
		break
	}
	if kind != .key_module {
		// Files without a module declaration are implicit main programs.
		return true
	}
	kind = lexer.scan()
	if kind != .name && !kind.is_keyword() {
		// Let the compiler report malformed declarations instead of hiding them.
		return true
	}
	name := lexer.lit
	return lexer.scan() != .dot && name in ['main', 'no_main']
}

// prepare_test_session discovers standalone programs, preserving configured folder exclusions.
pub fn prepare_test_session(zargs string, folder string, oskipped []string, main_label string) TestSession {
	vexe := pref.vexe_path()
	parent_dir := os.dir(vexe)
	nparent_dir := parent_dir.replace('\\', '/')
	vlib_should_be_present(parent_dir)
	vargs := zargs.replace(vexe, '')
	eheader(main_label)
	if vargs.len > 0 {
		eprintln('v compiler args: "${vargs}"')
	}
	mut session := new_test_session(vargs, true)
	files := os.walk_ext(os.join_path_single(parent_dir, folder), '.v')
	mut mains := []string{}
	mut skipped := oskipped.clone()
	next_file: for f in files {
		fnormalised := f.replace('\\', '/')
		// Note: a `testdata` folder, is the preferred name of a folder, containing V code,
		// that you *do not want* the test framework to find incidentally for various reasons,
		// for example module import tests, or subtests, that are compiled/run by other parent tests
		// in specific configurations, etc.
		// A `modules` folder used to be skipped along with those: it was a virtual
		// lookup root, holding library code rather than programs. It is an ordinary
		// directory now, so a program in one is built like any other.
		if fnormalised.contains('testdata/') || fnormalised.contains('preludes/') {
			continue
		}
		$if windows {
			// skip process/command examples on windows. TODO: remove the need for this, fix os.Command
			if fnormalised.ends_with('examples/process/command.v') {
				skipped << fnormalised.replace(nparent_dir + '/', '')
				continue
			}
		}
		c := os.read_file(fnormalised) or { panic(err) }
		// Scan past the complete comment header; library declarations can occur
		// well beyond the first few hundred bytes of an example support file.
		if !build_source_is_program(c) {
			skipped << fnormalised.replace(nparent_dir + '/', '')
			continue next_file
		}
		for skip_prefix in oskipped {
			skip_folder := skip_prefix + '/'
			if fnormalised.starts_with(skip_folder) {
				continue next_file
			}
		}
		mains << fnormalised
	}
	session.files << mains
	session.skip_files << skipped
	return session
}

pub type FnTestSetupCb = fn (mut session TestSession)

pub fn v_build_failing_skipped(zargs string, folder string, oskipped []string, cb FnTestSetupCb) bool {
	main_label := 'Building ${folder} ...'
	finish_label := 'building ${folder}'
	mut session := prepare_test_session(zargs, folder, oskipped, main_label)
	cb(mut session)
	session.test()
	eprintln(session.benchmark.total_message(finish_label))
	return session.has_failures()
}

// build_v_cmd_failed reports whether a legacy command string fails.
@[deprecated: 'use build_v_args_failed with an argument array to avoid shell injection']
pub fn build_v_cmd_failed(cmd string) bool {
	return build_v_args_failed(os.split_args(cmd) or { panic(err) })
}

// build_v_args_failed reports whether a program with literal arguments fails.
pub fn build_v_args_failed(args []string) bool {
	res := os.exec(args)
	if res.exit_code < 0 {
		return true
	}
	if res.exit_code != 0 {
		eprintln('')
		eprintln(res.output)
		return true
	}
	return false
}

// building_any_v_binaries_failed builds the debug and production V executables, reporting failures.
pub fn building_any_v_binaries_failed() bool {
	eheader('Building V binaries...')
	eprintln('VFLAGS is: "' + os.getenv('VFLAGS') + '"')
	vexe := pref.vexe_path()
	parent_dir := os.dir(vexe)
	vlib_should_be_present(parent_dir)
	os.chdir(parent_dir) or { panic(err) }
	mut failed := false
	mut inherited_options := os.split_args(os.getenv('VFLAGS')) or { panic(err) }
	inherited_options << '-prod'
	production_cc := if pref.tcc_with_prod_requested(inherited_options) {
		pref.find_system_assembler() or {
			eprintln('Production V binaries require GCC or Clang when VFLAGS selects TinyCC')
			return true
		}
	} else {
		''
	}
	if production_cc != '' {
		eprintln('Using ${production_cc} for production V binaries')
	}
	// The builds run side by side, as far as their memory allows: each production build spends
	// minutes in one C compiler process, using one core, so they come first. There is no
	// `-prod -cg` build: apart from the `#line` directives, its C code is the same as with
	// `-prod -g`, so it would only repeat the longest build.
	v_build_options := [
		['-o', 'v_prod_g', '-prod', '-g'],
		['-o', 'v_prod', '-prod'],
		['-o', 'v_g', '-g'],
		['-o', 'v_cg', '-cg'],
	]
	production_compiler := v_binaries_production_compiler(inherited_options, production_cc)
	mut builds := []&VBinaryBuild{}
	for options in v_build_options {
		mut args := [vexe]
		args << options
		if '-prod' in options && production_cc != '' {
			args << ['-cc', production_cc]
		}
		args << 'cmd/v'
		builds << &VBinaryBuild{
			args:   args
			cmd:    args.map(os.quoted_path(it)).join(' ')
			memory: v_binary_build_memory(options, production_compiler)
		}
	}
	mut bmark := benchmark.new_benchmark()
	mut workers := runtime.nr_jobs()
	if workers > builds.len {
		workers = builds.len
	}
	mut budget := &VBinaryMemoryBudget{
		limit: v_binaries_memory_limit()
	}
	mut builders := pool.new_pool_processor(
		maxjobs:  if workers < 1 { 1 } else { workers }
		callback: build_v_binary
	)
	builders.set_shared_context(budget)
	builds_done := chan bool{cap: 1}
	least_free := spawn least_free_memory(builds_done)
	builders.work_on_items(builds)
	builds_done <- true
	for build in builds {
		bmark.step()
		if build.failed {
			bmark.fail()
			failed = true
			if build.output != '' {
				eprintln('')
				eprintln(build.output)
			}
			eprintln(bmark.step_message_with_label_and_duration(benchmark.b_fail, 'command: ${build.cmd} . See details above ^^^^^^^',
				build.duration))
			eprintln('')
			continue
		}
		bmark.ok()
		if !hide_oks {
			eprintln(bmark.step_message_with_label_and_duration(benchmark.b_ok, 'command: ${build.cmd}',
				build.duration))
		}
	}
	bmark.stop()
	h_divider()
	eprintln(bmark.total_message('building v binaries'))
	// Shows whether the estimates of v_binary_build_memory hold.
	total := u64(runtime.total_memory() or { 0 })
	eprintln('Least free memory during the builds: ${least_free.wait() >> 20} MB of ${total >> 20} MB.')
	return failed
}

// least_free_memory returns the least free physical memory seen until `done` receives a value.
fn least_free_memory(done chan bool) u64 {
	mut least := u64(runtime.free_memory() or { return 0 })
	for {
		select {
			_ := <-done {
				return least
			}
			time.second {
				free_now := u64(runtime.free_memory() or { continue })
				if free_now < least {
					least = free_now
				}
			}
		}
	}
	return least
}

// VBinaryBuild is one build of cmd/v by building_any_v_binaries_failed.
struct VBinaryBuild {
	args   []string
	cmd    string
	memory u64 // the most memory the build is expected to use
mut:
	failed   bool
	output   string
	duration time.Duration
}

const gib = u64(1) << 30

// VBinaryCompiler is a kind of C compiler, by the memory that its production builds need.
enum VBinaryCompiler {
	gcc
	msvc
	other
}

// v_binaries_production_compiler returns what makes the production builds: the C compiler that
// was chosen for them, or else the last `-cc` of the inherited options.
fn v_binaries_production_compiler(inherited_options []string, production_cc string) VBinaryCompiler {
	mut ccompiler := production_cc
	if ccompiler == '' {
		for i, option in inherited_options {
			if option == '-cc' && i + 1 < inherited_options.len {
				ccompiler = inherited_options[i + 1]
			} else if option.starts_with('-cc=') {
				ccompiler = option.all_after('=')
			}
		}
	}
	if ccompiler == '' {
		return .other
	}
	if ccompiler == 'msvc' {
		return .msvc
	}
	version := os.exec([ccompiler, '--version'])
	return if version.exit_code == 0 && ccompiler_version_is_gcc(version.output) {
		.gcc
	} else {
		.other
	}
}

// ccompiler_version_is_gcc reports whether `output` is what GCC prints for `--version`. The `gcc`
// command of macOS is Clang.
fn ccompiler_version_is_gcc(output string) bool {
	return output.contains('Free Software Foundation') && !output.contains('clang')
}

// v_binary_build_memory estimates the peak memory of a build of cmd/v with `options`. A production
// build is one C compilation unit: Clang peaked at 4.5 GB, and at 9 GB with debug information,
// while GCC stayed below 2.5 GB in both cases. MSVC was not measured. It optimizes one function
// at a time, without link-time optimization, so two of its builds are assumed to fit in 16 GB.
// Other compilers are assumed to be like Clang.
fn v_binary_build_memory(options []string, compiler VBinaryCompiler) u64 {
	if '-prod' !in options {
		return 2 * gib
	}
	return match compiler {
		.gcc { 3 * gib }
		.msvc { 5 * gib }
		.other {
			if '-g' in options { 9 * gib } else { 5 * gib }
		}
	}
}

// v_binaries_memory_limit is how much memory the builds of building_any_v_binaries_failed may use
// at once: three quarters of the physical memory, or 0 (one build at a time) when it is unknown.
fn v_binaries_memory_limit() u64 {
	total := u64(runtime.total_memory() or { 0 })
	return total / 4 * 3
}

// VBinaryMemoryBudget lets builds start only while their estimated memory fits in `limit`. A build
// always starts when no other runs, so a small or unknown limit runs them one by one.
@[heap]
struct VBinaryMemoryBudget {
	limit u64
mut:
	mu     &sync.Mutex = sync.new_mutex()
	in_use u64
}

fn (mut b VBinaryMemoryBudget) acquire(amount u64) {
	for {
		b.mu.lock()
		if b.in_use == 0 || b.in_use + amount <= b.limit {
			b.in_use += amount
			b.mu.unlock()
			return
		}
		b.mu.unlock()
		time.sleep(200 * time.millisecond)
	}
}

fn (mut b VBinaryMemoryBudget) release(amount u64) {
	b.mu.lock()
	b.in_use -= amount
	b.mu.unlock()
}

fn build_v_binary(mut p pool.PoolProcessor, idx int, _ int) voidptr {
	mut build := p.get_item[&VBinaryBuild](idx)
	mut budget := unsafe { &VBinaryMemoryBudget(p.get_shared_context()) }
	budget.acquire(build.memory)
	sw := time.new_stopwatch()
	res := os.exec(build.args)
	build.duration = sw.elapsed()
	budget.release(build.memory)
	if res.exit_code != 0 {
		build.failed = true
		if res.exit_code > 0 {
			build.output = res.output
		}
	}
	return pool.no_result
}

pub fn h_divider() {
	eprintln(term.h_divider('-')#[..max_header_len])
}

// The `v` launcher serves plain builds of the V3 source named by these variables with copies of
// the compiler they name, and builds with `-d ownership` with copies of the ownership compiler
// (cmd/v/shared_test_compiler.v); vlib/v/test_all.vsh sets the first two as well.
const shared_v_env = 'V3_TEST_UNIT_SHARED_V3'
const shared_v_src_env = 'V3_TEST_UNIT_V3_SRC'
const shared_v3_ownership_env = 'V3_TEST_UNIT_SHARED_V3_OWNERSHIP'
const shared_v_min_builders = 2
const shared_v_source_marker = "'v.v'"

// shared_v_names are the executables that prepare_shared_v3 builds in the session folder.
const shared_v_names = ['shared_v3', 'shared_v3_ownership']

fn (ts &TestSession) shared_v_compilers_to_build(files []string, need_plain bool, need_ownership bool) (bool, bool) {
	vroot := os.real_path(ts.vroot) + os.path_separator
	mut skipped := map[string]bool{}
	for path in ts.skip_files {
		skipped[path] = true
	}
	mut plain_remaining := if need_plain { shared_v_min_builders } else { 0 }
	mut ownership_remaining := if need_ownership { shared_v_min_builders } else { 0 }
	for file in files {
		if plain_remaining == 0 && ownership_remaining == 0 {
			break
		}
		path := os.real_path(file)
		if !path.starts_with(vroot) || path in skipped {
			continue
		}
		source := os.read_file(path) or { continue }
		if !source.contains(shared_v_source_marker) {
			continue
		}
		ownership_builder := ownership_remaining > 0 && source.contains("'-d', 'ownership'")
		if plain_remaining == 0 && !ownership_builder {
			continue
		}
		if source.contains('// vtest build:') {
			details := test_details_from_source(source)
			if details.vbuild != '' && !(ts.build_environment.eval(details.vbuild) or { false }) {
				continue
			}
		}
		if ts.already_passed(path) {
			continue
		}
		if plain_remaining > 0 {
			plain_remaining--
		}
		if ownership_builder {
			ownership_remaining--
		}
	}
	return need_plain && plain_remaining == 0, need_ownership && ownership_remaining == 0
}

// prepare_shared_v3 prepares a compiler variant when at least two runnable files may use it.
// If preparation fails, tests can still build the compiler themselves.
fn (mut ts TestSession) prepare_shared_v3(files []string) {
	if files.len < shared_v_min_builders {
		return
	}
	need_plain := os.getenv(shared_v_env) == ''
	need_ownership := os.getenv(shared_v3_ownership_env) == ''
	if !need_plain && !need_ownership {
		return
	}
	v_src := os.join_path(ts.vroot, 'vlib', 'v', 'v.v')
	if !os.is_file(v_src) {
		return
	}
	// A compiler shared by an outer runner must be of the same source.
	if configured := os.getenv_opt(shared_v_src_env) {
		if os.real_path(configured) != os.real_path(v_src) {
			return
		}
	}
	build_plain, build_ownership := ts.shared_v_compilers_to_build(files, need_plain, need_ownership)
	mut values := map[string]string{}
	for i, should_build in [build_plain, build_ownership] {
		if !should_build {
			continue
		}
		shared_v3 := os.join_path(ts.vtmp_dir, shared_v_names[i] + $if windows { '.exe' } $else { '' })
		mut args := [ts.vexe, '-gc', 'none']
		if i == 1 {
			args << ['-d', 'ownership']
		}
		args << ['-path', os.join_path(ts.vroot, 'vlib'), '-o', shared_v3, v_src]
		build := os.exec(args)
		if build.exit_code == 0 && os.is_executable(shared_v3) {
			env := if i == 0 { shared_v_env } else { shared_v3_ownership_env }
			values[env] = shared_v3
		}
	}
	if values.len == 0 {
		return
	}
	values[shared_v_src_env] = v_src
	for name, value in values {
		ts.shared_v_env[name] = os.getenv_opt(name)
		os.setenv(name, value, true)
	}
}

// session_shared_object_cache is the VTMP folder of cached native objects that a test session
// shares with its parent VTMP.
const session_shared_object_cache = 'v3_thirdparty_objs'

// shared_test_module_cache_dir is the V3CACHE that test sessions share, when the
// caller sets none.
pub fn shared_test_module_cache_dir() string {
	return os.join_path(os.vtmp_dir(), 'vtest_module_cache')
}

// setup_new_vtmp_folder creates a new nested folder inside VTMP, then resets VTMP to it,
// so that V programs/tests will write their temporary files to new location.
// The new nested folder, and its contents, will get removed after all tests/programs finish, except for
// the non-binary artifacts of failed tests.
pub fn setup_new_vtmp_folder(hash string) string {
	// Test builds share a module cache of their own across sessions, so that each
	// session does not rebuild every cached module, unless isolation was requested.
	isolate_cache := os.getenv('V3_TEST_ISOLATE_CACHE') == '1'
	// It is not the default cache of `v` in VTMP: the builds of a session populate
	// it concurrently, and must not change what the user's own builds find.
	if os.getenv('V3CACHE') == '' && !isolate_cache {
		os.setenv('V3CACHE', shared_test_module_cache_dir(), true)
	}
	parent_vtmp_dir := os.vtmp_dir()
	new_vtmp_dir := testsession.create(parent_vtmp_dir, hash, os.getenv('V3CACHE'), isolate_cache) or {
		panic(err)
	}
	os.setenv('VTMP', new_vtmp_dir, true)
	return new_vtmp_dir
}

pub struct TestDetails {
pub mut:
	retry int
	flaky bool // when flaky tests fail, the whole run is still considered successful, unless VTEST_FAIL_FLAKY is 1
	//
	hide_retries bool   // when true, all retry tries are silent; used by `vlib/v/tests/retry_test.v`
	vbuild       string // could be `!(windows && tinyc)`
	vbuild_line  int    // for more precise error reporting, if the `vbuild` expression is incorrect
	vflags       string // custom compilation flags for the test (enables for example: `// vtest vflags: -w`, for tests that have known warnings, but should still pass with -W)
	own_cache    bool   // the test passes its own `-nocache` or `V3CACHE` to the builds it runs
}

// Workers need the directives of a single test or the first file of a batch.
// A retry that starts at another file reads its directives from disk.
fn (mut ts TestSession) plan_unit_details(units []string, sources map[string]string) {
	ts.unit_details.clear()
	if sources.len == 0 {
		return
	}
	for unit in units {
		file := unit.all_before('\n')
		if source := sources[file] {
			ts.unit_details[file] = test_details_from_source(source)
		}
	}
}

// get_test_details reads the vtest directives in file.
pub fn get_test_details(file string) TestDetails {
	if !os.is_file(file) {
		return TestDetails{}
	}
	source := os.read_file(file) or { return TestDetails{} }
	return test_details_from_source(source)
}

fn test_details_from_source(source string) TestDetails {
	// Cache settings can occur in nested compiler commands even without vtest directives.
	mut res := TestDetails{
		own_cache: test_chooses_own_cache(source)
	}
	if !source.contains('// vtest ') {
		return res
	}
	for idx, line in source.split_into_lines() {
		if !line.starts_with('// vtest ') {
			continue
		}
		if line.starts_with('// vtest retry:') {
			res.retry = line.all_after(':').trim_space().int()
		}
		if line.starts_with('// vtest flaky:') {
			res.flaky = line.all_after(':').trim_space().bool()
		}
		if line.starts_with('// vtest build:') {
			res.vbuild = line.all_after(':').trim_space()
			res.vbuild_line = idx + 1
		}
		if line.starts_with('// vtest vflags:') {
			res.vflags = line.all_after(':').trim_space()
		}
		if line.starts_with('// vtest hide_retries') {
			res.hide_retries = true
		}
	}
	return res
}

// uncached_test_module_dirs are the modules whose tests build faster without the
// module cache. A test of `v.types` compiles that module from source with its test
// files, and the module is most of what the build compiles: the C that the cache
// splits into units grows with it, and the build compiles 6-11% more instructions
// with the cache than without it (Apple M4, warm cache, every 4th test of the dir).
const uncached_test_module_dirs = ['vlib/v/types']

// test_builds_without_cache reports whether the test `file` (an absolute path) is
// compiled with `-nocache` by default, see uncached_test_module_dirs.
pub fn test_builds_without_cache(file string) bool {
	dir := os.dir(file).replace('\\', '/')
	return uncached_test_module_dirs.any(dir.ends_with('/' + it))
}

// test_chooses_own_cache reports whether a test passes its own `-nocache` or `V3CACHE` to
// the builds it runs: in its code and string literals, or in its `// vtest vflags:`.
// A comment that only names one of them chooses nothing.
fn test_chooses_own_cache(source string) bool {
	if !source.contains('-nocache') && !source.contains('V3CACHE') {
		return false
	}
	text := test_text(source, keep_strings: true)
	return text.contains('-nocache') || text.contains('V3CACHE')
		|| test_file_vflags(source).contains('-nocache')
}

// test_uses_own_module_cache reports whether the test `file` (an absolute path) is
// kept out of the module cache that the test builds of a session share: the tests of
// `v.modulecache`, `*cache*_test.v`, `unchanged_build_*` and `program_executable_*`
// files, and tests that pass their own `-nocache` or `V3CACHE`.
pub fn test_uses_own_module_cache(file string, details TestDetails) bool {
	path := file.replace('\\', '/')
	name := os.file_name(path)
	return details.own_cache || path.contains('/vlib/v/modulecache/')
		|| name.all_before_last('_test').contains('cache')
		|| name.starts_with('unchanged_build_') || name.starts_with('program_executable_')
}

pub fn find_started_process(pname string) !string {
	for line in get_all_processes() {
		if line.contains(pname) {
			return line
		}
	}
	return error('could not find process matching ${pname}')
}

fn limited_header(msg string) string {
	return term.header_left(msg, '-')#[..max_header_len]
}

pub fn eheader(msg string) {
	eprintln(limited_header(msg))
}

pub fn header(msg string) {
	println(limited_header(msg))
	flush_stdout()
}

fn random_sleep_ms(_ int, _ int) {
	time.sleep((50 + rand.intn(50) or { 0 }) * time.millisecond)
}

fn get_max_header_len() int {
	maximum := 140
	cols, _ := term.get_terminal_size()
	if cols > maximum {
		return maximum
	}
	return cols
}

fn check_openssl_present() bool {
	if github_job != '' && os.user_os() == 'windows' {
		// TODO: investigate the https://github.com/vlang/v/actions/runs/18590919000/job/53005499130 failure in more details
		return false
	}
	$if openbsd {
		return os.exec(['eopenssl35', '--version']).exit_code == 0
			&& os.exec(['${get_pkgcmd()}', 'eopenssl35', '--libs']).exit_code == 0
	} $else {
		return os.exec(['openssl', '--version']).exit_code == 0
			&& os.exec(['${get_pkgcmd()}', 'openssl', '--libs']).exit_code == 0
	}
}

fn check_modern_openssl_present() bool {
	if !check_openssl_present() {
		return false
	}
	mut version_cmd := 'openssl version'
	$if openbsd {
		version_cmd = 'eopenssl35 version'
	}
	res := os.exec(os.split_args(version_cmd) or { panic(err) })
	if res.exit_code != 0 {
		return false
	}
	return has_modern_openssl_version(res.output)
}

fn has_modern_openssl_version(output string) bool {
	words := output.fields()
	if words.len < 2 || words[0] != 'OpenSSL' {
		return false
	}
	version := semver.coerce(words[1].all_before('-')) or { return false }
	return version.satisfies('>=3.5.0')
}

// A running redis-server only serves the db.redis tests on the default port 6379, which they
// connect to; one that another tool started on a different port can not serve them.

fn find_started_redis_on_default_port(process_lines []string) !string {
	for line in process_lines {
		if vtest.is_default_port_redis_server(line) {
			return line
		}
	}
	return error('could not find a redis-server process, that serves the default port 6379')
}

fn (ts &TestSession) needs_autofree_compiler(candidates map[string]string) bool {
	for file, constraint in candidates {
		if os.real_path(file) in ts.skip_files {
			continue
		}
		if constraint == '' || (ts.build_environment.eval(constraint) or { false }) {
			return true
		}
	}
	return false
}

// The MemorySanitizer launcher builds the ownership compiler with Clang -O2.
// Warm it before the workers start so the build cannot exhaust a test's timeout.
fn warm_autofree_compiler(vexe string) {
	dir := os.join_path(os.vtmp_dir(), 'vtest_self_autofree_${os.getpid()}')
	os.mkdir_all(dir) or { return }
	defer {
		os.rmdir_all(dir) or {}
	}
	probe := os.join_path(dir, 'probe.v')
	os.write_file(probe, 'fn main() {}\n') or { return }
	// The C output is enough: only the delegated compiler is wanted from this call.
	res := os.exec([vexe, '-autofree', '-gc', 'none', '-o', os.join_path(dir, 'probe.c'), probe])
	if res.exit_code != 0 {
		eprintln('warning: could not build the ownership compiler before the tests:\n${res.output}')
	}
}

struct TestBuildInputs {
	autofree_candidates map[string]string
	constraints         []string
	shared_v_candidates []string
mut:
	sources map[string]string
}

@[params]
struct TestBuildScanOptions {
	find_autofree    bool
	find_shared_v3   bool
	remember_sources bool
	sources          map[string]string
}

// scan_test_build_inputs collects constraints, possible shared compiler users, and the
// source text needed to plan batches and order the queue.
fn scan_test_build_inputs(files []string, options TestBuildScanOptions) TestBuildInputs {
	mut constraints := []string{}
	mut shared_v_candidates := []string{}
	mut autofree_candidates := map[string]string{}
	mut sources := map[string]string{}
	for file in files {
		text := options.sources[file] or { os.read_file(file) or { continue } }
		if options.remember_sources {
			sources[file] = text
		}
		if options.find_shared_v3 && text.contains(shared_v_source_marker) {
			shared_v_candidates << file
		}
		if options.find_autofree && test_file_starts_autofree_compiler(text) {
			autofree_candidates[file] = test_details_from_source(text).vbuild
		}
		if !text.contains('// vtest build:') {
			continue
		}
		for line in text.split_into_lines() {
			if line.starts_with('// vtest build:') {
				constraints << line.all_after(':').trim_space()
			}
		}
	}
	return TestBuildInputs{
		constraints:         constraints
		shared_v_candidates: shared_v_candidates
		autofree_candidates: autofree_candidates
		sources:             sources
	}
}

// setup_build_environment sets the build facts and defines required by the files.
pub fn (mut ts TestSession) setup_build_environment(files []string) {
	inputs := scan_test_build_inputs(files)
	ts.setup_build_environment_from_constraints(inputs.constraints)
}

fn (mut ts TestSession) setup_build_environment_from_constraints(constraints []string) {
	facts, mut defines := pref.get_build_facts_and_defines()
	if github_job.starts_with('sanitize-') {
		defines << 'sanitized_job'
	}
	// Add the runtime information that a constraint of these files asks for.
	needs := fn [constraints] (define string) bool {
		return constraints.any(it.contains(define))
	}
	if needs('started_') {
		processes := get_all_processes()
		started := fn [processes] (pname string) bool {
			return processes.any(it.contains(pname))
		}
		if started('mysqld') {
			defines << 'started_mysqld'
		}
		if started('postgres') {
			defines << 'started_postgres'
		}
		if started('sqlservr') {
			defines << 'started_mssql'
		}
		if started('tnslsnr') {
			// The Oracle Net listener runs with every Oracle Database server.
			defines << 'started_oracle'
		}
		if _ := find_started_redis_on_default_port(processes) {
			defines << 'started_redis'
		}
	}
	if needs('present_node') && is_node_present() {
		defines << 'present_node'
	}
	if needs('present_python') && is_python_present() {
		defines << 'present_python'
	}
	if needs('present_ruby') && is_ruby_present() {
		defines << 'present_ruby'
	}
	if needs('present_go') && is_go_present() {
		defines << 'present_go'
	}
	if needs('present_oracle') && oracle_client_present(os.getenv('ORACLE_CLIENT_DIR'), os.user_os()) {
		defines << 'present_oracle'
	}
	if needs('present_sqlite3') && get_present_sqlite() {
		defines << 'present_sqlite3'
	}
	if needs('present_openssl') && check_openssl_present() {
		defines << 'present_openssl'
	}
	if needs('has_modern_openssl') && check_modern_openssl_present() {
		defines << 'has_modern_openssl'
	}

	// detect the linux distribution as well when possible:
	if os.is_file('/etc/os-release') {
		mut distro_kind := ''
		if lines := os.read_lines('/etc/os-release') {
			for line in lines {
				if line.starts_with('ID=') {
					distro_kind = line.all_after('ID=')
					break
				}
			}
		}
		if distro_kind != '' {
			defines << 'os_id_${distro_kind}' // os_id_alpine, os_id_freebsd, os_id_ubuntu, os_id_debian etc
		}
	}

	defines << ts.custom_defines
	$if trace_vbuild ? {
		eprintln('>>> testing.get_build_environment facts: ${facts}')
		eprintln('>>> testing.get_build_environment defines: ${defines}')
	}
	ts.build_environment = build_constraint.new_environment(facts, defines)
}
