// vtest build: !self_sandboxed_packaging? && !sanitized_job?
import os
import term
import v.tempname
import v.util.diff
import v.util.vtest
import time
import runtime
import benchmark

$if windows {
	import v.fixturetest
}

const skip_files = [
	'non_existing.vv', // minimize commit diff churn, do not remove
	'vlib/v/checker/tests/var_duplicate_const.vv', // produces non-deterministic C error output
]

const skip_on_cstrict = [
	'vlib/v/checker/tests/missing_c_lib_header_1.vv',
	'vlib/v/checker/tests/missing_c_lib_header_with_explanation_2.vv',
	'vlib/v/checker/tests/comptime_value_d_in_include_errors.vv',
	'vlib/v/checker/tests/missing_shader_header_1.vv',
]

const skip_on_ubuntu_musl = [
	'vlib/v/checker/tests/orm_op_with_option_and_none.vv',
	'vlib/v/checker/tests/orm_unused_var.vv',
	'vlib/v/tests/skip_unused/gg_code.vv',
]

const skip_on_ci_musl = [
	'vlib/v/tests/skip_unused/gg_code.vv',
]

const vexe = os.getenv('VEXE')

@[markused]
const turn_off_vcolors = os.setenv('VCOLORS', 'never', true)

const show_cmd = os.getenv('VTEST_SHOW_CMD') != ''

// This is needed, because some of the .vv files are tests, and we do need stable
// output from them, that can be compared against their .out files:
const turn_on_normal_test_runner = os.setenv('VTEST_RUNNER', 'normal', true)

const should_autofix = os.getenv('VAUTOFIX') != ''

const is_silent = $if silent ? { true } $else { false }

const github_job = os.getenv('GITHUB_JOB')

const should_show_details = !is_silent && github_job == ''

const v_ci_ubuntu_musl = os.getenv('V_CI_UBUNTU_MUSL').len > 0

const v_ci_musl = os.getenv('V_CI_MUSL').len > 0

const v_ci_cstrict = os.getenv('V_CI_CSTRICT').len > 0

struct TaskDescription {
	vexe             string
	evars            string
	dir              string
	voptions         string
	result_extension string
	path             string
mut:
	is_error          bool
	is_skipped        bool
	is_module         bool
	expected          string
	expected_out_path string
	found___          string
	took              time.Duration
	cli_cmd           string
	ntries            int
	max_ntries        int = 1
}

struct Tasks {
	output_dir    string // optional temporary directory shared by this batch
	vexe          string
	parallel_jobs int // 0 is using VJOBS, anything else is an override
	label         string
mut:
	show_cmd bool
	all      []TaskDescription
}

fn test_all() ! {
	vroot := os.dir(vexe)
	os.chdir(vroot) or {}
	checker_dir := 'vlib/v/checker/tests'
	checker_with_check_option_dir := 'vlib/v/checker/tests/with_check_option'
	parser_dir := 'vlib/v/parser/tests'
	scanner_dir := 'vlib/v/scanner/tests'
	module_dir := '${checker_dir}/modules'
	global_dir := '${checker_dir}/globals'
	global_run_dir := '${checker_dir}/globals_run'
	run_dir := '${checker_dir}/run'
	su_dir := 'vlib/v/tests/skip_unused'
	no_closures_dir := 'vlib/v/tests/no_closures'
	// Fixtures that compile write their executables (and, with -g on macOS, debug symbol
	// bundles) next to their sources. Remove what this run added once every task is done.
	output_dirs := [checker_dir, checker_with_check_option_dir, parser_dir, scanner_dir, module_dir,
		global_dir, global_run_dir, run_dir, su_dir, no_closures_dir]
	outputs_before := fixture_outputs(output_dirs)
	defer {
		for output in fixture_outputs(output_dirs) {
			if output !in outputs_before {
				if os.is_dir(output) {
					os.rmdir_all(output) or {}
				} else {
					os.rm(output) or {}
				}
			}
		}
	}
	js_checker_tests := ['index_expr_implicit_int_downcast_err.vv',
		'js_number_requires_explicit_cast.vv']
	// These literals straddle the signed 32-bit boundary and fit a 64-bit int.
	int32_checker_tests := ['overflow_int_err.vv', 'const_int_overflow_err.vv']
	raw_asm_checker_tests := ['asm_raw_label_ok.vv']
	disable_explicit_mutability_tests := ['disable_explicit_mutability.vv']
	fixture_import_tests := ['import_mod_as_import_alias_duplicate_err.vv',
		'import_mod_as_import_duplicate_err.vv', 'import_mod_sub_as_duplicate_err.vv',
		'import_mod_sub_duplicate_as_mod.vv', 'import_mod_sub_duplicate_err.vv',
		'veb_context_param_mutability.vv', 'veb_ctx_on_fn_err.vv', 'veb_handler_param_type_err.vv']

	checker_tests := get_tests_in_dir(checker_dir, false).filter(!it.contains('with_check_option')
		&& it !in js_checker_tests && it !in raw_asm_checker_tests && it !in int32_checker_tests
		&& it !in disable_explicit_mutability_tests && it !in fixture_import_tests)
	parser_tests := get_tests_in_dir(parser_dir, false)
	scanner_tests := get_tests_in_dir(scanner_dir, false)
	global_tests := get_tests_in_dir(global_dir, false)
	global_run_tests := get_tests_in_dir(global_run_dir, false)
	// These fixtures exercise V3's checks of uninstantiated generic bodies.
	v_module_tests := ['generic_fn_own_module_private_access', 'generic_fn_private_access_err']
	module_tests := get_tests_in_dir(module_dir, true).filter(it !in v_module_tests)
	run_tests := get_tests_in_dir(run_dir, false)
	su_dir_tests := get_tests_in_dir(su_dir, false)
	no_closures_tests := get_tests_in_dir(no_closures_dir, false)
	checker_with_check_option_tests := get_tests_in_dir(checker_with_check_option_dir, false)

	if os.user_os() == 'linux' {
		// Each fixture now runs once and writes to its own executable path.
		mut su_tasks := Tasks{
			vexe:  vexe
			label: '-skip-unused tests'
		}
		su_tasks.add('', su_dir, ' run ', '.run.out', su_dir_tests, false)
		su_tasks.run()!
	}

	if github_job == 'ubuntu-tcc' {
		// This is done with tcc only, because the error output is compiler specific.
		// Note: the tasks should be run serially, since they depend on
		// setting and using environment variables.
		mut cte_tasks := Tasks{
			vexe:          vexe
			parallel_jobs: 1
			label:         'comptime env tests'
		}
		cte_dir := '${checker_dir}/comptime_env'
		files := get_tests_in_dir(cte_dir, false)
		cte_tasks.add('', cte_dir, '-no-retry-compilation run', '.run.out', files, false)
		cte_tasks.add_evars('VAR=/usr/include', '', cte_dir, '-no-retry-compilation run', '.var.run.out', [
			'using_comptime_env.vv',
		], false)
		cte_tasks.add_evars('VAR=/opt/invalid/path', '', cte_dir, '-no-retry-compilation run', '.var_invalid.run.out', [
			'using_comptime_env.vv',
		], false)
		cte_tasks.run()!
	}
	// Several variants run the same fixture. Give each its own executable so
	// the worker pool can compile and run them independently.
	mut ct_tasks := Tasks{
		vexe:       vexe
		label:      'comptime define tests'
		output_dir: os.join_path(os.vtmp_dir(), 'comptime_defines_${tempname.compact_unique_token()}')
	}
	ct_tasks.add_checked_run('-d mysymbol run', '.mysymbol.run.out', 'custom_comptime_define_error.vv')
	flag_fixture := 'custom_comptime_define_if_flag.vv'
	ct_tasks.add_checked_run('-d mydebug run', '.mydebug.run.out', flag_fixture)
	ct_tasks.add_checked_run('-d nodebug run', '.nodebug.run.out', flag_fixture)
	debug_fixture := 'custom_comptime_define_if_debug.vv'
	ct_tasks.add_checked_run('run', '.run.out', debug_fixture)
	ct_tasks.add_checked_run('-g run', '.g.run.out', debug_fixture)
	// Only -cg uses the implicit path. An explicit -o would retain the C
	// debug directory and add a note to the output being compared.
	ct_tasks.add('', checker_dir, '-cg run', '.cg.run.out', [debug_fixture], false)
	ct_tasks.add_checked_run('-d debug run', '.debug.run.out', debug_fixture)
	ct_tasks.add_checked_run('-d debug -d bar run', '.debug.bar.run.out', debug_fixture)
	ct_tasks.run()!

	mut tasks := Tasks{
		vexe:  vexe
		label: 'all tests'
	}
	tasks.add('', parser_dir, '', '.out', parser_tests, false)
	tasks.add('', checker_dir, '', '.out', checker_tests, false)
	// Import and route diagnostics need the module names and declarations.
	// Resolve those imports to the small fixture modules for these cases.
	tasks.add('', checker_dir, '-path "@vroot/${checker_dir}/testdata/import_modules|@vlib|@vmodules"',
		'.out', fixture_import_tests, false)
	tasks.add('', checker_dir, '-b js', '.js.out', js_checker_tests, false)
	tasks.add('', checker_dir, '-arch x86 -check', '.out', int32_checker_tests, false)
	// Keep raw assembly on the compiler selected for this test and its skip rules.
	tasks.add('', checker_dir, '-cc ${@CCOMPILER}', '.out', raw_asm_checker_tests, false)
	tasks.add('', scanner_dir, '', '.out', scanner_tests, false)
	tasks.add('', checker_dir, '-enable-globals run', '.run.out', ['globals_error.vv'], false)
	tasks.add('', global_run_dir, '-enable-globals run', '.run.out', global_run_tests, false)
	tasks.add('', global_dir, '-enable-globals', '.out', global_tests, false)
	// TinyCC rejects -prod. Keep these fixtures on the selected compiler;
	// optimizing compiler jobs still cover production mode.
	module_options := $if tinyc { 'run' } $else { '-prod run' }
	tasks.add('', module_dir, module_options, '.out', module_tests, true)
	tasks.add('', module_dir, '${module_options}', '.out', v_module_tests, true)
	tasks.add('', run_dir, 'run', '.run.out', run_tests, false)
	tasks.add('', checker_dir, '-disable-explicit-mutability run', '.disable_explicit_mutability.run.out', disable_explicit_mutability_tests, false)
	tasks.add('', checker_with_check_option_dir, '-check', '.out', checker_with_check_option_tests, false)
	tasks.add('', no_closures_dir, '-no-closures run', '.out', no_closures_tests, false)
	tasks.run()!
}

fn (mut tasks Tasks) add_checked_run(voptions string, result_extension string, test string) {
	output := os.join_path(tasks.output_dir, 'program_${tasks.all.len}')
	tasks.add('', 'vlib/v/checker/tests', '-o ${os.quoted_path(output)} ${voptions}', result_extension, [test], false)
}

fn (mut tasks Tasks) add(custom_vexe string, dir string, voptions string, result_extension string, tests []string,
	is_module bool) {
	tasks.add_evars('', custom_vexe, dir, voptions, result_extension, tests, is_module)
}

fn (mut tasks Tasks) add_evars(evars string, custom_vexe string, dir string, voptions string, result_extension string,
	tests []string, is_module bool) {
	max_ntries := get_max_ntries()
	paths := vtest.filter_vtest_only(tests, basepath: dir)
	for path in paths {
		tasks.all << TaskDescription{
			evars:            evars
			vexe:             if custom_vexe != '' { custom_vexe } else { tasks.vexe }
			dir:              dir
			voptions:         voptions
			result_extension: result_extension
			path:             path
			is_module:        is_module
			max_ntries:       max_ntries
		}
	}
}

fn bstep_message(mut bench benchmark.Benchmark, label string, msg string, sduration time.Duration) string {
	return bench.step_message_with_label_and_duration(label, msg, sduration)
}

// fixture_compiler_jobs is how many worker threads each fixture compiler gets, while `fixture_jobs`
// fixtures compile at once on `available_cpus`, and at most the `configured_jobs` of VJOBS.
fn fixture_compiler_jobs(available_cpus int, fixture_jobs int, configured_jobs int) int {
	mut jobs := available_cpus / if fixture_jobs < 1 { 1 } else { fixture_jobs }
	if jobs > configured_jobs {
		jobs = configured_jobs
	}
	return if jobs < 1 { 1 } else { jobs }
}

// process an array of tasks in parallel, using no more than vjobs worker threads
fn (mut tasks Tasks) run() ! {
	if tasks.all.len == 0 {
		return
	}
	if tasks.output_dir != '' {
		os.mkdir(tasks.output_dir) or { panic(err) }
	}
	tasks.show_cmd = show_cmd
	vjobs := if tasks.parallel_jobs > 0 { tasks.parallel_jobs } else { runtime.nr_jobs() }
	// The fixture compilers share the CPUs with each other, like the compilers of `v test`:
	// with every core busy running fixtures, the worker threads of each one only add
	// overhead (one thread each retires about 12% fewer instructions).
	previous_vjobs := os.getenv_opt('VJOBS')
	os.setenv('VJOBS', fixture_compiler_jobs(runtime.nr_cpus(), vjobs, runtime.nr_jobs()).str(),
		true)
	defer {
		if value := previous_vjobs {
			os.setenv('VJOBS', value, true)
		} else {
			os.unsetenv('VJOBS')
		}
	}
	mut bench := benchmark.new_benchmark()
	bench.set_total_expected_steps(tasks.all.len)
	mut work := chan TaskDescription{cap: tasks.all.len}
	mut results := chan TaskDescription{cap: tasks.all.len}
	mut m_skip_files := skip_files.clone()
	if v_ci_ubuntu_musl {
		m_skip_files << skip_on_ubuntu_musl
	}
	if v_ci_musl {
		m_skip_files << skip_on_ci_musl
	}
	if v_ci_cstrict {
		m_skip_files << skip_on_cstrict
	}
	$if noskip ? {
		m_skip_files = []
	}
	$if tinyc {
		// Note: tcc does not support __has_include, so the detection mechanism
		// used for the other compilers does not work. It still provides a
		// cleaner error message, than a generic C error, but without the explanation.
		m_skip_files << 'vlib/v/checker/tests/missing_c_lib_header_1.vv'
		m_skip_files << 'vlib/v/checker/tests/missing_c_lib_header_with_explanation_2.vv'
		m_skip_files << 'vlib/v/checker/tests/comptime_value_d_in_include_errors.vv'
		m_skip_files << 'vlib/v/checker/tests/missing_shader_header_1.vv'
		// tcc has no `%=` operand in inline assembly templates.
		m_skip_files << 'vlib/v/checker/tests/asm_raw_label_ok.vv'
	}
	$if msvc {
		m_skip_files << 'vlib/v/checker/tests/asm_alias_does_not_exist.vv'
		m_skip_files << 'vlib/v/checker/tests/asm_immutable_err.vv'
		m_skip_files << 'vlib/v/checker/tests/asm_raw_label_ok.vv'
		// TODO: investigate why MSVC regressed
		m_skip_files << 'vlib/v/checker/tests/missing_c_lib_header_1.vv'
		m_skip_files << 'vlib/v/checker/tests/missing_c_lib_header_with_explanation_2.vv'
		m_skip_files << 'vlib/v/checker/tests/comptime_value_d_in_include_errors.vv'
		m_skip_files << 'vlib/v/checker/tests/missing_shader_header_1.vv'
	}
	$if windows {
		m_skip_files << 'vlib/v/checker/tests/invalid_utf8_string.vv'
		m_skip_files << 'vlib/v/checker/tests/modules/deprecated_module'
	}
	for i in 0 .. tasks.all.len {
		if tasks.all[i].path in m_skip_files {
			tasks.all[i].is_skipped = true
		}
		work <- tasks.all[i]
	}
	work.close()
	for _ in 0 .. vjobs {
		spawn work_processor(work, results)
	}
	if should_show_details {
		println('')
	}
	mut line_can_be_erased := true
	mut total_errors := 0
	for _ in 0 .. tasks.all.len {
		mut task := TaskDescription{}
		task = <-results
		bench.step()
		if task.is_skipped {
			bench.skip()
			if should_show_details {
				eprintln(bstep_message(mut bench, benchmark.b_skip, task.path, task.took))
				line_can_be_erased = false
			}
			continue
		}
		if task.is_error {
			total_errors++
			bench.fail()
			eprintln(bstep_message(mut bench, benchmark.b_fail, task.path, task.took))
			println('============')
			println('failed cmd: ${task.cli_cmd}')
			println('expected_out_path: ${task.expected_out_path}')
			println('============')
			println('expected (len: ${task.expected.len:5}, hash: ${task.expected.hash()}):')
			println(task.expected)
			println('============')
			println('found    (len: ${task.found___.len:5}, hash: ${task.found___.hash()}):')
			println(task.found___)
			println('============\n')
			diff_content(task.expected, task.found___)
			line_can_be_erased = false
		} else {
			bench.ok()
			assert true
			if tasks.show_cmd {
				eprintln(bstep_message(mut bench, benchmark.b_ok, '${task.cli_cmd}', task.took))
				line_can_be_erased = true
			} else {
				if should_show_details {
					// local mode:
					if line_can_be_erased {
						term.clear_previous_line()
					}
					println(bstep_message(mut bench, benchmark.b_ok, task.path, task.took))
					line_can_be_erased = true
				}
			}
		}
	}
	bench.stop()
	if should_show_details {
		eprintln(term.h_divider('-'))
	}
	eprintln(bench.total_message(tasks.label))
	if tasks.output_dir != '' {
		os.rmdir_all(tasks.output_dir) or { panic(err) }
	}
	if total_errors != 0 {
		return error('${tasks.label}: ${total_errors} failed')
	}
}

// a single worker thread spends its time getting work from the `work` channel,
// processing the task, and then putting the task in the `results` channel
fn work_processor(work chan TaskDescription, results chan TaskDescription) {
	for {
		mut task := <-work or { break }
		mut i := 0
		for i = 1; i <= task.max_ntries; i++ {
			// reset the .is_error flag, from the potential previous retries, otherwise it can
			// be set on the first retry, all the next retries can succeed, and the task will
			// be still considered failed, with a very puzzling non difference reported.
			task.is_error = false
			sw := time.new_stopwatch()
			task.execute()
			task.took = sw.elapsed()
			cli_cmd := task.get_cli_cmd()
			if !task.is_error {
				if i > 1 {
					eprintln('>    succeeded after ${i:3}/${task.max_ntries} retries, doing `${cli_cmd}`')
				}
				break
			}
			eprintln('>    failed ${i:3}/${task.max_ntries} times, doing `${cli_cmd}`')
			if i <= task.max_ntries {
				time.sleep(100 * time.millisecond)
			}
		}
		task.ntries = i
		results <- task
	}
}

fn (mut task TaskDescription) get_cli_cmd() string {
	program := task.path
	cmd_prefix := if task.evars.len > 0 { '${task.evars} ' } else { '' }
	cli_cmd := '${cmd_prefix}${os.quoted_path(task.vexe)} ${task.voptions} ${os.quoted_path(program)}'
	return cli_cmd
}

// actual processing; Note: no output is done here at all
fn (mut task TaskDescription) execute() {
	if task.is_skipped {
		return
	}
	cli_cmd := task.get_cli_cmd()
	program := task.path
	mut command := [task.vexe, ...(os.split_args(task.voptions) or { panic(err) }), program]
	if task.evars != '' {
		command.prepend(os.split_args(task.evars) or { panic(err) })
		command.prepend('env')
	}
	res := os.exec(command)
	expected_out_path := task.path.replace('.vv', '') + task.result_extension
	task.expected_out_path = expected_out_path
	task.cli_cmd = cli_cmd
	if should_autofix && !os.exists(expected_out_path) {
		os.create(expected_out_path) or { panic(err) }
	}
	mut expected := os.read_file(expected_out_path) or { panic(err) }
	task.expected = clean_line_endings(expected)
	mut found := res.output
	$if windows {
		found = fixturetest.slash_diagnostic_paths(found)
	}
	task.found___ = clean_line_endings(found)
	if task.expected != task.found___ {
		task.is_error = true
		if should_autofix {
			os.write_file(expected_out_path, found) or { panic(err) }
		}
	}
}

// fixture_outputs lists the executables and macOS debug symbol bundles that exist next to
// the `.vv` fixtures of `dirs`, which is where compiling a fixture writes them, and the
// folders with the C source of debug builds.
fn fixture_outputs(dirs []string) []string {
	mut outputs := []string{}
	for dir in dirs {
		for entry in os.ls(dir) or { continue } {
			if entry.starts_with('.') && entry.contains('.v3cc.') {
				outputs << os.join_path(dir, entry)
				continue
			}
			if !entry.ends_with('.vv') {
				continue
			}
			base := os.join_path(dir, entry.all_before_last('.vv'))
			for candidate in [base, base + '.exe', base + '.dSYM'] {
				if os.exists(candidate) {
					outputs << candidate
				}
			}
		}
	}
	return outputs
}

fn clean_line_endings(s string) string {
	mut res := s.trim_space()
	res = res.replace(' \n', '\n')
	res = res.replace(' \r\n', '\n')
	res = res.replace('\r\n', '\n')
	res = res.trim('\n')
	return res
}

fn chunks(s string, chunk_size int) string {
	mut res := []string{}
	for i := 0; i < s.len; i += chunk_size {
		res << s#[i..i + chunk_size]
	}
	return res.join('\n')
}

fn chunka(s []u8, chunk_size int) string {
	mut res := []string{}
	for i := 0; i < s.len; i += chunk_size {
		res << s#[i..i + chunk_size].str()
	}
	return res.join('\n')
}

fn diff_content(expected string, found string) {
	println(term.bold(term.yellow('diff: ')))
	if diff_ := diff.compare_text(expected, found) {
		println(diff_)
	} else {
		println('>>>> `${err}`; dumping bytes instead...')
		println('expected bytes:\n${chunka(expected.bytes(), 25)}')
		println('   found bytes:\n${chunka(found.bytes(), 25)}')
		println('============')
		println('  expected hex:\n${chunks(expected.hex(), 80)}')
		println('     found hex:\n${chunks(found.hex(), 80)}')
	}
	println('============\n')
}

fn get_tests_in_dir(dir string, is_module bool) []string {
	files := os.ls(dir) or { panic(err) }
	mut tests := files.clone()
	if !is_module {
		tests = files.filter(it.ends_with('.vv'))
	} else {
		tests = files.filter(!it.ends_with('.out'))
	}
	tests.sort()
	return tests
}

fn get_max_ntries() int {
	return if v_ci_musl { 3 } else { 1 }
}

fn test_fixture_compilers_share_the_cpus_within_vjobs() {
	assert fixture_compiler_jobs(18, 18, 18) == 1
	assert fixture_compiler_jobs(16, 4, 16) == 4
	assert fixture_compiler_jobs(16, 1, 4) == 4
	assert fixture_compiler_jobs(2, 8, 8) == 1
}
