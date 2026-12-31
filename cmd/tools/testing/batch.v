module testing

import os
import arrays
import time
import runtime
import benchmark
import sync.pool
import v.cmdexec
import v.pref
import v.util.vtest

// Most of the time of a module's internal test (a `_test.v` file that declares the
// module it tests) is the compilation of the whole module, and a small `main` test
// pays the fixed cost of a whole program (the runtime, the C compilation, the link).
// By default a binary holds up to 32 compatible internal tests of one module
// or 16 test programs from one directory.
// Failed batches retry their files separately, with smaller groups tried first when
// a large batch hits the compiler memory limit. `VTEST_NO_BATCH=1` turns batching off.
const test_batch_size_env = 'VTEST_BATCH_SIZE'
const test_batch_disable_env = 'VTEST_NO_BATCH'
const default_test_batch_size = 16
// A batch of a module's internal tests compiles the whole module once. The limit
// can be set for runners with less memory or to split a long-running suite.
const test_module_batch_size_env = 'VTEST_MODULE_BATCH_SIZE'
const default_test_module_batch_size = 32
// A batch compiles several programs as one, and a combination can need far more
// memory than any of its files alone (several empty interfaces in one program grow
// cgen's memory steeply). It gets a limit of its own, so such a batch fails early
// and its files run one by one under the usual limit.
const test_batch_memory_limit_env = 'VTEST_BATCH_MEMORY_LIMIT'
const default_test_batch_memory_limit_mib = 4096
const test_batch_memory_retry_size = 32

// With VTEST_LIST_UNITS=path, `v test` only writes there what it would run: a line for each
// file, and an empty line between those of two units, the files that it builds into one binary.
// vlib/v/test_all.vsh deals the units out to several runners.
const test_list_units_env = 'VTEST_LIST_UNITS'

// A file that uses one of these is run on its own: test directives configure one
// file (but see test_batch_directives_allow), and the rest change or depend on
// state of the whole process. `$if threads` holds when any file starts a thread. A `fn main`
// of a module's internal test is an ordinary function of the module; one in two files
// collides by name. The suite hooks of a file of a batch run before the first and after
// the last test of that file, as when it runs alone. A directive is a comment; the other
// markers and the identifiers below are looked for outside comments, where code uses them.
const test_batch_directive_marker = '// v test'
const test_batch_excluded_markers = ['os.executable(', 'os.args', 'arguments()', 'g_main_argv',
	'$if threads', '$if !threads']
// Match identifiers so whitespace, aliases and function values are covered.
const test_batch_process_identifiers = ['before_each', 'after_each', 'exit', '_Exit', '_exit',
	'quick_exit', 'setenv', 'unsetenv', 'putenv', 'clearenv', 'chdir', 'fchdir', '_chdir']

// A test with this line shares a binary though some of the above suggest that it should not:
// it puts the environment and the working folder back after each of its tests, it reads
// `os.args` without expecting certain arguments, and passes flags like `-nocache` only to the
// compilers that it starts. It is for tests of a program that is slow to compile, such as those
// of `cmd/v` and of the compiler's modules.
const test_batch_allowed_line = '// vtest batch: allowed'
// What still keeps such a file out: a program that ends itself or starts itself again, and
// hooks around every test, would affect the other files of the batch.
const test_batch_allowed_excluded_markers = ['os.executable(', 'g_main_argv', '$if threads',
	'$if !threads']
const test_batch_allowed_excluded_identifiers = ['before_each', 'after_each', 'exit', '_Exit',
	'_exit', 'quick_exit']

// test_file_allows_batch reports whether `source` has the line `// vtest batch: allowed`.
fn test_file_allows_batch(source string) bool {
	return source.contains(test_batch_allowed_line)
		&& source.split_into_lines().any(it.trim_space_right() == test_batch_allowed_line)
}

// test_file_import_group returns the group of large modules whose tests are batched with each
// other (see vtest.test_import_group). A `module main` test that allows batching has none: the
// other sources of its directory, and not its own imports, decide how large its program is.
pub fn test_file_import_group(source string, module_name string) string {
	if module_name == 'main' && test_file_allows_batch(source) {
		return ''
	}
	return vtest.test_import_group(source)
}

// A test file that uses one of these starts other programs, mostly the compiler, and runs
// far longer than it takes to compile: seconds, where most tests take milliseconds.
const test_unit_program_markers = ['@VEXE', 'os.execute(', 'os.exec(', 'os.system(', 'cmdexec.',
	'os.new_process(', 'os.execvp(', 'native_fixture.']

// A test file that asks for `-prod` (`// vtest vflags: -prod`) is compiled and linked by an
// optimizing C compiler, with its native dependencies: minutes, where others take seconds.
const test_unit_prod_weight = 1000

// Large imports add a compile cost once per binary, even when several files use them.
const test_unit_network_compile_weight = 4
const test_unit_compiler_compile_weight = 9

// A test file that mentions one of these builds the compiler: half a minute for each build.
const test_unit_compiler_build_markers = ["'v.v'", "/v.v'", "'cmd', 'v')"]
const test_unit_native_compiler_build_markers = ['native_fixture.run(', 'native_fixture.build(']

// test_unit_compiler_build_weight estimates the cost of building another compiler.
pub const test_unit_compiler_build_weight = 150

fn test_file_builds_compiler(source string, code string) bool {
	return test_unit_compiler_build_markers.any(source.contains(it))
		|| test_unit_native_compiler_build_markers.any(code.contains(it))
}

// Optimized freestanding builds compile their runtime along with each probe.
const test_unit_optimized_freestanding_weight = 75

// Compiler-cache suites build each fixture several times to verify cache reuse.
const test_unit_compiler_cache_weight = 100

fn test_file_builds_optimized_freestanding(source string) bool {
	return source.contains_any_substr(["'-freestanding'", '"-freestanding"'])
		&& source.contains_any_substr(["'-prod'", '"-prod"'])
}

fn test_file_exercises_compiler_cache(source string, test_count int) bool {
	return test_count >= 3 && source.contains_any_substr(["'-show-timings'", '"-show-timings"'])
		&& source.contains_any_substr(["'V3_CACHE_TRACE'", '"V3_CACHE_TRACE"'])
}

// test_file_starts_autofree_compiler identifies nested calls that launch the ownership compiler.
pub fn test_file_starts_autofree_compiler(source string) bool {
	if !source.contains_any_substr(["'-autofree'", '"-autofree"', "'-ownership'", '"-ownership"',
		"'--ownership'", '"--ownership"', "'-downership'", '"-downership"']) {
		return false
	}
	code := test_code_text(source)
	return test_unit_program_markers.any(code.contains(it))
}

// test_file_weight estimates a source file's scheduling cost relative to a small test.
pub fn test_file_weight(source string) int {
	if source.contains('-prod') && '-prod' in test_file_vflags(source).fields() {
		return test_unit_prod_weight
	}
	if !test_unit_program_markers.any(source.contains(it)) {
		return 1
	}
	code := test_code_text(source)
	if test_unit_program_markers.any(code.contains(it)) {
		test_count := code.count('fn test_')
		return 5 + 3 * test_count +
			if test_file_builds_compiler(source, code) {
				test_unit_compiler_build_weight
			} else if test_file_exercises_compiler_cache(source, test_count) {
				test_unit_compiler_cache_weight
			} else if test_file_builds_optimized_freestanding(source) {
				test_unit_optimized_freestanding_weight
			} else {
				0
			}
	}
	return 1
}

@[params]
struct TestPlanningInputs {
	sources        map[string]string
	resolved_paths map[string]string
}

// test_units_longest_first orders the units of a pool of several runners by how long they
// are likely to take. It includes the time to compile large imports and the time spent
// running other programs from tests. A batch compiles its imports once and runs its files
// one after the other. Starting expensive units early keeps workers busy toward the end.
fn test_units_longest_first(units []string, prioritize_large_imports bool, input TestPlanningInputs) []string {
	mut weights := []u64{len: units.len}
	mut autofree_bootstrap_unit := -1
	for i, unit in units {
		mut needs_autofree := false
		mut compile_weight := 0
		for file in unit.split('\n') {
			source := input.sources[file] or { os.read_file(file) or { continue } }
			weights[i] += u64(test_file_weight(source))
			needs_autofree = needs_autofree || test_file_starts_autofree_compiler(source)
			if prioritize_large_imports {
				import_weight := match vtest.test_import_group(source) {
					'compiler' { test_unit_compiler_compile_weight }
					'network' { test_unit_network_compile_weight }
					else { 0 }
				}
				if import_weight > compile_weight {
					compile_weight = import_weight
				}
			}
		}
		weights[i] += u64(compile_weight)
		if needs_autofree && (autofree_bootstrap_unit < 0 || weights[i] < weights[autofree_bootstrap_unit]) {
			autofree_bootstrap_unit = i
		}
	}
	if autofree_bootstrap_unit >= 0 {
		// Start a short probe early to build the cached compiler the rest can use.
		weights[autofree_bootstrap_unit] += test_unit_compiler_build_weight
	}
	return units_by_descending_weight(units, weights)
}

// tool_units_largest_first orders vet and format batches by their total input size.
fn (ts &TestSession) tool_units_largest_first(units []string) []string {
	mut weights := []u64{len: units.len}
	vet_planned := ts.vet_batch_files.len > 0
	for i, unit in units {
		for file in unit.split('\n') {
			if vet_planned {
				if size := ts.vet_batch_files[file].source_size {
					weights[i] += size
					continue
				}
			}
			info := os.stat(file) or { continue }
			weights[i] += info.size
		}
	}
	return units_by_descending_weight(units, weights)
}

fn units_by_descending_weight(units []string, weights []u64) []string {
	mut order := []int{len: units.len, init: index}
	order.sort_with_compare(fn [weights] (a &int, b &int) int {
		left, right := weights[*a], weights[*b]
		if left != right {
			return if left < right { 1 } else { -1 }
		}
		return *a - *b
	})
	return order.map(units[it])
}

// test_batch_renamed_type_name reports whether the compiler gives the top-level name `name`
// of a file with the top-level names `names` a name of its own, when an earlier file of the
// batch declares it too: the name of a type (V spells types with a capital letter), or of a
// method of a type of the file.
fn test_batch_renamed_type_name(name string, names []string) bool {
	type_name := name.all_before('.')
	if type_name.len == 0 || !type_name[0].is_capital() || type_name == 'C'
		|| type_name in test_batch_kept_type_names {
		return false
	}
	return type_name == name || type_name in names
}

// test_batch_renamed_value_name reports whether the compiler gives the top-level name
// `name` of a file with the constants `consts` a name of its own, when an earlier file of
// the batch declares it too: the name of a function or of a global (both spelled in lower
// case, as constants are), other than a test function or one called by its name. For
// constants, see TestBatch.renames_const_of.
fn test_batch_renamed_value_name(name string, consts []string) bool {
	return name.len > 0 && !name[0].is_capital() && !name.contains('.')
		&& !name.starts_with('test_') && name !in test_batch_kept_value_names && name !in consts
}

// Functions that the program or the test harness calls by their names, and the names that
// `sort(a < b)` and `map(it)` give their values (see batch_kept_value_names in
// vlib/v/driver/batch_test_types.v).
const test_batch_kept_value_names = ['main', 'init', 'cleanup', 'builtin_init', 'testsuite_begin',
	'testsuite_end', 'before_each', 'after_each', 'a', 'b', 'it']

// The compiler keeps the names of these types, which it gives a meaning of their own (see
// batch_kept_type_names in vlib/v/driver/batch_test_types.v).
const test_batch_kept_type_names = ['Array', 'Builder', 'Context', 'Drop', 'Error', 'IError',
	'MessageError', 'Option', 'Result']

// The suite hooks that run before the first and after the last test of a file.
const test_batch_suite_hooks = ['testsuite_begin', 'testsuite_end']

// Native directives and exports affect the whole binary, including other files of
// an internal test module. For example, a test's `#flag -D` can change a sibling's C code.
const test_batch_native_directives = ['#flag', '#include', '#pkgconfig', '#define', '#undef']
const test_batch_native_attributes = ['@[export', '@[noinit]', '@[console]', '@[windows_stdcall]']

struct TestBatchCandidate {
	key    string
	names  []string
	consts []string
	source string
	// An explicitly declared module, including `module main` with sibling sources.
	module_test bool
	// A test expected to spend a long time starting other programs.
	long bool
}

struct TestBatch {
	key string
mut:
	files   []string
	names   map[string]bool
	consts  []string
	sources []string
	// A file of the batch is long, see TestBatchCandidate.
	long bool
}

// Keep a file with this many test functions and a program launch apart from other long files.
const test_batch_long_tests = 20

// fits reports whether `candidate` can join the batch: no top-level name of one
// file is declared by another, and no constant of one is a word of another's
// source. A constant of the module conflicts with a local or an import alias of
// the same name in another file (`const it`, `const os`), which only shows up as
// a word there. A test function may share its name: the compiler renames that of
// a later file of a batch (`fn test_main()` in many files), as long as nothing in
// that file but its declaration names it. It renames the suite hooks of every file
// (test_batch_candidate keeps out files that call theirs), and a type, function or global
// that an earlier file of the batch declares too (`struct Foo`, `fn helper()` in many
// files), though the program still prints its name as spelled.
fn (batch &TestBatch) fits(candidate TestBatchCandidate) bool {
	if batch.long && candidate.long {
		return false
	}
	for name in candidate.names {
		if name !in batch.names || name in test_batch_suite_hooks
			|| test_batch_renamed_type_name(name, candidate.names)
			|| test_batch_renamed_value_name(name, candidate.consts)
			|| batch.renames_const_of(candidate, name) {
			continue
		}
		if !(name.starts_with('test_')
			&& candidate.source.count(name) == 1 && source_mentions_word(candidate.source, name)) {
			return false
		}
	}
	for name in candidate.consts {
		if !batch.renames_const_of(candidate, name)
			&& batch.sources.any(source_mentions_word(it, name)) {
			return false
		}
	}
	for name in batch.consts {
		if !batch.renames_const_of(candidate, name) && source_mentions_word(candidate.source, name) {
			return false
		}
	}
	return true
}

// renames_const_of reports whether the compiler renames the constant `name` of `candidate`
// in the batch: a constant at the top level of a file of the batch and of `candidate` (the
// constants of `$if` branches are not renamed, nor `test_` names, those of test functions).
// The word is then the candidate's own constant in its source, and the batch's in theirs.
fn (batch &TestBatch) renames_const_of(candidate TestBatchCandidate, name string) bool {
	return name.len > 0 && !name[0].is_capital() && !name.starts_with('test_')
		&& name !in test_batch_kept_value_names
		&& name in candidate.consts && name in candidate.names && name in batch.consts
		&& name in batch.names
}

fn test_batch_memory_limit_mib() int {
	value := os.getenv(test_batch_memory_limit_env).int()
	return if value > 0 { value } else { default_test_batch_memory_limit_mib }
}

// test_batch_size returns how many test files the runner builds into one binary at
// most: `VTEST_BATCH_SIZE`, or 16.
pub fn test_batch_size() int {
	value := os.getenv(test_batch_size_env)
	if value == '' {
		return default_test_batch_size
	}
	return value.int()
}

// test_module_batch_size returns how many internal tests of one module the runner
// builds into one binary at most: `VTEST_MODULE_BATCH_SIZE`, an explicit
// `VTEST_BATCH_SIZE`, or 32 by default.
pub fn test_module_batch_size() int {
	value := os.getenv(test_module_batch_size_env)
	if value != '' {
		return value.int()
	}
	if os.getenv(test_batch_size_env) != '' {
		return test_batch_size()
	}
	return default_test_module_batch_size
}

// can_batch_tests reports whether this session compiles and runs plain test files,
// the only mode that batches them.
fn (ts &TestSession) can_batch_tests() bool {
	if os.getenv(test_batch_disable_env) !in ['', '0'] {
		return false
	}
	if !ts.will_compile || ts.exec_mode != .compile_and_run || ts.show_stats || ts.build_tools
		|| ts.resume_dir != '' {
		return false
	}
	vargs := os.split_args(ts.vargs) or { return false }
	return test_batch_accepts_args(vargs) && (test_batch_size() > 1 || test_module_batch_size() > 1)
}

fn test_batch_accepts_args(args []string) bool {
	mut i := 0
	for i < args.len {
		arg := args[i]
		if arg in ['fmt', 'vet', '-b', '-backend', '-native', '-stats', '-o', '-output', '-prof',
			'-profile'] || arg.starts_with('-b=') || arg.starts_with('-backend=') {
			return false
		}
		if arg == '-cf' || pref.option_may_consume_value(arg) {
			i++
		}
		i++
	}
	return true
}

// test_units returns what the pool of test runners works on: each element is
// either a single file, or the files of one batch joined with newlines. A batch
// takes the place of its first file in the order of `files`.
fn (mut ts TestSession) test_units(files []string, input TestPlanningInputs) []string {
	ts.batch_tools = ts.can_batch_tool_runs()
	if ts.batch_tools {
		return ts.tool_units(files)
	}
	if !ts.can_batch_tests() {
		return files.clone()
	}
	max_size := test_batch_size()
	module_max_size := test_module_batch_size()
	mut skipped := map[string]bool{}
	for file in ts.skip_files {
		skipped[file] = true
	}
	mut batches := []TestBatch{}
	mut open_batches := map[string][]int{}
	// The unit of each position: a file, or the index of a batch.
	mut unit_files := []string{cap: files.len}
	mut unit_batches := []int{cap: files.len}
	for file in files {
		candidate := ts.test_batch_candidate(file, skipped, input) or {
			unit_files << file
			unit_batches << -1
			continue
		}
		limit := if candidate.module_test { module_max_size } else { max_size }
		if limit <= 1 {
			unit_files << file
			unit_batches << -1
			continue
		}
		mut target := -1
		for bi in open_batches[candidate.key] {
			batch := batches[bi]
			if batch.files.len < limit && batch.fits(candidate) {
				target = bi
				break
			}
		}
		if target < 0 {
			target = batches.len
			batches << TestBatch{
				key: candidate.key
			}
			mut indexes := open_batches[candidate.key]
			indexes << target
			open_batches[candidate.key] = indexes
			unit_files << ''
			unit_batches << target
		}
		batches[target].files << file
		batches[target].long = batches[target].long || candidate.long
		for name in candidate.names {
			batches[target].names[name] = true
		}
		batches[target].consts << candidate.consts
		batches[target].sources << candidate.source
	}
	mut units := []string{cap: unit_files.len}
	for i, file in unit_files {
		bi := unit_batches[i]
		if bi < 0 {
			units << file
		} else {
			units << batches[bi].files.join('\n')
		}
	}
	return units
}

// unit_batch_sizes returns the number of files of each unit that is a batch. The keys are the
// paths that run_test_batch reports for it: those of the first files.
fn (ts &TestSession) unit_batch_sizes(units []string) map[string]int {
	mut sizes := map[string]int{}
	for unit in units {
		files := unit.split('\n')
		if files.len > 1 {
			sizes[ts.resolved_test_path(files[0])] = files.len
		}
	}
	return sizes
}

// write_units writes the units of `files` to the file `list` (see test_list_units_env).
fn (mut ts TestSession) write_units(list string, files []string, input TestPlanningInputs) ! {
	os.write_file(list, ts.test_units(files, input).map(it + '\n').join('\n'))!
}

// test_batch_candidate returns the batch key (directory and module) and the
// top-level names of `file`, when it can share a binary with other tests.
fn (ts &TestSession) test_batch_candidate(file string, skipped map[string]bool, input TestPlanningInputs) ?TestBatchCandidate {
	name := os.file_name(file)
	// `.js.v` and other suffixes select another backend or architecture. A `.c.v` test
	// runs with `-b c`, which is the backend of every batch (can_batch_tests).
	if !(name.ends_with('_test.v') || name.ends_with('_test.c.v'))
		|| name.all_before_last('_test.').contains('.') {
		return none
	}
	real_file := input.resolved_paths[file] or { os.real_path(file) }
	if real_file in skipped {
		return none
	}
	// Programs that a test writes out or compiles are string literals: what they
	// declare or call is not part of the test binary.
	original := input.sources[file] or { os.read_file(real_file) or { return none } }
	allowed := test_file_allows_batch(original)
	if !allowed && test_uses_own_module_cache(real_file, TestDetails{
		own_cache: test_chooses_own_cache(original)
	}) {
		return none
	}
	mut source := test_code_text(original)
	// A `testsuite_begin` that only unsets environment variables does the same when it
	// runs once for a whole batch of files that all have it (see test_env_cleanup_hook).
	// In a file that allows batching it is a hook like any other.
	mut hook := ''
	if !allowed {
		if cleanup := test_env_cleanup_hook(source, original) {
			source = source[..cleanup.start] + ' '.repeat(cleanup.end - cleanup.start) +
				source[cleanup.end..]
			hook = cleanup.text
		}
	}
	// The code alone: a word in a comment neither runs nor declares anything.
	code := test_text(source)
	// Process state can leak even when a test saves some of it and defers cleanup.
	process_identifiers := if allowed {
		test_batch_allowed_excluded_identifiers
	} else {
		test_batch_process_identifiers
	}
	excluded_markers := if allowed {
		test_batch_allowed_excluded_markers
	} else {
		test_batch_excluded_markers
	}
	if process_identifiers.any(source_mentions_word(code, it))
		|| excluded_markers.any(source_contains_marker(code, it))
		|| source_contains_marker(source, test_batch_directive_marker)
		|| (code.contains_u8(`#`) && test_batch_native_directives.any(code.contains(it)))
		|| (code.contains_u8(`@`) && test_batch_native_attributes.any(code.contains(it))) {
		return none
	}
	if !ts.test_batch_directives_allow(source) {
		return none
	}
	vflags := test_file_vflags(source)
	if vflags != '' && !test_batch_accepts_args(os.split_args(vflags) or { return none }) {
		return none
	}
	// The compiler renames the suite hooks of each file of a batch, which a call breaks.
	if test_batch_suite_hooks.any(code.count(it) > 1) {
		return none
	}
	lines := source.split_into_lines()
	mut module_name := test_file_module(lines)
	module_test := module_name !in ['', 'main']
	if !module_test {
		// A test that says `module main` is compiled with the other `main` sources of
		// its directory, one without a module clause is not; their batches differ.
		group := if source.contains('import ') {
			test_file_import_group(source, module_name)
		} else {
			''
		}
		module_name = if module_name == 'main' { 'main with its directory' } else { 'main' }
		if group != '' {
			module_name += '\nimports of the ${group}'
		}
	}
	names := test_file_top_level_names(lines)
	mut words := if source.contains('const') { test_file_const_names(lines) } else { []string{} }
	// A type named with one capital letter is spelled like a generic parameter of
	// another file (`struct T` and `fn f[T]()`), which then names the type.
	words << names.filter(it.len == 1 && it[0].is_capital())
	// A file that allows batching is slow to compile, not to run.
	long := if !allowed && test_unit_program_markers.any(source.contains(it)) {
		test_count := source.count('fn test_')
		test_count >= test_batch_long_tests || test_file_builds_compiler(original, source)
			|| test_file_exercises_compiler_cache(original, test_count)
			|| test_file_builds_optimized_freestanding(original)
			|| test_file_starts_autofree_compiler(original)
	} else {
		false
	}
	return TestBatchCandidate{
		key:         os.dir(real_file) + '\n' + module_name + if hook != '' {
			'\n' + hook
		} else {
			''
		} +
			'\nvflags ' + vflags +
			if ts.adds_enable_globals(real_file, code) { '\nglobals' } else { '' } +
			if source.contains('// vtest retry:') && test_file_retries(lines) {
				'\nretry'
			} else {
				''
			}
		names:       names
		consts:      words
		module_test: module_test
		long:        long
		source:      source
	}
}

// test_file_retries reports whether the file has a `// vtest retry:` line. Such tests failed
// now and then (most for a C toolchain race on Windows); a batch keeps them apart from the
// other files, so that a failure sends only them back to running one by one.
fn test_file_retries(lines []string) bool {
	return lines.any(it.starts_with('// vtest retry:'))
}

// adds_enable_globals reports whether the file at the real path `path` needs other flags than
// its neighbours because of test_path_enables_globals: not in a session that compiles all of
// its files with `-enable-globals`, and not when only its name has `global` and its code,
// `code`, declares none. Many compiler tests are named after what their string literals declare.
fn (ts &TestSession) adds_enable_globals(path string, code string) bool {
	return test_path_enables_globals(path) && '-enable-globals' !in ts.vargs.fields()
		&& (code.contains('__global') || test_path_enables_globals(os.dir(path)))
}

// test_path_enables_globals reports whether run_test_file compiles the file at the real
// path `path` with `-enable-globals`: when `global` is anywhere in that path.
fn test_path_enables_globals(path string) bool {
	return path.contains('global')
}

// test_file_vflags returns the flags of the last `// vtest vflags:` line of `source`, which
// get_test_details applies to a file that runs on its own.
fn test_file_vflags(source string) string {
	if !source.contains('// vtest vflags:') {
		return ''
	}
	mut vflags := ''
	for line in source.split_into_lines() {
		if line.starts_with('// vtest vflags:') {
			vflags = line.all_after(':').trim_space()
		}
	}
	return vflags
}

struct TestEnvCleanupHook {
	start int
	end   int
	text  string
}

// test_env_cleanup_hook finds a `fn testsuite_begin` whose body only has lines like
// `os.unsetenv('VFLAGS')` and `os.setenv('VCOLORS', 'never', true)`, maybe in one
// `if os.getenv('VFLAGS').contains('msvc') {` block, and comments, in the code text
// `code` of the file `original`. Files with the same such hook share a batch: each sets
// the same variables before its tests, and the change stays for the files after it.
fn test_env_cleanup_hook(code string, original string) ?TestEnvCleanupHook {
	head := 'fn testsuite_begin() {\n'
	start := if code.starts_with(head) {
		0
	} else {
		(code.index('\n' + head) or { return none }) + 1
	}
	body_start := start + head.len
	body_end := code.index_after('\n}', body_start - 1) or { return none }
	if body_end < body_start {
		return none
	}
	mut lines := []string{}
	mut in_condition := false
	mut unsets := 0
	for line in original[body_start..body_end].split_into_lines() {
		text := line.trim_space()
		if text == '' || text.starts_with('//') {
			continue
		}
		if !in_condition && test_env_hook_condition(text) {
			in_condition = true
			lines << text
			continue
		}
		if in_condition && text == '}' {
			in_condition = false
			lines << text
			continue
		}
		if !test_env_hook_unset(text) && !test_env_hook_set(text) {
			return none
		}
		lines << text
		unsets++
	}
	if unsets == 0 || in_condition {
		return none
	}
	return TestEnvCleanupHook{
		start: start
		end:   body_end + 2
		text:  lines.join('\n')
	}
}

// test_env_hook_unset reports whether `text` is `os.unsetenv('NAME')`.
fn test_env_hook_unset(text string) bool {
	return text.starts_with("os.unsetenv('") && text.ends_with("')")
		&& test_env_hook_name(text["os.unsetenv('".len..text.len - 2])
}

// test_env_hook_set reports whether `text` is `os.setenv('NAME', 'value', true)`, with a
// value without quotes or escapes.
fn test_env_hook_set(text string) bool {
	prefix := "os.setenv('"
	suffix := "', true)"
	if !text.starts_with(prefix) || !text.ends_with(suffix) {
		return false
	}
	rest := text[prefix.len..text.len - suffix.len]
	name := rest.all_before("', '")
	value := rest.all_after("', '")
	return name != rest && test_env_hook_name(name)
		&& !value.bytes().any(it in [`'`, `"`, `\\`, `$`])
}

// test_env_hook_condition reports whether `text` opens a block of a test_env_cleanup_hook:
// `if os.getenv('NAME').contains('text') {`.
fn test_env_hook_condition(text string) bool {
	prefix := "if os.getenv('"
	if !text.starts_with(prefix) || !text.ends_with("') {") {
		return false
	}
	rest := text[prefix.len..text.len - "') {".len]
	name := rest.all_before("').contains('")
	value := rest.all_after("').contains('")
	return name != rest && test_env_hook_name(name) && value.len > 0
		&& value.bytes().all(it.is_letter() || it.is_digit() || it in [`_`, `-`, `.`])
}

fn test_env_hook_name(name string) bool {
	return name != '' && name.bytes().all(it.is_letter() || it.is_digit() || it == `_`)
}

// test_batch_directives_allow reports whether the `// vtest` directives of `source`
// let it share a binary. `// vtest build:` does, when its constraint holds: it
// decides whether the file runs, not how. One that does not hold leaves the file to
// run, and be skipped, on its own. `// vtest vflags:` does too: the batch key holds
// the flags (test_file_vflags), so a batch only has files compiled with the same ones.
// `retry:` files share batches only with each other; `flaky:` marks tests that fail
// now and then, which would send their whole batch back to running file by file.
fn (ts &TestSession) test_batch_directives_allow(source string) bool {
	if !source.contains('// vtest') {
		return true
	}
	for line in source.split_into_lines() {
		if !line.contains('// vtest') {
			continue
		}
		// `// vtest ownership` only decides whether the file runs at all, like `build:`.
		if line.starts_with('// vtest vflags:') || line == '// vtest ownership'
			|| line.starts_with('// vtest ownership ') || line.starts_with('// vtest ownership\t') {
			continue
		}
		if line.trim_space_right() == test_batch_allowed_line {
			continue
		}
		// A `retry:` file batches only with other such files (test_file_retries), which
		// run one by one, with their retries, when their batch fails.
		if line.starts_with('// vtest retry:') {
			continue
		}
		if !line.starts_with('// vtest build:') {
			return false
		}
		holds := ts.build_environment.eval(line.all_after(':').trim_space()) or { false }
		if !holds {
			return false
		}
	}
	return true
}

// test_file_const_names lists the constants that the file declares, also those of
// compile-time branches (`$if`, `$match`), which are indented.
fn test_file_const_names(lines []string) []string {
	mut names := []string{}
	mut in_block := false
	for line in lines {
		trimmed := line.trim_space()
		if in_block {
			if trimmed.starts_with(')') {
				in_block = false
			} else if trimmed != '' && !trimmed.starts_with('//') {
				name := test_leading_ident(trimmed)
				if name != '' {
					names << name
				}
			}
			continue
		}
		mut rest := trimmed
		if rest.starts_with('pub ') {
			rest = rest[4..].trim_space()
		}
		if !rest.starts_with('const ') && !rest.starts_with('const(') {
			continue
		}
		rest = rest[5..].trim_space()
		if rest.starts_with('(') {
			in_block = true
			continue
		}
		name := test_leading_ident(rest)
		if name != '' {
			names << name
		}
	}
	return names
}

// source_contains_marker reports whether `marker` occurs in `source` where an
// identifier can start: `exit(` and `arguments()` are calls, while a test named
// `test_early_exit()` or `test_literal_arguments()` only ends with the same text.
fn source_contains_marker(source string, marker string) bool {
	mut start := 0
	for {
		idx := source.index_after_(marker, start)
		if idx < 0 {
			return false
		}
		if idx == 0 || !is_test_ident_char(source[idx - 1]) {
			return true
		}
		start = idx + 1
	}
	return false
}

// source_mentions_word reports whether `word` occurs in `source` as a whole
// identifier.
fn source_mentions_word(source string, word string) bool {
	mut start := 0
	for {
		idx := source.index_after_(word, start)
		if idx < 0 {
			return false
		}
		before_ok := idx == 0 || !is_test_ident_char(source[idx - 1])
		end := idx + word.len
		after_ok := end >= source.len || !is_test_ident_char(source[end])
		if before_ok && after_ok {
			return true
		}
		start = idx + 1
	}
	return false
}

// test_code_text returns `source` with the contents of its string literals
// replaced by spaces, keeping newlines, comments and the expressions of string
// interpolations. A misread literal only makes a batch fail to compile, after
// which its files run one by one.
fn test_code_text(source string) string {
	return test_text(source, keep_comments: true)
}

@[params]
struct TestTextOptions {
	keep_strings  bool // keep the contents of string literals
	keep_comments bool // keep `//` and `/* */` comments
}

// test_text returns `source` with the contents of its string literals and its
// comments replaced by spaces, except those that `opts` keeps. Newlines, rune
// literals and the expressions of string interpolations stay.
fn test_text(source string, opts TestTextOptions) string {
	blank_strings := !opts.keep_strings && (source.contains_u8(`'`) || source.contains_u8(`"`))
	blank_comments := !opts.keep_comments && source.contains_u8(`/`)
	if !blank_strings && !blank_comments {
		return source
	}
	out := source.clone()
	// Each open interpolation (`${`) is the brace depth inside it, and the string
	// that it continues, quote and all.
	mut interp_depths := []int{}
	mut interp_quotes := []u8{}
	mut quote := u8(0)
	mut raw := false
	mut i := 0
	for i < out.len {
		c := out[i]
		if quote != 0 {
			if !raw && c == `\\` && i + 1 < out.len {
				if blank_strings {
					blank_test_text_byte(out, i)
					blank_test_text_byte(out, i + 1)
				}
				i += 2
				continue
			}
			if c == quote {
				quote = 0
				i++
				continue
			}
			if !raw && c == `$` && i + 1 < out.len && out[i + 1] == `{` {
				interp_depths << 0
				interp_quotes << quote
				quote = 0
				i += 2
				continue
			}
			if blank_strings {
				blank_test_text_byte(out, i)
			}
			i++
			continue
		}
		if c == `/` && i + 1 < out.len && out[i + 1] == `/` {
			start := i
			for i < out.len && out[i] != `\n` {
				i++
			}
			if blank_comments {
				blank_test_text_range(out, start, i)
			}
			continue
		}
		if c == `/` && i + 1 < out.len && out[i + 1] == `*` {
			start := i
			mut depth := 1
			i += 2
			for i < out.len && depth > 0 {
				if out[i] == `/` && i + 1 < out.len && out[i + 1] == `*`
					&& (i + 2 >= out.len || out[i + 2] != `/`) {
					// Like the scanner, `/*/` (as in `//*/`) closes the comment instead
					// of opening a nested one.
					depth++
					i += 2
				} else if out[i] == `*` && i + 1 < out.len && out[i + 1] == `/` {
					depth--
					i += 2
				} else {
					i++
				}
			}
			if blank_comments {
				blank_test_text_range(out, start, i)
			}
			continue
		}
		if c == `\`` {
			// A rune literal, which can hold a quote.
			i++
			for i < out.len && out[i] != `\`` && out[i] != `\n` {
				if out[i] == `\\` {
					i++
				}
				i++
			}
			i++
			continue
		}
		if c == `'` || c == `"` {
			raw = i > 0 && out[i - 1] == `r` && (i == 1 || !is_test_ident_char(out[i - 2]))
			quote = c
			i++
			continue
		}
		if interp_depths.len > 0 {
			if c == `{` {
				interp_depths[interp_depths.len - 1]++
			} else if c == `}` {
				if interp_depths.last() == 0 {
					interp_depths.delete_last()
					quote = interp_quotes.pop()
					raw = false
				} else {
					interp_depths[interp_depths.len - 1]--
				}
			}
		}
		i++
	}
	return out
}

fn blank_test_text_byte(text string, i int) {
	if text[i] != `\n` {
		// test_text passes its private string copy.
		unsafe { text.str[i] = ` ` }
	}
}

fn blank_test_text_range(text string, start int, end int) {
	for i in start .. end {
		blank_test_text_byte(text, i)
	}
}

fn is_test_ident_char(c u8) bool {
	return c.is_letter() || c.is_digit() || c == `_`
}

// test_file_module returns the module that the file declares, or ''.
fn test_file_module(lines []string) string {
	for line in lines {
		trimmed := line.trim_space()
		if trimmed == '' || trimmed.starts_with('//') || trimmed.starts_with('@[') {
			continue
		}
		if trimmed.starts_with('module ') {
			return trimmed.all_after('module ').all_before('//').trim_space()
		}
		return ''
	}
	return ''
}

const test_declaration_keywords = ['fn ', 'const ', 'struct ', 'union ', 'enum ', 'type ', 'interface ',
	'__global ']

// test_file_top_level_names lists the declarations that would collide
// with a declaration of the same name in another file of the module: functions
// (methods as `Receiver.name`), constants, types and globals. Only declarations
// that start a line count; give it the lines of test_code_text, so that the
// programs in a test's string literals do not count.
fn test_file_top_level_names(lines []string) []string {
	mut names := []string{}
	mut in_block := ''
	for raw_line in lines {
		if in_block != '' {
			if raw_line.starts_with(')') {
				in_block = ''
				continue
			}
			trimmed := raw_line.trim_space()
			if trimmed == '' || trimmed.starts_with('//') {
				continue
			}
			ident := test_leading_ident(trimmed)
			if ident != '' {
				names << ident
			}
			continue
		}
		// Only a declaration block can contribute an indented name.
		if raw_line.len == 0 || (!raw_line[0].is_letter() && raw_line[0] != `_`) {
			continue
		}
		mut line := raw_line
		if line.starts_with('pub ') {
			line = line[4..]
		}
		mut keyword := ''
		for kw in test_declaration_keywords {
			if line.starts_with(kw) {
				keyword = kw
				break
			}
		}
		if keyword == '' {
			continue
		}
		rest := line[keyword.len..].trim_space()
		if rest.starts_with('(') {
			if keyword == 'fn ' {
				// A method: `fn (mut r Receiver) name(`.
				receiver := rest.all_before(')').all_after_last(' ').trim_left('&')
				method := test_leading_ident(rest.all_after(')').trim_space())
				if method != '' {
					names << receiver + '.' + method
				}
			} else {
				in_block = keyword
			}
			continue
		}
		mut ident := test_leading_ident(rest)
		if keyword == 'fn ' && rest.starts_with('C.') {
			ident = 'C.' + test_leading_ident(rest[2..])
		}
		if ident != '' {
			names << ident
		}
	}
	return names
}

fn test_leading_ident(text string) string {
	mut end := 0
	for end < text.len && (text[end].is_letter() || text[end].is_digit() || text[end] == `_`) {
		end++
	}
	return text[..end]
}

// test_batch_output_head returns the first lines of `output` that are not notices
// or warnings, to name the failure of a batch.
fn test_batch_output_head(output string) string {
	mut lines := []string{}
	mut skipping := false
	for line in output.split_into_lines() {
		if line.contains(': notice: ') || line.contains(': warning: ') {
			skipping = true
			continue
		}
		if skipping && (line.starts_with(' ') || line.trim_space() == '') {
			continue
		}
		skipping = false
		lines << line
		if lines.len == 12 {
			break
		}
	}
	return lines.join('\n')
}

// test_output_tail returns the last lines of `output`, which tell where a program that did
// not finish was.
fn test_output_tail(output string) string {
	lines := output.trim_space().split_into_lines()
	return lines#[-12..].join('\n')
}

// test_label is how the result line of `file` names it.
fn (ts &TestSession) test_label(file string) string {
	mut relative_file := file
	if ts.root_relative {
		relative_file = relative_file.replace_once(ts.vroot + os.path_separator, '')
	}
	return relative_file.replace('\\', '/')
}

// The wall limit of a batch whose files start programs grows with their number up to
// this many times the limit of one test program, and up to this many seconds.
const test_batch_max_timeout_factor = 3
const test_batch_max_timeout_s = 900

// test_batch_timeout_s returns the wall limit in seconds of a batch, given the limit
// `timeout_s` of one test program. A batch runs its files one after the other, and those that
// start compilers take up to a minute each: under the limit of one program a healthy batch is
// killed, and all its files run again. Other batches keep the limit, so that a hang ends soon.
fn test_batch_timeout_s(timeout_s int, sources []string) int {
	if timeout_s <= 0 || timeout_s >= test_batch_max_timeout_s {
		return timeout_s
	}
	mut program_files := 0
	for source in sources {
		if test_unit_program_markers.any(source.contains(it)) {
			code := test_text(test_code_text(source))
			if test_unit_program_markers.any(code.contains(it)) {
				program_files++
			}
		}
	}
	factor := int_max(1, int_min(program_files, test_batch_max_timeout_factor))
	return int_min(timeout_s * factor, test_batch_max_timeout_s)
}

// run_test_batch compiles the test files `files` into one binary and runs it.
// It retries oversized batches in smaller groups and isolates other failures per file.
fn (mut ts TestSession) run_test_batch(files []string, test_id string, thread_id int, mut tls_bench benchmark.Benchmark) voidptr {
	abs_files := files.map(ts.resolved_test_path(it))
	mtc := MessageThreadContext{
		file:    abs_files[0]
		flow_id: thread_id.str()
	}
	folder := os.join_path(ts.vtmp_dir, test_id)
	binary := os.join_path(folder, 'test_batch' + $if windows { '.exe' } $else { '' })
	timeout_s := test_batch_timeout_s(ts.timeout_s, abs_files.map(os.read_file(it) or { '' }))
	mut passed := false
	mut timed_out := false
	mut hit_memory_limit := false
	// What failed, for VTEST_SHOW_CMD=1: a batch that only fails together points to
	// a compiler bug or to state that the tests share.
	mut failure := 'its folder could not be created'
	mut compile_duration := time.Duration(0)
	mut run_duration := time.Duration(0)
	if _ := os.mkdir_all(folder) {
		mut argv := ['-skip-running']
		argv << ts.batch_args
		// The files of a batch have the same `// vtest vflags:` (see test_file_vflags).
		if test_path_enables_globals(abs_files[0]) {
			argv << '-enable-globals'
		}
		details := ts.unit_details[files[0]] or { get_test_details(abs_files[0]) }
		batch_vflags := details.vflags
		if batch_vflags != '' {
			argv << os.split_args(batch_vflags) or { []string{} }
		}
		if (ts.nocache || test_builds_without_cache(abs_files[0])) && '-nocache' !in argv {
			argv << '-nocache'
		}
		if !argv.any(it in ['-memory-limit', '--memory-limit', '-no-memory-limit', '--no-memory-limit']) {
			argv << ['-memory-limit', test_batch_memory_limit_mib().str()]
		}
		argv << ['-o', binary]
		argv << abs_files
		ts.append_message(.compile_begin, cmdexec.display(ts.vexe, argv), mtc)
		mut env := map[string]string{}
		if ts.compiler_jobs > 0 && ts.compiler_jobs != runtime.nr_jobs() {
			env['VJOBS'] = ts.compiler_jobs.str()
		}
		compile_sw := time.new_stopwatch()
		compiled := cmdexec.run_in_merged_with_env(ts.vexe, argv, '', env)
		compile_duration = compile_sw.elapsed()
		ts.append_message_with_duration(.compile_end, compiled.output, compile_duration,
			mtc)
		if compiled.exit_code == 0 {
			ts.append_message(.cmd_begin, os.quoted_path(binary), mtc)
			run_sw := time.new_stopwatch()
			run, did_time_out := ts.exec_with_limit([binary], {}, timeout_s, mtc)
			timed_out = did_time_out
			run_duration = run_sw.elapsed()
			ts.append_message_with_duration(.cmd_end, run.output, run_duration, mtc)
			passed = run.exit_code == 0
			failure = if timed_out {
				'it did not finish within ${timeout_s} seconds; its last output:\n${test_output_tail(run.output)}'
			} else {
				'it exited with ${run.exit_code}:\n${test_batch_output_head(run.output)}'
			}
		} else {
			hit_memory_limit = compiled.output.contains('error: v3 compiler memory usage reached ')
			failure = 'it did not compile:\n${test_batch_output_head(compiled.output)}'
		}
		if ts.rm_binaries {
			os.rmdir_all(folder) or {}
		} else {
			os.rm(binary) or {}
			$if macos {
				os.rmdir_all(binary + '.dSYM') or {}
			}
		}
	}
	if !passed {
		retry_size := if hit_memory_limit && files.len > test_batch_memory_retry_size {
			test_batch_memory_retry_size
		} else {
			1
		}
		// A batch that does not finish is a deadlock that may not happen again.
		if show_cmd || timed_out {
			labels := abs_files.map(ts.test_label(it)).join(' ')
			retry := if retry_size == 1 {
				'running them one by one'
			} else {
				'retrying in groups of up to ${retry_size} after reaching the compiler memory limit'
			}
			ts.append_message(.info, '> the batch of ${files.len} test files failed; ${retry}: ${labels}\n> ${failure}',
				mtc)
		}
		for k, group in arrays.chunk(files, retry_size) {
			if (ts.fail_fast && ts.has_failures()) || cmdexec.bounded_runs_cancelled() != 0 {
				break
			}
			if group.len == 1 {
				ts.run_test_file(group[0], '${test_id}_${k}', thread_id, mut tls_bench)
			} else {
				ts.run_test_batch(group, '${test_id}_${k}', thread_id, mut tls_bench)
			}
		}
		return pool.no_result
	}
	compile_share := time.Duration(i64(compile_duration) / files.len)
	run_share := time.Duration(i64(run_duration) / files.len)
	for file in abs_files {
		ts.benchmark_step()
		tls_bench.step()
		ts.record_verdict_pass(file)
		ts.benchmark_ok()
		tls_bench.ok()
		if !hide_oks {
			ts.append_message_with_duration(.ok, tls_bench.step_message_with_label_and_duration(benchmark.b_ok,
				ts.test_label(file), run_share,
				preparation: compile_share
			), run_share, mtc)
		}
	}
	return pool.no_result
}

// `v vet`, `v fmt -verify` and `v fmt -inprocess -l` check every file they are given and name
// the ones they reject, so a session of one of them passes up to tool_batch_size files to one
// command instead of starting one (two, with the tool's own process) per file. A batch that
// fails runs again file by file.
const tool_batch_size = 64

// can_batch_tool_runs reports whether the session runs `v vet`, `v fmt -verify` or
// `v fmt -inprocess -l` over its files.
fn (ts &TestSession) can_batch_tool_runs() bool {
	if os.getenv(test_batch_disable_env) !in ['', '0'] || ts.show_stats || ts.build_tools
		|| ts.resume_dir != '' {
		return false
	}
	vargs := os.split_args(ts.vargs) or { return false }
	if 'vet' in vargs {
		return true
	}
	// `v test-fmt` runs `fmt -inprocess -l`.
	return 'fmt' in vargs && '-w' !in vargs
		&& ('-verify' in vargs || ('-inprocess' in vargs && '-l' in vargs))
}

struct VetBatchFile {
	path           string
	enable_globals bool
	vflags         string
	source_size    ?u64
}

// read_vet_batch_file resolves the input and reads its flags and size together.
fn read_vet_batch_file(file string) VetBatchFile {
	real_file := os.real_path(file)
	planned := VetBatchFile{
		path:           real_file
		enable_globals: test_path_enables_globals(real_file)
	}
	source := os.read_file(real_file) or { return planned }
	return VetBatchFile{
		...planned
		vflags:      test_file_vflags(source)
		source_size: u64(source.len)
	}
}

// tool_units groups `files` for can_batch_tool_runs sessions. The files of a group get the same
// options from run_test_file: `vet` checks a file whose path has `global` with `-enable-globals`,
// and with its `// vtest vflags:`.
fn (mut ts TestSession) tool_units(files []string) []string {
	ts.vet_batch_files.clear()
	if ts.vargs.contains('fmt') {
		return arrays.chunk(files, tool_batch_size).map(it.join('\n'))
	}
	mut groups := [][]string{}
	mut open_group := map[string]int{}
	mut unit_groups := []int{cap: files.len}
	for file in files {
		planned := read_vet_batch_file(file)
		ts.vet_batch_files[file] = planned
		key := '${planned.enable_globals} ${planned.vflags}'
		gi := open_group[key] or { -1 }
		if gi >= 0 && groups[gi].len < tool_batch_size {
			groups[gi] << file
			continue
		}
		open_group[key] = groups.len
		unit_groups << groups.len
		groups << [file]
	}
	return unit_groups.map(groups[it].join('\n'))
}

// tool_batch_paths uses the same resolved vet inputs that supplied the flags.
fn (ts &TestSession) tool_batch_paths(files []string) []string {
	if ts.vet_batch_files.len == 0 {
		return files.map(os.real_path(it))
	}
	return files.map(if planned := ts.vet_batch_files[it] { planned.path } else { os.real_path(it) })
}

fn (ts &TestSession) tool_batch_argv(leader string, abs_files []string) []string {
	mut argv := [ts.vexe, '-skip-running']
	argv << ts.batch_args
	options := ts.vet_batch_files[leader]
	if options.enable_globals {
		argv << '-enable-globals'
	}
	if options.vflags != '' {
		argv << os.split_args(options.vflags) or { []string{} }
	}
	argv << abs_files
	return argv
}

// run_tool_batch runs the tool of a can_batch_tool_runs session over `files` with one command.
// When it fails, every file is run on its own, so that the failures are reported as without
// batching.
fn (mut ts TestSession) run_tool_batch(files []string, test_id string, thread_id int, mut tls_bench benchmark.Benchmark) voidptr {
	abs_files := ts.tool_batch_paths(files)
	mtc := MessageThreadContext{
		file:    abs_files[0]
		flow_id: thread_id.str()
	}
	argv := ts.tool_batch_argv(files[0], abs_files)
	ts.append_message(.compile_begin, cmdexec.display(ts.vexe, argv[1..]), mtc)
	sw := time.new_stopwatch()
	res := ts.exec_compiler(argv, {}, mtc)
	duration := sw.elapsed()
	if res.exit_code != 0 {
		// The files run again one by one and print their own output.
		ts.append_message_with_duration(.compile_end, '', duration, mtc)
		if show_cmd {
			ts.append_message(.info, '> the batch of ${files.len} files failed; running them one by one\n> ${test_batch_output_head(res.output)}',
				mtc)
		}
		for k, file in files {
			if ts.fail_fast && ts.has_failures() {
				break
			}
			ts.run_test_file(file, '${test_id}_${k}', thread_id, mut tls_bench)
		}
		return pool.no_result
	}
	ts.append_message_with_duration(.compile_end, res.output, duration, mtc)
	share := time.Duration(i64(duration) / files.len)
	for file in abs_files {
		ts.benchmark_step()
		tls_bench.step()
		ts.benchmark_ok()
		tls_bench.ok()
		if !hide_oks {
			ts.append_message_with_duration(.ok, tls_bench.step_message_with_label_and_duration(benchmark.b_ok,
				ts.test_label(file), 0,
				preparation: share
			), 0, mtc)
		}
	}
	return pool.no_result
}
