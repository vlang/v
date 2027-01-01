module main

import os
import os.cmdline
import testing
import v.pref
import v.util.vtest

struct Context {
mut:
	verbose     bool
	dry_run     bool
	fail_fast   bool
	run_only    []string
	target_arch string = pref.host_arch()
}

fn main() {
	args := os.args.clone()
	if os.args.last() == 'test' {
		show_usage()
		return
	}
	args_to_executable := args[1..]
	args_before := cmdline.options_before(args_to_executable, ['test'])
	mut args_after := cmdline.options_after(args_to_executable, ['test'])
	mut ctx := Context{}
	// These come first: no other option may be taken out from behind a `--changed-path`.
	changed_paths := extract_flag_repeated('--changed-path', mut args_after)
	ctx.dry_run = extract_flag_bool('--dry-run', mut args_after, false)
	ctx.fail_fast = extract_flag_bool('-fail-fast', mut args_after, testing.fail_fast)
	ctx.verbose = extract_flag_bool('-v', mut args_after, false)
	ctx.run_only = extract_flag_string_array('-run-only', mut args_after, testing.test_only_fn)
	changed, changed_base := extract_flag_optional_value('--changed', mut args_after)
	fast_cones := extract_flag_bool('--fast-cones', mut args_after, false)
	cache_requested, cache_dir := extract_flag_optional_value('--cache', mut args_after)
	cache_refresh := extract_flag_bool('--cache-refresh', mut args_after, false)
	// A resume or a request to list units needs the complete selection.
	cache_enabled := (cache_requested || cache_refresh) && os.getenv('VTEST_RESUME_DIR') == ''
		&& os.getenv_opt('VTEST_LIST_UNITS') == none
	timeout_text := extract_flag_string_array('-timeout', mut args_after, [''])[0]
	if timeout_text != '' && (timeout_text.len > 9 || !timeout_text.bytes().all(it.is_digit())) {
		eprintln('`-timeout` takes a number of seconds, `0` for no limit; got `${timeout_text}`')
		exit(2)
	}
	retry_timeouts := extract_flag_bool('-retry-timeouts', mut args_after, false)
	seed_text := extract_flag_string_array('-seed', mut args_after, [''])[0]
	if seed_text != '' {
		testing.parse_test_seed(seed_text) or {
			eprintln('`-seed` takes a u64, `random`, or 0; got `${seed_text}`')
			exit(2)
		}
	}
	os.setenv('VTEST_ONLY_FN', ctx.run_only.join(','), true)
	if args_after == ['v'] {
		eprintln('`v test v` has been deprecated.')
		eprintln('Use `v test-all` instead.')
		exit(1)
	}
	requested_args := os.split_args(os.getenv('VFLAGS')) or { panic(err) }
	mut all_requested_args := requested_args.clone()
	all_requested_args << args_before
	backend := test_backend(all_requested_args)
	ctx.target_arch = test_target_arch(all_requested_args)
	// The launcher forwards VFLAGS as a complete prefix. Standalone vtest
	// also accepts environment flags, preserving option/value pairs and order.
	mut session_args := args_before.clone()
	if args_before.len < requested_args.len || args_before[..requested_args.len] != requested_args {
		session_args = all_requested_args.clone()
	}
	os.unsetenv('VFLAGS')
	// A test that drives `@VEXE` itself can pass the flags this session
	// compiles with explicitly, instead of inheriting a host compiler choice
	// (or none) by accident through VFLAGS.
	session_vargs := vtest.session_flags(session_args)
	os.setenv('VTEST_VFLAGS', session_vargs, true)
	// Only this session writes the list; a `v test` that a test runs must not.
	// A dry run leaves the list of the last real run alone.
	failed_list := if ctx.dry_run { '' } else { os.getenv('VTEST_FAILED_LIST') }
	os.unsetenv('VTEST_FAILED_LIST')

	mut ts := testing.new_test_session(session_vargs, true, dry_run: ctx.dry_run)
	ts.exec_mode = .compile_and_run
	ts.fail_fast = ctx.fail_fast
	if timeout_text != '' {
		ts.timeout_s = timeout_text.int()
	}
	if retry_timeouts {
		ts.retry_timeouts = true
	}
	for raw_targ in args_after {
		targ := os.norm_path(raw_targ)
		if os.is_dir(targ) {
			// Fetch all tests from the directory
			files, skip_files := ctx.should_test_dir(targ.trim_right(os.path_separator), backend)
			ts.files << files
			ts.skip_files << skip_files
			continue
		} else if os.exists(targ) {
			match ctx.should_test(targ, backend) {
				.test {
					ts.files << targ
					continue
				}
				.skip {
					if ctx.run_only.len > 0 {
						continue
					}
					ts.files << targ
					ts.skip_files << os.abs_path(targ)
					continue
				}
				.ignore {}
			}
		} else {
			eprintln('\nUnrecognized test file `${targ}`.\n `v test` can only be used with folders and/or _test.v files.\n')
			if !ctx.dry_run {
				show_usage()
			}
			ts.discard()
			exit(1)
		}
	}
	// Overlapping arguments (`v test dir dir/sub`) name a file more than once. Run it once:
	// a batch with the same file twice does not even compile.
	ts.files = unique_test_files(ts.files)
	select_changed := changed || changed_paths.len > 0
	mut changed_files := []string{}
	if select_changed {
		if changed {
			changed_files = testing.changed_files(changed_base) or {
				eprintln('--changed: ${err}')
				ts.discard()
				exit(1)
			}
		}
		changed_files << expand_changed_paths(changed_paths)
		if changed_files.len == 0 {
			if changed_paths.len == 0 {
				eprintln('No files changed; nothing to test.')
			} else {
				eprintln('No changed V source files; nothing to test.')
			}
			ts.discard()
			return
		}
	}
	vexe := ts.vexe
	mut batch_cones := map[string][]string{}
	if fast_cones && (select_changed || cache_enabled) && ts.files.len > 1 {
		batch_cones = testing.batch_dependency_files(vexe, session_args, ts.files) or {
			eprintln('--fast-cones: ${err}; falling back to exact cones')
			map[string][]string{}
		}
	}
	if select_changed {
		ts.files = testing.filter_changed_files_with(ts.files, changed_files,
			fn [vexe, session_args, batch_cones] (file string) ![]string {
				return cone_lookup(vexe, session_args, batch_cones, file)
			})
		if ts.files.len == 0 {
			eprintln('No test files depend on the ${changed_files.len} changed file(s).')
			ts.discard()
			return
		}
	}
	mut verdict_cache := testing.VerdictCache{}
	mut verdict_ctx := testing.VerdictContext{}
	mut pending_verdicts := []testing.VerdictInput{}
	if cache_enabled {
		ts.track_verdicts = true
		ts.files = vtest.filter_vtest_only(ts.files, fix_slashes: false)
		dir := if cache_dir != '' {
			cache_dir
		} else {
			os.join_path(os.cache_dir(), 'v', 'test-verdicts')
		}
		verdict_cache = testing.VerdictCache{
			...testing.new_verdict_cache(dir, cache_refresh)
			read_only: ctx.dry_run
		}
		verdict_ctx = testing.new_verdict_context(ts.vexe, session_args)
		mut selected := []string{}
		mut cached := 0
		for file in ts.files {
			if file in ts.skip_files || os.abs_path(file) in ts.skip_files {
				selected << file
				continue
			}
			cone := cone_lookup(vexe, session_args, batch_cones, file) or {
				selected << file
				continue
			}
			input := verdict_cache.prepare(verdict_ctx, file, cone) or {
				eprintln('cache: could not prepare ${file}: ${err}')
				selected << file
				continue
			}
			if verdict_cache.hit(input) {
				cached++
				continue
			}
			selected << file
			pending_verdicts << input
		}
		ts.files = selected
		if cached > 0 {
			testing.print_note('cache: ${cached} test file(s) passed from cache', ctx.dry_run)
		}
		if ts.files.len == 0 {
			ts.write_failed_files_list(failed_list)
			ts.discard()
			return
		}
	}
	if ctx.dry_run {
		// One path per line, and nothing else on stdout.
		for file in ts.files_to_run() {
			println(file)
		}
		ts.discard()
		return
	}
	ts.session_start('Testing...')
	ts.test()
	ts.session_stop('all V _test.v files')
	if cache_enabled && !ts.has_failures() {
		for input in pending_verdicts {
			if !ts.passed_verdicts[os.real_path(input.test_file)] {
				continue
			}
			verdict_cache.store(verdict_ctx, input) or {
				eprintln('cache: could not store ${input.test_file}: ${err}')
			}
		}
	}
	resolved_seed := os.getenv(testing.test_seed_env)
	if ts.has_failures() && resolved_seed != '' {
		eprintln(testing.test_seed_message(resolved_seed.u64()))
	}
	ts.write_failed_files_list(failed_list)
	if ts.has_failures() {
		exit(1)
	}
}

// cone_lookup returns a precomputed batch cone when available, and otherwise
// asks the compiler for the exact `-print-v-files` cone of one test file.
fn cone_lookup(vexe string, vargs []string, batch map[string][]string, file string) ![]string {
	if deps := batch[testing.path_key(file)] {
		return deps
	}
	return testing.dependency_files(vexe, vargs, file)
}

// unique_test_files keeps the first of the paths in `files` that name the same file.
fn unique_test_files(files []string) []string {
	mut seen := map[string]bool{}
	mut result := []string{cap: files.len}
	for file in files {
		key := os.real_path(file)
		if seen[key] {
			continue
		}
		seen[key] = true
		result << file
	}
	return result
}

// test_backend selects the last requested backend while keeping option operands opaque.
fn test_backend(args []string) string {
	mut backend := 'c'
	mut i := 0
	for i < args.len {
		arg := args[i]
		if arg in ['-b', '-backend'] && i + 1 < args.len {
			i++
			backend = args[i]
		} else if arg == '-native' {
			backend = 'native'
		} else if arg.starts_with('-b=') || arg.starts_with('-backend=') {
			backend = arg.all_after('=')
		} else if arg in ['-prof', '-profile'] {
			if i + 1 < args.len && !args[i + 1].starts_with('-') {
				i++
			}
		} else if arg == '-cf' || pref.option_may_consume_value(arg) {
			i++
		}
		i++
	}
	return match backend {
		'native' { pref.native_backend_for_arch(test_target_arch(args)) }
		'amd64', 'x86_64', 'x86-64' { 'x64' }
		else { backend }
	}
}

// test_target_arch selects files for the test programs, independently of the
// architecture of the host runner. Option operands must remain opaque.
fn test_target_arch(args []string) string {
	mut arch := pref.host_arch()
	mut i := 0
	for i < args.len {
		arg := args[i]
		if arg == '-arch' && i + 1 < args.len {
			i++
			arch = pref.arch_from_string(args[i]) or { arch }
		} else if arg.starts_with('-arch=') {
			arch = pref.arch_from_string(arg.all_after('=')) or { arch }
		} else if arg in ['-prof', '-profile'] {
			if i + 1 < args.len && !args[i + 1].starts_with('-') {
				i++
			}
		} else if arg == '-cf' || pref.option_may_consume_value(arg) {
			i++
		}
		i++
	}
	return arch
}

fn show_usage() {
	println('Usage:')
	println('   A)')
	println('      v test folder/ : run all v tests in the given folder.')
	println('      v -stats test folder/ : the same, but print more stats.')
	println('   B)')
	println('      v test file_test.v : run test functions in a given test file.')
	println('      v -stats test file_test.v : as above, but with more stats.')
	println('   Note: you can also give many and mixed folder/ file_test.v arguments after `v test` .')
	println('   v test -timeout 60 folder/ : kill a test that runs longer than 60 seconds, and report it as failed')
	println('      (the default is ${testing.default_test_timeout_s} seconds; `0` means no limit; VTEST_TIMEOUT sets it too).')
	println('   v test --changed[=base] folder/ : run only the tests affected by files changed since base (default HEAD).')
	println('   v test --changed-path PATH folder/ : select tests affected by PATH (repeatable; works without Git).')
	println('   v test --dry-run folder/ : print the selected test files without compiling or running them.')
	println('   v test --fast-cones --changed folder/ : get the dependency cones for --changed, --changed-path or --cache from one compiler process.')
	println('   v test --cache[=dir] folder/ : reuse passing verdicts keyed by the full dependency cone.')
	println('   v test -seed 42 folder/ : run seeded/randomized tests with seed 42; `random` or 0 draws one')
	println('      (VTEST_SEED sets it too; a failure prints the seed to repeat it).')
	println('')
}

// should_test_dir recursively discovers test files and returns their paths and skipped paths.
pub fn (ctx &Context) should_test_dir(path string, backend string) ([]string, []string) { // return is (files, skip_files)
	mut files := os.ls(path) or { return []string{}, []string{} }
	mut local_path_separator := os.path_separator
	if path.ends_with(os.path_separator) {
		local_path_separator = ''
	}
	mut res_files := []string{}
	mut skip_files := []string{}
	for file in files {
		p := path + local_path_separator + file
		if os.is_dir(p) && !os.is_link(p) {
			if file == 'testdata' {
				continue
			}
			ret_files, ret_skip_files := ctx.should_test_dir(p, backend)
			res_files << ret_files
			skip_files << ret_skip_files
		} else if os.exists(p) {
			match ctx.should_test_discovered(p, backend) {
				.test {
					res_files << p
				}
				.skip {
					if ctx.run_only.len > 0 {
						continue
					}
					res_files << p
					skip_files << os.abs_path(p)
				}
				.ignore {}
			}
		}
	}
	return res_files, skip_files
}

enum ShouldTestStatus {
	test   // do test, print OK or FAIL, depending on if it passes
	skip   // print SKIP for the test
	ignore // just ignore the file, so it will not be printed at all in the list of tests
}

// Explicit file selection must reach the compiler even when directory discovery
// temporarily excludes a test family on CI. The compiler still checks its build
// constraints; -run-only still filters its functions.
fn (ctx &Context) should_test_discovered(path string, backend string) ShouldTestStatus {
	status := ctx.should_test(path, backend)
	if status == .test && should_skip_multiwindow_discovery(path) {
		return .skip
	}
	return status
}

fn should_skip_multiwindow_discovery(path string) bool {
	if os.getenv('GITHUB_ACTIONS') != 'true' {
		return false
	}
	// Temporarily keep multiwindow tests out of recursive CI discovery on every OS.
	normalized := path.replace('\\', '/')
	file_name := normalized.all_after_last('/')
	return normalized.contains('/multiwindow/') || normalized.starts_with('multiwindow/')
		|| file_name.contains('multiwindow')
}

fn (ctx &Context) should_test(path string, backend string) ShouldTestStatus {
	if path.ends_with('_test.v') {
		return ctx.should_test_when_it_contains_matching_fns(path, backend)
	}
	if path.ends_with('_test.c.v') {
		return ctx.should_test_when_it_contains_matching_fns(path, backend)
	}
	if path.ends_with('_test.js.v') {
		// JS tests compile under `-b js` and run with node; every other
		// backend skips them.
		return if backend == 'js' {
			ctx.should_test_when_it_contains_matching_fns(path, backend)
		} else {
			ShouldTestStatus.skip
		}
	}
	file_name := os.file_name(path)
	if file_name.ends_with('.v') && file_name.count('.') == 2 {
		if !file_name.all_before_last('.v').all_before_last('.').ends_with('_test') {
			return .ignore
		}
		backend_arg := file_name.all_before_last('.v').all_after_last('.')
		// A backend name is checked before the architecture aliases: `wasm` spells both,
		// and `foo_test.wasm.v` is a WASM backend test. Reading it as an architecture
		// skipped it on every native host instead of running it under `-b wasm`.
		if pref.suffix_is_backend_name(backend_arg) {
			return if pref.is_test_file_for_backend(path, backend) {
				ctx.should_test_when_it_contains_matching_fns(path, backend)
			} else {
				ShouldTestStatus.skip
			}
		}
		if arch := pref.arch_from_string(backend_arg) {
			if arch != ctx.target_arch {
				return .skip
			}
			return ctx.should_test_when_it_contains_matching_fns(path, backend)
		}
	}
	return .ignore
}

fn (ctx &Context) should_test_when_it_contains_matching_fns(path string, _backend string) ShouldTestStatus {
	if vtest.skip_ownership_autofree_tests() && vtest.is_ownership_autofree_test(path) {
		return .skip
	}
	if ctx.run_only.len == 0 {
		// no filters set, so just compile and test
		return .test
	}
	lines := os.read_lines(path) or { return .ignore }
	for line in lines {
		if line.match_glob('fn test_*') || line.match_glob('pub fn test_*') {
			tname := line.replace_each(['pub fn ', '', 'fn ', '']).all_before('(')
			for pattern in ctx.run_only {
				mut pat := pattern.clone()
				if pat.contains('.') {
					pat = pat.all_after_last('.')
				}
				if tname.match_glob(pat) {
					if ctx.verbose {
						testing.print_note('> compiling path: ${path}, since test fn `${tname}` matches glob pattern `${pat}`',
							ctx.dry_run)
					}
					return .test
				}
			}
		}
	}
	return .ignore
}

fn extract_flag_bool(flag_name string, mut after []string, flag_default bool) bool {
	mut res := flag_default
	orig_after :=
		after.clone() // workaround for after.filter() codegen bug, when `mut after []string`
	matches_after := orig_after.filter(it != flag_name)
	if matches_after.len < after.len {
		after = matches_after.clone()
		res = true
	}
	return res
}

fn extract_flag_string_array(flag_name string, mut after []string, flag_default []string) []string {
	mut res := flag_default.clone()
	mut found := after.index(flag_name)
	if found > -1 {
		if found + 1 < after.len {
			res = after[found + 1].split_any(',')
			after.delete(found)
		}
		after.delete(found)
	}
	return res
}

// extract_flag_repeated removes every `--flag VALUE` or `--flag=VALUE` pair
// from `after` and returns the values in order. Unlike extract_flag_string_array
// it does not split on commas, so file paths are preserved verbatim. An empty value is an
// error, and so is a separate one that looks like an option; `--flag=-x` passes such a value.
fn extract_flag_repeated(flag_name string, mut after []string) []string {
	mut res := []string{}
	mut i := 0
	for i < after.len {
		arg := after[i]
		if arg == flag_name {
			value := after[i + 1] or { '' }
			if value == '' || value.starts_with('-') {
				exit_without_flag_value(flag_name)
			}
			res << value
			after.delete_many(i, 2)
			continue
		}
		if arg.starts_with('${flag_name}=') {
			value := arg.all_after('=')
			if value == '' {
				exit_without_flag_value(flag_name)
			}
			res << value
			after.delete(i)
			continue
		}
		i++
	}
	return res
}

@[noreturn]
fn exit_without_flag_value(flag_name string) {
	eprintln('`${flag_name}` requires a value')
	exit(2)
}

// expand_changed_paths turns explicit `--changed-path` arguments into V source
// paths, expanding directories so a changed module directory selects its tests.
// It notes the arguments that cannot select a test, since only V sources are followed.
fn expand_changed_paths(paths []string) []string {
	mut out := []string{}
	for path in paths {
		if os.is_dir(path) {
			mut sources := os.walk_ext(path, '.v')
			sources << os.walk_ext(path, '.vsh')
			if sources.len == 0 {
				eprintln('--changed-path: the directory `${path}` has no V source files.')
			}
			out << sources
		} else {
			if os.exists(path) && os.file_ext(path) !in ['.v', '.vsh'] {
				eprintln('--changed-path: `${path}` is not a V source file; no test is selected by it.')
			}
			out << path
		}
	}
	return out
}

// extract_flag_optional_value removes `flag` or `flag=value` from `after`,
// returning whether it was present and its value (empty when no value was given).
fn extract_flag_optional_value(flag_name string, mut after []string) (bool, string) {
	mut found := false
	mut value := ''
	mut i := 0
	for i < after.len {
		arg := after[i]
		if arg == flag_name {
			found = true
			after.delete(i)
			continue
		}
		if arg.starts_with(flag_name + '=') {
			found = true
			value = arg.all_after('=')
			after.delete(i)
			continue
		}
		i++
	}
	return found, value
}
