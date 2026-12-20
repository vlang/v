import os
import time
import v.cmdexec

// An unchanged program can reuse an executable only when all native inputs are
// certifiable. Opaque headers instead require the C compiler on every build.
// These tests retain runtime and input-change checks for both policies.

struct SavedEnv {
	name    string
	value   string
	present bool
}

fn save_env(name string) SavedEnv {
	value := os.getenv_opt(name) or {
		return SavedEnv{
			name: name
		}
	}
	return SavedEnv{
		name:    name
		value:   value
		present: true
	}
}

fn (s SavedEnv) restore() {
	if s.present {
		os.setenv(s.name, s.value, true)
	} else {
		os.unsetenv(s.name)
	}
}

// pin_module_cache points the module cache at `dir`, whatever the runner exports,
// and makes the compiler say why it does not restore an executable. The receipt
// of an unchanged build would restore it before this cache is consulted, so these
// tests turn that receipt off.
fn pin_module_cache(dir string) []SavedEnv {
	saved := ['VTMP', 'V3CACHE', 'VFLAGS', 'V3_CACHE_FORCE_SOURCE', 'V3_CACHE_TRACE', 'VMODULES',
		'V3_CACHE_DISABLE_PROGRAM_EXECUTABLE', 'V3_DISABLE_UNCHANGED_BUILD_CACHE'].map(save_env(it))
	os.setenv('VTMP', dir, true)
	os.setenv('V3CACHE', dir, true)
	os.setenv('V3_CACHE_TRACE', '1', true)
	os.setenv('V3_DISABLE_UNCHANGED_BUILD_CACHE', '1', true)
	os.unsetenv('VFLAGS')
	os.unsetenv('V3_CACHE_FORCE_SOURCE')
	os.unsetenv('V3_CACHE_DISABLE_PROGRAM_EXECUTABLE')
	return saved
}

// suite_dir holds the projects of the tests and one module cache for each kind of
// build, so that `builtin` is compiled once for all of them. It is fixed before a
// test points VTMP at a cache.
const suite_dir = os.join_path(os.vtmp_dir(), 'v_program_executable_cache_${os.getpid()}')
const default_cache_mode_file = os.join_path(suite_dir, 'usecache_with_tcc')

fn suite_root() string {
	return suite_dir
}

fn testsuite_begin() {
	os.rmdir_all(suite_root()) or {}
	os.mkdir_all(suite_root()) or { panic(err) }
}

fn testsuite_end() {
	os.rmdir_all(suite_root()) or {}
}

fn new_project(name string) string {
	root := os.join_path(suite_root(), name)
	os.rmdir_all(root) or {}
	os.mkdir_all(root) or { panic(err) }
	return root
}

const fixture_mtime = time.utc().unix() - 3600

// Keep V source fixtures older than the build marker. Each rewrite still has
// a distinct modification time, including same-size edits.
fn write_cache_fixture_source(path string, content string) ! {
	previous_mtime := os.file_last_mod_unix(path)
	mtime := if previous_mtime >= fixture_mtime {
		previous_mtime + 1
	} else {
		fixture_mtime
	}
	os.write_file(path, content)!
	os.utime(path, mtime, mtime)!
}

// cache_dir returns the module cache of the builds with `flags`.
fn cache_dir(flags []string) string {
	return os.join_path(suite_root(), 'cache${flags.join('')}')
}

// The executable-cache probes do not depend on GC. Use the shard's GC mode for
// their child compilers after pin_module_cache clears the inherited VFLAGS.
fn fixture_build_flags(flags []string) []string {
	if os.getenv('GITHUB_JOB') == 'sanitize-memory-clang' {
		$if linux {
			// Reuse Ubuntu's libc selection and omit the signal handler from cache probes.
			return [...flags, '-gc', 'none', '-d', 'glibc', '-d', 'no_segfault_handler']
		}
		return [...flags, '-gc', 'none']
	}
	return flags
}

fn executable_cache_build_args(root string, flags []string, main_file string, name string) []string {
	return [...fixture_build_flags(flags), '-show-timings', '-o', os.join_path(root, name), main_file]
}

// build compiles `main_file` to `root/name` and returns what the compiler printed,
// with the stage table of `-show-timings`.
fn build(root string, flags []string, main_file string, name string) string {
	res := os.exec([@VEXE, ...executable_cache_build_args(root, flags, main_file, name)])
	assert res.exit_code == 0, res.output
	return res.output
}

// run_built runs a built program and returns what it wrote to standard output.
fn run_built(root string, name string) string {
	res := os.exec(['/bin/sh', '-c', 'exec "$0" 2>/dev/null', os.join_path(root, name)])
	assert res.exit_code == 0, res.output
	return res.output.trim_space()
}

// make_answer_library writes a static library whose answer function returns value.
fn make_answer_library(archive string, value int) {
	make_test_library(archive, 'answer', value)
}

fn make_test_library(archive string, symbol string, value int) {
	dir := os.dir(archive)
	os.mkdir_all(dir) or { panic(err) }
	source := os.join_path(dir, '${symbol}_${value}.c')
	object := os.join_path(dir, '${symbol}.o')
	os.write_file(source, 'int ${symbol}(void) { return ${value}; }\n') or { panic(err) }
	compiled := os.exec(['cc', '-c', '-o', object, source])
	assert compiled.exit_code == 0, compiled.output
	write_test_archive(archive, object, false)
}

// write_test_archive packages an existing object. It reports whether ar supports
// thin archives when the archive should refer to the object by path.
fn write_test_archive(archive string, object string, thin bool) bool {
	next := archive + '.next'
	os.rm(next) or {}
	kind := if thin { 'rcsT' } else { 'rcs' }
	archived := os.exec(['ar', kind, next, object])
	if archived.exit_code != 0 {
		assert thin, archived.output
		return false
	}
	// `T` asks BSD `ar` for something else: only GNU `ar` makes a thin archive.
	if thin && !(os.read_file(next) or { '' }).starts_with('!<thin>\n') {
		os.rm(next) or {}
		return false
	}
	os.mv(next, archive) or { panic(err) }
	return true
}

fn replace_test_archive(archive string, replacement string) ! {
	next := archive + '.next'
	os.cp(replacement, next)!
	os.mv(next, archive)!
}

// linker_reads_scripts reports whether the linker of `cc` takes a file of text
// among its inputs for a script that names inputs: GNU ld and LLD do.
fn linker_reads_scripts() bool {
	version := os.exec(['cc', '-Wl,--version'])
	return version.exit_code == 0 && (version.output.contains('GNU ld')
		|| version.output.contains('GNU gold') || version.output.contains('LLD'))
}

const answer_program = 'fn C.answer() int\n\nfn main() {\n\tprintln(C.answer())\n}\n'

// restored reports whether a build took its executable from the cache.
fn restored(output string) bool {
	return output.contains('V3 program executable restored')
}

// cached_executables returns the executables that the cache of the builds with
// `flags` keeps.
fn cached_executables(flags []string) []string {
	return os.walk_ext(cache_dir(flags), '.exe').filter(os.file_name(it).starts_with('program_'))
}

// linked reports whether a build ran the C compiler for its executable.
fn linked(output string) bool {
	for line in output.split_into_lines() {
		if (line.starts_with('  tcc ') || line.starts_with('  cc ')) && !line.contains('(cached)') {
			return true
		}
	}
	return false
}

fn native_headers_prevent_reuse(output string) bool {
	return output.contains('V3 program executable not cached: native headers require C compiler processing')
}

fn assert_reused_or_native_header_rebuild(output string) {
	if native_headers_prevent_reuse(output) {
		assert_rebuilt(output)
		return
	}
	assert restored(output), output
	assert !linked(output), output
	assert output.contains('cgen (cached)'), output
	assert output.contains('  tcc (cached)') || output.contains('  cc (cached)'), output
	assert !output.contains('Caching module '), output
	assert !output.contains('V3 module cache miss'), output
}

fn assert_rebuilt(output string) {
	assert linked(output), output
	assert !restored(output), output
}

// assert_rebuilt_with_reason also accepts the earlier native-header safety bypass.
fn assert_rebuilt_with_reason(output string, reason string) {
	assert_rebuilt(output)
	assert native_headers_prevent_reuse(output) || output.contains(reason), output
}

fn record_default_cache_mode(output string) bool {
	uses_tcc := output.contains('  tcc ') && output.contains('C module plan')
	os.write_file(default_cache_mode_file, uses_tcc.str()) or { panic(err) }
	return uses_tcc
}

// default_cache_builds_with_tcc probes the default mode when the first fixture did not run.
fn default_cache_builds_with_tcc() bool {
	if answer := os.read_file(default_cache_mode_file) {
		return answer == 'true'
	}
	root := new_project('probe')
	probe := os.join_path(root, 'probe.v')
	write_cache_fixture_source(probe, 'fn main() {}\n') or { panic(err) }
	saved := pin_module_cache(cache_dir([]string{}))
	defer {
		for env in saved {
			env.restore()
		}
	}
	return record_default_cache_mode(build(root, []string{}, probe, 'probe'))
}

// cache_modes returns build flags for the system C compiler and the default
// compiler when it uses the module cache with the bundled TinyCC.
fn cache_modes(try_default bool) [][]string {
	mut modes := [][]string{}
	if _ := os.find_abs_path_of_executable('cc') {
		modes << ['-cc', 'cc']
	}
	if try_default || default_cache_builds_with_tcc() {
		modes << []string{}
	}
	return modes
}

const program = 'import encoding.hex

fn main() {
	bytes := hex.decode("29") or { [u8(0)] }
	n := int(bytes[0])
	println(n + 1)
}
'

fn test_unchanged_program_restores_its_executable_and_a_changed_one_does_not() {
	$if windows {
		return
	}
	root := new_project('unchanged')
	// Use the first fixture's cold build to detect the default cache mode.
	for flags in cache_modes(true) {
		saved := pin_module_cache(cache_dir(flags))
		defer {
			for env in saved {
				env.restore()
			}
		}
		main_file := os.join_path(root, 'main.v')
		write_cache_fixture_source(main_file, program)!
		kept_for_others := cached_executables(flags).len
		// The linked and restored copies must both honor the caller's umask.
		mut with_umask := ['/bin/sh', '-c', 'umask 077 && exec "$0" "$@"', @VEXE]
		with_umask << fixture_build_flags(flags)
		with_umask << ['-show-timings', '-o']
		cold_path := os.join_path(root, 'cold')
		cold := os.exec([...with_umask, cold_path, main_file])
		assert cold.exit_code == 0, cold.output
		if flags.len == 0 && !record_default_cache_mode(cold.output) {
			continue
		}
		assert_rebuilt(cold.output)
		cold_bypassed := native_headers_prevent_reuse(cold.output)
		expected_cold := kept_for_others + if cold_bypassed { 0 } else { 1 }
		assert cached_executables(flags).len == expected_cold, cached_executables(flags).str()
		cold_mode := os.stat(cold_path)!.mode & 0o777
		assert cold_mode == 0o700, cold.output
		assert run_built(root, 'cold') == '42'

		// Re-saving the same source and changing the output path preserve the cache hit.
		write_cache_fixture_source(main_file, program)!
		same_path := os.join_path(root, 'same')
		mut same := os.exec([...with_umask, same_path, main_file])
		assert same.exit_code == 0, same.output
		// A cold build may lack a native dependency manifest. When the next
		// link can publish an executable, check reuse on the following build.
		same_bypassed := native_headers_prevent_reuse(same.output)
		mut published_path := cold_path
		if cold_bypassed && !same_bypassed {
			assert_rebuilt(same.output)
			assert os.stat(same_path)!.mode & 0o777 == cold_mode, same.output
			assert run_built(root, 'same') == '42'
			// Compare against the link that populated the cache. Independent links
			// can differ, and the restore must recreate the output file.
			published_path = os.join_path(root, 'published')
			os.rename(same_path, published_path)!
			same = os.exec([...with_umask, same_path, main_file])
			assert same.exit_code == 0, same.output
		}
		assert_reused_or_native_header_rebuild(same.output)
		assert os.stat(same_path)!.mode & 0o777 == cold_mode, same.output
		if restored(same.output) {
			assert os.is_executable(same_path)
			assert os.read_bytes(same_path)! == os.read_bytes(published_path)!
			// Linux can keep a recently run executable busy. Overwrite this
			// copy in place now and run the next restored copy.
			os.write_file(same_path, 'not an executable')!
			again := build(root, flags, main_file, 'again')
			assert_reused_or_native_header_rebuild(again)
			assert run_built(root, 'again') == '42'
		} else {
			assert run_built(root, 'same') == '42'
		}

		// Another declaration: the program is built, and its executable replaces the old one.
		write_cache_fixture_source(main_file, program.replace('println(n + 1)', 'println(twice(n + 1))') +
			'\nfn twice(n int) int {\n\treturn n * 2\n}\n')!
		changed := build(root, flags, main_file, 'changed')
		assert_rebuilt(changed)
		assert run_built(root, 'changed') == '84'
		if !native_headers_prevent_reuse(changed) {
			assert_reused_or_native_header_rebuild(build(root, flags, main_file, 'changed_again'))
			assert run_built(root, 'changed_again') == '84'
		}

		// Back to the first text: one executable is kept for a program, the last one.
		write_cache_fixture_source(main_file, program)!
		back := build(root, flags, main_file, 'back')
		assert_rebuilt(back)
		assert run_built(root, 'back') == '42'
		can_reuse_plain := !native_headers_prevent_reuse(back)
		if can_reuse_plain {
			assert_reused_or_native_header_rebuild(build(root, flags, main_file, 'back_again'))
		}
		// A later bypass leaves an earlier cached executable in place.
		never_cached := cold_bypassed && same_bypassed
			&& native_headers_prevent_reuse(changed) && !can_reuse_plain
		expected_kept := kept_for_others + if never_cached { 0 } else { 1 }
		assert cached_executables(flags).len == expected_kept, cached_executables(flags).str()
		assert_executable_cache_input_changes(root, flags, main_file, can_reuse_plain)!
	}
}

// assert_executable_cache_input_changes checks how flags and cached inputs affect reuse.
fn assert_executable_cache_input_changes(root string, flags []string, main_file string, can_reuse_plain bool) ! {
	cflags := ['-cflags', '-DV_PROGRAM_EXECUTABLE_TEST=1']
	ldflags := ['-ldflags', '-L${root}']
	if can_reuse_plain {
		// A build that is asked to show its C compiler runs it.
		mut with_showcc := flags.clone()
		with_showcc << '-showcc'
		assert_rebuilt(build(root, with_showcc, main_file, 'showcc'))
		// Debug builds link a fresh executable and leave existing cache entries intact.
		cached_before_debug := cached_executables(flags).sorted()
		contents_before_debug := cached_before_debug.map(os.read_bytes(it) or { panic(err) })
		assert_rebuilt(build(root, [...flags, '-g'], main_file, 'debug'))
		assert run_built(root, 'debug') == '42'
		assert cached_executables(flags).sorted() == cached_before_debug
		for i, cached in cached_before_debug {
			assert os.read_bytes(cached)! == contents_before_debug[i], cached
		}

		// Flags of the C compiler and of the linker are inputs of the executable.
		with_cflags := [...flags, ...cflags]
		planned_cflags := build(root, with_cflags, main_file, 'cflags')
		assert_rebuilt(planned_cflags)
		if !native_headers_prevent_reuse(planned_cflags) {
			assert_reused_or_native_header_rebuild(build(root, with_cflags, main_file, 'cflags_again'))
		}
		with_ldflags := [...flags, ...ldflags]
		planned_ldflags := build(root, with_ldflags, main_file, 'ldflags')
		assert_rebuilt(planned_ldflags)
		if !native_headers_prevent_reuse(planned_ldflags) {
			assert_reused_or_native_header_rebuild(build(root, with_ldflags, main_file, 'ldflags_again'))
		}

		plain := build(root, flags, main_file, 'plain')
		assert_rebuilt(plain)
		if !native_headers_prevent_reuse(plain) {
			assert_reused_or_native_header_rebuild(build(root, flags, main_file, 'plain_again'))
		}
	} else {
		// Native headers already require a fresh link, so exercise both flags together.
		combined := build(root, [...flags, ...cflags, ...ldflags], main_file, 'cflags_and_ldflags')
		assert_rebuilt(combined)
		assert native_headers_prevent_reuse(combined), combined
	}

	// Remove the object for the program's hex import and check that it links again.
	objects := os.walk_ext(cache_dir(flags), '.o').filter(os.file_name(it).starts_with('hex_'))
	assert objects.len > 0
	for object in objects {
		os.rm(object)!
	}
	without_object := build(root, flags, main_file, 'without_object')
	assert !restored(without_object), without_object
	assert native_headers_prevent_reuse(without_object) || without_object.contains('V3 program executable miss: an input of the compiler or the linker changed'), without_object
	assert run_built(root, 'without_object') == '42'
	if !native_headers_prevent_reuse(without_object) {
		assert_reused_or_native_header_rebuild(build(root, flags, main_file, 'with_object'))
	}

	// Corruption and disabling reuse need an executable in the cache.
	cached := cached_executables(flags)
	if cached.len > 0 {
		for executable in cached {
			os.write_file(executable, 'damaged')!
		}
		damaged := build(root, flags, main_file, 'damaged')
		assert_rebuilt(damaged)
		assert run_built(root, 'damaged') == '42'
		if !native_headers_prevent_reuse(damaged) {
			assert_reused_or_native_header_rebuild(build(root, flags, main_file, 'repaired'))
		}

		os.setenv('V3_CACHE_DISABLE_PROGRAM_EXECUTABLE', '1', true)
		assert_rebuilt(build(root, flags, main_file, 'disabled'))
		os.unsetenv('V3_CACHE_DISABLE_PROGRAM_EXECUTABLE')
	}
}

fn test_run_restores_the_executable_and_keeps_its_exit_code() {
	$if windows {
		return
	}
	root := new_project('run')
	for flags in cache_modes(false) {
		saved := pin_module_cache(cache_dir(flags))
		defer {
			for env in saved {
				env.restore()
			}
		}
		// Outside the project, so that the program reads the module from its interface.
		modules := os.join_path(root, 'modules${flags.join('')}')
		os.setenv('VMODULES', modules, true)
		os.mkdir_all(os.join_path(modules, 'exeanswer'))!
		module_file := os.join_path(modules, 'exeanswer', 'exeanswer.v')
		write_cache_fixture_source(module_file, 'module exeanswer\n\npub fn answer() int {\n\treturn 42\n}\n')!
		main_file := os.join_path(root, 'main.v')
		write_cache_fixture_source(main_file, 'import exeanswer

fn main() {
	unused := 5
	if arguments().len == 1 {
		println("done")
		println(exeanswer.answer())
		return
	}
	println("ran " + arguments()[1..].join(","))
	exit(3)
}
')!
		warning := 'unused variable: `unused`'

		mut run_flags := flags.clone()
		$if linux && glibc ? {
			if os.getenv('GITHUB_JOB') == 'sanitize-address-clang-without-gc' {
				// Apply glibc in the same define order as host detection, preserving module reuse.
				run_flags << '-glibc'
			}
		}
		shown_warnings := if flags == ['-cc', 'cc'] {
			// Showing the C compiler leaves its C in the cache without keeping the executable.
			mut showing := run_flags.clone()
			showing << '-showcc'
			shown := build(root, showing, main_file, 'shown')
			assert !restored(shown), shown
			count := shown.count(warning)
			assert count > 0, shown
			count
		} else {
			0
		}

		runner := 'runner${flags.join('')}'
		output := os.join_path(root, runner)
		mut args := [@VEXE]
		args << fixture_build_flags(run_flags)
		args << ['-show-timings', '-o']
		run_args := ['run', main_file, 'a', 'b']
		// A first link, including a link from cached C, must retain its warning.
		cold := os.exec([...args, output, ...run_args])
		assert cold.exit_code == 3, cold.output
		assert cold.output.contains('ran a,b'), cold.output
		assert !restored(cold.output), cold.output
		assert os.is_file(output)
		assert run_built(root, runner) == 'done\n42'
		assert cold.output.contains('main.v:4:2: warning: ${warning}'), cold.output
		if shown_warnings > 0 {
			assert cold.output.count(warning) == shown_warnings, cold.output
		}

		// Restore to a different output and verify warnings and both ways of running it.
		if !native_headers_prevent_reuse(cold.output) {
			warm_runner := '${runner}_warm'
			warm_output := os.join_path(root, warm_runner)
			warm := os.exec([...args, warm_output, ...run_args])
			assert warm.exit_code == 3, warm.output
			assert warm.output.contains('ran a,b'), warm.output
			assert_reused_or_native_header_rebuild(warm.output)
			assert warm.output.contains('main.v:4:2: warning: ${warning}'), warm.output
			assert warm.output.count('unused variable') == cold.output.count('unused variable'), warm.output
			assert os.is_file(warm_output)
			assert run_built(root, warm_runner) == 'done\n42'
		}
		assert_module_edits_rebuild_the_program(root, run_flags, main_file, module_file)!
	}
}

fn assert_module_edits_rebuild_the_program(root string, flags []string, main_file string, module_file string) ! {
	// The body of a function of the module changes while its interface stays the same.
	write_cache_fixture_source(module_file, 'module exeanswer\n\npub fn answer() int {\n\treturn 43\n}\n')!
	changed := build(root, flags, main_file, 'changed')
	assert !restored(changed), changed
	assert run_built(root, 'changed') == 'done\n43'
	if !native_headers_prevent_reuse(changed) {
		assert_reused_or_native_header_rebuild(build(root, flags, main_file, 'changed_again'))
		assert run_built(root, 'changed_again') == 'done\n43'
	}

	write_cache_fixture_source(os.join_path(os.dir(module_file), 'more.v'), 'module exeanswer\n\nfn init() {\n\tprintln("more")\n}\n')!
	more := build(root, flags, main_file, 'more')
	assert !restored(more), more
	assert run_built(root, 'more') == 'more\ndone\n43'
	if !native_headers_prevent_reuse(more) {
		assert_reused_or_native_header_rebuild(build(root, flags, main_file, 'more_again'))
	}
}

fn test_libraries_of_the_link_are_inputs_of_the_executable() {
	$if windows {
		return
	}
	real_cc := os.find_abs_path_of_executable('cc') or { return }
	os.find_abs_path_of_executable('ar') or { return }
	// The program declares answer to V, not to the C compiler.
	answer_flags := ['-cc', 'cc', '-cflags', '-Wno-error=implicit-function-declaration']
	mut archive_flags := answer_flags.clone()
	$if linux && glibc ? {
		if os.getenv('GITHUB_JOB') == 'sanitize-address-clang-without-gc' {
			// Apply glibc in the same order as host detection so module objects can be reused.
			archive_flags << '-glibc'
		}
	}
	root := new_project('libraries')
	saved := pin_module_cache(cache_dir(['-cc', 'cc']))
	defer {
		for env in saved {
			env.restore()
		}
	}
	main_file := os.join_path(root, 'main.v')
	write_cache_fixture_source(main_file, answer_program)!

	direct := os.join_path(root, 'direct_library', 'libanswer.a')
	direct_option := '-Wl,${direct}'
	with_direct := [...archive_flags, '-ldflags', direct_option]
	assert_direct_archive_replacement(root, main_file, real_cc, direct, with_direct)!

	// Link libraries found through ordinary and forwarded search flags together.
	// Replace each archive separately before adding one earlier in the search path.
	earlier := os.join_path(root, 'earlier_libraries')
	searched := os.join_path(root, 'searched_libraries')
	os.mkdir_all(earlier)!
	searched_archive := os.join_path(searched, 'libanswer.a')
	forwarded := os.join_path(root, 'forwarded_libraries', 'libforwarded.a')
	make_answer_library(searched_archive, 51)
	make_test_library(forwarded, 'forwarded_answer', 71)
	searched_file := os.join_path(root, 'searched.v')
	write_cache_fixture_source(searched_file, 'fn C.answer() int
fn C.forwarded_answer() int

fn main() {
	println(C.answer())
	println(C.forwarded_answer())
}
')!
	mut with_search := archive_flags.clone()
	with_search << ['-ldflags',
		'-L${earlier} -L${searched} -lanswer -Wl,-L,${os.dir(forwarded)},-lforwarded']
	searched_build := build(root, with_search, searched_file, 'searched')
	assert_rebuilt(searched_build)
	assert run_built(root, 'searched') == '51\n71'
	if !native_headers_prevent_reuse(searched_build) {
		assert_reused_or_native_header_rebuild(build(root, with_search, searched_file, 'searched_same'))
	}
	make_answer_library(searched_archive, 52)
	searched_replaced := build(root, with_search, searched_file, 'searched_replaced')
	assert !restored(searched_replaced), searched_replaced
	assert run_built(root, 'searched_replaced') == '52\n71'
	// Repeat after an edit only when the executable is eligible for reuse.
	if !native_headers_prevent_reuse(searched_replaced) {
		assert_reused_or_native_header_rebuild(build(root, with_search, searched_file, 'searched_again'))
	}
	make_test_library(forwarded, 'forwarded_answer', 72)
	forwarded_replaced := build(root, with_search, searched_file, 'forwarded_replaced')
	assert_rebuilt_with_reason(forwarded_replaced, 'V3 program executable miss: an input of the compiler or the linker changed')
	assert run_built(root, 'forwarded_replaced') == '52\n72'
	if !native_headers_prevent_reuse(forwarded_replaced) {
		assert_reused_or_native_header_rebuild(build(root, with_search, searched_file, 'forwarded_again'))
	}
	earlier_archive := os.join_path(earlier, 'libanswer.a')
	make_answer_library(earlier_archive, 53)
	shadowed := build(root, with_search, searched_file, 'shadowed')
	assert !restored(shadowed), shadowed
	assert native_headers_prevent_reuse(shadowed) || shadowed.contains('V3 program executable miss: a file appeared where the compiler or the linker looks'), shadowed
	assert run_built(root, 'shadowed') == '53\n72'

	// An option of the linker that the driver has no word of: Apple's linker tells
	// every file that it read and every place where it found none, so an
	// executable is kept of such a link, and follows its library.
	$if macos {
		forwarded_file := os.join_path(root, 'forwarded.v')
		write_cache_fixture_source(forwarded_file, answer_program.replace('answer()', 'forwarded_answer()'))!
		mut with_unlisted := answer_flags.clone()
		with_unlisted << ['-ldflags', '-Wl,-no_order_inits -L${os.dir(forwarded)} -lforwarded']
		assert_rebuilt(build(root, with_unlisted, forwarded_file, 'unlisted'))
		assert run_built(root, 'unlisted') == '72'
		assert_reused_or_native_header_rebuild(build(root, with_unlisted, forwarded_file, 'unlisted_same'))
		make_test_library(forwarded, 'forwarded_answer', 73)
		unlisted_replaced := build(root, with_unlisted, forwarded_file, 'unlisted_replaced')
		assert !restored(unlisted_replaced), unlisted_replaced
		assert run_built(root, 'unlisted_replaced') == '73'
	}

	// Reuse the search-path archives so changing LIBRARY_PATH leaves both files intact.
	mut with_environment := archive_flags.clone()
	with_environment << ['-ldflags', '-lanswer']
	saved_library_path := os.getenv_opt('LIBRARY_PATH')
	os.setenv('LIBRARY_PATH', searched, true)
	env_first := build(root, with_environment, main_file, 'env_first')
	assert_rebuilt(env_first)
	assert run_built(root, 'env_first') == '52'
	if !native_headers_prevent_reuse(env_first) {
		assert_reused_or_native_header_rebuild(build(root, with_environment, main_file, 'env_first_same'))
	}
	os.setenv('LIBRARY_PATH', earlier, true)
	env_changed := build(root, with_environment, main_file, 'env_second')
	if value := saved_library_path {
		os.setenv('LIBRARY_PATH', value, true)
	} else {
		os.unsetenv('LIBRARY_PATH')
	}
	assert !restored(env_changed), env_changed
	assert run_built(root, 'env_second') == '53'

	// The same relative linker path resolves against each output directory.
	// Copy existing archives so each place has an independent link input.
	place_a_archive := os.join_path(root, 'place_a', 'libs', 'libanswer.a')
	place_b_archive := os.join_path(root, 'place_b', 'libs', 'libanswer.a')
	os.mkdir_all(os.dir(place_a_archive))!
	os.mkdir_all(os.dir(place_b_archive))!
	os.cp(direct, place_a_archive)!
	os.cp(earlier_archive, place_b_archive)!
	mut with_relative := archive_flags.clone()
	with_relative << ['-ldflags', '-L../libs -lanswer']
	first_place := build(root, with_relative, main_file, 'place_a/out')
	assert_rebuilt(first_place)
	assert run_built(root, 'place_a/out') == '42'
	if !native_headers_prevent_reuse(first_place) {
		assert_reused_or_native_header_rebuild(build(root, with_relative, main_file, 'place_a/out'))
	}
	other_place := build(root, with_relative, main_file, 'place_b/out')
	assert !restored(other_place), other_place
	assert run_built(root, 'place_b/out') == '53'
	if !native_headers_prevent_reuse(other_place) {
		assert_reused_or_native_header_rebuild(build(root, with_relative, main_file, 'place_b/out'))
	}
	replace_test_archive(place_b_archive, searched_archive)!
	relative_replaced := build(root, with_relative, main_file, 'place_b/out')
	assert !restored(relative_replaced), relative_replaced
	assert run_built(root, 'place_b/out') == '52'

	// A linker script names the archive that is read: its name says nothing of it.
	if linker_reads_scripts() {
		script := os.join_path(root, 'answer.ld')
		os.write_file(script, 'INPUT ( ${searched_archive} )\n')!
		mut with_script := answer_flags.clone()
		with_script << ['-ldflags', script]
		scripted := build(root, with_script, main_file, 'scripted')
		assert_rebuilt(scripted)
		assert run_built(root, 'scripted') == '52'
		if !native_headers_prevent_reuse(scripted) {
			assert_reused_or_native_header_rebuild(build(root, with_script, main_file, 'scripted_same'))
		}
		replace_test_archive(searched_archive, earlier_archive)!
		scripted_replaced := build(root, with_script, main_file, 'scripted_replaced')
		assert !restored(scripted_replaced), scripted_replaced
		assert run_built(root, 'scripted_replaced') == '53'
		if !native_headers_prevent_reuse(scripted_replaced) {
			assert_reused_or_native_header_rebuild(build(root, with_script, main_file, 'scripted_again'))
		}
	}

	// A command that asks its linker for a file of its own gets it from every
	// build: one that took a kept executable would link nothing and write none.
	own_report := os.join_path(root, 'own_report')
	own_option := if os.user_os() == 'macos' {
		'-Wl,-dependency_info,${own_report}'
	} else {
		'-Wl,--dependency-file=${own_report}'
	}
	direct_object := os.join_path(os.dir(direct), 'answer.o')
	if os.exec(['cc', own_option, '-o', os.join_path(root, 'own_probe'), direct_object, '-shared']).exit_code == 0 {
		os.rm(own_report) or {}
		with_report := [...answer_flags, '-ldflags', '${direct_option} ${own_option}']
		own_first := build(root, with_report, main_file, 'own_report_build')
		assert_rebuilt(own_first)
		assert_rebuilt_with_reason(own_first, 'writes a file besides the executable')
		assert run_built(root, 'own_report_build') == '42'
		assert os.file_size(own_report) > 0
		os.rm(own_report)!
		assert_rebuilt(build(root, with_report, main_file, 'own_report_same'))
		assert os.file_size(own_report) > 0
	}

	// A thin archive names its member. Reuse two objects from the earlier links
	// to change that member while keeping the archive byte-for-byte identical.
	thin_dir := os.join_path(root, 'thin_library')
	thin := os.join_path(thin_dir, 'libanswer.a')
	thin_member := os.join_path(thin_dir, 'answer.o')
	os.mkdir_all(thin_dir)!
	os.cp(direct_object, thin_member)!
	if write_test_archive(thin, thin_member, true) {
		archive_bytes := os.read_bytes(thin)!
		mut with_thin := answer_flags.clone()
		with_thin << ['-ldflags', '-L${os.dir(thin)} -lanswer']
		first := build(root, with_thin, main_file, 'thin')
		assert_rebuilt_with_reason(first, 'is a thin archive')
		assert run_built(root, 'thin') == '42'
		os.cp(os.join_path(os.dir(earlier_archive), 'answer.o'), thin_member)!
		assert os.read_bytes(thin)! == archive_bytes
		second := build(root, with_thin, main_file, 'thin_member')
		assert !restored(second), second
		assert run_built(root, 'thin_member') == '53'
	}
}

fn assert_direct_archive_replacement(root string, main_file string, real_cc string, archive string, flags []string) ! {
	// Use the comma-containing output path for both kinds of replacement.
	output_dir := os.join_path(root, 'with,comma')
	os.mkdir_all(output_dir)!
	replacement := os.join_path(os.dir(archive), 'libanswer.replacement')
	make_answer_library(archive, 41)
	os.mv(archive, replacement)!
	make_answer_library(archive, 40)
	// Only the race link needs to return to the wrapper to swap the archive.
	bin := os.join_path(root, 'bin')
	os.mkdir_all(bin)!
	wrapper := os.join_path(bin, 'cc')
	compiler := os.quoted_path(real_cc)
	os.write_file(wrapper, '#!/bin/sh
case "$*" in
*libanswer.a*)
	if [ -f "$V_LINK_RACE_REPLACEMENT" ]; then
		${compiler} "$@" || exit $?
		mv "$V_LINK_RACE_REPLACEMENT" "$V_LINK_RACE_ARCHIVE"
		exit 0
	fi;;
esac
exec ${compiler} "$@"
')!
	os.chmod(wrapper, 0o755)!
	cached_before := cached_executables(['-cc', 'cc']).sorted()
	raced := cmdexec.run_in_merged_with_env(@VEXE, executable_cache_build_args(output_dir, flags,
		main_file, 'direct_race'), '', {
		'PATH':                    bin + os.path_delimiter + os.getenv('PATH')
		'V_LINK_RACE_REPLACEMENT': replacement
		'V_LINK_RACE_ARCHIVE':     archive
	})
	assert raced.exit_code == 0, raced.output
	assert run_built(output_dir, 'direct_race') == '40'
	assert !os.exists(replacement)
	assert_rebuilt(raced.output)
	assert raced.output.contains('the C compiler command is outside the native cache contract'), raced.output
	assert cached_executables(['-cc', 'cc']).sorted() == cached_before

	// Publish the executable with the archive now in place.
	direct := build(output_dir, flags, main_file, 'direct')
	assert_rebuilt(direct)
	assert run_built(output_dir, 'direct') == '41'
	if !native_headers_prevent_reuse(direct) {
		assert_reused_or_native_header_rebuild(build(output_dir, flags, main_file, 'direct_same'))
		assert run_built(output_dir, 'direct_same') == '41'
	}

	// Replacing the archive between builds invalidates the cached executable.
	make_answer_library(archive, 42)
	replaced := build(output_dir, flags, main_file, 'direct_replaced')
	assert_rebuilt_with_reason(replaced, 'V3 program executable miss: an input of the compiler or the linker changed')
	assert run_built(output_dir, 'direct_replaced') == '42'
	if !native_headers_prevent_reuse(replaced) {
		assert_reused_or_native_header_rebuild(build(output_dir, flags, main_file, 'direct_again'))
		assert run_built(output_dir, 'direct_again') == '42'
	}
}

// header_change_took_effect checks for the changed value. A toolchain that
// resolves a different value must agree with a build that forces a fresh link.
fn header_change_took_effect(root string, flags []string, main_file string, name string, actual string, want string) bool {
	if actual == want {
		return true
	}
	saved := save_env('V3_CACHE_DISABLE_PROGRAM_EXECUTABLE')
	os.setenv('V3_CACHE_DISABLE_PROGRAM_EXECUTABLE', '1', true)
	defer {
		saved.restore()
	}
	reference := '${name}_linked'
	log := build(root, flags, main_file, reference)
	assert actual == run_built(root, reference), '${name}: ${log}'
	return false
}

fn test_headers_that_the_c_of_a_program_reads_are_inputs_of_the_executable() {
	$if windows {
		return
	}
	root := new_project('headers')
	saved_cpath := os.getenv_opt('CPATH')
	defer {
		if value := saved_cpath {
			os.setenv('CPATH', value, true)
		} else {
			os.unsetenv('CPATH')
		}
	}
	for flags in cache_modes(false) {
		saved := pin_module_cache(cache_dir(flags))
		defer {
			for env in saved {
				env.restore()
			}
		}
		first := os.join_path(root, 'first_headers${flags.join('')}')
		later := os.join_path(root, 'later_headers${flags.join('')}')
		nested_dir := os.join_path(first, 'nested')
		os.mkdir_all(nested_dir)!
		os.mkdir_all(later)!
		os.setenv('CPATH', [first, later].join(os.path_delimiter), true)
		name := 'v_executable_header_test.h'
		outer := 'outer_${name}'
		inner := 'inner_${name}'
		// The unchanged build also checks that an unused time macro in an opaque
		// header allows reuse whenever native headers can be cached.
		unused_time_macro := '#define HEADER_BUILT __DATE__ " " __TIME__\n'
		os.write_file(os.join_path(later, name), unused_time_macro +
			'static inline int header_answer(void) { return 1; }\n')!
		os.write_file(os.join_path(nested_dir, outer), '#include "${inner}"\n')!
		os.write_file(os.join_path(later, inner), 'static inline int nested_answer(void) { return 1; }\n')!
		main_file := os.join_path(root, 'main.v')
		write_cache_fixture_source(main_file, '#include <${name}>
#include <nested/${outer}>

fn C.header_answer() int
fn C.nested_answer() int

fn main() {
	println(C.header_answer())
	println(C.nested_answer())
}
')!
		cold := build(root, flags, main_file, 'cold')
		assert_rebuilt(cold)
		assert run_built(root, 'cold') == '1\n1'
		if !native_headers_prevent_reuse(cold) {
			assert_reused_or_native_header_rebuild(build(root, flags, main_file, 'same'))
			assert run_built(root, 'same') == '1\n1'
		}

		// Replacing the header must give the value from a fresh link.
		os.write_file(os.join_path(later, name), 'static inline int header_answer(void) { return 2; }\n')!
		edited := build(root, flags, main_file, 'edited')
		if header_change_took_effect(root, flags, main_file, 'edited', run_built(root, 'edited'),
			'2\n1') {
			assert_rebuilt(edited)
			assert native_headers_prevent_reuse(edited) || edited.contains('V3 program executable miss: an input of the compiler or the linker changed'), edited
			if !native_headers_prevent_reuse(edited) {
				assert_reused_or_native_header_rebuild(build(root, flags, main_file, 'edited_same'))
				assert run_built(root, 'edited_same') == '2\n1'
			}
		}

		// A header of the same name appears where the compiler finds it first.
		os.write_file(os.join_path(first, name), 'static inline int header_answer(void) { return 3; }\n')!
		shadowed := build(root, flags, main_file, 'shadowed')
		shadowed_output := run_built(root, 'shadowed')
		assert shadowed_output.all_after('\n') == '1', shadowed_output
		if header_change_took_effect(root, flags, main_file, 'shadowed', shadowed_output, '3\n1') {
			assert !restored(shadowed), shadowed
			assert native_headers_prevent_reuse(shadowed) || shadowed.contains('V3 program executable miss: a file appeared where the compiler or the linker looks'), shadowed
		}

		// A header includes another in quotation marks: the directory of the header
		// is where the compiler looks for that one first.
		os.write_file(os.join_path(nested_dir, inner), 'static inline int nested_answer(void) { return 2; }\n')!
		nested := build(root, flags, main_file, 'nested_shadowed')
		nested_expected := shadowed_output.all_before('\n') + '\n2'
		if header_change_took_effect(root, flags, main_file, 'nested_shadowed',
			run_built(root, 'nested_shadowed'), nested_expected) {
			assert !restored(nested), nested
		}

		// A header that asks for the time of the compilation makes another program
		// each time it is compiled: no executable is kept of it.
		os.write_file(os.join_path(later, name), 'static inline const char *header_answer(void) { return __DATE__ " " __TIME__; }\n')!
		write_cache_fixture_source(main_file, '#include <${name}>\n\nfn C.header_answer() &char\n\nfn main() {\n\tprintln(unsafe { cstring_to_vstring(C.header_answer()) })\n}\n')!
		os.rm(os.join_path(first, name))!
		timed := build(root, flags, main_file, 'timed')
		assert run_built(root, 'timed').len == 'Jan  1 2026 00:00:00'.len
		compiles_each_time := flags == []string{} || os.user_os() != 'macos'
		time_macro_reason := 'V3 program executable not cached: the C of the program asks for the time of its compilation'
		if compiles_each_time || timed.contains('V3 program executable not cached') {
			assert_rebuilt_with_reason(timed, time_macro_reason)
			// Repeat the build when the time macro is what prevents reuse.
			if !native_headers_prevent_reuse(timed) {
				assert !restored(build(root, flags, main_file, 'timed_again'))
			}
		}

		// Token pasting can hide a time macro. Opaque headers remain C inputs;
		// V never preprocesses their contents to decide reuse.
		os.write_file(os.join_path(later, name), '#define HEADER_JOIN_(a, b) a##b\n#define HEADER_JOIN(a, b) HEADER_JOIN_(a, b)\nstatic inline const char *header_answer(void) { return HEADER_JOIN(__TI, ME__); }\n')!
		pasted := build(root, flags, main_file, 'pasted')
		if compiles_each_time {
			assert run_built(root, 'pasted').len == '00:00:00'.len
			assert_rebuilt_with_reason(pasted, time_macro_reason)
			if !native_headers_prevent_reuse(pasted) {
				assert !restored(build(root, flags, main_file, 'pasted_again'))
			}
		}

		// Also check reuse when both the header and the command line define an
		// unused time macro.
		os.write_file(os.join_path(later, name), unused_time_macro +
			'static inline const char *header_answer(void) { return "always"; }\n')!
		mut with_definition := flags.clone()
		with_definition << ['-cflags', '-DHEADER_UNUSED=__TIME__']
		defined := build(root, with_definition, main_file, 'defined')
		if compiles_each_time {
			assert run_built(root, 'defined') == 'always'
			if native_headers_prevent_reuse(defined) {
				assert_rebuilt(defined)
			} else {
				assert !defined.contains('V3 program executable not cached'), defined
				assert_reused_or_native_header_rebuild(build(root, with_definition, main_file, 'defined_again'))
			}
		}
	}
}
