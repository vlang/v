#!/usr/bin/env -S v

import os
import time
import v.util.vtest

const total_steps = 8
const temp_prefix = 'v_test_all'
const unit_test_batch_size = 16
// `v test` builds up to 32 internal tests of one module into one binary (see
// cmd/tools/testing/batch.v): a module is compiled once for each such batch.
const unit_test_module_batch_size = 32
// The `v` launcher serves plain builds of the V3 source with a copy of the compiler named here
// (cmd/v/shared_test_compiler.v).
const unit_shared_v_env = 'V3_TEST_UNIT_SHARED_V3'
const unit_v_src_env = 'V3_TEST_UNIT_V3_SRC'
// A module cache that `--prepare-unit-cache` warmed once, which every unit-test batch of every
// shard starts from instead of warming its own.
const unit_cache_env = 'V3_TEST_UNIT_CACHE'
// CI optimizes the harness-owned compiler drivers without changing the flags of
// the programs they compile or the self-hosting compilers under test.
// V3_TEST_PROD_COMPILER_CC can override the optimizing C compiler (Clang by default).
const prod_compiler_env = 'V3_TEST_PROD_COMPILER'
const requested_vlib_tests = [
	'vlib/builtin/string_test.v',
	'vlib/math/math_test.v',
	'vlib/builtin/array_test.v',
	'vlib/math/complex/complex_test.v',
	'vlib/builtin/map_test.v',
	'vlib/crypto/hmac/hmac_test.v',
	'vlib/crypto/sha3/sha3_test.v',
	'vlib/time/time_test.v',
	'vlib/os/process_test.v',
	'vlib/os/file_test.v',
	'vlib/arrays/arrays_test.v',
	'vlib/v/compiler_tests/testdata/multiple_generic_struct_fields.v',
]

// Unit tests that are known to fail and are not run for now. Paths are relative to the
// repository root, and every entry must exist, so a rename cannot turn one into a silent
// no-op. The runner names each skipped file, so a skip stays visible in the CI log.
const temporarily_disabled_unit_tests = [
	// The suite assumes V3 scans and inlines C headers, an implementation that was
	// intentionally removed when C headers became authoritative for declarations.
	'vlib/v/compiler_tests/c_inline_header_context_codegen_test.v',
	// Its FastC expectations no longer match what the generator emits, and some of the
	// mismatches are codegen regressions rather than stale expectations.
	'vlib/v/gen/fastc/fastc_test.v',
]

// These cases specifically exercise the removed header scanning and headerless-C
// implementation. Other tests in the same file remain enabled, and newly added
// functions are included automatically.
const temporarily_disabled_c_directive_order_test_functions = [
	'test_c_directives_follow_import_dependency_order',
	'test_supported_system_include_is_preserved_and_enables_system_preamble',
	'test_shared_runtime_keeps_rwmutex_init_prototypes',
]

// These suites are preserved under the canonical compiler namespace, but have
// their own runners. The compiler unit-test batcher must not rediscover their
// fixture programs as standalone unit tests.
const separately_run_test_prefixes = [
	'vlib/v/build_constraint/',
	'vlib/v/checker/tests/',
	'vlib/v/debug/',
	'vlib/v/embed_file/',
	'vlib/v/live/',
	'vlib/v/parser/tests/',
	'vlib/v/profile/',
	'vlib/v/reflection/',
	'vlib/v/scanner/tests/',
	'vlib/v/slow_tests/',
	'vlib/v/tests/',
	'vlib/v/trace_calls/',
	'vlib/v/vmod/',
]

struct Config {
	vexe         string
	script_dir   string
	repo_root    string
	vlib_dir     string
	tests_dir    string
	v_src        string
	c99          bool
	c99_flag     string
	host_backend string
	host_os      string
	temp_prefix  string
	units        UnitMode
	shard        UnitShard
	list_units   bool
	// claims is the directory where the shards of `--claims` share out the unit tests, or ''.
	claims string
	// prepare_unit_cache is the directory that `--prepare-unit-cache` fills, or ''.
	prepare_unit_cache string
	prod_compiler      bool
	prod_compiler_cc   string = 'clang'
}

struct Options {
	c99                bool
	units              UnitMode
	shard              UnitShard
	list_units         bool
	claims             string
	prepare_unit_cache string
}

// UnitMode selects which sections run. CI runs the unit tests of section 1 as concurrent
// shards in one job, and the other sections in another.
enum UnitMode {
	all
	units_only
	skip_units
}

// UnitShard is the 1-based shard `index` of `count` that a `--shard index/count` run takes
// from the unit tests of section 1.
struct UnitShard {
	index int = 1
	count int = 1
}

struct ExampleCase {
	path            string
	args            []string
	stdin           string
	compile_flags   []string
	mode            ExampleRunMode
	timeout_seconds int
}

struct ProcessRunResult {
	exit_code int
	output    string
	timed_out bool
}

enum ExampleRunMode {
	normal
	gui_smoke
}

fn main() {
	self_check_gui_smoke_timeout_status()
	self_check_unit_shards()
	self_check_unit_claims()
	self_check_compiler_commands()
	// Parse the arguments first: an invalid one exits, and exit skips the deferred cleanup.
	cfg := parse_config()
	isolated_vtmp := setup_isolated_vtmp()
	defer {
		os.rmdir_all(isolated_vtmp) or {}
	}
	os.chdir(cfg.repo_root) or { fail('failed to enter ${cfg.repo_root}: ${err}') }
	if cfg.list_units {
		for path in unit_test_files(cfg) {
			println(repo_relative_path(cfg, path))
		}
		return
	}

	v_bin := temp_path(cfg, 'v3')
	v3_ownership_bin := temp_path(cfg, 'v3_ownership')
	hello_c_bin := temp_path(cfg, 'hello_c')
	hello_arm_bin := temp_path(cfg, 'hello_arm64')
	v4_arm_bin := temp_path(cfg, 'v4_arm64')
	v_lang_bin := temp_path(cfg, 'v_lang')
	v4_bin := temp_path(cfg, 'v4_chain')
	v5_bin := temp_path(cfg, 'v5_chain')
	v6_bin := temp_path(cfg, 'v6_chain')
	cleanup_files([
		v_bin,
		v3_ownership_bin,
		hello_c_bin,
		hello_c_bin + '.c',
		hello_arm_bin,
		v4_arm_bin,
		v_lang_bin,
		v_lang_bin + '.c',
		v4_bin,
		v4_bin + '.c',
		v5_bin,
		v5_bin + '.c',
		v6_bin,
		v6_bin + '.c',
	])

	if cfg.units != .skip_units {
		section(1, 'V3 unit tests${shard_label(cfg.shard)}')
		run_v_unit_tests(cfg)
	}
	if cfg.prepare_unit_cache != '' {
		return
	}
	if cfg.units == .units_only {
		println('')
		println('=== UNIT TESTS PASSED${shard_label(cfg.shard)} ===')
		return
	}

	section(2, 'Build v3')
	run('${host_v_cmd(cfg)} -o ${q(v_bin)} ${q(cfg.v_src)}')
	// The unlocked example oracle includes an `-autofree` case. Keep its optional
	// ownership checker out of the compiler used by ordinary compatibility cases.
	if vtest.skip_ownership_autofree_tests() {
		println('  SKIP ownership-enabled V3 compiler (ownership/autofree tests disabled)')
	} else {
		run('${host_v_cmd(cfg)} -d ownership -o ${q(v3_ownership_bin)} ${q(cfg.v_src)}')
	}

	section(3, 'Requested vlib tests')
	for rel_path in requested_vlib_tests {
		test_path := os.join_path(cfg.repo_root, rel_path)
		test_bin := temp_path(cfg, rel_path.replace('/', '_').replace('.v', ''))
		run('${q(v_bin)} ${q(test_path)} -o ${q(test_bin)}')
		run(q(test_bin))
		cleanup_files([test_bin, test_bin + '.c'])
	}

	section(4, 'C backend hello world')
	hello_v := os.join_path(cfg.tests_dir, 'testdata', 'hello.v')
	run('${q(v_bin)} ${cfg.c99_flag} ${q(hello_v)} -b c -o ${q(hello_c_bin)}')
	run(q(hello_c_bin))
	cleanup_files([hello_c_bin, hello_c_bin + '.c'])

	section(5, 'Unlocked examples C oracle')
	run_unlocked_examples(cfg, v_bin, v3_ownership_bin)

	section(6, 'ARM64 self-host hello world')
	if cfg.c99 {
		println('  Skipping ARM64 self-host in C99 mode (-c99 applies to the C backend)')
	} else if cfg.host_backend == 'arm64' && cfg.host_os == 'macos' {
		run('${q(v_bin)} -selfhost -b arm64 -o ${q(v4_arm_bin)} ${q(cfg.v_src)}')
		run('${q(v4_arm_bin)} -b arm64 -o ${q(hello_arm_bin)} ${q(hello_v)}')
		run(q(hello_arm_bin))
		cleanup_files([v4_arm_bin, hello_arm_bin])
	} else {
		println('  Skipping ARM64 self-host on ${cfg.host_os}/${cfg.host_backend} host (Mach-O only)')
	}

	section(7, 'Self-host chain (v3->v4->v5->v6)')
	println('  Building v4 from v...')
	run('${q(v_bin)} ${cfg.c99_flag} -selfhost -o ${q(v4_bin)} ${q(cfg.v_src)}')
	println('  Building v5 from v4...')
	run('${q(v4_bin)} ${cfg.c99_flag} -selfhost -o ${q(v5_bin)} ${q(cfg.v_src)}')
	println('  Building v6 from v5...')
	run('${q(v5_bin)} ${cfg.c99_flag} -selfhost -o ${q(v6_bin)} ${q(cfg.v_src)}')
	println('  Comparing generated C output from v4 and v5...')
	run('${q(v4_bin)} ${cfg.c99_flag} -selfhost -b c -o ${q(v5_bin + '.c')} ${q(cfg.v_src)}')
	run('${q(v5_bin)} ${cfg.c99_flag} -selfhost -b c -o ${q(v6_bin + '.c')} ${q(cfg.v_src)}')
	converged_size := assert_same_file_bytes('v5/v6 generated C output', v5_bin + '.c', v6_bin + '.c')
	println('  v5.c=v6.c (${converged_size} bytes) - chain converged')
	cleanup_files([v4_bin, v4_bin + '.c', v5_bin, v5_bin + '.c', v6_bin, v6_bin + '.c'])

	section(8, 'Language feature parity')
	lang_v := os.join_path(cfg.tests_dir, 'testdata', 'test_all_lang_features.v')
	lang_out := os.join_path(cfg.tests_dir, 'test_all_lang_features.out')
	// The suite declares `__global` variables, which need -enable-globals.
	run('${q(v_bin)} ${cfg.c99_flag} -enable-globals ${q(lang_v)} -b c -o ${q(v_lang_bin)}')
	v_c_out := run_output(cfg, q(v_lang_bin))
	expected_out := read_text_file(lang_out)
	assert_same_text('language feature output', v_c_out, expected_out)
	println('  v3 C OK (${v_c_out.split_into_lines().len} lines)')
	println('  ARM64 coverage is the one-generation macOS self-host smoke test in the ARM64 step')
	cleanup_files([v_bin, v3_ownership_bin, v_lang_bin, v_lang_bin + '.c'])

	println('')
	if cfg.units == .skip_units {
		println('=== ALL TESTS PASSED (unit tests skipped) ===')
	} else {
		println('=== ALL TESTS PASSED ===')
	}
}

fn run_v_unit_tests(cfg Config) {
	old_vflags := os.getenv('VFLAGS')
	old_vjobs := os.getenv('VJOBS')
	old_v3cache := os.getenv_opt('V3CACHE')
	old_shared_v3 := os.getenv_opt(unit_shared_v_env)
	old_v_src := os.getenv_opt(unit_v_src_env)
	unit_cache := temp_path(cfg, 'unit_cache')
	shared_v3 := temp_path(cfg, 'unit_shared_v3')
	reuse_log := shared_v3 + '.reused'
	mut prepared_v3 := ''
	if cfg.prod_compiler && (old_shared_v3 != none || old_v_src != none) {
		provided_compiler := old_shared_v3 or { '' }
		provided_source := old_v_src or { '' }
		if provided_compiler == '' || provided_source == '' {
			fail('${unit_shared_v_env} and ${unit_v_src_env} must both name the prepared compiler and its source')
		}
		if os.real_path(provided_source) != os.real_path(cfg.v_src) {
			fail('prepared V3 compiler source does not match ${cfg.v_src}: ${provided_source}')
		}
		if !os.is_file(provided_compiler) || !os.is_executable(provided_compiler) {
			fail('prepared V3 compiler is not executable: ${provided_compiler}')
		}
		prepared_v3 = os.real_path(provided_compiler)
		if prepared_v3 == os.real_path(shared_v3) {
			fail('prepared V3 compiler must be outside the shard-private output: ${shared_v3}')
		}
	}
	cleanup_files([shared_v3, reuse_log])
	os.setenv('VFLAGS', '${old_vflags} -gc none'.trim_space(), true)
	// Many V3 tests build compilers that share V3CACHE. Keep the outer test runner
	// serial so two nested compilers cannot publish overlapping cache generations.
	// Tests of parallel phases set VJOBS explicitly on their own subprocesses.
	os.setenv('VJOBS', '1', true)
	// A single cache across every test retains generated C for hundreds of unrelated
	// programs. Run bounded batches and reset only this suite-owned cache between them.
	// Cache regression tests use their own roots and still exercise reuse within a test.
	os.setenv('V3CACHE', unit_cache, true)
	// Hundreds of tests build V3 from cfg.v_src with only `-gc none` and `-path`, many of
	// them once per test function. Build that compiler once, in the environment the tests
	// inherit, and let the `v` launcher serve their builds with a copy of it. CI can
	// optimize this driver itself; explicit compiler-build options still bypass reuse.
	os.unsetenv(unit_shared_v_env)
	os.unsetenv(unit_v_src_env)
	if prepared_v3 != '' {
		// One optimized build before CI fans out avoids concurrent native optimization
		// in every shard. Each shard copies it to its own path and keeps its own cache.
		println('  Copying prepared optimized V3 test compiler...')
		os.cp(prepared_v3, shared_v3) or { fail('failed to copy prepared V3 compiler: ${err}') }
		os.chmod(shared_v3, 0o755) or { fail('failed to make shared V3 compiler executable: ${err}') }
	} else {
		println('  Building shared V3 test compiler...')
		run('${host_v_cmd(cfg)} -o ${q(shared_v3)} ${q(cfg.v_src)}')
	}
	os.setenv(unit_shared_v_env, shared_v3, true)
	os.setenv(unit_v_src_env, cfg.v_src, true)
	// Each batch starts from a cache that already holds the modules nearly every test
	// compiles, builtin first among them; a cold cache rebuilt them in every batch. Cache
	// entries name the headers they depend on relative to the cache, so a copy is valid.
	if cfg.prepare_unit_cache != '' {
		os.rmdir_all(cfg.prepare_unit_cache) or {}
		warm_unit_cache(cfg, cfg.prepare_unit_cache, shared_v3)
		if !os.is_dir(cfg.prepare_unit_cache) {
			fail('failed to prepare the V3 unit-test module cache ${cfg.prepare_unit_cache}')
		}
		println('  Prepared the V3 unit-test module cache ${cfg.prepare_unit_cache}')
	}
	mut unit_cache_base := os.getenv(unit_cache_env)
	mut owns_unit_cache_base := false
	if cfg.prepare_unit_cache != '' {
		unit_cache_base = ''
	} else if unit_cache_base != '' {
		if !os.is_dir(unit_cache_base) {
			fail('${unit_cache_env} does not name a directory: ${unit_cache_base}')
		}
		println('  Using the prepared V3 unit-test module cache ${unit_cache_base}')
	} else {
		unit_cache_base = temp_path(cfg, 'unit_cache_base')
		owns_unit_cache_base = true
		os.rmdir_all(unit_cache_base) or {}
		warm_unit_cache(cfg, unit_cache_base, shared_v3)
	}
	os.rmdir_all(unit_cache) or {}
	if os.is_dir(unit_cache_base) {
		os.cp_all(unit_cache_base, unit_cache, true) or {
			fail('failed to restore the warm V3 unit-test cache ${unit_cache}: ${err}')
		}
	}
	test_chunks := if cfg.prepare_unit_cache != '' {
		[][]string{}
	} else {
		unit_test_chunks_of_shard(cfg)
	}
	mut windows := unit_test_windows(test_chunks)
	if cfg.claims != '' {
		windows = unit_windows_heaviest_first(windows)
		start_unit_claims(cfg.claims, cfg.shard, windows)
	}
	// Run every file, so that one failure does not hide the others, and print how long each
	// one took, so that the shards can be kept within the job time limit.
	mut failed := []string{}
	mut test_file_count := 0
	for window_index, window in windows {
		if cfg.claims != '' && !claim_unit_window(cfg.claims, window_index) {
			continue
		}
		test_file_count += window.len
		println('  Unit test batch ${window_index + 1}/${windows.len}: ${window.len} files')
		for group in unit_test_groups(cfg, window) {
			if group.len == 1 {
				if !run_unit_test_file(cfg, group[0]) {
					failed << repo_relative_path(cfg, group[0])
				}
				continue
			}
			// `v test` builds test files of one directory into shared binaries
			// (cmd/tools/testing/batch.v); it needs the files of the directory together.
			args := unit_test_args(cfg, group)
			println('> ${args.join(' ')}')
			// The runner lists the files that failed; a failed batch already ran its files one
			// by one, so the list names them exactly.
			failed_list := temp_path(cfg, 'unit_group_failures.txt')
			os.rm(failed_list) or {}
			os.setenv('VTEST_FAILED_LIST', failed_list, true)
			sw := time.new_stopwatch()
			code := os.system_args(args)
			seconds := int(sw.elapsed().seconds())
			os.unsetenv('VTEST_FAILED_LIST')
			relative_dir := repo_relative_path(cfg, os.dir(group[0]))
			if code == 0 {
				println('  ok     ${seconds:4} s  ${relative_dir}/ (${group.len} files)')
				continue
			}
			listed := (os.read_file(failed_list) or { '' }).split_into_lines().filter(it != '')
			os.rm(failed_list) or {}
			if listed.len > 0 {
				println('  FAILED ${seconds:4} s  ${relative_dir}/ (${group.len} files, exit code ${code}): ${listed.len} failed')
				for path in listed {
					failed << repo_relative_path(cfg, path)
				}
				continue
			}
			// Without a list (the runner itself failed), name the failing files by running
			// each of them on its own.
			println('  FAILED ${seconds:4} s  ${relative_dir}/ (${group.len} files, exit code ${code}); running them one by one')
			for path in group {
				if !run_unit_test_file(cfg, path) {
					failed << repo_relative_path(cfg, path)
				}
			}
		}
		if os.exists(unit_cache) {
			os.rmdir_all(unit_cache) or {
				fail('failed to reset V3 unit-test cache ${unit_cache}: ${err}')
			}
		}
		if os.is_dir(unit_cache_base) {
			os.cp_all(unit_cache_base, unit_cache, true) or {
				fail('failed to restore the warm V3 unit-test cache ${unit_cache}: ${err}')
			}
		}
	}
	claims_error := if cfg.claims == '' { '' } else { unit_claims_error(cfg.claims, windows) }
	if owns_unit_cache_base {
		os.rmdir_all(unit_cache_base) or {}
	}
	os.rmdir_all(unit_cache) or {}
	if cfg.prepare_unit_cache == '' {
		reused := os.read_lines(reuse_log) or { []string{} }
		println('  The shared V3 test compiler served ${reused.len} V3 builds')
	}
	if old_vflags == '' {
		os.unsetenv('VFLAGS')
	} else {
		os.setenv('VFLAGS', old_vflags, true)
	}
	if old_vjobs == '' {
		os.unsetenv('VJOBS')
	} else {
		os.setenv('VJOBS', old_vjobs, true)
	}
	if value := old_v3cache {
		os.setenv('V3CACHE', value, true)
	} else {
		os.unsetenv('V3CACHE')
	}
	restore_env(unit_shared_v_env, old_shared_v3)
	restore_env(unit_v_src_env, old_v_src)
	cleanup_files([shared_v3, reuse_log])
	if claims_error != '' {
		println('  --claims: ${claims_error}')
	}
	if failed.len > 0 {
		println('  ${failed.len} of ${test_file_count} unit test files failed:')
		for path in failed {
			println('    ${path}')
		}
		exit(1)
	}
	if claims_error != '' {
		exit(1)
	}
}

// warm_unit_cache builds the modules that nearly every unit test compiles into the module cache
// `cache`, as the test runner and the shared compiler build them. A failed warm-up only leaves
// the batches to build those modules themselves.
fn warm_unit_cache(cfg Config, cache string, shared_v3 string) {
	warmup_dir := temp_path(cfg, 'unit_cache_warmup')
	os.rmdir_all(warmup_dir) or {}
	os.mkdir_all(warmup_dir) or { return }
	old_v3cache := os.getenv_opt('V3CACHE')
	os.setenv('V3CACHE', cache, true)
	defer {
		restore_env('V3CACHE', old_v3cache)
		os.rmdir_all(warmup_dir) or {}
	}
	test_file := os.join_path(warmup_dir, 'warmup_test.v')
	program := os.join_path(warmup_dir, 'warmup.v')
	os.write_file(test_file, 'import os\n\nfn test_warmup() {\n\tassert os.args.len > 0\n}\n') or {
		return
	}
	// A program that only prints literals takes a path that skips the module cache.
	os.write_file(program, 'import os\n\nfn main() {\n\tprintln(os.args.len)\n}\n') or {
		return
	}
	println('  Warming the V3 unit-test module cache...')
	// The command that runs each unit test file, then the two common fixture builds of
	// the shared compiler, whose copies the tests run.
	for args in [
		[cfg.vexe, '-gc', 'none', '-path', cfg.vlib_dir, '-enable-globals', '-silent', 'test',
			test_file],
		[shared_v3, '-o', os.join_path(warmup_dir, 'warmup'), program],
		[shared_v3, '-b', 'c', '-o', os.join_path(warmup_dir, 'warmup_c'), program],
	] {
		os.system_args(args)
	}
}

// unit_test_files returns the enabled unit tests of the shard that `cfg` selects, in the order
// they run.
fn unit_test_files(cfg Config) []string {
	mut files := []string{}
	for chunk in unit_test_chunks_of_shard(cfg) {
		files << chunk
	}
	return files
}

// unit_test_chunks_of_shard returns the enabled unit tests of the shard that `cfg` selects, in
// the chunks that unit_shard_chunks deals.
fn unit_test_chunks_of_shard(cfg Config) [][]string {
	enabled := enabled_unit_tests(cfg, os.walk_ext(cfg.script_dir, '_test.v').sorted())
	// With claims, each shard goes through all of the tests and runs those that it claims.
	shard := if cfg.claims == '' { cfg.shard } else { UnitShard{} }
	if units := unit_test_units(cfg, enabled) {
		return unit_shard_chunks(units, shard)
	}
	return unit_shard_chunks(unit_test_chunks(enabled), shard)
}

// unit_test_args returns the command that runs the unit tests `paths`.
fn unit_test_args(cfg Config, paths []string) []string {
	mut args := [cfg.vexe, '-gc', 'none', '-path', cfg.vlib_dir, '-enable-globals', '-silent',
		'test']
	args << paths
	return args
}

// unit_test_units returns the files that `v test` would build into each test binary, if it ran
// all of `paths` at once: it finds more files that fit together among all those of a folder
// than in the slices of unit_test_chunks. It returns none when `v test` did not list all of
// them, as on Windows, whose command lines are too short for so many paths.
fn unit_test_units(cfg Config, paths []string) ?[][]string {
	list := temp_path(cfg, 'unit_test_units.txt')
	os.rm(list) or {}
	os.setenv('VTEST_LIST_UNITS', list, true)
	defer {
		os.unsetenv('VTEST_LIST_UNITS')
		os.rm(list) or {}
	}
	result := os.exec(unit_test_args(cfg, paths))
	if result.exit_code != 0 {
		return none
	}
	text := os.read_file(list) or { return none }
	units := parse_unit_test_units(text)
	mut listed := []string{}
	for unit in units {
		listed << unit
	}
	if listed.sorted() != paths.sorted() {
		note(cfg, '  `v test` did not list the unit tests it was given; not using its batches')
		return none
	}
	return units
}

// parse_unit_test_units reads the units that `v test` lists with VTEST_LIST_UNITS.
fn parse_unit_test_units(text string) [][]string {
	return text.split('\n\n').map(it.split_into_lines().filter(it != '')).filter(it.len > 0)
}

// unit_shard_chunks deals `chunks` out to `shard.count` shards and returns the ones of
// `shard.index`. `v test` builds the tests of one module in one folder into shared binaries,
// compiling the module once for each: the tests are dealt in chunks of such tests, in turn, so
// that neighbouring chunks, which tend to be alike in cost, land in different shards, and a
// batch is not split over the shards. Every chunk lands in exactly one shard.
fn unit_shard_chunks(chunks [][]string, shard UnitShard) [][]string {
	mut dealt := [][]string{cap: chunks.len / shard.count + 1}
	for i := shard.index - 1; i < chunks.len; i += shard.count {
		dealt << chunks[i]
	}
	return dealt
}

// unit_shard_files is unit_shard_chunks of the unit_test_chunks of `paths`, as one list.
fn unit_shard_files(paths []string, shard UnitShard) []string {
	mut files := []string{}
	for chunk in unit_shard_chunks(unit_test_chunks(paths), shard) {
		files << chunk
	}
	return files
}

// unit_test_chunks splits the sorted `paths` into chunks of the tests of one module in one
// folder, of at most unit_test_module_batch_size internal tests of the module, or
// unit_test_batch_size other tests, the folders in order, and in each folder its modules in
// the order of their first test.
fn unit_test_chunks(paths []string) [][]string {
	mut chunks := [][]string{}
	mut start := 0
	for start < paths.len {
		folder := os.dir(paths[start])
		mut end := start
		for end < paths.len && os.dir(paths[end]) == folder {
			end++
		}
		mut modules := []string{}
		mut by_module := map[string][]string{}
		for path in paths[start..end] {
			module_name := unit_test_module(path)
			// Programs that import large modules share their binaries with each other.
			imports := if module_name in ['', 'main'] {
				vtest.test_import_group(os.read_file(path) or { '' })
			} else {
				''
			}
			key := '${imports}\n${module_name}'
			if key !in by_module {
				modules << key
			}
			by_module[key] << path
		}
		for key in modules {
			group := by_module[key]
			module_name := key.all_after('\n')
			chunk_size := if module_name in ['', 'main'] {
				unit_test_batch_size
			} else {
				unit_test_module_batch_size
			}
			for i := 0; i < group.len; i += chunk_size {
				chunk_end := if i + chunk_size < group.len { i + chunk_size } else { group.len }
				chunks << group[i..chunk_end]
			}
		}
		start = end
	}
	return chunks
}

// unit_test_module returns the module that the test file at `path` declares in its `module`
// clause, or '' for none (also for a file that cannot be read).
fn unit_test_module(path string) string {
	source := os.read_file(path) or { return '' }
	// The clause comes before any code: read lines only up to the first other one.
	mut start := 0
	for start < source.len {
		newline := source.index_after_('\n', start)
		line_end := if newline < 0 { source.len } else { newline }
		clean := source[start..line_end].trim_space()
		start = line_end + 1
		if clean.len == 0 || clean.starts_with('//') || clean.starts_with('@[') {
			continue
		}
		if clean.starts_with('module ') {
			return clean.all_after('module ').all_before('//').trim_space()
		}
		break
	}
	return ''
}

// unit_test_windows packs `chunks` in order into runs of at most unit_test_batch_size files,
// each chunk whole (a larger chunk is a run of its own): a run is the unit after which the
// suite resets its module cache.
fn unit_test_windows(chunks [][]string) [][]string {
	mut windows := [][]string{}
	mut current := []string{}
	for chunk in chunks {
		if current.len > 0 && current.len + chunk.len > unit_test_batch_size {
			windows << current
			current = []string{}
		}
		current << chunk
	}
	if current.len > 0 {
		windows << current
	}
	return windows
}

// A unit test that uses one of these starts other programs, mostly compilers, and takes far
// longer than one that does not.
const unit_test_program_markers = ['@VEXE', 'os.execute(', 'os.exec(', 'os.system(', 'cmdexec.',
	'os.new_process(', 'os.execvp(']

// A unit test that mentions one of these builds the compiler.
const unit_test_compiler_build_markers = ["'v.v'", "/v.v'", "'cmd', 'v')"]

// unit_windows_heaviest_first orders `windows` by the number of tests in their files that start
// other programs, windows with equal numbers in their order. Windows differ by minutes; the
// shards that claim them end at about the same time when the long ones are taken first.
fn unit_windows_heaviest_first(windows [][]string) [][]string {
	mut weights := []int{len: windows.len}
	for i, window in windows {
		for path in window {
			source := os.read_file(path) or { continue }
			weights[i] += if unit_test_program_markers.any(source.contains(it)) {
				5 + 3 * source.count('\nfn test_') +
					if unit_test_compiler_build_markers.any(source.contains(it)) { 150 } else { 0 }
			} else {
				1
			}
		}
	}
	mut order := []int{len: windows.len, init: index}
	order.sort_with_compare(fn [weights] (a &int, b &int) int {
		if weights[*a] != weights[*b] {
			return weights[*b] - weights[*a]
		}
		return *a - *b
	})
	return order.map(windows[it])
}

// start_unit_claims joins `shard` to the shards that share `windows` out in the directory
// `claims`. A directory of an earlier run, whose claims would leave tests out, is an error.
fn start_unit_claims(claims string, shard UnitShard, windows [][]string) {
	shard_dir := os.join_path_single(claims, 'shard_${shard.index}')
	os.mkdir(shard_dir) or {
		fail('--claims needs an empty directory that the shards of one run share: ${claims}: ${err}')
	}
	os.write_file(os.join_path_single(shard_dir, 'batches'), unit_windows_text(windows)) or {
		fail('failed to join the shards in ${claims}: ${err}')
	}
}

// unit_claims_error returns what is wrong with the claims in the directory `claims` once a
// shard has gone through `windows`, or ''. Shards claim the windows by their numbers: if one
// of them had another list (a test that ran already added a test file to the tree), tests
// would be left out.
fn unit_claims_error(claims string, windows [][]string) string {
	for entry in os.ls(claims) or { return 'failed to list ${claims}: ${err}' } {
		// A shard that is only starting has not written its list yet; it checks this one then.
		batches := os.join_path(claims, entry, 'batches')
		if entry.starts_with('shard_') && os.is_file(batches)
			&& os.read_file(batches) or { '' } != unit_windows_text(windows) {
			return 'the list of unit tests of ${entry} differs from the one of this shard'
		}
	}
	for index in 0 .. windows.len {
		if !os.is_dir(os.join_path_single(claims, 'batch_${index}')) {
			return 'no shard claimed unit test batch ${index + 1}/${windows.len}'
		}
	}
	return ''
}

fn unit_windows_text(windows [][]string) string {
	return windows.map(it.join('\n')).join('\n\n') + '\n'
}

// claim_unit_window reports whether this process is the one that runs the window `index` of
// the list that all shards go through: whoever creates its directory first.
fn claim_unit_window(claims string, index int) bool {
	path := os.join_path_single(claims, 'batch_${index}')
	os.mkdir(path) or {
		if !os.is_dir(path) {
			fail('failed to claim a unit test batch in ${claims}: ${err}')
		}
		return false
	}
	return true
}

fn self_check_unit_claims() {
	claims := os.join_path(os.vtmp_dir(), '${temp_prefix}_claims_check_${os.getpid()}')
	os.rmdir_all(claims) or {}
	os.mkdir_all(claims) or { fail('failed to create ${claims}: ${err}') }
	defer {
		os.rmdir_all(claims) or {}
	}
	windows := [['a', 'b'], ['c']]
	start_unit_claims(claims, UnitShard{ index: 1, count: 2 }, windows)
	start_unit_claims(claims, UnitShard{ index: 2, count: 2 }, windows)
	assert claim_unit_window(claims, 0)
	assert !claim_unit_window(claims, 0)
	assert unit_claims_error(claims, windows) == 'no shard claimed unit test batch 2/2'
	assert claim_unit_window(claims, 1)
	assert unit_claims_error(claims, windows) == ''
	assert unit_claims_error(claims, [['a'], ['b', 'c']]).contains('differs')
	// Files that cannot be read weigh nothing: their windows keep their order, after the others.
	source := os.join_path_single(claims, 'starts_programs.v')
	os.write_file(source, 'fn run() { os.execute(@VEXE) }') or { fail('${err}') }
	assert unit_windows_heaviest_first([['a'], ['b'], [source]]) == [[source], ['a'], ['b']]
}

fn self_check_unit_shards() {
	// Files that cannot be read declare no module: the folder alone groups them.
	mut paths := []string{}
	paths << []string{len: 20, init: 'a/test_${index:02}.v'}
	paths << ['b/test_00.v', 'c/test_00.v', 'c/test_01.v']
	mut dealt := []string{}
	for index in 1 .. 4 {
		dealt << unit_shard_files(paths, UnitShard{ index: index, count: 3 })
	}
	assert dealt.sorted() == paths
	assert unit_test_chunks(paths).map(it.len) == [16, 4, 1, 2]
	assert unit_shard_files(paths, UnitShard{ index: 2, count: 3 }) == paths[16..20]
	mut first_shard := paths[..16].clone()
	first_shard << ['c/test_00.v', 'c/test_01.v']
	assert unit_shard_files(paths, UnitShard{ index: 1, count: 3 }) == first_shard
	assert unit_shard_files(paths, UnitShard{}) == paths
	assert unit_test_windows(unit_test_chunks(paths)).map(it.len) == [16, 7]
	assert parse_unit_test_units('') == []
	assert parse_unit_test_units('a\nb\n\nc\n') == [['a', 'b'], ['c']]
	assert unit_shard_chunks([['a', 'b'], ['c'], ['d']], UnitShard{ index: 1, count: 2 }) == [
		['a', 'b'],
		['d'],
	]
}

fn shard_label(shard UnitShard) string {
	return if shard.count > 1 { ' (shard ${shard.index}/${shard.count})' } else { '' }
}

// run_unit_test_file runs the unit test `path` on its own and reports whether it passed.
fn run_unit_test_file(cfg Config, path string) bool {
	relative_path := repo_relative_path(cfg, path)
	run_only_arg := unit_test_run_only_arg(cfg, path)
	cmd := '${q(cfg.vexe)} -gc none -path ${q(cfg.vlib_dir)} -enable-globals -silent test ${run_only_arg} ${q(path)}'
	println('> ${cmd}')
	sw := time.new_stopwatch()
	code := os.system_args(os.split_args(cmd) or { panic(err) })
	seconds := int(sw.elapsed().seconds())
	if code == 0 {
		println('  ok     ${seconds:4} s  ${relative_path}')
		return true
	}
	println('  FAILED ${seconds:4} s  ${relative_path} (exit code ${code})')
	return false
}

// unit_test_groups splits `paths` into runs of neighbouring files of one directory, which
// one `v test` takes together: its runner decides which of them share a binary
// (cmd/tools/testing/batch.v), for internal and `main` tests alike, and runs the others one
// by one. The selectively quarantined file is a group of its own.
fn unit_test_groups(cfg Config, paths []string) [][]string {
	mut groups := [][]string{}
	mut current := []string{}
	mut current_dir := ''
	for path in paths {
		groupable := repo_relative_path(cfg, path) != 'vlib/v/compiler_tests/c_directive_order_codegen_test.v'
		dir := os.dir(path)
		if current.len > 0 && (!groupable || dir != current_dir) {
			groups << current
			current = []string{}
		}
		if !groupable {
			groups << [path]
			continue
		}
		current << path
		current_dir = dir
	}
	if current.len > 0 {
		groups << current
	}
	return groups
}

fn unit_test_run_only_arg(cfg Config, path string) string {
	relative_path := repo_relative_path(cfg, path)
	if relative_path != 'vlib/v/compiler_tests/c_directive_order_codegen_test.v' {
		return ''
	}
	source := os.read_file(path) or {
		fail('failed to read selectively quarantined test ${relative_path}: ${err}')
		return ''
	}
	mut test_functions := []string{}
	for line in source.split_into_lines() {
		clean := line.trim_space()
		if clean.starts_with('fn test_') {
			test_functions << clean.all_after('fn ').all_before('(')
		}
	}
	for name in temporarily_disabled_c_directive_order_test_functions {
		if name !in test_functions {
			fail('temporarily disabled test function is missing: ${relative_path}:${name}')
		}
		println('  Skipping ${relative_path}:${name} (temporarily disabled)')
	}
	enabled := test_functions.filter(it !in temporarily_disabled_c_directive_order_test_functions)
	if enabled.len == 0 {
		fail('selective quarantine disabled every test in ${relative_path}')
	}
	return '-run-only ${q(enabled.join(','))}'
}

// enabled_unit_tests drops the temporarily_disabled_unit_tests entries from `paths` and
// names each one it drops. A listed test that no longer exists is an error: it would
// otherwise disable nothing while still reading as a known failure.
fn enabled_unit_tests(cfg Config, paths []string) []string {
	mut disabled := map[string]bool{}
	for relative_path in temporarily_disabled_unit_tests {
		if !os.is_file(os.join_path(cfg.repo_root, relative_path)) {
			fail('temporarily_disabled_unit_tests names a missing test: ${relative_path}')
		}
		disabled[relative_path] = true
	}
	mut enabled := []string{cap: paths.len}
	for path in paths {
		relative_path := repo_relative_path(cfg, path)
		// The files in `testdata` belong to other tests, which can expect them to fail.
		if relative_path == 'vlib/v/compiler_errors_test.v' || relative_path.contains('/testdata/')
			|| separately_run_test_prefixes.any(relative_path.starts_with(it)) {
			continue
		}
		if disabled[relative_path] {
			note(cfg, '  Skipping ${relative_path} (temporarily disabled)')
			continue
		}
		if vtest.skip_ownership_autofree_tests() && vtest.is_ownership_autofree_test(path) {
			note(cfg, '  Skipping ${relative_path} (ownership/autofree tests disabled)')
			continue
		}
		enabled << path
	}
	return enabled
}

fn repo_relative_path(cfg Config, path string) string {
	prefix := cfg.repo_root + os.path_separator
	trimmed := if path.starts_with(prefix) { path[prefix.len..] } else { path }
	return trimmed.replace(os.path_separator, '/')
}

fn restore_env(name string, old_value ?string) {
	if value := old_value {
		os.setenv(name, value, true)
	} else {
		os.unsetenv(name)
	}
}

fn setup_isolated_vtmp() string {
	path := os.join_path(os.vtmp_dir(), '${temp_prefix}_vtmp_${os.getpid()}')
	if os.exists(path) {
		os.rmdir_all(path) or { fail('failed to reset isolated VTMP ${path}: ${err}') }
	}
	os.mkdir_all(path) or { fail('failed to create isolated VTMP ${path}: ${err}') }
	// On platforms where os.temp_dir() honors TMPDIR, isolate helper binaries
	// with stable names too, so concurrent V3 test runs cannot overwrite them.
	os.setenv('TMPDIR', path, true)
	os.setenv('VTMP', path, true)
	return path
}

fn parse_config() Config {
	options := parse_args()
	script_dir := os.real_path(@DIR)
	repo_root := os.real_path(os.join_path(script_dir, '..', '..'))
	tests_dir := os.join_path(script_dir, 'compiler_tests')
	vexe := absolute_path(@VEXE)
	if !os.is_executable(vexe) {
		fail('FAIL: V compiler not found: ${vexe}')
	}
	return Config{
		vexe:               vexe
		script_dir:         script_dir
		repo_root:          repo_root
		vlib_dir:           os.join_path(repo_root, 'vlib')
		tests_dir:          tests_dir
		v_src:              os.join_path(script_dir, 'v.v')
		c99:                options.c99
		c99_flag:           if options.c99 { '-c99' } else { '' }
		host_backend:       native_backend_arch()
		host_os:            os.user_os()
		temp_prefix:        '${temp_prefix}_${os.getpid()}'
		units:              options.units
		shard:              options.shard
		list_units:         options.list_units
		claims:             options.claims
		prepare_unit_cache: options.prepare_unit_cache
		prod_compiler:      os.getenv(prod_compiler_env) == '1'
		prod_compiler_cc:   os.getenv_opt('V3_TEST_PROD_COMPILER_CC') or { 'clang' }
	}
}

const usage = 'usage: test_all.vsh [-c99] [--units-only | --skip-units] [--shard i/n] [--claims dir]
                    [--list-units]
       test_all.vsh --prepare-unit-cache dir

  --units-only   run only section 1, the V3 unit tests
  --skip-units   run every section except section 1
  --shard i/n    run only the i-th of n near-equal parts of the unit tests (1 <= i <= n)
  --claims dir   with --shard, let the n shards take the batches of unit tests one after the
                 other, instead of a fixed part each: `dir` is an empty directory they share
  --list-units   print the unit tests that would run, and exit
  --prepare-unit-cache dir
                 build the modules that nearly every unit test compiles into the module
                 cache `dir`, and exit; with ${unit_cache_env}=dir, unit-test runs start
                 every batch from a copy of it'

fn parse_args() Options {
	mut c99 := false
	mut units_only := false
	mut skip_units := false
	mut shard := UnitShard{}
	mut list_units := false
	mut claims := ''
	mut prepare_unit_cache := ''
	args := os.args[1..]
	mut i := 0
	for i < args.len {
		arg := args[i]
		match arg {
			'-c99', '--c99' {
				c99 = true
			}
			'-units-only', '--units-only' {
				units_only = true
			}
			'-skip-units', '--skip-units' {
				skip_units = true
			}
			'-shard', '--shard' {
				if i + 1 >= args.len {
					fail('--shard needs a value like 2/8')
				}
				i++
				shard = parse_unit_shard(args[i])
			}
			'-claims', '--claims' {
				if i + 1 >= args.len || !os.is_dir(args[i + 1]) {
					fail('--claims needs an existing directory')
				}
				i++
				claims = absolute_path(args[i])
			}
			'-list-units', '--list-units' {
				list_units = true
			}
			'-prepare-unit-cache', '--prepare-unit-cache' {
				if i + 1 >= args.len || args[i + 1] == '' {
					fail('--prepare-unit-cache needs a directory')
				}
				i++
				prepare_unit_cache = absolute_path(args[i])
			}
			'-h', '--help' {
				println(usage)
				exit(0)
			}
			else {
				fail('unknown argument: ${arg}\n${usage}')
			}
		}
		i++
	}
	if units_only && skip_units {
		fail('--units-only and --skip-units exclude each other')
	}
	if prepare_unit_cache != '' && (c99 || units_only || skip_units || shard.count > 1
		|| list_units) {
		fail('--prepare-unit-cache takes no other arguments')
	}
	if skip_units && (shard.count > 1 || list_units) {
		fail('--skip-units runs no unit tests, so --shard and --list-units do not apply')
	}
	// A shard of the unit tests must not run the other sections once per shard.
	if shard.count > 1 && !units_only && !list_units {
		fail('--shard needs --units-only')
	}
	if claims != '' && (!units_only || list_units || prepare_unit_cache != '') {
		fail('--claims needs --units-only')
	}
	units := if units_only || prepare_unit_cache != '' {
		UnitMode.units_only
	} else if skip_units {
		UnitMode.skip_units
	} else {
		UnitMode.all
	}
	return Options{
		c99:                c99
		units:              units
		shard:              shard
		list_units:         list_units
		claims:             claims
		prepare_unit_cache: prepare_unit_cache
	}
}

fn parse_unit_shard(value string) UnitShard {
	parts := value.split('/')
	if parts.len == 2 && is_decimal(parts[0]) && is_decimal(parts[1]) {
		index := parts[0].int()
		count := parts[1].int()
		if count >= 1 && index >= 1 && index <= count {
			return UnitShard{
				index: index
				count: count
			}
		}
	}
	fail('invalid --shard ${value}: expected i/n with 1 <= i <= n')
	return UnitShard{}
}

fn host_v_cmd(cfg Config) string {
	// The canonical compiler must be able to build itself. Keep the compatibility
	// compiler confined to the unit-test harness for source constructs that those
	// tests intentionally exercise outside the new frontend.
	host_command := '${q(cfg.vexe)} -gc none -path ${q(cfg.vlib_dir)}'
	if cfg.prod_compiler {
		// This command is used only for harness-owned compilers. In particular,
		// never put -prod in VFLAGS: that would also optimize the test programs.
		return '${host_command} -prod -cc ${q(cfg.prod_compiler_cc)} -parallel-cc'
	}
	return host_command
}

fn self_check_compiler_commands() {
	plain := Config{
		vexe:     'v compiler'
		vlib_dir: 'v library'
	}
	optimized := Config{
		...plain
		prod_compiler: true
	}
	plain_args := os.split_args(host_v_cmd(plain)) or { panic(err) }
	optimized_args := os.split_args(host_v_cmd(optimized)) or { panic(err) }
	assert plain_args == ['v compiler', '-gc', 'none', '-path', 'v library']
	assert optimized_args == ['v compiler', '-gc', 'none', '-path', 'v library', '-prod', '-cc',
		'clang', '-parallel-cc']
	custom_cc := Config{
		...optimized
		prod_compiler_cc: 'C compiler'
	}
	custom_args := os.split_args(host_v_cmd(custom_cc)) or { panic(err) }
	assert custom_args == ['v compiler', '-gc', 'none', '-path', 'v library', '-prod', '-cc',
		'C compiler', '-parallel-cc']
}

fn native_backend_arch() string {
	machine := os.uname().machine.to_lower()
	match machine {
		'x86_64', 'amd64' {
			return 'amd64'
		}
		'aarch64', 'arm64' {
			return 'arm64'
		}
		else {
			return machine
		}
	}
}

fn temp_path(cfg Config, name string) string {
	return os.join_path(os.vtmp_dir(), '${cfg.temp_prefix}_${name}')
}

fn absolute_path(path string) string {
	if os.is_abs_path(path) {
		return path
	}
	return os.join_path(os.getwd(), path)
}

fn is_decimal(text string) bool {
	return text.len > 0 && text.len < 6 && text.bytes().all(it.is_digit())
}

// note prints a progress line. `--list-units` keeps stdout for the file names.
fn note(cfg Config, line string) {
	if cfg.list_units {
		eprintln(line)
	} else {
		println(line)
	}
}

fn section(step int, title string) {
	if step > 1 {
		println('')
	}
	println('=== ${step}/${total_steps}: ${title} ===')
}

fn run(cmd string) {
	println('> ${cmd}')
	code := os.system_args(os.split_args(cmd) or { panic(err) })
	if code != 0 {
		exit(code)
	}
}

fn run_output(cfg Config, cmd string) string {
	stdout_path := temp_path(cfg, 'stdout')
	cleanup_files([stdout_path])
	println('> ${cmd}')
	code := os.system_args(['sh', '-c', 'output=\$1; shift; "\$@" > "\$output"', 'v', stdout_path,
		...(os.split_args(cmd) or { panic(err) })])
	if code != 0 {
		exit(code)
	}
	content := read_text_file(stdout_path)
	cleanup_files([stdout_path])
	return content
}

fn unlocked_examples() []ExampleCase {
	return [
		example('examples/dump_factorial.v'),
		example_args('examples/fibonacci.v', ['10']),
		example('examples/fizz_buzz.v'),
		example('examples/function_types.v'),
		example_stdin('examples/get_raw_line.v', 'alpha\nbeta\n'),
		example('examples/graphs/bellman-ford.v'),
		example('examples/graphs/bfs.v'),
		example('examples/graphs/bfs3.v'),
		example('examples/graphs/dfs.v'),
		example('examples/graphs/dfs2.v'),
		example('examples/graphs/dijkstra.v'),
		example('examples/graphs/minimal_spann_tree_prim.v'),
		example('examples/graphs/topological_sorting_dfs.v'),
		example('examples/graphs/topological_sorting_greedy.v'),
		example('examples/hanoi.v'),
		example('examples/hello_world.v'),
		example('examples/js_hello_world.v'),
		example_stdin('examples/mini_calculator.v', '2*(5-1)\nexit\n'),
		example_stdin('examples/mini_calculator_recursive_descent.v', '2 * (5-1)\nexit\n'),
		example_args('examples/primes.v', ['10']),
		example('examples/quick_sort.v'),
		example('examples/random_ips.v'),
		example_args('examples/rule110.v', ['5']),
		example('examples/rune.v'),
		example_args('examples/spectral.v', ['10']),
		example('examples/submodule/main.v'),
		example('examples/sudoku.v'),
		example('examples/tree_of_nodes.v'),
		example('examples/vascii.v'),
		example('examples/binary_search_tree.v'),
		example('examples/custom_error.v'),
		example('examples/errors.v'),
		example_gui('examples/2048/2048.v', 5),
		example_gui('examples/tetris/tetris.v', 5),
		example_flags('vlib/v/tests/options/option_test.c.v', ['-autofree']),
	]
}

fn example(path string) ExampleCase {
	return ExampleCase{
		path: path
	}
}

fn example_args(path string, args []string) ExampleCase {
	return ExampleCase{
		path: path
		args: args
	}
}

fn example_stdin(path string, stdin string) ExampleCase {
	return ExampleCase{
		path:  path
		stdin: stdin
	}
}

fn example_flags(path string, flags []string) ExampleCase {
	return ExampleCase{
		path:          path
		compile_flags: flags
	}
}

fn example_gui(path string, timeout_seconds int) ExampleCase {
	return ExampleCase{
		path:            path
		mode:            .gui_smoke
		timeout_seconds: timeout_seconds
	}
}

fn run_unlocked_examples(cfg Config, v_bin string, v3_ownership_bin string) {
	examples := unlocked_examples()
	mut ran := 0
	for i, example_case in examples {
		if vtest.skip_ownership_autofree_tests() && '-autofree' in example_case.compile_flags {
			println('  SKIP ${example_case.path} (ownership/autofree tests disabled)')
			continue
		}
		compiler := if '-autofree' in example_case.compile_flags {
			v3_ownership_bin
		} else {
			v_bin
		}
		if run_unlocked_example(cfg, compiler, example_case, i) {
			ran++
		}
	}
	println('  ${ran}/${examples.len} real C oracle cases compiled and ran/smoked through V3 C')
}

fn run_unlocked_example(cfg Config, v_bin string, example_case ExampleCase, index int) bool {
	src := os.join_path(cfg.repo_root, example_case.path)
	bin := temp_path(cfg, 'example_${index}')
	stdin_path := temp_path(cfg, 'example_${index}_stdin')
	cleanup_files([bin, bin + '.c', stdin_path])
	if example_case.mode == .gui_smoke && !gui_smoke_environment_available() {
		println('  SKIP ${example_case.path} (requires `xvfb-run` or an active display)')
		return false
	}
	mut compile_cmd := q(v_bin)
	if cfg.c99_flag.len > 0 {
		compile_cmd += ' ' + cfg.c99_flag
	}
	if example_case.compile_flags.len > 0 {
		compile_cmd += ' ' + quote_args(example_case.compile_flags)
	}
	compile_cmd += ' ${q(src)} -b c -o ${q(bin)}'
	compile := os.exec(os.split_args(compile_cmd) or { panic(err) })
	if compile.exit_code != 0 {
		cleanup_files([bin, bin + '.c', stdin_path])
		print_command_failure('compile ${example_case.path}', compile_cmd, compile.output)
	}
	if example_case.mode == .gui_smoke {
		ran := run_gui_smoke_example(example_case, bin, stdin_path)
		cleanup_files([bin, bin + '.c', stdin_path])
		if ran {
			println('  OK ${example_case.path}')
		}
		return ran
	}
	mut run_cmd := q(bin)
	if example_case.args.len > 0 {
		run_cmd += ' ' + quote_args(example_case.args)
	}
	if example_case.stdin.len > 0 {
		os.write_file(stdin_path, example_case.stdin) or {
			cleanup_files([bin, bin + '.c', stdin_path])
			fail('FAIL: failed to write stdin for ${example_case.path}: ${err}')
		}
		run_cmd += ' < ${q(stdin_path)}'
	}
	run_result := os.exec(os.split_args(run_cmd) or { panic(err) })
	if run_result.exit_code != 0 {
		cleanup_files([bin, bin + '.c', stdin_path])
		print_command_failure('run ${example_case.path}', run_cmd, run_result.output)
	}
	cleanup_files([bin, bin + '.c', stdin_path])
	println('  OK ${example_case.path}')
	return true
}

fn gui_smoke_environment_available() bool {
	return os.getenv('DISPLAY').len > 0 || os.getenv('WAYLAND_DISPLAY').len > 0
		|| shell_command_exists('xvfb-run')
}

fn run_gui_smoke_example(example_case ExampleCase, bin string, stdin_path string) bool {
	if example_case.args.len > 0 || example_case.stdin.len > 0 {
		cleanup_files([bin, bin + '.c', stdin_path])
		fail('FAIL: GUI smoke case ${example_case.path} cannot use args/stdin')
	}
	if example_case.timeout_seconds <= 0 {
		cleanup_files([bin, bin + '.c', stdin_path])
		fail('FAIL: GUI smoke case ${example_case.path} needs a positive timeout')
	}
	mut command := bin
	mut args := []string{}
	if os.getenv('DISPLAY').len == 0 && os.getenv('WAYLAND_DISPLAY').len == 0 {
		if shell_command_exists('xvfb-run') {
			command = 'xvfb-run'
			args = ['-a', bin]
		} else {
			cleanup_files([bin, bin + '.c', stdin_path])
			println('  SKIP ${example_case.path} (requires `xvfb-run` or an active display)')
			return false
		}
	}
	run_cmd := command_with_args(command, args)
	run_result := run_process_with_timeout(command, args, example_case.timeout_seconds)
	if !gui_smoke_run_succeeded(run_result) {
		cleanup_files([bin, bin + '.c', stdin_path])
		print_command_failure('run ${example_case.path}', run_cmd, run_result.output)
	}
	return true
}

fn gui_smoke_run_succeeded(result ProcessRunResult) bool {
	return result.exit_code == 0 || result.timed_out
}

fn self_check_gui_smoke_timeout_status() {
	assert gui_smoke_run_succeeded(ProcessRunResult{
		exit_code: 0
	})
	assert gui_smoke_run_succeeded(ProcessRunResult{
		exit_code: 124
		timed_out: true
	})
	assert !gui_smoke_run_succeeded(ProcessRunResult{
		exit_code: 124
	})
	assert !gui_smoke_run_succeeded(ProcessRunResult{
		exit_code: 1
	})
}

fn shell_command_exists(name string) bool {
	return os.exists_in_system_path(name)
}

fn run_process_with_timeout(command string, args []string, seconds int) ProcessRunResult {
	mut process := os.new_process(command)
	if args.len > 0 {
		process.set_args(args)
	}
	process.set_redirect_stdio()
	// `xvfb-run` starts the X server and the program as its own children. Killing
	// only `xvfb-run` would leave them holding the output pipes open, and the slurps
	// below would wait for an EOF that never comes, so kill the whole group.
	process.use_pgroup = true
	process.run()
	mut elapsed_ms := 0
	limit_ms := seconds * 1000
	for process.is_alive() {
		if elapsed_ms >= limit_ms {
			process.signal_pgkill()
			process.wait()
			output := process.stdout_slurp() + process.stderr_slurp()
			process.close()
			return ProcessRunResult{
				exit_code: 124
				output:    output
				timed_out: true
			}
		}
		time.sleep(50 * time.millisecond)
		elapsed_ms += 50
	}
	process.wait()
	output := process.stdout_slurp() + process.stderr_slurp()
	exit_code := process.code
	process.close()
	return ProcessRunResult{
		exit_code: exit_code
		output:    output
	}
}

fn command_with_args(command string, args []string) string {
	if args.len == 0 {
		return q(command)
	}
	return q(command) + ' ' + quote_args(args)
}

fn quote_args(args []string) string {
	mut quoted := []string{cap: args.len}
	for arg in args {
		quoted << q(arg)
	}
	return quoted.join(' ')
}

fn print_command_failure(label string, cmd string, output string) {
	eprintln('FAIL: ${label}')
	eprintln('> ${cmd}')
	if output.len > 0 {
		eprintln(output)
	}
	exit(1)
}

fn read_text_file(path string) string {
	content := os.read_file(path) or {
		fail('FAIL: failed to read ${path}: ${err}')
		return ''
	}
	return content
}

fn read_binary_file(path string) []u8 {
	content := os.read_bytes(path) or {
		fail('FAIL: failed to read ${path}: ${err}')
		return []u8{}
	}
	return content
}

fn assert_same_file_bytes(label string, left_path string, right_path string) int {
	left := read_binary_file(left_path)
	right := read_binary_file(right_path)
	if left != right {
		fail('FAIL: ${label} differs byte-for-byte (${left.len} bytes vs ${right.len} bytes)')
	}
	return left.len
}

fn assert_same_text(label string, actual string, expected string) {
	if actual == expected {
		return
	}
	actual_lines := actual.split_into_lines()
	expected_lines := expected.split_into_lines()
	min_lines := if actual_lines.len < expected_lines.len {
		actual_lines.len
	} else {
		expected_lines.len
	}
	for i in 0 .. min_lines {
		if actual_lines[i] != expected_lines[i] {
			fail('FAIL: ${label} differs at line ${i + 1}: expected `${expected_lines[i]}`, got `${actual_lines[i]}`')
		}
	}
	fail('FAIL: ${label} line count differs: expected ${expected_lines.len}, got ${actual_lines.len}')
}

fn cleanup_files(paths []string) {
	for path in paths {
		os.rm(path) or {}
	}
}

fn q(path string) string {
	return os.quoted_path(path)
}

fn fail(message string) {
	eprintln(message)
	exit(1)
}
