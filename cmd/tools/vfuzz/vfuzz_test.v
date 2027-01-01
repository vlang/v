// Tests for vfuzz. No real fuzz engine is needed: engine wiring is checked
// with a fake engine compiled from V on PATH, and the shrinking algorithm is
// checked through its injected crash predicate.
//
// This file lives in module main, so V compiles it on its own; the tool's logic
// is imported from the vfuzzlib module in the subfolder.
import os
import time
import vfuzzlib

const test_root = os.join_path(os.vtmp_dir(), 'vfuzz_test_${os.getpid()}')

fn testsuite_begin() {
	os.rmdir_all(test_root) or {}
	os.mkdir_all(test_root)!
}

fn testsuite_end() {
	os.rmdir_all(test_root) or {}
}

// case_dir is a fresh folder for one test.
fn case_dir(name string) !string {
	dir := os.join_path(test_root, name)
	os.rmdir_all(dir) or {}
	os.mkdir_all(dir)!
	return dir
}

// demo_harness_source crashes on inputs containing `boom`.
fn demo_harness_source() string {
	return [
		'module main',
		'',
		'import os',
		'',
		'fn main() {',
		'\tdata := os.read_bytes(os.args[1]) or { panic(err) }',
		'\tfuzz_target(data)',
		'}',
		'',
		'pub fn fuzz_target(data []u8) {',
		"\tif data.bytestr().contains('boom') {",
		"\t\tpanic('boom on input')",
		'\t}',
		'}',
	].join('\n') + '\n'
}

fn fake_engine_source() string {
	return [
		'import os',
		'',
		'fn main() {',
		"\tmut out := ''",
		'\tfor i, a in os.args {',
		"\t\tif (a == '-o' || a == '-W') && i + 1 < os.args.len {",
		'\t\t\tout = os.args[i + 1]',
		'\t\t}',
		'\t}',
		"\tif out == '' {",
		'\t\texit(2)',
		'\t}',
		'\tos.mkdir_all(out)!',
		"\tos.write_file(os.join_path(out, 'fake_engine_args.txt'), os.args.join(' '))!",
		'}',
	].join('\n') + '\n'
}

fn fake_radamsa_source() string {
	return [
		'import os',
		'',
		'fn main() {',
		'\tdata := os.read_file(os.args[1]) or { exit(1) }',
		'\tprint(data)',
		'}',
	].join('\n') + '\n'
}

// build_fake_engine compiles `source` into `bin_dir/name`, so the engine lookup
// on PATH finds a real executable that records its arguments.
fn build_fake_engine(bin_dir string, name string, source string) ! {
	source_path := os.join_path(bin_dir, '${name}_fake.v')
	os.write_file(source_path, source)!
	res := os.exec([@VEXE, '-o', os.join_path(bin_dir, name), source_path])
	assert res.exit_code == 0, res.output
}

// SavedEnv is the PATH and VEXE a test found, so it can restore them.
struct SavedEnv {
	path string
	vexe string
}

// set_fake_path puts `bin_dir` first on PATH and points VEXE at the test
// compiler, returning what the caller must restore with restore_env.
fn set_fake_path(bin_dir string) SavedEnv {
	saved := SavedEnv{
		path: os.getenv('PATH')
		vexe: os.getenv('VEXE')
	}
	os.setenv('PATH', bin_dir + os.path_delimiter + saved.path, true)
	os.setenv('VEXE', @VEXE, true)
	return saved
}

fn restore_env(saved SavedEnv) {
	os.setenv('PATH', saved.path, true)
	os.setenv('VEXE', saved.vexe, true)
}

// write_demo_harness writes the crashing demo harness and returns its path.
fn write_demo_harness(root string) !string {
	harness := os.join_path(root, 'demo_fuzz.v')
	os.write_file(harness, demo_harness_source())!
	return harness
}

fn test_parse_args_splits_positionals_values_and_flags() {
	parsed := vfuzzlib.parse_args(['h.v', '--engine', 'afl', '--san', '--timeout=5', '--', '--literal'], [
		'engine',
		'timeout',
	], ['san'])!
	assert parsed.positionals == ['h.v', '--literal']
	assert parsed.values['engine'] == 'afl'
	assert parsed.values['timeout'] == '5'
	assert parsed.flags['san']
}

fn parse_error(args []string) string {
	vfuzzlib.parse_args(args, [], []) or { return err.msg() }
	return ''
}

fn test_parse_args_rejects_unknown_options() {
	assert parse_error(['--nope']).contains('unknown option')
	assert parse_error(['--nope=1']).contains('does not take a value')
	assert parse_error(['-x']).contains('unknown option')
}

fn engine_error(name string) string {
	vfuzzlib.parse_engine(name) or { return err.msg() }
	return ''
}

fn test_engine_commands_are_the_documented_ones() {
	afl := vfuzzlib.engine_command(vfuzzlib.Engine.afl, '/tmp/harness', '/tmp/corpus', '/tmp/out')
	assert afl == ['afl-fuzz', '-i', '/tmp/corpus', '-o', '/tmp/out', '--', '/tmp/harness', '@@']
	honggfuzz := vfuzzlib.engine_command(vfuzzlib.Engine.honggfuzz, '/tmp/harness', '/tmp/corpus',
		'/tmp/out')
	assert honggfuzz == ['honggfuzz', '-i', '/tmp/corpus', '-W', '/tmp/out', '--', '/tmp/harness',
		'___FILE___']
	assert vfuzzlib.parse_engine('afl')! == vfuzzlib.Engine.afl
	assert vfuzzlib.parse_engine('honggfuzz')! == vfuzzlib.Engine.honggfuzz
	assert vfuzzlib.parse_engine('radamsa')! == vfuzzlib.Engine.radamsa
	assert engine_error('nope').contains('unknown engine')
}

fn test_harness_build_args_only_add_sanitizers_on_request() {
	plain := vfuzzlib.harness_build_args('v', 'demo_fuzz.v', 'demo.exe', '', false)!
	assert plain == ['v', '-o', 'demo.exe', 'demo_fuzz.v']
	with_flags := vfuzzlib.harness_build_args('v', 'demo_fuzz.v', 'demo.exe', '-g -keepc', false)!
	assert with_flags == ['v', '-g', '-keepc', '-o', 'demo.exe', 'demo_fuzz.v']
	with_san := vfuzzlib.harness_build_args('v', 'demo_fuzz.v', 'demo.exe', '', true)!
	assert with_san.contains('-cflags')
	assert with_san.any(it.contains('-fsanitize=address'))
	assert !plain.contains('-cflags')
}

fn test_fuzz_name_matches_the_init_layout() {
	assert vfuzzlib.fuzz_name('json_fuzz.v') == 'json'
	assert vfuzzlib.fuzz_name('json.v') == 'json'
	assert vfuzzlib.default_corpus('json_fuzz.v') == os.join_path('fuzzdata', 'json')
	assert vfuzzlib.default_out('json_fuzz.v') == os.join_path('fuzz-out', 'json')
}

fn test_ddmin_shrinks_to_the_crashing_core() {
	data := 'the quick brown fox'.bytes()
	predicate := fn (candidate []u8) bool {
		return candidate.bytestr().contains('quick')
	}
	minimized := vfuzzlib.ddmin(data, predicate)
	assert minimized.bytestr() == 'quick', minimized.bytestr()
}

fn test_ddmin_keeps_the_input_when_nothing_crashes() {
	predicate := fn (candidate []u8) bool {
		return false
	}
	result := vfuzzlib.ddmin('abc'.bytes(), predicate)
	assert result.bytestr() == 'abc'
}

fn test_ddmin_can_reduce_to_the_empty_input() {
	predicate := fn (candidate []u8) bool {
		return candidate.len == 0
	}
	assert vfuzzlib.ddmin('abc'.bytes(), predicate).len == 0
}

fn test_string_literal_escapes_bytes() {
	assert vfuzzlib.string_literal('abc'.bytes()) == "'abc'"
	assert vfuzzlib.string_literal([]u8{}) == "''"
	expected := "'" + "\\'" + '\\\\' + '\\n' + '\\x00' + '\\xff' + "'"
	assert vfuzzlib.string_literal([u8(0x27), 0x5c, 0x0a, 0x00, 0xff]) == expected
}

fn test_bytes_literal_is_wrapped_when_long() {
	assert vfuzzlib.bytes_literal([]u8{}, '\t') == '[]u8{}'
	assert vfuzzlib.bytes_literal([u8(0x41), u8(0x42)], '\t') == '[u8(0x41), u8(0x42)]'
	mut data := []u8{}
	for i in 0 .. 40 {
		data << u8(i)
	}
	long := vfuzzlib.bytes_literal(data, '\t')
	assert long.starts_with('[\n')
	assert long.contains('\t\tu8(0x00),')
	assert long.ends_with('\t]')
}

fn test_generate_test_copies_module_imports_and_call() {
	root := case_dir('generate')!
	harness := os.join_path(root, 'h_fuzz.v')
	os.write_file(harness, 'module foo\n\nimport json\nimport os\n')!
	content := vfuzzlib.generate_test(harness, 'crash.bin', 'xy'.bytes(), 'json.decode',
		'string', true)
	assert content.contains('module foo')
	assert content.contains('import json')
	assert content.contains('import os')
	assert content.contains("input := 'xy'")
	assert content.contains('_ := json.decode(input) or { return }')
	plain := vfuzzlib.generate_test(harness, 'crash.bin', 'xy'.bytes(), 'json.decode',
		'string', false)
	assert plain.contains('\tjson.decode(input)\n')
	assert !plain.contains('or { return }')
	assert vfuzzlib.test_fn_name('crash-1.bin') == 'test_crash_1_bin'
}

fn test_init_creates_a_compiling_template_and_keeps_it() {
	root := case_dir('init')!
	project := os.join_path(root, 'project')
	assert vfuzzlib.dispatch(['init', project]) == 0
	harness := os.join_path(project, 'project_fuzz.v')
	corpus := os.join_path(project, 'fuzzdata', 'project')
	assert os.is_file(harness), harness
	assert os.is_dir(corpus), corpus
	template := os.read_file(harness)!
	assert template.contains('pub fn fuzz_target(data []u8)')
	exe := os.join_path(root, 'template_check' + vfuzzlib.exe_suffix())
	res := os.exec([@VEXE, '-o', exe, harness])
	assert res.exit_code == 0, res.output
	os.write_file(harness, '// mine')!
	assert vfuzzlib.dispatch(['init', project]) == 0
	assert os.read_file(harness)! == '// mine'
}

fn test_dispatch_rejects_bad_commands() {
	assert vfuzzlib.dispatch([]) == 1
	assert vfuzzlib.dispatch(['nope']) == 1
	assert vfuzzlib.dispatch(['run']) == 1
	assert vfuzzlib.dispatch(['run', 'x.v', '--engine', 'nope']) == 1
	assert vfuzzlib.dispatch(['init', '--bogus']) == 1
	assert vfuzzlib.dispatch(['help']) == 0
}

fn test_missing_engine_message_points_at_docs() {
	msg := vfuzzlib.missing_engine_message(vfuzzlib.Engine.afl)
	assert msg.contains('afl-fuzz')
	assert msg.contains(vfuzzlib.vfuzz_docs)
	$if windows {
		assert msg.contains('WSL')
	}
}

fn test_repro_runs_the_harness_on_one_input() {
	root := case_dir('repro')!
	harness := write_demo_harness(root)!
	crash := os.join_path(root, 'crash.bin')
	os.write_file(crash, 'xxboomxx')!
	saved := set_fake_path(root)
	defer {
		restore_env(saved)
	}
	res := vfuzzlib.reproduce(harness, crash, 10, '')!
	assert !res.timed_out
	assert res.code != 0
	assert res.output.contains('boom')
	vfuzzlib.reproduce(harness, os.join_path(root, 'missing.bin'), 10, '') or {
		assert err.msg().contains('crash file not found')
		return
	}
	assert false, 'a missing crash file must be refused'
}

fn test_minimize_shrinks_a_crash_and_refuses_a_clean_input() {
	root := case_dir('minimize')!
	harness := write_demo_harness(root)!
	saved := set_fake_path(root)
	defer {
		restore_env(saved)
	}
	crash := os.join_path(root, 'crash.bin')
	os.write_file(crash, 'xxboomxx')!
	res := vfuzzlib.minimize_crash(harness, crash, 10, '')!
	assert res.minimized_size == 4
	assert os.read_file(crash + '.min')! == 'boom'
	clean := os.join_path(root, 'clean.bin')
	os.write_file(clean, 'nothing bad')!
	vfuzzlib.minimize_crash(harness, clean, 10, '') or {
		assert err.msg().contains('not reproducible')
		assert !os.exists(clean + '.min')
		return
	}
	assert false, 'a clean input must be refused'
}

fn test_coverage_build_args_inserts_coverage_flags() {
	args := vfuzzlib.coverage_build_args('v', 'demo_fuzz.v', 'demo.exe', '', '/tmp/cov')!
	assert args[0] == 'v'
	assert args[1] == '-coverage'
	assert args[2] == '/tmp/cov'
	assert args.contains('demo_fuzz.v')
}

fn test_cover_counts_replayed_inputs() {
	root := case_dir('cover')!
	harness := write_demo_harness(root)!
	corpus := os.join_path(root, 'corpus')
	os.mkdir_all(corpus)!
	os.write_file(os.join_path(corpus, 'a.txt'), 'hello')!
	os.write_file(os.join_path(corpus, 'b.txt'), 'boom')!
	os.write_file(os.join_path(corpus, 'c.txt'), 'world')!
	saved := set_fake_path(root)
	defer {
		restore_env(saved)
	}
	counts := vfuzzlib.replay_corpus(harness, corpus, 10, '')!
	assert counts.total == 3
	assert counts.clean == 2
	assert counts.crashes == 1
	assert counts.timeouts == 0
	assert counts.crash_inputs.len == 1
	assert counts.crash_inputs[0].ends_with('b.txt')
}

fn test_run_wires_the_engine_command() {
	root := case_dir('run_engine')!
	harness := write_demo_harness(root)!
	corpus := os.join_path(root, 'corpus')
	os.mkdir_all(corpus)!
	os.write_file(os.join_path(corpus, 'seed'), 'hello')!
	bin := os.join_path(root, 'bin')
	os.mkdir_all(bin)!
	build_fake_engine(bin, 'afl-fuzz', fake_engine_source())!
	saved := set_fake_path(bin)
	defer {
		restore_env(saved)
	}
	out := os.join_path(root, 'out')
	assert vfuzzlib.dispatch(['run', harness, '--engine', 'afl', '--corpus', corpus, '--out', out]) == 0
	marker := os.join_path(out, 'afl', 'fake_engine_args.txt')
	assert os.is_file(marker), marker
	recorded := os.read_file(marker)!
	assert recorded.contains('@@'), recorded
	assert recorded.contains('demo_fuzz'), recorded
	assert recorded.contains('-i ${corpus}'), recorded
}

fn test_afl_run_defaults_the_crash_exitcode() {
	root := case_dir('afl_env')!
	harness := write_demo_harness(root)!
	corpus := os.join_path(root, 'corpus')
	os.mkdir_all(corpus)!
	os.write_file(os.join_path(corpus, 'seed'), 'hello')!
	bin := os.join_path(root, 'bin')
	os.mkdir_all(bin)!
	build_fake_engine(bin, 'afl-fuzz', fake_engine_source())!
	saved_path := set_fake_path(bin)
	saved_env := os.getenv('AFL_CRASH_EXITCODE')
	os.unsetenv('AFL_CRASH_EXITCODE')
	defer {
		restore_env(saved_path)
		if saved_env == '' {
			os.unsetenv('AFL_CRASH_EXITCODE')
		} else {
			os.setenv('AFL_CRASH_EXITCODE', saved_env, true)
		}
	}
	out := os.join_path(root, 'out')
	assert vfuzzlib.dispatch(['run', harness, '--engine', 'afl', '--corpus', corpus, '--out', out]) == 0
	assert os.getenv('AFL_CRASH_EXITCODE') == '1'
}

fn test_run_with_radamsa_saves_crashes() {
	root := case_dir('run_radamsa')!
	harness := write_demo_harness(root)!
	corpus := os.join_path(root, 'corpus')
	os.mkdir_all(corpus)!
	os.write_file(os.join_path(corpus, 'seed.txt'), 'boom')!
	bin := os.join_path(root, 'bin')
	os.mkdir_all(bin)!
	build_fake_engine(bin, 'radamsa', fake_radamsa_source())!
	saved := set_fake_path(bin)
	defer {
		restore_env(saved)
	}
	out := os.join_path(root, 'out')
	assert vfuzzlib.dispatch(['run', harness, '--engine', 'radamsa', '--corpus', corpus, '--out',
		out, '--iterations', '2']) == 0
	crashes := os.ls(os.join_path(out, 'radamsa', 'crashes'))!
	assert crashes.len == 2, crashes.str()
}

fn test_run_with_timeout_kills_a_hanging_harness() {
	root := case_dir('timeout')!
	harness := os.join_path(root, 'hang_fuzz.v')
	os.write_file(harness, [
		'module main',
		'',
		'import os',
		'',
		'fn main() {',
		'\tdata := os.read_bytes(os.args[1]) or { panic(err) }',
		'\tfuzz_target(data)',
		'}',
		'',
		'pub fn fuzz_target(data []u8) {',
		"\tif data.bytestr().contains('hang') {",
		'\t\tfor {',
		'\t\t\t// spin until the timeout kills this process',
		'\t\t}',
		'\t}',
		'}',
	].join('\n') + '\n')!
	input := os.join_path(root, 'hang.bin')
	os.write_file(input, 'hang')!
	exe := os.join_path(root, 'hang_fuzz' + vfuzzlib.exe_suffix())
	built := os.exec([@VEXE, '-o', exe, harness])
	assert built.exit_code == 0, built.output
	sw := time.new_stopwatch()
	res := vfuzzlib.run_with_timeout([exe, input], 1)
	assert res.timed_out
	assert sw.elapsed().seconds() < 30
}
