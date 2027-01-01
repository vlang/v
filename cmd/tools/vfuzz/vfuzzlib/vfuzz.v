// vfuzz orchestrates external fuzz engines for V harnesses. It deliberately
// contains no mutation engine of its own: afl, honggfuzz and radamsa do the
// mutating, and vfuzz builds the harness, wires the engine up, replays and
// minimizes crashes, and turns them into regression tests.
module vfuzzlib

import os
import strconv

const vfuzz_version = '0.1.0'

pub const vfuzz_docs = 'cmd/tools/vfuzz/README.md'

// dispatch routes a command line to its subcommand and returns the exit code.
// Keeping it separate from main lets the tests exercise the CLI without
// starting a second process.
pub fn dispatch(args []string) int {
	if args.len == 0 {
		eprintln(usage_text())
		return 1
	}
	return match args[0] {
		'init' { cmd_init(args[1..]) }
		'run' { cmd_run(args[1..]) }
		'repro' { cmd_repro(args[1..]) }
		'minimize' { cmd_minimize(args[1..]) }
		'to-test' { cmd_to_test(args[1..]) }
		'cover' { cmd_cover(args[1..]) }
		'help', '--help', '-h' {
			println(usage_text())
			0
		}
		else {
			eprintln('vfuzz: unknown subcommand `${args[0]}`')
			eprintln(usage_text())
			1
		}
	}
}

fn usage_text() string {
	return 'vfuzz ${vfuzz_version} - orchestrate external fuzz engines for V harnesses

Usage:
  vfuzz init [dir]
  vfuzz run <harness.v> [--engine afl|honggfuzz|radamsa] [--corpus dir] [--out dir]
      [--timeout seconds] [--iterations n] [--vflags "..."] [--san]
  vfuzz repro <harness.v> <crashfile> [--timeout seconds] [--vflags "..."]
  vfuzz minimize <harness.v> <crashfile> [--timeout seconds] [--vflags "..."]
  vfuzz to-test <harness.v> <crashfile> --call <callee> [--arg string|bytes] [--result]
      [--output file]
  vfuzz cover <harness.v> <corpus-dir> [--timeout seconds] [--vflags "..."]

Docs: ${vfuzz_docs}'
}

// fail prints one prefixed error line and returns the exit code 1, so a command
// can `return fail(...)`.
fn fail(message string) int {
	eprintln('vfuzz: ${message}')
	return 1
}

// ParsedArgs is a subcommand's command line after parse_args.
pub struct ParsedArgs {
pub mut:
	positionals []string
	flags       map[string]bool
	values      map[string]string
}

// parse_args splits `--name value`, `--name=value` and `--flag` arguments from
// positional ones. value_options and bool_options are the only accepted
// options, so a typo is reported instead of silently ignored.
pub fn parse_args(args []string, value_options []string, bool_options []string) !ParsedArgs {
	mut parsed := ParsedArgs{}
	mut literal := false
	mut i := 0
	for i < args.len {
		arg := args[i]
		if literal {
			parsed.positionals << arg
			i++
			continue
		}
		if arg == '--' {
			literal = true
			i++
			continue
		}
		if arg.starts_with('--') {
			body := arg[2..]
			if body.contains('=') {
				key := body.all_before('=')
				value := body.all_after('=')
				if !value_options.contains(key) {
					return error('option `--${key}` does not take a value')
				}
				parsed.values[key] = value
				i++
				continue
			}
			if value_options.contains(body) {
				if i + 1 >= args.len {
					return error('option `--${body}` needs a value')
				}
				parsed.values[body] = args[i + 1]
				i += 2
				continue
			}
			if bool_options.contains(body) {
				parsed.flags[body] = true
				i++
				continue
			}
			return error('unknown option `--${body}`')
		}
		if arg.starts_with('-') && arg.len > 1 {
			return error('unknown option `${arg}`')
		}
		parsed.positionals << arg
		i++
	}
	return parsed
}

// int_option reads a numeric option, or default_value when it was not given.
fn int_option(parsed ParsedArgs, name string, default_value int) !int {
	value := parsed.values[name] or { return default_value }
	number := strconv.atoi(value) or {
		return error('`--${name}` expects a number, got `${value}`')
	}
	return number
}

// exe_suffix is what the compiler appends to an executable name on this
// platform.
pub fn exe_suffix() string {
	$if windows {
		return '.exe'
	} $else {
		return ''
	}
}

// harness_stem is the harness file name without its `.v` extension.
fn harness_stem(harness string) string {
	name := os.file_name(harness)
	if name.ends_with('.v') {
		return name[..name.len - 2]
	}
	return name
}

// fuzz_name is the project name behind a harness: `json_fuzz.v` belongs to
// `json`, matching the `fuzzdata/json/` corpus that `vfuzz init` creates.
pub fn fuzz_name(harness string) string {
	stem := harness_stem(harness)
	if stem.ends_with('_fuzz') {
		return stem[..stem.len - 5]
	}
	return stem
}

// default_corpus is the corpus folder `vfuzz init` creates for a harness.
pub fn default_corpus(harness string) string {
	return os.join_path('fuzzdata', fuzz_name(harness))
}

// default_out is where vfuzz keeps the built harness and engine findings.
pub fn default_out(harness string) string {
	return os.join_path('fuzz-out', fuzz_name(harness))
}

// v_executable is the compiler used to build harnesses: VEXE when it is set
// (the tool may run beside a compiler that is not on PATH), else `v`.
fn v_executable() string {
	vexe := os.getenv('VEXE')
	if vexe != '' {
		return vexe
	}
	return 'v'
}

// harness_build_args is the compiler command line for one harness. It is a
// pure function so the tests can pin the `--san` and `--vflags` wiring without
// needing a sanitizer runtime.
pub fn harness_build_args(v_exe string, harness string, output_exe string, vflags string,
	san bool) ![]string {
	mut args := [v_exe]
	if vflags.trim_space() != '' {
		extra := os.split_args(vflags) or {
			return error('cannot parse --vflags `${vflags}`: ${err.msg()}')
		}
		args << extra
	}
	if san {
		args << '-cflags'
		args << '-fsanitize=address -fno-omit-frame-pointer'
	}
	args << '-o'
	args << output_exe
	args << harness
	return args
}

// build_harness compiles a harness once and returns the executable path.
fn build_harness(harness string, build_dir string, vflags string, san bool) !string {
	if !os.is_file(harness) {
		return error('harness not found: `${harness}`')
	}
	os.mkdir_all(build_dir)!
	output_exe := os.join_path(build_dir, harness_stem(harness) + exe_suffix())
	args := harness_build_args(v_executable(), harness, output_exe, vflags, san)!
	println('vfuzz: building `${harness}`')
	res := os.exec(args)
	if res.exit_code != 0 {
		return error('building the harness failed (exit ${res.exit_code}):\n${res.output}')
	}
	return output_exe
}

// RunResult is one harness execution.
pub struct RunResult {
pub:
	code      int
	output    string
	timed_out bool
}

// run_with_timeout runs a command, killing it after timeout_s seconds. A
// timeout_s of 0 (or less) waits forever. The killer thread only touches the
// process handle until it acknowledges, so the handle is never closed under it.
pub fn run_with_timeout(cmd []string, timeout_s int) RunResult {
	if cmd.len == 0 {
		return RunResult{
			code:   -1
			output: 'empty command'
		}
	}
	mut p := os.new_process(cmd[0])
	p.set_args(cmd[1..])
	p.set_redirect_stdio()
	p.run()
	mut timed_out := false
	if timeout_s > 0 {
		done := chan bool{cap: 1}
		killed := chan bool{cap: 1}
		spawn fn (p &os.Process, done chan bool, killed chan bool, timeout_ms i64) {
			select {
				_ := <-done {
				}
				timeout_ms * 1_000_000 {
					if p.is_alive() {
						// The process handle is shared with the waiting thread only
						// to terminate the child; ownership stays with that thread.
						unsafe {
							p.signal_kill()
						}
						killed <- true
						return
					}
				}
			}
			killed <- false
		}(p, done, killed, i64(timeout_s) * 1000)
		p.wait()
		done <- true
		timed_out = <-killed
	} else {
		p.wait()
	}
	code := p.code
	output := p.stdout_slurp() + p.stderr_slurp()
	p.close()
	return RunResult{
		code:      code
		output:    output
		timed_out: timed_out
	}
}

// corpus_files lists the regular files of a corpus folder in a stable order.
fn corpus_files(corpus string) ![]string {
	entries := os.ls(corpus)!
	mut files := []string{}
	for entry in entries {
		path := os.join_path(corpus, entry)
		if os.is_file(path) {
			files << path
		}
	}
	files.sort()
	return files
}

// reproduce builds the harness and runs it on one crash input.
pub fn reproduce(harness string, crashfile string, timeout_s int, vflags string) !RunResult {
	if !os.is_file(crashfile) {
		return error('crash file not found: `${crashfile}`')
	}
	exe := build_harness(harness, os.join_path(default_out(harness), 'build'), vflags, false)!
	return run_with_timeout([exe, crashfile], timeout_s)
}

fn cmd_repro(args []string) int {
	parsed := parse_args(args, ['timeout', 'vflags'], []) or { return fail(err.msg()) }
	if parsed.positionals.len < 2 {
		return fail('usage: vfuzz repro <harness.v> <crashfile>')
	}
	timeout_s := int_option(parsed, 'timeout', 10) or { return fail(err.msg()) }
	res := reproduce(parsed.positionals[0], parsed.positionals[1], timeout_s, parsed.values['vflags'] or {
		''
	}) or {
		return fail(err.msg())
	}
	if res.timed_out {
		println('vfuzz: the harness timed out after ${timeout_s}s')
	} else {
		println('vfuzz: exit code ${res.code}')
	}
	if res.output != '' {
		print(res.output)
		if !res.output.ends_with('\n') {
			println('')
		}
	}
	return 0
}

// project_name is the folder name a harness template and corpus are named
// after.
fn project_name(dir string) string {
	name := os.file_name(os.real_path(dir))
	if name == '' {
		return 'fuzz'
	}
	return name
}

// harness_template is the starter harness `vfuzz init` writes. It compiles as
// it is and reads the input the same way every engine passes it: a file path.
fn harness_template() string {
	lines := [
		'module main',
		'',
		'import os',
		'',
		'fn main() {',
		'\t// vfuzz runs this harness with the input as a file path argument',
		'\t// (afl `@@`, honggfuzz `___FILE___`). With no argument, read stdin.',
		'\tdata := if os.args.len > 1 {',
		'\t\tos.read_bytes(os.args[1]) or { panic(err) }',
		'\t} else {',
		'\t\tos.get_raw_lines_joined().bytes()',
		'\t}',
		'\tfuzz_target(data)',
		'}',
		'',
		'// fuzz_target exercises the code under test with arbitrary bytes.',
		'// Return on invalid input; only a real bug should crash.',
		'pub fn fuzz_target(data []u8) {',
		'\tif data.len == 0 {',
		'\t\treturn',
		'\t}',
		'\t// TODO: parse `data` with the code under test, for example:',
		'\t// _ := json.decode(Input, data) or { return }',
		'}',
	]
	return lines.join('\n') + '\n'
}

fn cmd_init(args []string) int {
	parsed := parse_args(args, [], []) or { return fail(err.msg()) }
	dir := if parsed.positionals.len > 0 { parsed.positionals[0] } else { '.' }
	os.mkdir_all(dir) or { return fail('cannot create `${dir}`: ${err.msg()}') }
	name := project_name(dir)
	harness := os.join_path(dir, '${name}_fuzz.v')
	corpus := os.join_path(dir, 'fuzzdata', name)
	corpus_existed := os.is_dir(corpus)
	os.mkdir_all(corpus) or { return fail('cannot create `${corpus}`: ${err.msg()}') }
	if os.exists(harness) {
		println('vfuzz: `${harness}` already exists, left untouched')
	} else {
		os.write_file(harness, harness_template()) or {
			return fail('cannot write `${harness}`: ${err.msg()}')
		}
		println('created ${harness}')
	}
	if corpus_existed {
		println('corpus ${corpus}${os.path_separator}')
	} else {
		println('created ${corpus}${os.path_separator}')
	}
	println('next: add seed inputs to `${corpus}` and run `vfuzz run ${harness}`')
	return 0
}

fn cmd_run(args []string) int {
	parsed := parse_args(args, ['engine', 'corpus', 'out', 'timeout', 'iterations', 'vflags'], [
		'san',
	]) or {
		return fail(err.msg())
	}
	if parsed.positionals.len < 1 {
		return fail('usage: vfuzz run <harness.v> [--engine afl|honggfuzz|radamsa]')
	}
	harness := parsed.positionals[0]
	engine_name := parsed.values['engine'] or { 'afl' }
	engine := parse_engine(engine_name) or { return fail(err.msg()) }
	corpus := parsed.values['corpus'] or { default_corpus(harness) }
	out := parsed.values['out'] or { default_out(harness) }
	timeout_s := int_option(parsed, 'timeout', 10) or { return fail(err.msg()) }
	iterations := int_option(parsed, 'iterations', 0) or { return fail(err.msg()) }
	vflags := parsed.values['vflags'] or { '' }
	san := parsed.flags['san']

	engine_exe := find_engine(engine) or {
		eprintln(missing_engine_message(engine))
		return 1
	}
	os.mkdir_all(corpus) or { return fail('cannot create `${corpus}`: ${err.msg()}') }
	seeds := corpus_files(corpus) or { return fail('cannot list `${corpus}`: ${err.msg()}') }
	if seeds.len == 0 {
		println('vfuzz: warning: `${corpus}` is empty; add seed inputs before running an engine')
	}
	os.mkdir_all(out) or { return fail('cannot create `${out}`: ${err.msg()}') }
	harness_exe := build_harness(harness, os.join_path(out, 'build'), vflags, san) or {
		if san {
			eprintln('vfuzz: --san needs a C toolchain with the address sanitizer runtime.')
			eprintln('  on Windows, run vfuzz inside WSL, where gcc ships the ASan runtime')
		}
		return fail(err.msg())
	}
	if engine == .radamsa {
		return run_radamsa(engine_exe, harness, harness_exe, corpus, out, timeout_s, iterations)
	}
	engine_out := os.join_path(out, engine_name)
	if engine == .afl && os.getenv('AFL_CRASH_EXITCODE') == '' {
		// A V panic exits with code 1, which AFL does not save as a crash by default.
		os.setenv('AFL_CRASH_EXITCODE', '1', true)
	}
	argv := engine_command(engine, harness_exe, corpus, engine_out)
	println('vfuzz: running `${argv.join(' ')}`')
	res := os.exec(argv)
	if res.output != '' {
		print(res.output)
		if !res.output.ends_with('\n') {
			println('')
		}
	}
	return res.exit_code
}

// ReplayCounts summarizes replaying a corpus through one harness.
pub struct ReplayCounts {
pub:
	total        int
	clean        int
	crashes      int
	timeouts     int
	crash_inputs []string
}

// replay_corpus runs every corpus input through the harness once.
pub fn replay_corpus(harness string, corpus string, timeout_s int, vflags string) !ReplayCounts {
	if !os.is_dir(corpus) {
		return error('corpus folder not found: `${corpus}`')
	}
	files := corpus_files(corpus)!
	exe := build_harness(harness, os.join_path(default_out(harness), 'build'), vflags, false)!
	mut clean := 0
	mut crashes := 0
	mut timeouts := 0
	mut crash_inputs := []string{}
	for file in files {
		res := run_with_timeout([exe, file], timeout_s)
		if res.timed_out {
			timeouts++
		} else if res.code != 0 {
			crashes++
			crash_inputs << file
		} else {
			clean++
		}
	}
	return ReplayCounts{
		total:        files.len
		clean:        clean
		crashes:      crashes
		timeouts:     timeouts
		crash_inputs: crash_inputs
	}
}

fn cmd_cover(args []string) int {
	parsed := parse_args(args, ['timeout', 'vflags'], ['coverage']) or { return fail(err.msg()) }
	if parsed.positionals.len < 2 {
		return fail('usage: vfuzz cover <harness.v> <corpus-dir> [--coverage]')
	}
	harness := parsed.positionals[0]
	corpus := parsed.positionals[1]
	timeout_s := int_option(parsed, 'timeout', 10) or { return fail(err.msg()) }
	vflags := parsed.values['vflags'] or { '' }
	with_coverage := parsed.flags['coverage']
	if !os.is_dir(corpus) {
		return fail('corpus folder not found: `${corpus}`')
	}
	cover_dir := os.join_path(default_out(harness), 'coverage')
	mut exe := ''
	if with_coverage {
		exe = build_coverage_harness(harness, os.join_path(default_out(harness), 'build'), vflags,
			cover_dir) or {
			return fail(err.msg())
		}
	} else {
		exe = build_harness(harness, os.join_path(default_out(harness), 'build'), vflags, false) or {
			return fail(err.msg())
		}
	}
	counts := replay_corpus_with_exe(exe, corpus, timeout_s) or { return fail(err.msg()) }
	println('vfuzz cover: replayed ${counts.total} inputs from `${corpus}`')
	println('  clean exits: ${counts.clean}')
	println('  crashes:     ${counts.crashes}')
	println('  timeouts:    ${counts.timeouts}')
	for input in counts.crash_inputs {
		println('  crash: ${input}')
	}
	if with_coverage {
		println('')
		return report_coverage(cover_dir)
	}
	println('')
	println('Note: these are replay counts only, not line coverage. Pass --coverage to')
	println('build the harness with `-coverage` and print the `v cover` report.')
	return 0
}

// coverage_build_args inserts `-coverage <dir>` into the harness build arguments.
pub fn coverage_build_args(v_exe string, harness string, output_exe string, vflags string, cover_dir string) ![]string {
	mut args := harness_build_args(v_exe, harness, output_exe, vflags, false)!
	args.insert(1, '-coverage')
	args.insert(2, cover_dir)
	return args
}

// build_coverage_harness builds the harness with `-coverage`, so that running it
// records which lines the corpus reaches.
fn build_coverage_harness(harness string, build_dir string, vflags string, cover_dir string) !string {
	os.mkdir_all(build_dir)!
	os.mkdir_all(cover_dir)!
	mut exe_name := 'coverage_harness'
	$if windows {
		exe_name += '.exe'
	}
	output_exe := os.join_path(build_dir, exe_name)
	args := coverage_build_args(v_executable(), harness, output_exe, vflags, cover_dir)!
	res := os.exec(args)
	if res.exit_code != 0 {
		return error('cannot build `${harness}` with -coverage:\n${res.output}')
	}
	return output_exe
}

// report_coverage runs the vcover tool on the data the coverage build wrote.
fn report_coverage(cover_dir string) int {
	res := os.exec([v_executable(), 'cover', cover_dir])
	if res.output != '' {
		print(res.output)
		if !res.output.ends_with('\n') {
			println('')
		}
	}
	return res.exit_code
}

// replay_corpus_with_exe runs every corpus input through an already built harness.
fn replay_corpus_with_exe(exe string, corpus string, timeout_s int) !ReplayCounts {
	files := corpus_files(corpus)!
	mut clean := 0
	mut crashes := 0
	mut timeouts := 0
	mut crash_inputs := []string{}
	for file in files {
		res := run_with_timeout([exe, file], timeout_s)
		if res.timed_out {
			timeouts++
		} else if res.code != 0 {
			crashes++
			crash_inputs << file
		} else {
			clean++
		}
	}
	return ReplayCounts{
		total:        files.len
		clean:        clean
		crashes:      crashes
		timeouts:     timeouts
		crash_inputs: crash_inputs
	}
}
