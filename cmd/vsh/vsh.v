module main

import os
import time
import v.eval
import v.pref
import v.script

const vsh_version_str = 'vsh 0.1.0 (v:${@VHASH})'

struct CliOptions {
mut:
	mode            script.ExecMode = .auto
	check_only      bool
	explain         bool
	show_timings    bool
	show_version    bool
	show_help       bool
	is_inline       bool
	is_stdin        bool
	inline_source   string
	script_path     string
	script_args     []string
	user_defines    []string
	paired_v_exe    string
	vroot           string
	no_stdlib_image bool
}

fn next_opt_val(raw_args []string, idx int, arg string, flag string, desc string) !(string, int) {
	mut next_i := idx
	val := if arg == flag {
		next_i++
		if next_i >= raw_args.len || raw_args[next_i].starts_with('-') {
			return error('option `${flag}` requires ${desc}')
		}
		raw_args[next_i]
	} else {
		arg.all_after('=')
	}
	if val.len == 0 {
		return error('option `${flag}` requires ${desc}')
	}
	return val, next_i
}

fn parse_mode(mode_val string) !script.ExecMode {
	return match mode_val {
		'auto' { script.ExecMode.auto }
		'interpret' { script.ExecMode.interpret }
		'compile' { script.ExecMode.compile }
		else { error('invalid --mode `${mode_val}`; expected auto, interpret, or compile') }
	}
}

fn parse_cli(raw_args []string) !CliOptions {
	mut opts := CliOptions{}
	mut i := 1
	for i < raw_args.len {
		arg := raw_args[i]
		if arg == '--' {
			if opts.show_help || opts.show_version {
				return error('unexpected argument `${arg}` with `--help`/`--version`')
			}
			i++
			if i >= raw_args.len {
				return error('missing script operand after `--`')
			}
			opts.script_path = raw_args[i]
			if i + 1 < raw_args.len {
				opts.script_args = raw_args[i + 1..].clone()
			}
			return opts
		}
		if arg == '-' {
			if opts.show_help || opts.show_version {
				return error('unexpected argument `-` with `--help`/`--version`')
			}
			opts.is_stdin = true
			opts.script_path = '-'
			if i + 1 < raw_args.len {
				opts.script_args = raw_args[i + 1..].clone()
			}
			return opts
		}
		if arg == '-e' {
			if opts.show_help || opts.show_version {
				return error('unexpected option `-e` with `--help`/`--version`')
			}
			i++
			if i >= raw_args.len {
				return error('option `-e` requires a V source expression')
			}
			opts.is_inline = true
			opts.inline_source = raw_args[i]
			i++
			if i < raw_args.len && raw_args[i] == '--' {
				i++
			}
			if i < raw_args.len {
				opts.script_args = raw_args[i..].clone()
			}
			return opts
		}
		if arg == '--version' || arg == '-V' {
			opts.show_version = true
		} else if arg == '-h' || arg == '--help' {
			opts.show_help = true
		} else if arg == '--check' {
			opts.check_only = true
		} else if arg == '--explain' {
			opts.explain = true
		} else if arg == '--timings' {
			opts.show_timings = true
		} else if arg == '--no-stdlib-image' {
			opts.no_stdlib_image = true
		} else if arg == '--mode' || arg.starts_with('--mode=') {
			val, next_i := next_opt_val(raw_args, i, arg, '--mode',
				'a value (auto, interpret, or compile)')!
			opts.mode = parse_mode(val)!
			i = next_i
		} else if arg == '-d' {
			val, next_i := next_opt_val(raw_args, i, arg, '-d', 'a non-empty define name')!
			opts.user_defines << val
			i = next_i
		} else if arg == '--v-exe' || arg.starts_with('--v-exe=') {
			val, next_i := next_opt_val(raw_args, i, arg, '--v-exe', 'a non-empty path')!
			opts.paired_v_exe = val
			i = next_i
		} else if arg == '--vroot' || arg.starts_with('--vroot=') {
			val, next_i := next_opt_val(raw_args, i, arg, '--vroot', 'a non-empty directory')!
			opts.vroot = val
			i = next_i
		} else if arg.starts_with('-') {
			return error('unknown option `${arg}`')
		} else {
			if opts.show_help || opts.show_version {
				return error('unexpected argument `${arg}` with `--help`/`--version`')
			}
			opts.script_path = arg
			if i + 1 < raw_args.len {
				opts.script_args = raw_args[i + 1..].clone()
			}
			return opts
		}
		i++
	}
	if opts.show_help || opts.show_version {
		return opts
	}
	return error('missing script operand, `-e SOURCE`, or `-`')
}

fn print_usage() {
	println('usage: vsh [options] SCRIPT [SCRIPT_ARGUMENTS...]')
	println('       vsh [options] -- SCRIPT [SCRIPT_ARGUMENTS...]')
	println('       vsh [options] -e SOURCE [-- SCRIPT_ARGUMENTS...]')
	println('       vsh [options] - [SCRIPT_ARGUMENTS...]')
	println('options:')
	println('  --mode=auto|interpret|compile  execution route policy (default: auto)')
	println('  --check                        validate without running')
	println('  --explain                      print selected route and fallback reasons to stderr')
	println('  --timings                      print per-stage microsecond timings to stderr')
	println('  --no-stdlib-image              validate against live vlib instead of embedded interfaces')
	println('  --v-exe=PATH                   paired V compiler executable for fallback')
	println('  --vroot=DIR                    V source root containing vlib/')
	println('  -d NAME                        enable compile-time define')
	println('  --version, -V                  print version and host target')
	println('  --help, -h                     print this usage help')
	println('exit codes: 0 ok, 1 panic or script exit(n), 2 CLI usage/read error, 3 validation/--check diagnostic error, 4 compile/fallback error, 5 runtime or interpret-refusal error')
}

fn is_fd_stream_path(path string) bool {
	for p in [os.norm_path(path), os.real_path(path)] {
		if p in ['/dev/stdin', '/dev/stdout', '/dev/stderr'] || p.starts_with('/dev/fd/')
			|| (p.starts_with('/proc/') && p.contains('/fd/')) {
			return true
		}
	}
	return false
}

fn read_stream(mut f os.File) !string {
	mut buf := []u8{len: 4096}
	mut out := []u8{}
	for {
		n := f.read(mut buf) or {
			if err is os.Eof {
				break
			}
			return err
		}
		if n <= 0 {
			break
		}
		out << buf[..n]
	}
	return out.bytestr()
}

fn read_nonregular_source(path string) !string {
	mut f := os.open(path)!
	defer {
		f.close()
	}
	return read_stream(mut f)
}

fn load_source_input(opts CliOptions) !script.SourceInput {
	cwd := os.getwd()
	if opts.is_inline {
		return script.SourceInput{
			source:       opts.inline_source
			logical_name: '<eval>.vsh'
			base_dir:     cwd
			is_vsh:       true
			is_inline:    true
			args:         opts.script_args
		}
	}
	if opts.is_stdin {
		mut sin := os.stdin()
		src := read_stream(mut sin) or { return error('cannot read stdin: ${err.msg()}') }
		return script.SourceInput{
			source:       src
			logical_name: '<stdin>.vsh'
			base_dir:     cwd
			is_vsh:       true
			is_stdin:     true
			args:         opts.script_args
		}
	}
	st := os.stat(opts.script_path) or {
		return error('cannot open script `${opts.script_path}`: ${err.msg()}')
	}
	if st.get_filetype() == .directory {
		return error('cannot open script `${opts.script_path}`: is a directory')
	}
	is_reg := !is_fd_stream_path(opts.script_path) && st.get_filetype() == .regular
	src := if is_reg {
		os.read_file(opts.script_path) or {
			return error('cannot open script `${opts.script_path}`: ${err.msg()}')
		}
	} else {
		read_nonregular_source(opts.script_path) or {
			return error('cannot open script `${opts.script_path}`: ${err.msg()}')
		}
	}
	abs := if is_reg { os.abs_path(opts.script_path) } else { '' }
	base_dir := if is_reg { os.dir(os.real_path(abs)) } else { cwd }
	is_vsh := opts.script_path.ends_with('.vsh') || !opts.script_path.ends_with('.v')
	return script.SourceInput{
		source:         src
		logical_name:   opts.script_path
		canonical_path: abs
		base_dir:       base_dir
		is_vsh:         is_vsh
		is_stdin:       !is_reg
		args:           opts.script_args
	}
}

fn eval_argv(opts CliOptions, input script.SourceInput) []string {
	argv0 := if opts.is_inline {
		'<eval>'
	} else if opts.is_stdin {
		'-'
	} else {
		opts.script_path
	}
	mut argv := []string{cap: input.args.len + 1}
	argv << argv0
	argv << input.args
	return argv
}

fn print_diagnostics(diags []script.ScriptDiagnostic) {
	for d in diags {
		sev := d.severity.trim_right(':')
		if d.line > 0 {
			eprintln('${d.file}:${d.line}:${d.col}: ${sev}: ${d.message}')
		} else {
			eprintln('${d.file}: ${sev}: ${d.message}')
		}
	}
}

fn print_reasons(reasons []script.FallbackReason) {
	for r in reasons {
		eprintln('vsh: fallback reason: ${r.kind} (${r.file}:${r.line}): ${r.message}')
	}
}

fn print_timings(read_us i64, t script.PhaseTimings, exec_label string, exec_us i64) {
	eprintln('vsh: timings(us) read=${read_us} parse=${t.parse_us} resolve=${t.resolve_us} image=${t.stdlib_image_us} check=${t.check_us} preflight=${t.preflight_us} ${exec_label}=${exec_us} total=${read_us + t.total_us + exec_us}')
}

fn main() {
	opts := parse_cli(os.args) or {
		eprintln('vsh: ${err.msg()}')
		exit(2)
	}
	if opts.show_help {
		print_usage()
		exit(0)
	}
	if opts.show_version {
		hdr := script.qualified_stdlib_image_header()
		println('${vsh_version_str} target=${hdr.target_os}/${hdr.target_arch} image=${hdr.image_id}')
		exit(0)
	}
	read_sw := time.new_stopwatch()
	input := load_source_input(opts) or {
		eprintln('vsh: ${err.msg()}')
		exit(2)
	}
	read_us := read_sw.elapsed().microseconds()
	cfg := script.ProgramConfig{
		target:             pref.host_target()
		user_defines:       opts.user_defines
		vroot:              opts.vroot
		paired_v_exe:       opts.paired_v_exe
		mode:               opts.mode
		allow_stdlib_image: !opts.no_stdlib_image
	}
	prep := script.prepare(input, cfg)
	match prep {
		script.CheckedProgram {
			print_diagnostics(prep.warnings)
			if opts.explain {
				eprintln('vsh: route=interpret')
			}
			if opts.check_only {
				if opts.show_timings {
					print_timings(read_us, prep.timings, 'eval', 0)
				}
				exit(0)
			}
			eval_sw := time.new_stopwatch()
			outcome := script.execute(&prep, eval.ExecutionContext{
				args:           eval_argv(opts, input)
				capture_output: false
			})
			eval_us := eval_sw.elapsed().microseconds()
			if opts.show_timings {
				print_timings(read_us, prep.timings, 'eval', eval_us)
			}
			match outcome.kind {
				.ok {
					exit(0)
				}
				.exited {
					exit(outcome.exit_code)
				}
				.panic_ {
					if outcome.message.len > 0 {
						eprintln('V panic: ${outcome.message}')
					}
					exit(1)
				}
				.runtime_error {
					eprintln('vsh: runtime error: ${outcome.message}')
					exit(5)
				}
			}
		}
		script.InvalidProgram {
			print_diagnostics(prep.diagnostics)
			if opts.show_timings {
				print_timings(read_us, prep.timings, 'eval', 0)
			}
			exit(3)
		}
		script.CompileRequired {
			if opts.explain {
				route := if opts.mode == .interpret { 'refused' } else { 'compile' }
				eprintln('vsh: route=${route}')
				print_reasons(prep.reasons)
			}
			if opts.mode == .interpret {
				if !opts.explain {
					print_reasons(prep.reasons)
				}
				eprintln('vsh: refused to compile under --mode=interpret')
				if opts.show_timings {
					print_timings(read_us, prep.timings, 'fallback', 0)
				}
				exit(5)
			}
			fb_sw := time.new_stopwatch()
			if opts.check_only {
				rc, out := script.check_with_paired_compiler(input, cfg) or {
					eprintln('vsh: ${err.msg()}')
					if opts.show_timings {
						print_timings(read_us, prep.timings, 'fallback',
							fb_sw.elapsed().microseconds())
					}
					exit(4)
				}
				if out.len > 0 {
					if out.ends_with('\n') {
						eprint(out)
					} else {
						eprintln(out)
					}
				}
				if opts.show_timings {
					print_timings(read_us, prep.timings, 'fallback', fb_sw.elapsed().microseconds())
				}
				if rc == 0 {
					exit(0)
				}
				if rc == 1 && out.trim_space().len > 0 {
					exit(3)
				}
				if out.trim_space().len == 0 {
					eprintln('vsh: paired compiler check exited with code ${rc} without diagnostics')
				}
				exit(4)
			}
			run_code := script.run_with_paired_compiler(input, cfg) or {
				eprintln('vsh: ${err.msg()}')
				if opts.show_timings {
					print_timings(read_us, prep.timings, 'fallback', fb_sw.elapsed().microseconds())
				}
				exit(4)
			}
			if opts.show_timings {
				print_timings(read_us, prep.timings, 'fallback', fb_sw.elapsed().microseconds())
			}
			exit(run_code)
		}
	}
}
