// Copyright (c) 2019-2026 Alexander Medvednikov. All rights reserved.
// Use of this source code is governed by an MIT license
// that can be found in the LICENSE file.
module main

import flag
import os
import rand
import strings
import time
import v.verify

fn main() {
	exit(run_verification(os.args[1..]))
}

fn run_verification(args []string) int {
	mut fp := flag.new_flag_parser(args)
	fp.application('v verify')
	fp.description('Experimental formal verification of contracts, assertions and arithmetic safety in V.\nUses Z3 or cvc5. See `v help verify` for the supported language and proof scope.')
	fp.usage_example('[options] file.v [file.v ...]')
	solver_kind_name := fp.string('solver-kind', 0, 'z3', 'solver backend: z3 or cvc5')
	solver_override := fp.string('solver', 0, '', 'path to the selected solver executable')
	timeout := fp.int('timeout-ms', 0, 5000, 'time limit for each solver invocation, in milliseconds')
	emit_smt := fp.string('emit-smt', 0, '', 'also save proof queries to a new SMT-LIB file')
	files := fp.finalize() or {
		eprintln('v verify: ${err}')
		return 2
	}
	solver_kind := match solver_kind_name {
		'z3' { verify.SolverKind.z3 }
		'cvc5' { verify.SolverKind.cvc5 }
		else {
			eprintln('v verify: --solver-kind must be z3 or cvc5, got `${solver_kind_name}`')
			return 2
		}
	}
	solver := if solver_override != '' {
		solver_override
	} else if solver_kind == .z3 {
		os.getenv_opt('Z3_EXE') or { 'z3' }
	} else {
		os.getenv_opt('CVC5_EXE') or { 'cvc5' }
	}
	if files.len == 0 {
		eprintln(fp.usage())
		return 2
	}
	if timeout < 1 || timeout > 3_600_000 {
		eprintln('v verify: --timeout-ms must be between 1 and 3600000')
		return 2
	}
	if emit_smt != '' && os.exists(emit_smt) {
		eprintln('v verify: refusing to overwrite `${emit_smt}`')
		return 2
	}
	mut obligations := []verify.Obligation{}
	mut obligation_groups := []int{}
	mut functions := 0
	for file_index, file in files {
		if os.file_ext(file) != '.v' || !os.is_file(file) {
			eprintln('v verify: expected a V source file, got `${file}`')
			return 2
		}
		source := os.read_file(file) or {
			eprintln('v verify: ${err}')
			return 2
		}
		program := verify.generate(file, source, int(sizeof(int)) * 8) or {
			eprintln('v verify: ${err}')
			return 2
		}
		// Generate first: its scanner rejects attributes, directives and compile-time
		// execution before the compiler is allowed to inspect the source.
		check_source(file, source) or {
			eprintln('v verify: ${err}')
			return 2
		}
		functions += program.functions
		obligations << program.obligations
		for _ in program.obligations {
			obligation_groups << file_index
		}
	}
	if emit_smt != '' {
		write_queries(emit_smt, smt_queries(obligations)) or {
			eprintln('v verify: cannot write `${emit_smt}`: ${err}')
			return 2
		}
	}
	config := verify.SolverConfig{
		kind:       solver_kind
		executable: solver
		timeout_ms: timeout
	}
	mut proved := 0
	mut disproved := 0
	mut unknown := 0
	mut remaining := map[string]int{}
	mut unproved_functions := map[string]bool{}
	for index, obligation in obligations {
		key := verification_function_key(obligation_groups[index], obligation.file, obligation.function_name)
		remaining[key]++
	}
	for index, obligation in obligations {
		mut blocked := []string{}
		for dependency in obligation.dependencies {
			key := verification_function_key(obligation_groups[index], obligation.file, dependency)
			if unproved_functions[key] || remaining[key] > 0 {
				blocked << '`${dependency}`'
			}
		}
		result := if blocked.len > 0 {
			verify.CheckResult{
				obligation: obligation
				status:     .unknown
				detail:     'depends on unproved contracts in ${blocked.join(', ')}'
			}
		} else {
			verify.check(obligation, config) or {
				eprintln('${obligation.file}:${obligation.line}:${obligation.column}: ${obligation.description}: ${err}')
				return 2
			}
		}
		key := verification_function_key(obligation_groups[index], obligation.file, obligation.function_name)
		remaining[key]--
		if result.status != .proved {
			unproved_functions[key] = true
		}
		location := '${obligation.file}:${obligation.line}:${obligation.column}'
		description := obligation.description.replace('\n', ' ').replace('\r', ' ')
		match result.status {
			.proved {
				proved++
				println('${location}: proved ${description} in `${obligation.function_name}`')
			}
			.disproved {
				disproved++
				eprintln('${location}: ${description} can fail in `${obligation.function_name}`')
				eprintln('  ${result.detail}')
			}
			.unknown {
				unknown++
				eprintln('${location}: ${description} not proved in `${obligation.function_name}`')
				eprintln('  ${result.detail}')
			}
		}
	}
	println('${proved} proved, ${disproved} disproved, ${unknown} unknown; ${functions} functions checked')
	return if disproved + unknown == 0 { 0 } else { 1 }
}

fn verification_function_key(group int, file string, name string) string {
	return '${group}:${file.len}:${file}${name}'
}

fn write_queries(path string, content string) ! {
	// Check again atomically: a file may have appeared during type checking.
	mut output := os.open_file(path, 'wx')!
	defer {
		output.close()
	}
	if output.write_string(content)! != content.len {
		return error('incomplete SMT-LIB output')
	}
}

fn check_source(file string, source string) ! {
	directory := os.join_path(os.temp_dir(), 'v_verify_check_${rand.uuid_v4()}')
	os.mkdir(directory, mode: 0o700)!
	defer {
		os.rmdir_all(directory) or {}
	}
	// Imports and compile-time code have already been rejected. Check the exact
	// bytes used for the proof, without loading sibling files or project flags.
	snapshot := os.join_path(directory, 'input.v')
	os.write_file(snapshot, source)!
	compiler := os.getenv_opt('VEXE') or { @VEXE }
	mut process := os.new_process(compiler)
	process.set_args(['-check', '-shared', '-no-skip-unused', snapshot])
	process.set_work_folder(directory)
	mut environment := os.environ()
	// The proof models the default host semantics, independently of VFLAGS.
	environment['VFLAGS'] = ''
	process.set_environment(environment)
	process.set_redirect_stdio()
	process.run()
	defer {
		process.close()
	}
	if process.pid <= 0 {
		return error('could not start the V checker: ${process.err}')
	}
	mut output := strings.new_builder(1024)
	for {
		alive := process.is_alive()
		stdout := process.stdout_read()
		stderr := process.stderr_read()
		output.write_string(stdout)
		output.write_string(stderr)
		if !alive && stdout.len == 0 && stderr.len == 0 {
			break
		}
		if stdout.len == 0 && stderr.len == 0 {
			time.sleep(time.millisecond)
		}
	}
	process.wait()
	code := process.code
	if code != 0 {
		diagnostic := output.str().replace(snapshot, file).trim_space()
		return error('V type checking failed for `${file}`:\n${diagnostic}')
	}
}

fn smt_queries(obligations []verify.Obligation) string {
	mut output := strings.new_builder(1024)
	for obligation in obligations {
		output.writeln('(reset)')
		location := '${obligation.file}:${obligation.line}:${obligation.column}'.replace('\n', ' ').replace('\r', ' ')
		description := obligation.description.replace('\n', ' ').replace('\r', ' ')
		output.writeln('; ${location} ${obligation.function_name}: ${description}')
		output.writeln(obligation.smtlib)
	}
	return output.str()
}
