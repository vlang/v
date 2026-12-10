module verify

import os
import rand
import strconv
import time

const max_solver_output = 1024 * 1024

// SolverKind selects the SMT-LIB solver protocol and command-line options.
pub enum SolverKind {
	z3
	cvc5
}

// SolverConfig selects a solver backend, executable and time limit per invocation.
// An empty executable uses the selected backend's name on PATH.
pub struct SolverConfig {
pub:
	kind       SolverKind
	executable string
	timeout_ms int = 5000
}

// Status distinguishes a proof, a counterexample, and an inconclusive solver result.
pub enum Status {
	unknown
	proved
	disproved
}

// CheckResult records the outcome of one proof obligation.
pub struct CheckResult {
pub:
	obligation Obligation
	status     Status = .unknown
	detail     string
}

struct SolverOutput {
	stdout    string
	stderr    string
	exit_code int
	timed_out bool
}

// check asks the selected solver whether an obligation has a counterexample. Only a successful,
// unambiguous `unsat` response is accepted as proof. A timeout remains unknown.
// This result is conditional on Obligation.dependencies: callers must first prove
// every obligation of those functions. check does not enforce dependency order.
// The solver's answer is trusted; no independent proof-certificate checker is run.
pub fn check(obligation Obligation, config SolverConfig) !CheckResult {
	if config.timeout_ms < 1 || config.timeout_ms > 3_600_000 {
		return error('solver timeout must be between 1 and 3600000 milliseconds')
	}
	name := if config.executable == '' { config.kind.str() } else { config.executable }
	label := if config.kind == .z3 { 'Z3' } else { 'cvc5' }
	executable := os.find_abs_path_of_executable(name) or {
		return error('cannot find ${label} executable `${name}`: ${err}')
	}
	if !os.is_file(executable) || !os.is_executable(executable) {
		return error('cannot find ${label} executable `${name}`: expected an executable file')
	}
	query := solver_query(obligation.smtlib, config)
	output := run_solver(executable, query, config)!
	if output.timed_out {
		return CheckResult{
			obligation: obligation
			detail:     'solver timed out after ${config.timeout_ms} ms'
		}
	}
	status := parse_solver_status(output)!
	if status != .disproved {
		return CheckResult{
			obligation: obligation
			status:     status
			detail:     if status == .unknown {
				'solver returned unknown (possibly its internal timeout)'
			} else {
				''
			}
		}
	}
	if obligation.inputs.len == 0 {
		return CheckResult{
			obligation: obligation
			status:     .disproved
			detail:     'counterexample: this obligation can fail without any parameters'
		}
	}
	mut symbols := []string{}
	for input in obligation.inputs {
		if !valid_solver_symbol(input.symbol) {
			return error('invalid solver input symbol `${input.symbol}`')
		}
		symbols << input.symbol
	}
	model_query := query + '(get-value (${symbols.join(' ')}))\n'
	model_output := run_solver(executable, model_query, config) or {
		return CheckResult{
			obligation: obligation
			status:     .disproved
			detail:     'a counterexample exists; could not retrieve its values: ${err}'
		}
	}
	if model_output.timed_out {
		return CheckResult{
			obligation: obligation
			status:     .disproved
			detail:     'a counterexample exists; retrieving its values timed out'
		}
	}
	model := parse_counterexample(model_output, obligation.inputs) or {
		return CheckResult{
			obligation: obligation
			status:     .disproved
			detail:     'a counterexample exists; could not read its values: ${err}'
		}
	}
	return CheckResult{
		obligation: obligation
		status:     .disproved
		detail:     model
	}
}

fn solver_query(smtlib string, config SolverConfig) string {
	// :timeout is a Z3 extension. cvc5 gets its limit through a literal argv option.
	timeout := if config.kind == .z3 { '(set-option :timeout ${config.timeout_ms})\n' } else { '' }
	return '(set-option :print-success false)\n(set-option :produce-models true)\n${timeout}${smtlib}\n'
}

fn solver_arguments(path string, config SolverConfig) []string {
	return match config.kind {
		.z3 { ['-smt2', path] }
		.cvc5 { ['--lang=smt2', '--tlimit-per=${config.timeout_ms}', path] }
	}
}

fn run_solver(executable string, query string, config SolverConfig) !SolverOutput {
	directory := os.join_path(os.temp_dir(), 'v_verify_${rand.uuid_v4()}')
	os.mkdir(directory, mode: 0o700)!
	defer {
		os.rmdir_all(directory) or {}
	}
	path := os.join_path(directory, 'query.smt2')
	os.write_file(path, query)!
	mut process := os.new_process(executable)
	process.set_args(solver_arguments(path, config))
	process.set_redirect_stdio()
	// A stalled wrapper must not leave its child solver running after a timeout.
	process.use_pgroup = true
	process.run()
	defer {
		if process.is_alive() {
			process.signal_pgkill()
			process.signal_kill()
		}
		process.wait()
		process.close()
	}
	if process.pid <= 0 {
		return error('could not start ${config.kind} solver: ${process.err}')
	}
	watch := time.new_stopwatch()
	mut stdout := []string{}
	mut stderr := []string{}
	mut size := 0
	for {
		if watch.elapsed().milliseconds() >= config.timeout_ms {
			process.signal_pgkill()
			process.signal_kill()
			process.wait()
			return SolverOutput{ timed_out: true }
		}
		alive := process.is_alive()
		out_chunk := process.stdout_read()
		err_chunk := process.stderr_read()
		size += out_chunk.len + err_chunk.len
		if size > max_solver_output {
			return error('solver output exceeded ${max_solver_output} bytes')
		}
		if out_chunk.len > 0 {
			stdout << out_chunk
		}
		if err_chunk.len > 0 {
			stderr << err_chunk
		}
		if !alive && out_chunk.len == 0 && err_chunk.len == 0 {
			break
		}
		if out_chunk.len == 0 && err_chunk.len == 0 {
			time.sleep(time.millisecond)
		}
	}
	process.wait()
	return SolverOutput{
		stdout:    stdout.join('')
		stderr:    stderr.join('')
		exit_code: process.code
	}
}

fn validate_solver_exit(output SolverOutput) ! {
	if output.timed_out {
		return error('solver timed out')
	}
	if output.exit_code != 0 {
		return error('solver exited with code ${output.exit_code}: ${(output.stderr + output.stdout).trim_space()}')
	}
	if output.stderr.trim_space().len > 0 {
		return error('solver reported an error: ${output.stderr.trim_space()}')
	}
}

fn parse_solver_status(output SolverOutput) !Status {
	validate_solver_exit(output)!
	return match output.stdout.trim_space() {
		'unsat' { Status.proved }
		'sat' { Status.disproved }
		'unknown' { Status.unknown }
		else { return error('unexpected solver response: ${output.stdout.trim_space()}') }
	}
}

fn valid_solver_symbol(symbol string) bool {
	if symbol.len == 0 || !symbol[0].is_letter() {
		return false
	}
	for byte in symbol.bytes() {
		if !byte.is_alnum() && byte != `_` {
			return false
		}
	}
	return true
}

struct ModelReader {
	tokens []string
mut:
	index int
}

fn (mut reader ModelReader) next() !string {
	if reader.index >= reader.tokens.len {
		return error('incomplete solver model')
	}
	value := reader.tokens[reader.index]
	reader.index++
	return value
}

fn (mut reader ModelReader) expect(expected string) ! {
	actual := reader.next()!
	if actual != expected {
		return error('expected `${expected}` in solver model, got `${actual}`')
	}
}

fn parse_counterexample(output SolverOutput, inputs []Input) !string {
	validate_solver_exit(output)!
	// Generated parameter symbols and scalar model values contain no quoted atoms.
	mut reader := ModelReader{
		tokens: output.stdout.replace('(', ' ( ').replace(')', ' ) ').fields()
	}
	reader.expect('sat')!
	reader.expect('(')!
	mut values := []string{}
	for input in inputs {
		reader.expect('(')!
		reader.expect(input.symbol)!
		value := reader.scalar(input.type_name)!
		reader.expect(')')!
		values << '  ${input.name} = ${value} (${input.type_name})'
	}
	reader.expect(')')!
	if reader.index != reader.tokens.len {
		return error('unexpected trailing solver output')
	}
	return 'counterexample:\n' + values.join('\n')
}

fn (mut reader ModelReader) scalar(type_name string) !string {
	atom := reader.next()!
	if type_name == 'bool' {
		if atom !in ['true', 'false'] {
			return error('expected a Boolean model value')
		}
		return atom
	}
	mut bits := 0
	mut value := u64(0)
	if atom.starts_with('#x') {
		bits = (atom.len - 2) * 4
		value = strconv.parse_uint(atom[2..], 16, 64)!
	} else if atom.starts_with('#b') {
		bits = atom.len - 2
		value = strconv.parse_uint(atom[2..], 2, 64)!
	} else if atom == '(' {
		reader.expect('_')!
		decimal := reader.next()!
		if !decimal.starts_with('bv') {
			return error('expected a bit-vector model value')
		}
		value = strconv.parse_uint(decimal[2..], 10, 64)!
		width := reader.next()!
		bits = int(strconv.parse_uint(width, 10, 8)!)
		reader.expect(')')!
	} else {
		return error('expected a bit-vector model value')
	}
	if bits < 1 || bits > 64 || (bits < 64 && value >= (u64(1) << bits)) {
		return error('invalid bit-vector width in solver model')
	}
	expected_bits := match type_name {
		'int', 'uint' { bits }
		'i8', 'u8' { 8 }
		'i16', 'u16' { 16 }
		'i32', 'u32' { 32 }
		'i64', 'u64' { 64 }
		else { return error('unsupported model type `${type_name}`') }
	}
	if bits != expected_bits || (type_name in ['int', 'uint'] && bits !in [32, 64]) {
		return error('incorrect bit-vector width for `${type_name}`')
	}
	if type_name.starts_with('i') && (value & (u64(1) << (bits - 1))) != 0 {
		if bits == 64 {
			return i64(value).str()
		}
		return (i64(value) - (i64(1) << bits)).str()
	}
	return value.str()
}
