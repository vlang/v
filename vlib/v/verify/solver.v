module verify

import math
import os
import sync
import strconv
import time

const max_solver_output = 1024 * 1024

// SolverKind selects the SMT-LIB solver protocol and command-line options.
pub enum SolverKind {
	z3
	cvc5
}

// SolverConfig selects a solver backend, executable and limits per invocation.
// An empty executable uses the selected backend's name on PATH.
pub struct SolverConfig {
pub:
	kind       SolverKind
	executable string
	// Resource units are deterministic for a fixed solver build, not comparable across backends.
	resource_limit u64 = 1_000_000
	// timeout_ms is an emergency wall-clock watchdog, not the solver's proof budget.
	timeout_ms int = 5000
	// cache_dir opts into trusted local proof records. Leave empty to run every query.
	// Anyone able to modify these records is part of the proof's trust boundary.
	cache_dir string
	// incremental includes successful feasibility checks in the trusted cache.
	incremental bool
	// suggest probes proof holes without closing them or caching their answers.
	suggest bool
}

// Status distinguishes a proof, a counterexample, and an inconclusive solver result.
pub enum Status {
	unknown
	proved
	disproved
}

// ModelValue identifies one symbolic input in a counterexample.
pub struct ModelValue {
pub:
	name      string
	symbol    string
	type_name string
	value     string
}

// CheckResult records the outcome of one proof obligation.
pub struct CheckResult {
pub:
	obligation     Obligation
	status         Status = .unknown
	detail         string
	counterexample []ModelValue
	suggestion     string
	// cached is true only for an exact proof query reused from cache_dir.
	cached bool
}

// standalone returns the result with the complete query in `smtlib`, as in a report that
// leaves the process.
pub fn (result CheckResult) standalone() CheckResult {
	return CheckResult{
		...result
		obligation: Obligation{
			...result.obligation
			smtlib:      result.obligation.query()
			logic:       ''
			definitions: []
		}
	}
}

// Solver reuses solver identity work across obligations in one verification run.
// Keep the solver installation stable for its lifetime. Observable executable or
// environment changes invalidate its identity; a new session always rehashes bytes.
pub struct Solver {
	config     SolverConfig
	executable string
mut:
	cache_directory string
	cache_identity  string
	cache_snapshot  os.Stat
	cache_context   string
}

// solver_grace_seconds is how long a solver may outlive the watchdog of its verifier.
const solver_grace_seconds = 10

struct SolverOutput {
	stdout    string
	stderr    string
	exit_code int
	timed_out bool
}

// check evaluates an obligation using the selected solver. Proof obligations require
// a successful, exact `unsat` response; precondition satisfiability requires `sat`.
// Resource exhaustion and emergency watchdog timeouts remain unknown.
// This result is conditional on Obligation.dependencies: callers must first prove
// every obligation of those functions. check does not enforce dependency order.
// The solver's answer and any explicitly enabled local cache are trusted; no
// independent proof-certificate checker is run.
pub fn check(obligation &Obligation, config SolverConfig) !CheckResult {
	mut solver := new_solver(config)!
	return solver.check(obligation)
}

// new_solver validates the executable and limits for a reusable verification session.
// Proof-cache identity is initialized lazily.
pub fn new_solver(config SolverConfig) !Solver {
	if config.timeout_ms < 1 || config.timeout_ms > 3_600_000 {
		return error('solver timeout must be between 1 and 3600000 milliseconds')
	}
	if config.resource_limit < 1 || config.resource_limit > u64(4294967295) {
		return error('solver resource limit must be between 1 and 4294967295')
	}
	name := if config.executable == '' { config.kind.str() } else { config.executable }
	label := if config.kind == .z3 { 'Z3' } else { 'cvc5' }
	executable := os.find_abs_path_of_executable(name) or {
		return error('cannot find ${label} executable `${name}`: ${err}')
	}
	if !os.is_file(executable) || !os.is_executable(executable) {
		return error('cannot find ${label} executable `${name}`: expected an executable file')
	}
	return Solver{ config: config, executable: executable }
}

// check evaluates an obligation with the session's configuration and proof cache.
// As with the free check function, callers must enforce Obligation.dependencies.
pub fn (mut solver Solver) check(obligation &Obligation) !CheckResult {
	if obligation.open_hole {
		open := CheckResult{ obligation: obligation, status: .unknown, detail: 'open proof hole' }
		if !solver.config.suggest || obligation.candidate == '' { return open }
		mut probe := Solver{ executable: solver.executable, config: SolverConfig{ ...solver.config, cache_dir: '', suggest: false } }
		answer := probe.check(Obligation{ ...obligation, open_hole: false }) or { return open }
		if answer.status == .proved {
			return CheckResult{ ...open, suggestion: obligation.candidate }
		}
		return CheckResult{ ...open, detail: 'open proof hole: ' + answer.detail, counterexample: answer.counterexample }
	}
	mut result := solver.solve(obligation)!
	if solver.config.suggest && result.status != .proved && obligation.candidate != '' {
		result = CheckResult{ ...result, suggestion: obligation.candidate }
	}
	return result
}

fn (mut solver Solver) solve(obligation &Obligation) !CheckResult {
	if solver.executable == '' { return error('create a verification solver with new_solver') }
	config := solver.config
	executable := solver.executable
	query := solver_query(obligation.query(), config)
	cache := if config.cache_dir != '' && (obligation.kind == .proof || config.incremental) {
		record := solver.proof_cache(query)!
		if obligation.kind == .proof { record } else { record.feasibility() }
	} else {
		ProofCache{}
	}
	if cache.contains_proof() {
		return CheckResult{
			obligation: obligation
			status:     .proved
			cached:     true
			detail:     'reused an exact query from the trusted local proof cache'
		}
	}
	// Z3 explains an unknown answer in the same run; cvc5 rejects the question
	// after any other answer.
	explained := config.kind == .z3
	full := run_solver(executable, if explained {
		query + '(get-info :reason-unknown)\n'
	} else {
		query
	}, config)!
	output := if explained && !full.timed_out { without_reason(full)! } else { full }
	if output.timed_out {
		return CheckResult{
			obligation: obligation
			detail:     'solver emergency watchdog timed out after ${config.timeout_ms} ms'
		}
	}
	status := parse_solver_status(output)!
	if status == .unknown {
		return CheckResult{
			obligation: obligation
			detail:     if explained {
				unknown_detail(full, config)
			} else {
				solver_unknown_detail(executable, query, config)
			}
		}
	}
	if obligation.kind == .precondition_satisfiable {
		// parse_solver_status uses .disproved for SAT.
		if status == .disproved { cache.store_proof(executable) or {} }
		return CheckResult{
			obligation: obligation
			status:     if status == .disproved { .proved } else { .disproved }
			detail:     if status == .proved {
				"unsatisfiable requires clauses: no input can satisfy this function's preconditions"
			} else {
				''
			}
		}
	}
	if status == .proved {
		// Do not publish if observable installation/environment changes occurred
		// while the query was running. Fresh sessions always recompute identity.
		cache.store_proof(executable) or {}
		return CheckResult{
			obligation: obligation
			status:     .proved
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
	model := model_values(model_output, obligation.inputs) or {
		return CheckResult{
			obligation: obligation
			status:     .disproved
			detail:     'a counterexample exists; could not read its values: ${err}'
		}
	}
	return CheckResult{
		obligation:     obligation
		status:         .disproved
		detail:         format_model(model)
		counterexample: model
	}
}

fn solver_query(smtlib string, config SolverConfig) string {
	// These work budgets avoid load-dependent solver timeouts. The process still
	// has an external watchdog for bugs or operations with sparse resource checks.
	limit := if config.kind == .z3 { '(set-option :rlimit ${config.resource_limit})\n' } else { '' }
	return '(set-option :print-success false)\n(set-option :produce-models true)\n${limit}${smtlib}\n'
}

// solver_arguments returns the options for one query. Their time limit is above that of
// the watchdog, which decides every result. It only ends a solver whose verifier was
// killed, and which would otherwise run and take memory without a limit.
fn solver_arguments(path string, config SolverConfig) []string {
	seconds := (config.timeout_ms + 999) / 1000 + solver_grace_seconds
	return match config.kind {
		.z3 {
			['-smt2', path, '-T:${seconds}']
		}
		.cvc5 {
			['--lang=smt2', '--rlimit-per=${config.resource_limit}', '--tlimit=${seconds * 1000}',
				path]
		}
	}
}

// without_reason checks that only a reason follows the answer, and removes it, so
// that the answer has to be exactly one word like that of any other solver.
fn without_reason(output SolverOutput) !SolverOutput {
	validate_solver_exit(output)!
	response := output.stdout.trim_space()
	if !response.contains('\n') { return output }
	reason := response.all_after('\n').trim_space()
	if !reason.starts_with('(:reason-unknown ') || !reason.ends_with(')') || reason.contains('\n') {
		return error('unexpected solver response: ${response}')
	}
	return SolverOutput{
		...output
		stdout: response.all_before('\n')
	}
}

fn solver_unknown_detail(executable string, query string, config SolverConfig) string {
	// reason-unknown is only valid after unknown in cvc5. Replaying a bounded
	// query here preserves the exact, single-answer proof protocol above.
	output := run_solver(executable, query + '(get-info :reason-unknown)\n', config) or {
		return 'solver returned unknown; could not retrieve its reason: ${err}'
	}
	if output.timed_out {
		return 'solver returned unknown; retrieving its reason hit the emergency watchdog'
	}
	return unknown_detail(output, config)
}

// unknown_detail describes an unknown answer that its reason follows.
fn unknown_detail(output SolverOutput, config SolverConfig) string {
	reason := parse_unknown_reason(output) or {
		return 'solver returned unknown; could not read its reason: ${err}'
	}
	if reason in ['resourceout', 'max. resource limit exceeded', 'resource limit exceeded'] {
		return 'solver resource limit exhausted (${config.resource_limit} ${config.kind} resource units)'
	}
	return 'solver returned unknown: ${reason}'
}

fn parse_unknown_reason(output SolverOutput) !string {
	validate_solver_exit(output)!
	response := output.stdout.trim_space()
	if !response.starts_with('unknown\n') && !response.starts_with('unknown\r\n') {
		return error('expected unknown before its explanation')
	}
	info := response.all_after('\n').trim_space()
	if !info.starts_with('(:reason-unknown ') || !info.ends_with(')') {
		return error('malformed reason-unknown response')
	}
	mut reason := info['(:reason-unknown '.len..info.len - 1].trim_space()
	if reason.starts_with('"') && reason.ends_with('"') && reason.len >= 2 {
		reason = reason[1..reason.len - 1]
	} else if reason.contains_any(' \t') {
		return error('malformed reason-unknown value')
	}
	if reason == '' || reason.contains_any('()"\r\n') {
		return error('malformed reason-unknown value')
	}
	return reason
}

fn run_solver(executable string, query string, config SolverConfig) !SolverOutput {
	// The process id keeps parallel runs apart, and the thread id the solvers of
	// one run: a thread uses its directory for one query at a time.
	directory := os.join_path(os.temp_dir(), 'v_verify_${os.getpid()}_${sync.thread_id()}_${time.sys_mono_now()}')
	os.mkdir(directory, mode: 0o700)!
	defer {
		os.rmdir_all(directory) or {}
	}
	path := os.join_path(directory, 'query.smt2')
	os.write_file(path, query)!
	return run_solver_process(executable, solver_arguments(path, config), config)
}

fn run_solver_process(executable string, arguments []string, config SolverConfig) !SolverOutput {
	mut process := os.new_process(executable)
	process.set_args(arguments)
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
	return format_model(model_values(output, inputs)!)
}

fn format_model(model []ModelValue) string {
	return 'counterexample:\n' + model.map('  ${it.name} = ${it.value} (${it.type_name})').join('\n')
}

fn model_values(output SolverOutput, inputs []Input) ![]ModelValue {
	validate_solver_exit(output)!
	// Solvers on Windows end their lines with CRLF, and `fields` splits only on
	// space, tab and `\n`, so `sat\r` never matches `sat`. Every CR becomes a
	// space: deleting a lone CR would join `#x0000\r0000` into one valid value.
	stdout := output.stdout.replace('\r', ' ')
	// Generated parameter symbols and scalar model values contain no quoted atoms.
	mut reader := ModelReader{
		tokens: stdout.replace('(', ' ( ').replace(')', ' ) ').fields()
	}
	reader.expect('sat')!
	reader.expect('(')!
	mut values := []ModelValue{}
	for input in inputs {
		reader.expect('(')!
		reader.expect(input.symbol)!
		value := reader.scalar(input.type_name)!
		reader.expect(')')!
		values << ModelValue{input.name, input.symbol, input.type_name, value}
	}
	reader.expect(')')!
	if reader.index != reader.tokens.len {
		return error('unexpected trailing solver output')
	}
	return values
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
		'int', 'uint', 'isize', 'usize' { bits }
		'i8', 'u8' { 8 }
		'i16', 'u16' { 16 }
		'i32', 'u32', 'f32' { 32 }
		'i64', 'u64', 'f64' { 64 }
		else { return error('unsupported model type `${type_name}`') }
	}
	if bits != expected_bits || (type_name in ['int', 'uint', 'isize', 'usize'] && bits !in [
		32,
		64,
	]) {
		return error('incorrect bit-vector width for `${type_name}`')
	}
	if type_name == 'f32' { return '${math.f32_from_bits(u32(value))} [0x${value:08x}]' }
	if type_name == 'f64' { return '${math.f64_from_bits(value)} [0x${value:016x}]' }
	if type_name.starts_with('i') && (value & (u64(1) << (bits - 1))) != 0 {
		if bits == 64 {
			return i64(value).str()
		}
		return (i64(value) - (i64(1) << bits)).str()
	}
	return value.str()
}
