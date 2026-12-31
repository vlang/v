// Copyright (c) 2019-2026 Alexander Medvednikov. All rights reserved.
// Use of this source code is governed by an MIT license
// that can be found in the LICENSE file.
module main

import flag
import crypto.sha256
import json2
import os
import runtime
import strings
import time
import v.verify

fn main() {
	exit(run_verification(os.args[1..]))
}

fn run_verification(args []string) int {
	mut report := &VerificationReport{}
	code := verify_args(args, mut report)
	if report.agent {
		report.exit_code = code
		report.result = match code {
			0 {
				if report.skipped > 0 { 'partial' } else { 'proved' }
			}
			1 { 'unproved' }
			3 { 'incomplete' }
			else { 'invalid' }
		}
		println(json2.encode(report))
	}
	return code
}

fn verify_args(args []string, mut report VerificationReport) int {
	mut fp := flag.new_flag_parser(args)
	fp.application('v verify')
	fp.description('Experimental formal verification of contracts, assertions and arithmetic safety in V.\nUses Z3 or cvc5. See `v help verify` for the supported language and proof scope.')
	fp.usage_example('[options] file.v|directory [...]')
	build := fp.string('build', 0, '', 'build a new executable from the checked snapshot after a complete proof run')
	repair := fp.string('repair', 0, '', 'write a verified copy with proof-hole and loop repairs to a new V file')
	infer_contracts := fp.bool('infer-contracts', 0, false, 'preview checked contract edits for --only NAME')
	report.preserve_contracts = fp.bool('preserve-contracts', 0, false, 'check input and result contract compatibility with --against')
	report.against = fp.string('against', 0, '', 'compare --only NAME with its implementation in a previous source file')
	report.agent = fp.bool('agent', 0, false, 'return a JSON proof report with unresolved goals and their context')
	emit_certificate := fp.string('emit-certificate', 0, '', 'write a certificate for finite proofs or bitwise equivalence')
	check_certificate := fp.string('check-certificate', 0, '', 'check a certificate against the source without a solver')
	baseline := fp.string('baseline', 0, '', 'compare proof queries with a prior --agent report')
	report.equivalent = fp.string('equivalent', 0, '', 'compare the function selected with --only against this scalar reference')
	report.only = fp.string('only', 0, '', 'verify one exact function name and its dependencies')
	solver_kind_name := fp.string('solver-kind', 0, 'z3', 'solver backend: z3 or cvc5')
	solver_override := fp.string('solver', 0, '', 'path to the selected solver executable')
	timeout := fp.int('timeout-ms', 0, 60000, 'emergency wall-clock watchdog per solver invocation')
	resource_limit := fp.int('resource-limit', 0, 1_000_000, 'deterministic solver work budget per query')
	jobs_option := fp.int('jobs', 0, 0, 'solver processes to run at once; 0 uses every CPU, or VJOBS')
	incremental := fp.string('incremental', 0, '', 'reuse exact proved queries and feasible preconditions in a trusted directory')
	require := fp.string('require', 0, '', 'comma-separated guarantees for the selection and all dependencies')
	emit_tests := fp.string('emit-tests', 0, '', 'write executable scalar counterexamples to a new sibling _test.v file')
	cache_dir := fp.string('cache-dir', 0, '', 'trusted local directory for caching proved exact queries')
	check_c_backend := fp.bool('check-c-backend', 0, false, 'compare a single unsigned expression function with the emitted C')
	_ = fp.bool('experimental-ranges', 0, false, 'accepted for compatibility, ranges are enabled by default')
	allow_skips := fp.bool('allow-skips', 0, false, 'allow success for partial coverage when at least one function was checked')
	emit_smt := fp.string('emit-smt', 0, '', 'also save proof queries to a new SMT-LIB file')
	files := fp.finalize() or {
		return report.invalid('${err}')
	}
	solver_kind := match solver_kind_name {
		'z3' { verify.SolverKind.z3 }
		'cvc5' { verify.SolverKind.cvc5 }
		else {
			return report.invalid('--solver-kind must be z3 or cvc5, got `${solver_kind_name}`')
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
		if report.agent { return report.invalid('expected a file or directory') }
		eprintln(fp.usage())
		return 2
	}
	if jobs_option < 0 || jobs_option > 1024 {
		return report.invalid('--jobs must be between 0 and 1024')
	}
	jobs := if jobs_option == 0 { runtime.nr_jobs() } else { jobs_option }
	if timeout < 1 || timeout > 3_600_000 {
		return report.invalid('--timeout-ms must be between 1 and 3600000')
	}
	if resource_limit < 1 || u64(resource_limit) > 4_294_967_295 {
		return report.invalid('--resource-limit must be between 1 and 4294967295')
	}
	if emit_smt != '' && os.exists(emit_smt) {
		return report.invalid('refusing to overwrite `${emit_smt}`')
	}
	for name in ['only', 'equivalent', 'repair', 'against', 'build', 'baseline', 'incremental',
		'require', 'emit-tests', 'emit-certificate', 'check-certificate'] {
		if args.contains('--${name}=') || args.contains('--${name}') && args.contains('') {
			return report.invalid('--${name} requires a nonempty value')
		}
	}
	if incremental != '' && cache_dir != '' {
		return report.invalid('choose either --incremental or --cache-dir')
	}
	if require != '' {
		report.requirements = require.split(',').map(it.trim_space())
	}
	if emit_tests != '' {
		if !emit_tests.ends_with('_test.v') || os.exists(emit_tests) || files.len != 1
			|| os.is_dir(files[0]) || os.real_path(os.dir(emit_tests)) != os.real_path(os.dir(files[0]))
			|| emit_tests in [emit_smt, build] || check_certificate != '' || emit_certificate != '' {
			return report.invalid('--emit-tests requires one source and a new sibling _test.v path without certificates')
		}
		report.collect_tests = true
	}
	certifying := emit_certificate != '' || check_certificate != ''
	if certifying {
		if allow_skips || build != ''
			|| check_c_backend || (emit_certificate != '' && check_certificate != '') {
			return report.invalid('choose one certificate option without partial checks, backend checks or builds')
		}
		if emit_certificate != '' && (os.exists(emit_certificate) || emit_certificate == emit_smt) {
			return report.invalid('expected a fresh certificate output path')
		}
	}
	if repair != '' || infer_contracts || report.against != '' {
		if files.len != 1 || os.is_dir(files[0]) || build != '' || check_c_backend || allow_skips
			|| certifying || emit_tests != '' || report.equivalent != '' {
			return report.invalid('repair, inference and version comparison require one file without builds, skips, certificates, test output or other comparisons')
		}
		if repair != '' {
			if infer_contracts || report.against != '' || report.only != '' || os.exists(repair)
				|| !repair.ends_with('.v') || repair.ends_with('_test.v') || repair == emit_smt {
				return report.invalid('--repair requires a new .v output and the whole file without --against or --infer-contracts')
			}
		} else if report.only == '' || (infer_contracts && report.against != '') {
			return report.invalid('choose --against or --infer-contracts with --only NAME')
		}
	}
	if baseline != '' && !report.agent {
		return report.invalid('--baseline requires --agent')
	}
	if build != '' && (report.only != '' || allow_skips || check_c_backend || files.len != 1 || os.exists(build)) {
		return report.invalid('--build needs a new output path and one complete selection without --only, --allow-skips or --check-c-backend')
	}
	if report.only != '' && check_c_backend {
		return report.invalid('--only cannot be used with --check-c-backend')
	}
	project := load_verification_project(files) or {
		return report.invalid('${err}')
	}
	mut previous := []verify.SourceFile{}
	if report.against != '' {
		if !os.is_file(report.against) {
			return report.invalid('--against requires a previous source file')
		}
		old := load_verification_project([report.against]) or { return report.invalid(err.msg()) }
		check_project_sources(old) or { return report.invalid(err.msg()) }
		previous = old.sources.clone()
		if !report.agent { println('comparing `${report.only}` against `${report.against}`') }
	}
	report.collect_repairs = repair != ''
	program := verify.generate_selected(project.sources, int(sizeof(int)) * 8,
		against:            previous
		preserve_contracts: report.preserve_contracts
		infer_contracts:    infer_contracts
		only:               report.only
		equivalent:         report.equivalent
		with_context:       report.agent || report.collect_repairs
		requirements:       report.requirements
		replay:             report.collect_tests
	) or {
		return report.invalid('${err}')
	}
	report.functions_checked = program.functions
	report.checked_names = program.checked_names
	report.abstract_callers = program.abstract_callers
	if build != '' && program.abstract_callers.len > 0 {
		return report.invalid('--build cannot verify calls with unseen effects in ${program.abstract_callers.join(', ')}')
	}
	report.skipped = program.skipped.len
	report.omissions = program.skipped
	if !report.agent {
		if report.equivalent != '' { println('comparing with reference `${report.equivalent}`') }
		if report.only != '' { println('selected `${report.only}` and its dependencies only') }
		for skipped in program.skipped {
			eprintln('${skipped.file}:${skipped.line}:${skipped.column}: skipped `${skipped.function_name}`: ${skipped.reason}')
		}
	}
	if program.selected_functions == 0 {
		if report.agent { return 3 }
		eprintln('0 functions checked from the selection; ${program.skipped.len} skipped; verification is incomplete')
		return 3
	}
	check_project_sources(project) or {
		return report.invalid('${err}')
	}
	mut obligations := program.obligations.clone()
	if check_c_backend {
		inputs := project.inputs()
		if inputs.len != 1 || program.skipped.len != 0 {
			return report.invalid('--check-c-backend requires a single source file with no skips')
		}
		input := inputs[0]
		translation := verify.prepare_c_translation(input.file, input.source) or {
			return report.invalid('${err}')
		}
		emitted := compile_project_snapshot(project, translation.function_name, '') or {
			return report.invalid('${err}')
		}
		goal := translation.obligation(emitted) or {
			return report.invalid('${err}')
		}
		obligations << &goal
	}
	mut certificate := ''
	if certifying {
		inputs := project.inputs()
		if inputs.len != 1 || program.skipped.len != 0 || program.abstract_callers.len > 0
			|| obligations.len == 0 || obligations.any(it.open_hole) {
			return report.invalid('certificates require one file with closed, fully modeled goals')
		}
		if check_certificate != '' {
			certificate = report.certificate(inputs[0], obligations) or {
				return report.invalid(err.msg())
			}
			// Compare canonical bytes. Never interpret instructions or expressions from a certificate.
			if os.file_size(check_certificate) != u64(certificate.len) {
				return report.invalid('missing or mismatched certificate')
			}
			content := os.read_file(check_certificate) or { return report.invalid(err.msg()) }
			if content != certificate {
				return report.invalid('certificate does not match the source')
			}
		}
	}
	functions := program.functions
	if report.agent {
		report.index_queries(obligations, baseline) or { return report.invalid(err.msg()) }
	}
	if emit_smt != '' {
		write_proof_file(emit_smt, smt_queries(obligations)) or {
			return report.invalid('cannot write `${emit_smt}`: ${err}')
		}
	}
	config := verify.SolverConfig{
		kind:           solver_kind
		executable:     solver
		timeout_ms:     timeout
		resource_limit: u64(resource_limit)
		cache_dir:      if incremental != '' { incremental } else { cache_dir }
		incremental:    incremental != ''
		suggest:        report.agent || report.collect_repairs
	}

	if check_certificate != '' {
		report.certificate_checked = true
		for goal in obligations {
			report.report(verify.CheckResult{ obligation: goal, status: .proved })
		}
		if !report.agent { println('checked certificate without a solver') }
	} else {
		verify.check_all(obligations, config, jobs, fn [mut report] (result verify.CheckResult) {
			report.report(result)
		}) or {
			return report.invalid('${err}')
		}
	}
	if !report.agent {
		println('${report.proved} proved, ${report.disproved} disproved, ${report.unknown} unknown; ${functions} functions checked; ${program.skipped.len} skipped; ${report.cached} cached')
	}
	if repair != '' || infer_contracts {
		if infer_contracts { report.edits = program.contracts.clone() }
		if report.edits.len == 0 {
			if !report.agent { println('no applicable edits') }
		} else {
			report.validate_edits(project, config, jobs, repair) or { return report.invalid(err.msg()) }
		}
	}
	if report.test_cases.len > 0 {
		content := 'module ${report.test_module}\n\n' + report.test_cases.join('\n')
		write_proof_file(emit_tests, content) or { return report.invalid(err.msg()) }
		report.tests_written = emit_tests
		if !report.agent {
			println('wrote ${report.test_cases.len} regression tests to `${emit_tests}`')
		}
	} else if report.collect_tests && report.disproved > 0 && !report.agent {
		eprintln('no executable scalar counterexamples to write')
	}
	if report.disproved + report.unknown > 0 { return 1 }
	if program.skipped.len > 0 && (!allow_skips || program.requires_coverage) { return 3 }
	if emit_certificate != '' {
		input := project.inputs()[0]
		certificate = report.certificate(input, obligations) or {
			return report.invalid(err.msg())
		}
		write_proof_file(emit_certificate, certificate) or { return report.invalid(err.msg()) }
		report.certificate_written = emit_certificate
		if !report.agent { println('wrote certificate to `${emit_certificate}`') }
	}
	if build != '' {
		compile_project_snapshot(project, '', build) or { return report.invalid(err.msg()) }
		report.built = build
		if !report.agent { println('built `${build}` from the checked snapshot') }
	}
	return 0
}

fn (report &VerificationReport) certificate(input verify.SourceFile, goals []&verify.Obligation) !string {
	if report.equivalent != '' && report.functions_checked == 2 && goals.len == 1
		&& goals[0].kind == .proof && goals[0].function_name == report.only {
		if table := verify.bitwise_certificate(input.file, input.source, report.only, report.equivalent) {
			return table
		}
	}
	return verify.finite_certificate(input.source, goals)
}

@[heap]
struct VerificationReport {
mut:
	agent               bool
	against             string
	preserve_contracts  bool
	collect_repairs     bool @[skip]
	edits               []verify.SourceEdit
	edits_verified      bool
	repair_written      string
	edit_error          string
	requirements        []string
	collect_tests       bool     @[skip]
	test_cases          []string @[skip]
	test_module         string   @[skip]
	tests_written       string
	reused_functions    []string
	rechecked_functions []string
	certificate_checked bool
	certificate_written string
	only                string
	equivalent          string
	exit_code           int
	result              string
	message             string
	functions_checked   int
	checked_names       []string
	query_hashes        map[string]string
	changed_queries     []string
	removed_functions   []string
	abstract_callers    []string
	built               string
	skipped             int
	omissions           []verify.SkippedFunction
	goals               []verify.CheckResult
	proved              int
	disproved           int
	unknown             int
	cached              int
}

// Only compare proof tasks. A previous report must never authorize a cached
// answer or change which obligations are checked.
fn (mut report VerificationReport) index_queries(goals []&verify.Obligation, baseline string) ! {
	mut by_function := map[string][]string{}
	for goal in goals {
		key := '${goal.kind}:${goal.open_hole}:${goal.dependencies.join(',')}:'
		by_function[goal.function_name] << sha256.hexhash(key + goal.query())
	}
	for name in report.checked_names {
		report.query_hashes[name] = sha256.hexhash(by_function[name].join(''))
	}
	if baseline == '' { return }
	previous := json2.decode[QueryIndex](os.read_file(baseline)!)!
	if !previous.agent || previous.query_hashes.len == 0 {
		return error('--baseline requires a previous agent report with a query index')
	}
	for name in report.checked_names {
		if previous.query_hashes[name] != report.query_hashes[name] {
			report.changed_queries << name
		}
	}
	for name in previous.query_hashes.keys() {
		if name !in report.query_hashes { report.removed_functions << name }
	}
	report.removed_functions.sort()
}

struct QueryIndex {
	agent        bool
	query_hashes map[string]string
}

fn (mut c VerificationReport) invalid(message string) int {
	c.message = message
	if !c.agent { eprintln('v verify: ${message}') }
	return 2
}

// report prints and counts one result.
fn (mut c VerificationReport) report(result verify.CheckResult) {
	obligation := result.obligation
	name := obligation.function_name
	if (c.agent || c.collect_repairs) && result.suggestion != '' && obligation.edit.kind != ''
		&& !c.edits.any(it.file == obligation.edit.file && it.start == obligation.edit.start) {
		c.edits << obligation.edit
	}
	if c.agent && !c.certificate_checked {
		if !result.cached && name !in c.rechecked_functions {
			c.rechecked_functions << name
			c.reused_functions = c.reused_functions.filter(it != name)
		} else if result.cached && name !in c.rechecked_functions && name !in c.reused_functions {
			c.reused_functions << name
		}
	}
	location := '${obligation.file}:${obligation.line}:${obligation.column}'
	description := obligation.description.replace('\n', ' ').replace('\r', ' ')
	match result.status {
		.proved {
			c.proved++
			if result.cached { c.cached++ }
			suffix := if result.cached { ' (cached)' } else { '' }
			if !c.agent {
				println('${location}: proved ${description} in `${obligation.function_name}`${suffix}')
			}
		}
		.disproved {
			c.disproved++
			if c.collect_tests {
				if statement := result.replay_statement() {
					c.test_module = obligation.replay_module
					c.test_cases << 'fn test_verify_${name}_${c.disproved}() {\n\t${statement}\n}\n'
				}
			}
			if c.agent {
				c.goals << result.standalone()
				return
			}
			eprintln('${location}: ${description} can fail in `${obligation.function_name}`')
			eprintln('  ${result.detail}')
		}
		.unknown {
			c.unknown++
			if c.agent {
				c.goals << result.standalone()
				return
			}
			eprintln('${location}: ${description} not proved in `${obligation.function_name}`')
			eprintln('  ${result.detail}')
		}
	}
}

fn write_proof_file(path string, content string) ! {
	// Check again atomically: a file may have appeared during type checking.
	mut output := os.open_file(path, 'wx')!
	defer {
		output.close()
	}
	if output.write_string(content)! != content.len {
		return error('incomplete proof output')
	}
}

fn compile_snapshot(snapshot string, directory string, search_paths []string, source_paths map[string]string, backend_function string, executable string) !string {
	mut checker_args := ['-b', 'c', '-shared', '-no-skip-unused']
	if executable != '' {
		checker_args = ['-b', 'c', '-o', executable]
	} else if backend_function == '' {
		checker_args << '-check'
	} else {
		// Request only the function text on stdout. Stop at the C source
		// stage so no user binary is linked or run.
		checker_args << ['-printfn', 'main__${backend_function}', '-o',
			os.join_path(directory, 'backend.c')]
	}
	if search_paths.len > 0 { checker_args << ['-path', search_paths.join('|')] }
	checker_args << snapshot
	code, output, emitted := run_compiler(checker_args, directory, backend_function != '')!
	if code != 0 {
		mut replacements := []string{}
		for path, original in source_paths {
			relative := os.path_rel(directory, path) or { path }
			replacements << [path, original, relative, original]
		}
		diagnostic := output.trim_space().replace_each(replacements)
		if executable != '' { return error('build failed:\n${diagnostic}') }
		if backend_function != '' { return error('C emission failed:\n${diagnostic}') }
		return error('V type checking failed:\n${diagnostic}')
	}
	return emitted
}

// run_compiler runs the compiler in `directory` and returns its exit code, its
// output, and what it wrote to stdout when `keep_stdout` is set.
fn run_compiler(args []string, directory string, keep_stdout bool) !(int, string, string) {
	compiler := os.getenv_opt('VEXE') or { @VEXE }
	mut process := os.new_process(compiler)
	process.set_args(args)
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
	mut emitted := strings.new_builder(256)
	for {
		alive := process.is_alive()
		stdout := process.stdout_read()
		stderr := process.stderr_read()
		if keep_stdout { emitted.write_string(stdout) }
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
	return process.code, output.str(), emitted.str()
}

fn smt_queries(obligations []&verify.Obligation) string {
	mut output := strings.new_builder(1024)
	for obligation in obligations {
		if obligation.open_hole {
			output.writeln('; open proof hole: replay cannot complete verification')
		}
		output.writeln('(reset)')
		location := '${obligation.file}:${obligation.line}:${obligation.column}'.replace('\n', ' ').replace('\r', ' ')
		description := obligation.description.replace('\n', ' ').replace('\r', ' ')
		output.writeln('; ${location} ${obligation.function_name}: ${description}')
		expected := if obligation.kind == .precondition_satisfiable { 'sat' } else { 'unsat' }
		output.writeln('; expected: ${expected}; kind: ${obligation.kind}')
		output.writeln(obligation.query())
	}
	return output.str()
}
