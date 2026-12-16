// Verification sandbox: compile the original and the candidate program, run
// both on a corpus of argument vectors and compare exit status and output.
//
// This is the last gate of the specialization loop. It does not prove
// equivalence; it finds counterexamples cheaply and keeps the ones it found.
module main

import flag
import json2
import os

// TestCase is one invocation of the programs under test.
pub struct TestCase {
pub:
	args []string
}

// CaseOutcome records both runs of one case.
pub struct CaseOutcome {
pub:
	args           []string
	ok             bool
	original_out   string
	candidate_out  string
	original_code  int
	candidate_code int
}

// VerifyReport is the machine-readable result of the sandbox.
pub struct VerifyReport {
pub:
	original  string
	candidate string
	checked   bool
pub mut:
	cases  []CaseOutcome
	passed int
	failed int
}

// RunResult is the subset of a process result the sandbox compares.
struct RunResult {
	code   int
	output string
}

// run_program starts `exe` with `args` and returns its result.
fn run_program(exe string, args []string) RunResult {
	mut cmd := [exe]
	cmd << args
	res := os.exec(cmd)
	return RunResult{
		code:   res.exit_code
		output: res.output
	}
}

// default_cases builds a deterministic boundary corpus: the empty invocation,
// single values and a few pairs.
fn default_cases() []TestCase {
	values := ['', '0', '1', '-1', '/health', 'hello']
	mut cases := []TestCase{}
	cases << TestCase{}
	for value in values {
		cases << TestCase{
			args: [value]
		}
	}
	for first in values[..4] {
		for second in values[..3] {
			cases << TestCase{
				args: [first, second]
			}
		}
	}
	return cases
}

// load_cases reads a JSON array of test cases.
fn load_cases(path string) ![]TestCase {
	text := os.read_file(path)!
	return json2.decode[[]TestCase](text)!
}

// verify_programs compiles both programs and compares them case by case.
fn verify_programs(original string, candidate string, cases []TestCase) !VerifyReport {
	vexe := os.getenv_opt('VEXE') or { @VEXE }
	work := os.join_path(os.vtmp_dir(), 'vagent_verify_${os.getpid()}')
	os.mkdir_all(work)!
	defer {
		os.rmdir_all(work) or {}
	}
	original_exe := os.join_path(work, 'original.exe')
	candidate_exe := os.join_path(work, 'candidate.exe')
	original_build := os.exec([vexe, '-o', original_exe, original])
	if original_build.exit_code != 0 {
		return error('the original program does not compile:\n${original_build.output}')
	}
	check := os.exec([vexe, '-check', candidate])
	if check.exit_code != 0 {
		return error('the candidate does not type check:\n${check.output}')
	}
	candidate_build := os.exec([vexe, '-o', candidate_exe, candidate])
	if candidate_build.exit_code != 0 {
		return error('the candidate does not compile:\n${candidate_build.output}')
	}
	mut report := VerifyReport{
		original:  original
		candidate: candidate
		checked:   true
	}
	for tc in cases {
		original_run := run_program(original_exe, tc.args)
		candidate_run := run_program(candidate_exe, tc.args)
		ok := original_run.code == candidate_run.code
			&& original_run.output == candidate_run.output
		report.cases << CaseOutcome{
			args:           tc.args
			ok:             ok
			original_out:   original_run.output
			candidate_out:  candidate_run.output
			original_code:  original_run.code
			candidate_code: candidate_run.code
		}
		if ok {
			report.passed++
		} else {
			report.failed++
		}
	}
	return report
}

// cmd_verify is the `v agent_ir verify` entry point.
fn cmd_verify(args []string) {
	mut fp := flag.new_flag_parser(args)
	fp.application('v agent_ir verify')
	fp.description('Compile two programs and compare them on a corpus of argument vectors.')
	original := fp.string('original', 0, '', 'the original program')
	candidate := fp.string('candidate', 0, '', 'the specialized program')
	cases_path := fp.string('cases', 0, '', 'JSON array of {"args": [...]} cases')
	json_output := fp.bool('json', 0, false, 'print the full report as JSON')
	fp.limit_free_args_to_at_least(0) or {}
	if original == '' || candidate == '' {
		eprintln('verify: --original and --candidate are required')
		exit(2)
	}
	cases := if cases_path != '' {
		load_cases(cases_path) or {
			eprintln('verify: cannot load cases: ${err.msg()}')
			exit(2)
		}
	} else {
		default_cases()
	}
	report := verify_programs(original, candidate, cases) or {
		eprintln('verify: ${err.msg()}')
		exit(1)
	}
	if json_output {
		println(json2.encode(report, prettify: true, escape_unicode: true))
	} else {
		println('verify: ${report.passed} passed, ${report.failed} failed')
		for outcome in report.cases {
			if outcome.ok {
				continue
			}
			println('  FAIL args=${outcome.args}')
			println('    original (${outcome.original_code}): ${outcome.original_out.trim_space()}')
			println('    candidate (${outcome.candidate_code}): ${outcome.candidate_out.trim_space()}')
		}
	}
	if report.failed > 0 {
		exit(4)
	}
}
