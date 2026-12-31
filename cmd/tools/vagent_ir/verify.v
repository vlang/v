// Differential verification: compile the original and the candidate program, run
// both on a corpus of argument vectors and compare exit status and output.
//
// This is the last gate of the specialization loop. It does not prove
// equivalence; it finds counterexamples cheaply and keeps the ones it found.
module main

import crypto.sha256
import flag
import json2
import os
import strconv
import v.cmdexec

const certificate_schema = 'v.specialize.certificate/v2'
const case_timeout_ms = i64(30_000)

// TestCase is one invocation of the programs under test.
pub struct TestCase {
pub:
	args  []string
	stdin string
}

// CaseOutcome records both runs of one case.
pub struct CaseOutcome {
pub:
	args           []string
	stdin          string
	ok             bool
	original_out   string
	candidate_out  string
	original_code  int
	candidate_code int
}

// ContractOutcome records an optional `v verify` run on the candidate.
pub struct ContractOutcome {
pub:
	requested bool
	ok        bool
	exit_code int
	output    string
}

// VerifyOptions selects optional verification stages.
pub struct VerifyOptions {
pub:
	contracts bool
}

// RequestKey identifies one verification request by content.
pub struct RequestKey {
pub:
	fingerprint      string
	original_sha256  string
	candidate_sha256 string
	cases_sha256     string
}

// Certificate records the outcome of a verified request.
pub struct Certificate {
pub:
	schema           string
	tool             string
	fingerprint      string
	original_sha256  string
	candidate_sha256 string
	cases_sha256     string
	contracts        bool
	contracts_ok     bool
	passed           int
	failed           int
}

// Keep the CLI verdict identical for fresh and cached reports.
fn (cert Certificate) exit_code() int {
	if cert.failed > 0 {
		return 4
	}
	if cert.contracts && !cert.contracts_ok {
		return 3
	}
	return 0
}

// request_key hashes the two sources, corpus, contract option and compiler version.
fn request_key(original string, candidate string, cases []TestCase, options VerifyOptions) !RequestKey {
	original_sha := sha256.hexhash(os.read_file(original)!)
	candidate_sha := sha256.hexhash(os.read_file(candidate)!)
	cases_sha := sha256.hexhash(json2.encode(cases))
	contracts := if options.contracts { 'contracts' } else { 'none' }
	fingerprint := sha256.hexhash('${original_sha}\n${candidate_sha}\n${cases_sha}\n${contracts}\n${@VHASH}')
	return RequestKey{
		fingerprint:      fingerprint
		original_sha256:  original_sha
		candidate_sha256: candidate_sha
		cases_sha256:     cases_sha
	}
}

// certificate_from_report seals a report under a request key.
fn certificate_from_report(key RequestKey, report VerifyReport, options VerifyOptions) Certificate {
	return Certificate{
		schema:           certificate_schema
		tool:             'v agent_ir'
		fingerprint:      key.fingerprint
		original_sha256:  key.original_sha256
		candidate_sha256: key.candidate_sha256
		cases_sha256:     key.cases_sha256
		contracts:        options.contracts
		contracts_ok:     report.contracts.requested && report.contracts.ok
		passed:           report.passed
		failed:           report.failed
	}
}

// cache_lookup returns a stored certificate for `fingerprint`, if any.
fn cache_lookup(cache_dir string, fingerprint string) ?Certificate {
	path := os.join_path(cache_dir, '${fingerprint}.json')
	if !os.exists(path) {
		return none
	}
	text := os.read_file(path) or { return none }
	cert := json2.decode[Certificate](text) or { return none }
	if cert.schema != certificate_schema || cert.fingerprint != fingerprint {
		return none
	}
	return cert
}

// cache_store writes a certificate under its fingerprint.
fn cache_store(cache_dir string, cert Certificate) ! {
	os.mkdir_all(cache_dir)!
	os.write_file(os.join_path(cache_dir, '${cert.fingerprint}.json'), json2.encode(cert,
		prettify: true
	))!
}

// VerifyReport contains the machine-readable comparison results.
pub struct VerifyReport {
pub:
	original  string
	candidate string
	checked   bool
	contracts ContractOutcome
pub mut:
	cases  []CaseOutcome
	passed int
	failed int
}

// Drain output while the program runs, including cases with redirected stdin.
// A failed setup or timeout cannot count as a matching result.
fn run_program(exe string, args []string, stdin string) !os.Result {
	mut input_path := ''
	if stdin != '' {
		input_path = os.join_path(os.dir(exe), 'stdin.txt')
		os.write_file(input_path, stdin)!
	}
	defer {
		if input_path != '' {
			os.rm(input_path) or {}
		}
	}
	result, timed_out := cmdexec.run_merged_timed_with_stdin(exe, args, case_timeout_ms,
		input_path)
	if timed_out {
		return error('${exe} exceeded the ${case_timeout_ms} ms case timeout')
	}
	return result
}

// default_cases builds a deterministic boundary corpus: the empty invocation,
// single values, a few pairs and one stdin case.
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
	cases << TestCase{
		stdin: 'hello\n'
	}
	return cases
}

// load_cases reads a JSON array of test cases.
fn load_cases(path string) ![]TestCase {
	text := os.read_file(path)!
	return json2.decode[[]TestCase](text)!
}

// Lcg is a tiny deterministic generator, so a fuzz corpus can be replayed
// from its seed without depending on the rand module's stream.
struct Lcg {
mut:
	state u64
}

fn (mut r Lcg) next() u64 {
	r.state = r.state * 6364136223846793005 + 1442695040888963407
	return r.state
}

fn (mut r Lcg) pick(values []string) string {
	return values[int(r.next() % u64(values.len))]
}

// fuzz_cases builds `count` argument vectors from a fixed alphabet.
fn fuzz_cases(count int, seed u64) []TestCase {
	alphabet := ['', '0', '1', '-1', '/health', 'hello', 'x y', '999999']
	stdins := ['', 'hello\n', 'a\nb\n']
	mut rng := Lcg{
		state: seed + 1
	}
	mut cases := []TestCase{}
	for _ in 0 .. count {
		arg_count := int(rng.next() % 4)
		mut args := []string{}
		for _ in 0 .. arg_count {
			args << rng.pick(alphabet)
		}
		cases << TestCase{
			args:  args
			stdin: rng.pick(stdins)
		}
	}
	return cases
}

// mutate_cases derives new cases from seeds by deleting, duplicating or
// replacing one argument. It is deterministic and grows the corpus without a
// random generator.
fn mutate_cases(seeds []TestCase) []TestCase {
	replacements := ['', '0', '-1', '/health', 'mutated', 'x y']
	mut out := []TestCase{}
	for seed in seeds {
		if seed.args.len == 0 {
			out << TestCase{
				args:  ['mutated']
				stdin: seed.stdin
			}
			continue
		}
		for i in 0 .. seed.args.len {
			mut deleted := seed.args.clone()
			deleted.delete(i)
			out << TestCase{
				args:  deleted
				stdin: seed.stdin
			}
			mut duplicated := seed.args.clone()
			duplicated << seed.args[i]
			out << TestCase{
				args:  duplicated
				stdin: seed.stdin
			}
			for replacement in replacements {
				mut replaced := seed.args.clone()
				replaced[i] = replacement
				out << TestCase{
					args:  replaced
					stdin: seed.stdin
				}
			}
		}
	}
	return out
}

// values_for_type returns boundary argv values for a scalar V type, using the
// width of the type. Types it does not model yield one empty value.
fn values_for_type(typ string) []string {
	clean := typ.trim_space()
	if clean.starts_with('[]') || clean.starts_with('?') {
		return ['', 'a']
	}
	return match clean {
		'int' {
			['0', '1', '-1', '2147483647', '-2147483648']
		}
		'i64' {
			['0', '1', '-1', '9223372036854775807', '-9223372036854775808']
		}
		'i32' {
			['0', '1', '-1', '2147483647', '-2147483648']
		}
		'i16' {
			['0', '1', '-1', '32767', '-32768']
		}
		'i8' {
			['0', '1', '-1', '127', '-128']
		}
		'u64' {
			['0', '1', '18446744073709551615']
		}
		'u32' {
			['0', '1', '4294967295']
		}
		'u16' {
			['0', '1', '65535']
		}
		'u8' {
			['0', '1', '255']
		}
		'string' {
			['', 'a', '/health', 'hello world', '"', "'", 'x'.repeat(64)]
		}
		'bool' {
			['true', 'false']
		}
		'f32', 'f64' {
			['0.0', '1.5', '-1.0']
		}
		'rune' {
			['0', '65']
		}
		else {
			['']
		}
	}
}

// constant_seeds turns the IR's scalar constants into candidate values for `typ`.
fn constant_seeds(ir AgentIr, typ string) []string {
	mut seeds := []string{}
	is_string := typ.trim_space() == 'string'
	is_bool := typ.trim_space() == 'bool'
	is_number := typ.trim_space() in ['int', 'i64', 'i32', 'i16', 'i8', 'u64', 'u32', 'u16', 'u8',
		'f32', 'f64']
	for c in ir.constants {
		value := c.value
		if is_string && value.starts_with('"') {
			if decoded := strconv.unquote(value) {
				seeds << decoded
			}
		} else if is_string && value.len >= 2 && value[0] == `'` && value[value.len - 1] == `'` {
			seeds << value[1..value.len - 1]
		} else if is_bool && value in ['true', 'false'] {
			seeds << value
		} else if is_number {
			if _ := strconv.parse_int(value, 10, 64) {
				seeds << value
			}
		}
	}
	return seeds
}

// merged_values returns the type boundaries plus the IR constants, deduplicated.
fn merged_values(ir AgentIr, typ string) []string {
	mut values := values_for_type(typ)
	for seed in constant_seeds(ir, typ) {
		if seed !in values {
			values << seed
		}
	}
	return values
}

// add_unique_case appends a case unless an identical argument vector exists.
fn add_unique_case(mut seen map[string]bool, mut cases []TestCase, args []string, limit int) bool {
	key := args.join('\u0000')
	if key !in seen {
		seen[key] = true
		cases << TestCase{
			args: args
		}
	}
	return cases.len >= limit
}

// corpus_from_ir treats the target's parameters as positional argv and builds
// the cartesian product of their boundary values, capped at `limit`.
fn corpus_from_ir(ir_path string, limit int) ![]TestCase {
	text := os.read_file(ir_path)!
	ir := json2.decode[AgentIr](text)!
	if ir.target.params.len == 0 {
		return default_cases()
	}
	mut cases := []TestCase{}
	cases << TestCase{}
	for param in ir.target.params {
		values := merged_values(ir, param.typ)
		mut next := []TestCase{}
		for base in cases {
			for value in values {
				mut args := base.args.clone()
				args << value
				next << TestCase{
					args:  args
					stdin: base.stdin
				}
				if next.len >= limit {
					break
				}
			}
			if next.len >= limit {
				break
			}
		}
		cases = next.clone()
	}
	return cases
}

// pairwise_corpus_from_ir varies two parameters at a time, holding the rest at
// their first value. It keeps the corpus small when the full product explodes.
fn pairwise_corpus_from_ir(ir_path string, limit int) ![]TestCase {
	text := os.read_file(ir_path)!
	ir := json2.decode[AgentIr](text)!
	if ir.target.params.len == 0 {
		return default_cases()
	}
	mut value_sets := [][]string{}
	mut baseline := []string{}
	for param in ir.target.params {
		values := merged_values(ir, param.typ)
		value_sets << values
		baseline << values[0]
	}
	mut seen := map[string]bool{}
	mut cases := []TestCase{}
	if add_unique_case(mut seen, mut cases, baseline.clone(), limit) {
		return cases
	}
	for i in 0 .. value_sets.len {
		for j in i + 1 .. value_sets.len {
			for first in value_sets[i] {
				for second in value_sets[j] {
					mut args := baseline.clone()
					args[i] = first
					args[j] = second
					if add_unique_case(mut seen, mut cases, args, limit) {
						return cases
					}
				}
			}
		}
	}
	return cases
}

// verify_programs compiles both programs and compares them case by case.
fn verify_programs(original string, candidate string, cases []TestCase) !VerifyReport {
	return verify_programs_with_options(original, candidate, cases, VerifyOptions{})
}

// verify_contracts runs the existing V verifier on the candidate. An exit code
// of 3 means the verifier could not decide, and is not a success.
fn verify_contracts(candidate string) ContractOutcome {
	vexe := os.getenv_opt('VEXE') or { @VEXE }
	res := os.exec([vexe, 'verify', candidate])
	return ContractOutcome{
		requested: true
		ok:        res.exit_code == 0
		exit_code: res.exit_code
		output:    res.output
	}
}

// verify_programs_with_options adds the optional contract check.
fn verify_programs_with_options(original string, candidate string, cases []TestCase, options VerifyOptions) !VerifyReport {
	if cases.len == 0 {
		return error('verification requires at least one test case')
	}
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
	contracts := if options.contracts {
		verify_contracts(candidate)
	} else {
		ContractOutcome{}
	}
	mut report := VerifyReport{
		original:  original
		candidate: candidate
		checked:   true
		contracts: contracts
	}
	for tc in cases {
		original_run := run_program(original_exe, tc.args, tc.stdin)!
		candidate_run := run_program(candidate_exe, tc.args, tc.stdin)!
		ok := original_run.exit_code == candidate_run.exit_code
			&& original_run.output == candidate_run.output
		report.cases << CaseOutcome{
			args:           tc.args
			stdin:          tc.stdin
			ok:             ok
			original_out:   original_run.output
			candidate_out:  candidate_run.output
			original_code:  original_run.exit_code
			candidate_code: candidate_run.exit_code
		}
		if ok {
			report.passed++
		} else {
			report.failed++
		}
	}
	return report
}

// Check the destination before reading the IR or starting a rewrite server.
// same_file also catches symbolic and hard links to existing inputs.
fn validate_output_path(path string, inputs []string, require_output bool) ! {
	if path == '' {
		if require_output {
			return error('--verify requires --out')
		}
		return
	}
	for input in inputs {
		if input != '' && (path == input || (os.exists(path) && os.same_file(path, input)!)) {
			return error('output must differ from input file `${input}`')
		}
	}
}

fn write_certificate(path string, cert Certificate) {
	if path == '' {
		return
	}
	os.write_file(path, json2.encode(cert, prettify: true)) or {
		eprintln('verify: cannot write the certificate: ${err.msg()}')
		exit(1)
	}
}

// cmd_verify is the `v agent_ir verify` entry point.
fn cmd_verify(args []string) {
	mut fp := flag.new_flag_parser(args)
	fp.application('v agent_ir verify')
	fp.description('Compile and run two programs locally without isolation, then compare the results.')
	original := fp.string('original', 0, '', 'the original program')
	candidate := fp.string('candidate', 0, '', 'the specialized program')
	cases_path := fp.string('cases', 0, '', 'JSON array of {"args": [...], "stdin": "..."} cases')
	from_ir := fp.string('from-ir', 0, '', 'generate the corpus from an Agent IR file')
	pairwise := fp.bool('pairwise', 0, false, 'from the IR, vary two parameters at a time')
	fuzz := fp.int('fuzz', 0, 0, 'append this many deterministic random cases')
	seed := fp.int('seed', 0, 0, 'seed for --fuzz')
	do_mutate := fp.bool('mutate', 0, false, 'append mutated versions of every seed case')
	do_contracts := fp.bool('contracts', 0, false, 'also run v verify on the candidate')
	cache_dir := fp.string('cache-dir', 0, '', 'reuse certificates stored in this directory')
	cert_path := fp.string('certificate', 0, '', 'write the certificate here')
	json_output := fp.bool('json', 0, false, 'print the full report as JSON')
	fp.limit_free_args_to_at_least(0) or {}
	if original == '' || candidate == '' {
		eprintln('verify: --original and --candidate are required')
		exit(2)
	}
	validate_output_path(cert_path, [original, candidate, cases_path, from_ir], false) or {
		eprintln('verify: ${err.msg()}')
		exit(2)
	}
	mut cases := if cases_path != '' {
		load_cases(cases_path) or {
			eprintln('verify: cannot load cases: ${err.msg()}')
			exit(2)
		}
	} else if from_ir != '' {
		if pairwise {
			pairwise_corpus_from_ir(from_ir, 64) or {
				eprintln('verify: cannot build the pairwise corpus from IR: ${err.msg()}')
				exit(2)
			}
		} else {
			corpus_from_ir(from_ir, 64) or {
				eprintln('verify: cannot build the corpus from IR: ${err.msg()}')
				exit(2)
			}
		}
	} else {
		default_cases()
	}
	if fuzz > 0 {
		cases << fuzz_cases(fuzz, u64(seed))
	}
	if do_mutate {
		seeds := cases.clone()
		cases << mutate_cases(seeds)
	}
	options := VerifyOptions{
		contracts: do_contracts
	}
	key := request_key(original, candidate, cases, options) or {
		eprintln('verify: ${err.msg()}')
		exit(1)
	}
	if cache_dir != '' {
		if cert := cache_lookup(cache_dir, key.fingerprint) {
			write_certificate(cert_path, cert)
			if json_output {
				println(json2.encode(cert, prettify: true, escape_unicode: true))
			} else {
				println('verify: cache hit ${key.fingerprint}: ${cert.passed} passed, ${cert.failed} failed')
			}
			if cert.exit_code() != 0 {
				exit(cert.exit_code())
			}
			return
		}
	}
	report := verify_programs_with_options(original, candidate, cases, options) or {
		eprintln('verify: ${err.msg()}')
		exit(1)
	}
	cert := certificate_from_report(key, report, options)
	// A missing solver or inconclusive proof can be retried on a later run.
	if cache_dir != '' && (!cert.contracts || cert.contracts_ok) {
		cache_store(cache_dir, cert) or {
			eprintln('verify: cannot store the certificate: ${err.msg()}')
			exit(1)
		}
	}
	write_certificate(cert_path, cert)
	if json_output {
		println(json2.encode(report, prettify: true, escape_unicode: true))
	} else {
		println('verify: ${report.passed} passed, ${report.failed} failed')
		if report.contracts.requested {
			println('verify: contracts ${if report.contracts.ok {
				'proved'
			} else {
				'not proved (exit ${report.contracts.exit_code})'
			}}')
			if !report.contracts.ok && report.contracts.output.trim_space() != '' {
				println(report.contracts.output.trim_space())
			}
		}
		for outcome in report.cases {
			if outcome.ok {
				continue
			}
			stdin_note := if outcome.stdin != '' {
				' stdin=${outcome.stdin.trim_space()}'
			} else {
				''
			}
			println('  FAIL args=${outcome.args}${stdin_note}')
			println('    original (${outcome.original_code}): ${outcome.original_out.trim_space()}')
			println('    candidate (${outcome.candidate_code}): ${outcome.candidate_out.trim_space()}')
		}
	}
	if cert.exit_code() != 0 {
		exit(cert.exit_code())
	}
}
