module main

import json2
import os
import v.astjson
import v.flat

const fixture = os.join_path(os.real_path(os.dir(@FILE)), 'testdata', 'http_server.v')

// collect_fixture parses the fixture with the same path the tool uses.
fn collect_fixture() Collector {
	a := astjson.parse(fixture)
	mut c := Collector{}
	for raw_id in a.file_node_ids {
		collect(a, flat.NodeId(raw_id), mut c)
	}
	return c
}

fn test_collects_module_imports_and_constants() {
	c := collect_fixture()
	assert c.module_name == 'main'
	assert c.imports == ['strings']
	assert c.consts.len == 1
	assert c.consts[0].name == 'cfg'
	assert c.consts[0].value.contains('route: "/health"')
	assert c.consts[0].value.contains('limit: 1024')
}

fn test_call_graph_is_reachable_from_target() {
	c := collect_fixture()
	ir := build_ir(fixture, 'source', 'handle', c, CheckIr{}) or { panic(err) }
	assert ir.target.found
	assert ir.target.fn == 'main.handle'
	assert 'main.handle' in ir.reachable
	assert 'main.encode_health' in ir.reachable
	assert 'strings.repeat_string' in ir.reachable
	assert 'main.main' !in ir.reachable
	assert 'println' !in ir.reachable
	assert ir.imports.len == 1
	assert ir.imports[0].used
}

fn test_all_functions_are_reachable_without_a_target() {
	c := collect_fixture()
	ir := build_ir(fixture, 'source', '', c, CheckIr{}) or { panic(err) }
	assert ir.target.found == false
	assert 'main.main' in ir.reachable
	assert 'println' in ir.reachable
}

fn test_ir_source_counts_physical_lines() {
	for content, expected in {
		'':                               0
		'\n':                             1
		'module main\n\n':                2
		'fn main() {\n\tprintln(1)\n}\n': 3
		'fn main() {\n\tprintln(1)\n}':   3
		'fn main() {\r\n}\r\n':           2
	} {
		ir := build_ir('main.v', content, '', Collector{}, CheckIr{})!
		assert ir.source.lines == expected, content
	}
}

fn test_ir_is_deterministic() {
	c := collect_fixture()
	a := build_ir(fixture, 'source', 'handle', c, CheckIr{}) or { panic(err) }
	b := build_ir(fixture, 'source', 'handle', c, CheckIr{}) or { panic(err) }
	assert json2.encode(a, prettify: true, escape_unicode: true) == json2.encode(b,
		prettify:       true
		escape_unicode: true
	)
}

fn test_unknown_target_is_an_error() {
	c := collect_fixture()
	if _ := build_ir(fixture, 'source', 'missing_fn', c, CheckIr{}) {
		assert false
	} else {
		assert err.msg().contains('not found')
		assert err.msg().contains('main.handle')
	}
}

fn test_op_symbol() {
	assert op_symbol(.plus) == '+'
	assert op_symbol(.ne) == '!='
	assert op_symbol(.logical_and) == '&&'
	assert op_symbol(.left_shift) == '<<'
}

const arg_printer_source = 'module main

import os

fn main() {
	println(os.args[1..].join(","))
}
'

// write_program writes a throwaway V program and returns its path.
fn write_program(file_name string, source string) string {
	dir := os.join_path(os.vtmp_dir(), 'vagent_verify_test_${os.getpid()}')
	os.mkdir_all(dir) or { panic(err) }
	path := os.join_path(dir, file_name)
	os.write_file(path, source) or { panic(err) }
	return path
}

fn test_verify_accepts_equivalent_programs() {
	original := write_program('original.v', arg_printer_source)
	candidate := write_program('candidate.v', arg_printer_source)
	report := verify_programs(original, candidate, [TestCase{}, TestCase{
		args: ['a', 'b']
	}]) or {
		panic(err)
	}
	assert report.failed == 0
	assert report.passed == 2
	assert report.cases.len == 2
}

fn test_verify_reports_a_counterexample() {
	original := write_program('original2.v', arg_printer_source)
	candidate := write_program('candidate2.v', 'module main\n\nfn main() {\n\tprintln("nope")\n}\n')
	report := verify_programs(original, candidate, [TestCase{}, TestCase{
		args: ['a']
	}]) or {
		panic(err)
	}
	assert report.passed == 0
	assert report.failed == 2
	for outcome in report.cases {
		assert !outcome.ok
	}
}

fn test_default_cases_are_deterministic() {
	assert default_cases() == default_cases()
	assert default_cases().len > 10
}

const typed_fixture = os.join_path(os.real_path(os.dir(@FILE)), 'testdata', 'typed.v')

fn typed_ir() AgentIr {
	a := astjson.parse(typed_fixture)
	mut c := Collector{}
	for raw_id in a.file_node_ids {
		collect(a, flat.NodeId(raw_id), mut c)
	}
	return build_ir(typed_fixture, 'source', 'route', c, CheckIr{}) or { panic(err) }
}

fn test_target_parameters_are_in_the_ir() {
	ir := typed_ir()
	assert ir.target.params.len == 2
	assert ir.target.params[0].name == 'code'
	assert ir.target.params[0].typ == 'int'
	assert ir.target.params[1].name == 'path'
	assert ir.target.params[1].typ == 'string'
}

fn test_values_for_type() {
	assert values_for_type('int').len == 5
	assert values_for_type('int')[0] == '0'
	assert values_for_type('string').len == 7
	assert '127' in values_for_type('i8')
	assert '255' in values_for_type('u8')
	assert values_for_type('bool') == ['true', 'false']
	assert values_for_type('Request').len == 1
	assert values_for_type('[]int').len == 2
	assert values_for_type('?string').len == 2
}

fn test_fuzz_cases_are_deterministic() {
	first := fuzz_cases(8, 42)
	second := fuzz_cases(8, 42)
	assert first.len == 8
	assert first == second
	assert fuzz_cases(8, 43) != first
}

fn test_mutate_cases() {
	seeds := [TestCase{
		args: ['a']
	}]
	mutated := mutate_cases(seeds)
	assert mutated.len == 8 // delete, duplicate and 6 replacements
	assert mutated == mutate_cases(seeds)
	assert TestCase{
		args: []
	} in mutated
	assert TestCase{
		args: ['a', 'a']
	} in mutated
}

fn test_string_constant_seeds_decode_rendered_literals() {
	path := os.join_path(os.vtmp_dir(), 'vagent_ir_strings_${os.getpid()}.v')
	os.write_file(path, 'module main\nconst magic = \'open "sesame"\'\nfn check(s string) bool { return s == magic }\n')!
	defer {
		os.rm(path) or {}
	}
	ir := build_agent_ir(path, 'check', false)!
	assert constant_seeds(ir, 'string') == ['open "sesame"']
	assert 'open "sesame"' in merged_values(ir, 'string')
}

fn test_corpus_from_ir() {
	ir := typed_ir()
	ir_path := os.join_path(os.vtmp_dir(), 'vagent_ir_typed_${os.getpid()}.json')
	os.write_file(ir_path, json2.encode(ir)) or { panic(err) }
	defer {
		os.rm(ir_path) or {}
	}
	cases := corpus_from_ir(ir_path, 64) or { panic(err) }
	assert cases.len == 42 // 6 int values (5 boundaries + the limit constant) x 7 strings
	assert cases[0].args == ['0', '']
	capped := corpus_from_ir(ir_path, 7) or { panic(err) }
	assert capped.len == 7
	// The `limit = 10` constant seeds the int values.
	assert '10' in merged_values(ir, 'int')
	assert cases.any(it.args == ['10', 'a'])
}

fn test_pairwise_corpus_from_ir() {
	ir := typed_ir()
	ir_path := os.join_path(os.vtmp_dir(), 'vagent_ir_pairwise_${os.getpid()}.json')
	os.write_file(ir_path, json2.encode(ir)) or { panic(err) }
	defer {
		os.rm(ir_path) or {}
	}
	cases := pairwise_corpus_from_ir(ir_path, 64) or { panic(err) }
	// Every int/string pair; the baseline is one of them: 6 * 7.
	assert cases.len == 42
	assert cases[0].args == ['0', '']
	mut seen := map[string]bool{}
	for c in cases {
		key := c.args.join('|')
		assert key !in seen
		seen[key] = true
	}
}

const stdin_echo_source = 'module main

import os

fn main() {
	line := os.get_line()
	println("got:" + line)
}
'

fn test_contracts_are_checked_when_a_solver_is_available() {
	// Solving is slow and needs a solver, so the case is opt-in. It was
	// validated with z3 5.1.0 on the implementation machine.
	if os.getenv('VAGENT_IR_SOLVER') == '' || os.exec(['z3', '--version']).exit_code != 0 {
		eprintln('skipping the contract test: set VAGENT_IR_SOLVER and put z3 on PATH')
		return
	}
	candidate := os.join_path(os.real_path(os.dir(@FILE)), 'testdata', 'contracts.v')
	report := verify_programs_with_options(candidate, candidate, [TestCase{}], VerifyOptions{
		contracts: true
	}) or {
		panic(err)
	}
	assert report.contracts.requested
	assert report.contracts.ok, report.contracts.output
}

fn test_stdin_cases_are_compared() {
	original := write_program('stdin_original.v', stdin_echo_source)
	candidate := write_program('stdin_candidate.v', stdin_echo_source)
	report := verify_programs(original, candidate, [TestCase{
		stdin: 'hello\n'
	}]) or {
		panic(err)
	}
	assert report.passed == 1
	assert report.failed == 0
	ignoring_stdin := write_program('stdin_ignoring.v', 'module main\n\nfn main() {\n\tprintln("got:")\n}\n')
	bad := verify_programs(original, ignoring_stdin, [TestCase{
		stdin: 'hello\n'
	}]) or {
		panic(err)
	}
	assert bad.failed == 1
}

fn test_verify_drains_large_output_with_stdin() {
	source := 'import os\n\nfn main() {\n\tprint(os.get_line().repeat(262144))\n}\n'
	path := write_program('large_echo.v', source)
	report := verify_programs(path, path, [TestCase{
		stdin: 'x\n'
	}])!
	assert report.passed == 1
	assert report.cases[0].original_out == 'x'.repeat(262144)
}

fn test_verify_requires_a_nonempty_corpus() {
	if _ := verify_programs('', '', []TestCase{}) {
		assert false
	} else {
		assert err.msg().contains('at least one test case')
	}
}

fn test_verify_requires_a_distinct_output_path() {
	input := write_program('original_path.v', arg_printer_source)
	validate_output_path('', [input], false)!
	validate_output_path(input + '.residual.v', [input], true)!
	if _ := validate_output_path('', [input], true) {
		assert false
	} else {
		assert err.msg() == '--verify requires --out'
	}
	for output in [input, os.dir(input) + '/./' + os.file_name(input)] {
		if _ := validate_output_path(output, [input], false) {
			assert false
		} else {
			assert err.msg().contains('output must differ')
		}
	}
	assert os.read_file(input)! == arg_printer_source
}

const proof_original_source = 'module main

fn double(x int) int {
	return x * 2
}

fn main() {
	println(double(2))
}
'

const proof_equal_source = 'module main

fn double(x int) int {
	return x + x
}

fn main() {
	println(double(2))
}
'

const proof_inequal_source = 'module main

fn double(x int) int {
	return x + 2
}

fn main() {
	println(double(2))
}
'

fn test_equivalence_is_proved_by_v_verify() {
	if os.getenv('VAGENT_IR_SOLVER') == '' || os.exec(['z3', '--version']).exit_code != 0 {
		eprintln('skipping the proof test: set VAGENT_IR_SOLVER and put z3 on PATH')
		return
	}
	original := write_program('proof_original.v', proof_original_source)
	equal := write_program('proof_equal.v', proof_equal_source)
	inequal := write_program('proof_inequal.v', proof_inequal_source)
	proved := prove_function(original, equal, 'double') or { panic(err) }
	assert proved.status == 'proved', proved.output
	disproved := prove_function(original, inequal, 'double') or { panic(err) }
	assert disproved.status == 'disproved', disproved.output
}

fn test_certificate_cache_round_trip() {
	dir := os.join_path(os.vtmp_dir(), 'vagent_cert_${os.getpid()}')
	defer {
		os.rmdir_all(dir) or {}
	}
	cert := Certificate{
		schema:      certificate_schema
		tool:        'v agent_ir'
		fingerprint: 'fingerprint-a'
		passed:      3
	}
	cache_store(dir, cert) or { panic(err) }
	got := cache_lookup(dir, 'fingerprint-a') or { panic('certificate not cached') }
	assert got.passed == 3
	assert got.schema == certificate_schema
	assert got.exit_code() == 0
	if _ := cache_lookup(dir, 'fingerprint-b') {
		assert false
	}
}

fn test_verify_contract_verdict_and_cache_schema() {
	dir := os.join_path(os.vtmp_dir(), 'vagent_contract_${os.getpid()}')
	defer {
		os.rmdir_all(dir) or {}
	}
	key := RequestKey{
		fingerprint: 'contracts'
	}
	options := VerifyOptions{
		contracts: true
	}
	for status in [0, 1, 3] {
		report := VerifyReport{
			passed:    1
			contracts: ContractOutcome{
				requested: true
				ok:        status == 0
				exit_code: status
			}
		}
		cert := certificate_from_report(key, report, options)
		expected := if status == 0 { 0 } else { 3 }
		assert cert.exit_code() == expected
		cache_store(dir, cert)!
		cached := cache_lookup(dir, key.fingerprint) or { panic('missing certificate') }
		assert cached.exit_code() == expected
	}
	cache_store(dir, Certificate{
		schema:      'v.specialize.certificate/v1'
		fingerprint: key.fingerprint
		contracts:   true
		passed:      1
	})!
	if _ := cache_lookup(dir, key.fingerprint) {
		assert false
	}
	counterexample := certificate_from_report(key, VerifyReport{ failed: 1 }, options)
	assert counterexample.exit_code() == 4
}

fn test_request_key_tracks_inputs() {
	original := write_program('key_original.v', arg_printer_source)
	candidate := write_program('key_candidate.v', 'module main\n\nfn main() {\n\tprintln("other")\n}\n')
	cases := [TestCase{}]
	base := request_key(original, candidate, cases, VerifyOptions{}) or { panic(err) }
	with_contracts := request_key(original, candidate, cases, VerifyOptions{
		contracts: true
	}) or { panic(err) }
	other_cases := request_key(original, candidate, [TestCase{
		args: ['x']
	}], VerifyOptions{}) or { panic(err) }
	assert base.fingerprint != with_contracts.fingerprint
	assert base.fingerprint != other_cases.fingerprint
	assert base.original_sha256 != base.candidate_sha256
}

fn test_mcp_round_trip() {
	server := os.join_path(os.real_path(os.dir(@FILE)), 'testdata', 'mcp', 'mock_mcp_server.v')
	// `v run` forwards stdin to the program, which the stdio transport needs.
	mut client := start_mcp_client(@VEXE, ['run', server]) or { panic(err) }
	defer {
		client.close()
	}
	tools := client.list_tools() or { panic(err) }
	assert tools.len == 1
	assert tools[0].name == 'rewrite'
	result := client.call_tool('rewrite', '{"ir":{},"source":"x"}') or { panic(err) }
	text := extract_tool_text(result) or { panic(err) }
	assert text == 'module main\n\nfn main() {}\n'
}

const chop_fixture = os.join_path(os.real_path(os.dir(@FILE)), 'testdata', 'chop.v')

fn chop_ir() AgentIr {
	a := astjson.parse(chop_fixture)
	mut c := Collector{}
	for raw_id in a.file_node_ids {
		collect(a, flat.NodeId(raw_id), mut c)
	}
	return build_ir(chop_fixture, 'source', 'handle', c, CheckIr{}) or { panic(err) }
}

fn test_reachable_from_stops_at_dropped_functions() {
	ir := chop_ir()
	reached := reachable_from(ir, ['main.handle'])
	assert 'main.handle' in reached
	assert 'main.helper' in reached
	assert 'strings.repeat_string' in reached
	assert 'main.dead_fn' !in reached
	assert 'main.main' !in reached
}

fn test_chop_keeps_reachable_declarations_and_imports() {
	ir := chop_ir()
	reached := reachable_from(ir, ['main.handle', 'main.main'])
	content := os.read_file(chop_fixture) or { panic(err) }
	lines := content.split_into_lines()
	a := astjson.parse(chop_fixture)
	residual, drops := chop_residual(a, ir, reached, lines, content)
	assert drops.len > 0
	assert residual.contains('fn handle(')
	assert residual.contains('fn helper(')
	assert residual.contains('import strings')
	assert !residual.contains('fn dead_fn(')
	assert !residual.contains('import os')
	path := os.join_path(os.vtmp_dir(), 'vagent_chop_${os.getpid()}.v')
	os.write_file(path, residual) or { panic(err) }
	defer {
		os.rm(path) or {}
	}
	run := os.exec([@VEXE, 'run', path])
	assert run.exit_code == 0, run.output
	assert run.output.trim_space() == '=='
}
