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
