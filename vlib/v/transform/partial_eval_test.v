module transform

import os
import v.astjson
import v.flat

const fixture_source = 'module main

const debug = false
const limit = 10

fn default_limit() int {
	return limit
}

fn classify(n int) string {
	if n > limit {
		return "big"
	} else {
		return "small"
	}
}

fn handle() int {
	return default_limit()
}

fn pick() int {
	x := if debug { 1 } else { 2 }
	return x
}

fn main() {
	if debug {
		println("debug")
	}
	println(classify(20))
	println(handle())
	println(pick())
}
'

// parse_fixture writes the fixture to a temporary file and parses it with the
// same parser path the compiler uses.
fn parse_fixture() flat.FlatAst {
	path := os.join_path(os.vtmp_dir(), 'partial_eval_fixture_${os.getpid()}.v')
	os.write_file(path, fixture_source) or { panic(err) }
	defer {
		os.rm(path) or {}
	}
	ptr := astjson.parse(path)
	return *ptr
}

// all_string_literals collects the raw text of every reachable string literal.
fn all_string_literals(a &flat.FlatAst) []string {
	mut out := []string{}
	for raw_id in a.file_node_ids {
		collect_strings(a, flat.NodeId(raw_id), mut out)
	}
	return out
}

fn collect_strings(a &flat.FlatAst, id flat.NodeId, mut out []string) {
	node := a.node(id)
	if node.kind == .string_literal {
		out << node.value_text()
	}
	for child in a.children_of(node) {
		collect_strings(a, child, mut out)
	}
}

// count_if_exprs counts reachable if expressions.
fn count_if_exprs(a &flat.FlatAst) int {
	mut count := 0
	for raw_id in a.file_node_ids {
		count += count_ifs(a, flat.NodeId(raw_id))
	}
	return count
}

fn count_ifs(a &flat.FlatAst, id flat.NodeId) int {
	node := a.node(id)
	mut count := if node.kind == .if_expr { 1 } else { 0 }
	for child in a.children_of(node) {
		count += count_ifs(a, child)
	}
	return count
}

// fn_return_value renders the first return expression of the named function.
fn fn_return_value(a &flat.FlatAst, name string) string {
	for raw_id in a.file_node_ids {
		if found := find_return(a, flat.NodeId(raw_id), name) {
			return found
		}
	}
	return ''
}

fn find_return(a &flat.FlatAst, id flat.NodeId, name string) ?string {
	node := a.node(id)
	if node.kind == .fn_decl && node.value_text() == name {
		for child in a.children_of(node) {
			if a.node(child).kind == .return_stmt {
				kids := a.children_of(a.node(child))
				if kids.len == 1 {
					value := a.node(kids[0])
					return '${value.kind}:${value.value_text()}'
				}
			}
		}
	}
	for child in a.children_of(node) {
		if found := find_return(a, child, name) {
			return found
		}
	}
	return none
}

fn test_constants_are_collected() {
	a := parse_fixture()
	config := collect_partial_eval_config(a)
	assert config.consts['debug'].value == 'false'
	assert config.consts['limit'].value == '10'
	assert config.fn_consts['default_limit'].value == '10'
}

fn test_prunes_dead_statement_branch() {
	mut a := parse_fixture()
	config := collect_partial_eval_config(a)
	res := partial_eval(mut a, config)
	assert res.pruned_branches == 1
	literals := all_string_literals(a)
	assert 'debug' !in literals
	assert 'big' in literals
	assert 'small' in literals
}

fn test_keeps_expression_position_if() {
	mut a := parse_fixture()
	config := collect_partial_eval_config(a)
	partial_eval(mut a, config)
	// classify's dynamic if and pick's expression if remain; the statement
	// `if debug` in main was pruned.
	assert count_if_exprs(a) == 2
}

fn test_folds_interprocedural_constant() {
	mut a := parse_fixture()
	config := collect_partial_eval_config(a)
	res := partial_eval(mut a, config)
	assert res.folded_calls == 1
	assert fn_return_value(a, 'handle') == 'int_literal:10'
}

fn test_no_constants_means_no_changes() {
	mut a := parse_fixture()
	res := partial_eval(mut a, PartialEvalConfig{})
	assert res.folded_idents == 0
	assert res.folded_calls == 0
	assert res.folded_expressions == 0
	assert res.pruned_branches == 0
}
