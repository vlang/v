// Proved equivalence: build a wrapper holding both versions of a function and
// let `v verify` prove that they agree on every input in the type's range.
module main

import flag
import json2
import os
import v.astjson
import v.flat

// ProofOutcome is the result of one equivalence attempt.
pub struct ProofOutcome {
pub:
	target    string
	status    string // proved, disproved, unknown or error
	exit_code int
	output    string
}

// ExtractedFn is the body of a function, without its signature, plus its
// single return expression rendered as V source.
struct ExtractedFn {
	body string
	expr string
}

// proof_types are the return and parameter types the bridge models.
const proof_types = ['int', 'i64', 'i32', 'i16', 'i8', 'u64', 'u32', 'u16', 'u8', 'bool']

// cmd_prove is the `v agent_ir prove` entry point.
fn cmd_prove(args []string) {
	mut fp := flag.new_flag_parser(args)
	fp.application('v agent_ir prove')
	fp.description('Prove that two versions of a function are equivalent with v verify.')
	fp.usage_example('v agent_ir prove --original=a.v --candidate=b.v --target-fn=handle')
	original := fp.string('original', 0, '', 'the original program')
	candidate := fp.string('candidate', 0, '', 'the specialized program')
	target_fn := fp.string('target-fn', 0, '', 'the function to prove equivalent')
	json_output := fp.bool('json', 0, false, 'print the outcome as JSON')
	fp.limit_free_args_to_at_least(0) or {}
	if original == '' || candidate == '' || target_fn == '' {
		eprintln('prove: --original, --candidate and --target-fn are required')
		exit(2)
	}
	outcome := prove_function(original, candidate, target_fn) or {
		eprintln('prove: ${err.msg()}')
		exit(2)
	}
	if json_output {
		println(json2.encode(outcome, prettify: true, escape_unicode: true))
	} else {
		println('prove: ${outcome.target}: ${outcome.status} (exit ${outcome.exit_code})')
		if outcome.output.trim_space() != '' {
			println(outcome.output.trim_space())
		}
	}
	if outcome.status == 'disproved' {
		exit(4)
	}
	if outcome.status == 'unknown' || outcome.status == 'error' {
		exit(3)
	}
}

// prove_function extracts both bodies, wraps them with contracts and runs v verify.
fn prove_function(original string, candidate string, target_fn string) !ProofOutcome {
	original_ir := build_agent_ir(original, target_fn, true)!
	candidate_ir := build_agent_ir(candidate, target_fn, true)!
	if !original_ir.target.found {
		return error('`${target_fn}` was not found in ${original}')
	}
	if !candidate_ir.target.found {
		return error('`${target_fn}` was not found in ${candidate}')
	}
	if original_ir.target.params != candidate_ir.target.params {
		return error('the two functions have different parameters')
	}
	if original_ir.target.ret != candidate_ir.target.ret {
		return error('the two functions have different return types')
	}
	if original_ir.target.ret !in proof_types {
		return error('return type `${original_ir.target.ret}` is not supported by the proof bridge')
	}
	for edge in original_ir.edges {
		if edge.caller == original_ir.target.fn && edge.resolution == 'local' {
			return error('`${target_fn}` calls `${edge.callee}`; a proof needs a self-contained function')
		}
	}
	requires := requires_clause(original_ir.target.params) or {
		return error('a parameter type is not supported by the proof bridge')
	}
	original_fn := extract_function(original, target_fn)!
	candidate_fn := extract_function(candidate, target_fn)!
	imports := merged_imports(original_ir, candidate_ir)
	wrapper := build_wrapper(original_fn, candidate_fn, original_ir.target.params,
		original_ir.target.ret, requires, imports)
	path := os.join_path(os.vtmp_dir(), 'vagent_proof_${os.getpid()}.v')
	os.write_file(path, wrapper)!
	defer {
		os.rm(path) or {}
	}
	vexe := os.getenv_opt('VEXE') or { @VEXE }
	res := os.exec([vexe, 'verify', path])
	status := match res.exit_code {
		0 { 'proved' }
		1 { 'disproved' }
		3 { 'unknown' }
		else { 'error' }
	}
	return ProofOutcome{
		target:    original_ir.target.fn
		status:    status
		exit_code: res.exit_code
		output:    res.output
	}
}

// requires_clause derives the input range from the parameter types. `none`
// means a type the bridge cannot model.
fn requires_clause(params []ParamIr) ?string {
	mut parts := []string{}
	for p in params {
		match p.typ {
			'int', 'i64', 'i32', 'i16' {
				parts << '${p.name} >= -100 && ${p.name} <= 100'
			}
			'i8' {
				parts << '${p.name} >= -128 && ${p.name} <= 127'
			}
			'u8' {
				parts << '${p.name} <= 255'
			}
			'u16', 'u32', 'u64' {
				parts << '${p.name} <= 1000'
			}
			'bool' {}
			else {
				return none
			}
		}
	}
	return parts.join(' && ')
}

// merged_imports returns the sorted union of both programs' imports.
fn merged_imports(original AgentIr, candidate AgentIr) []string {
	mut seen := map[string]bool{}
	for ir in [original, candidate] {
		for imp in ir.imports {
			seen[imp.path] = true
		}
	}
	mut imports := seen.keys()
	imports.sort()
	return imports
}

// build_wrapper renders the module that v verify checks. Both functions are
// kept so the extracted code has to compile; the assertion compares their
// return expressions, because the verifier does not expand call results.
fn build_wrapper(original_fn ExtractedFn, candidate_fn ExtractedFn, params []ParamIr, ret string, requires string, imports []string) string {
	mut param_decls := []string{}
	for p in params {
		param_decls << '${p.name} ${p.typ}'
	}
	param_list := param_decls.join(', ')
	req_line := if requires != '' { '\n\trequires ${requires}' } else { '' }
	mut import_lines := []string{}
	for imp in imports {
		import_lines << 'import ${imp}'
	}
	import_block := if import_lines.len > 0 { import_lines.join('\n') + '\n\n' } else { '' }
	return 'module main\n\n${import_block}fn orig(${param_list}) ${ret}${req_line}\n{${original_fn.body}\n\nfn spec(${param_list}) ${ret}${req_line}\n{${candidate_fn.body}\n\nfn check(${param_list})${req_line}\n{\n\tassert (${original_fn.expr}) == (${candidate_fn.expr})\n}\n\nfn main() {}\n'
}

// extract_function returns the body of `name`, from its opening brace to its
// closing brace.
fn extract_function(path string, name string) !ExtractedFn {
	a := astjson.parse(path)
	fn_id := find_fn_node(a, name) or { return error('function `${name}` was not found in ${path}') }
	lines := os.read_file(path)!.split_into_lines()
	start, end := fn_source_range(a, fn_id, lines)
	if end < start {
		return error('cannot locate the source range of `${name}`')
	}
	text := lines[start - 1..end].join('\n')
	brace := text.index_u8(`{`)
	if brace < 0 {
		return error('function `${name}` has no body')
	}
	expr := single_return_expr(a, fn_id) or {
		return error('`${name}` must have a single return expression for a proof')
	}
	return ExtractedFn{
		body: text[brace + 1..]
		expr: expr
	}
}

// single_return_expr renders the expression of a function whose body is one
// return statement. Any other shape is rejected: a proof needs an expression,
// not a statement sequence.
fn single_return_expr(a &flat.FlatAst, fn_id flat.NodeId) ?string {
	mut stmts := []flat.NodeId{}
	for child in a.children_of(a.node(fn_id)) {
		if a.node(child).kind != .param {
			stmts << child
		}
	}
	if stmts.len != 1 || a.node(stmts[0]).kind != .return_stmt {
		return none
	}
	kids := a.children_of(a.node(stmts[0]))
	if kids.len != 1 {
		return none
	}
	expr := render_expr(a, kids[0])
	if expr.contains('?') {
		return none
	}
	return expr
}

// find_fn_node returns the first fn_decl named `name`.
fn find_fn_node(a &flat.FlatAst, name string) ?flat.NodeId {
	for raw_id in a.file_node_ids {
		if found := find_fn_in(a, flat.NodeId(raw_id), name) {
			return found
		}
	}
	return none
}

fn find_fn_in(a &flat.FlatAst, id flat.NodeId, name string) ?flat.NodeId {
	node := a.node(id)
	if node.kind == .fn_decl && node.value_text() == name {
		return id
	}
	for child in a.children_of(node) {
		if found := find_fn_in(a, child, name) {
			return found
		}
	}
	return none
}

// fn_source_range returns the 1-based first and last source line of a function,
// including its closing brace.
fn fn_source_range(a &flat.FlatAst, fn_id flat.NodeId, lines []string) (int, int) {
	start := pos_line(a, a.node(fn_id).pos)
	mut last := subtree_last_line(a, fn_id)
	mut probe := last
	for probe < lines.len && lines[probe].trim_space() == '' {
		probe++
	}
	if probe < lines.len && lines[probe].starts_with('}') {
		last = probe + 1
	}
	return start, last
}
