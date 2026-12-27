// vagent_ir extracts a compact Agent IR from a V source file: the call
// subgraph reachable from a target function, the compile-time constants the
// file declares, and the imports each reachable call still needs.
//
// The AST comes from v.parser through v.astjson, the same path `v ast` uses.
// With --check (the default) the compiler's own checker runs first, so the IR
// only describes a program that type-checks.
module main

import crypto.sha256
import flag
import json2
import os
import strconv
import v.astjson
import v.flat
import v.token

const tool_version = 'v.agent-ir/v1'

// builtin_callees are names resolved by the language itself, not by a module.
const builtin_callees = ['cap', 'eprint', 'eprintln', 'error', 'exit', 'len', 'panic', 'print',
	'println', 'sizeof', 'typeof']

struct SourceIr {
	path   string
	module string
	sha256 string
	lines  int
}

struct ParamIr {
	name string
	typ  string
}

struct TargetIr {
	fn     string
	found  bool
	params []ParamIr
	ret    string
}

struct ConstIr {
	name  string
	value string
}

struct ImportIr {
	path string
	used bool
}

struct NodeIr {
	id        string
	kind      string
	external  bool
	reachable bool
	line      int
}

struct EdgeIr {
mut:
	caller       string
	callee       string
	resolution   string
	line         int
	arg_literals []string
}

struct RawDiagnostic {
	file     string
	line     int
	col      int
	end_line int
	end_col  int
	severity string
	message  string
}

struct DiagnosticIr {
	file     string
	line     int
	column   int
	severity string
	message  string
}

struct CheckIr {
	requested   bool
	ok          bool
	exit_code   int
	diagnostics []DiagnosticIr
}

struct AgentIr {
	schema    string
	tool      string
	compiler  string
	source    SourceIr
	target    TargetIr
	constants []ConstIr
	imports   []ImportIr
	nodes     []NodeIr
	edges     []EdgeIr
	reachable []string
	external  []string
	check     CheckIr
}

struct FnInfo {
	id     string
	line   int
	params []ParamIr
	ret    string
}

struct Collector {
mut:
	module_name  string = 'main'
	fns          []FnInfo
	consts       []ConstIr
	initializers map[string]NodeIr
	imports      []string
	import_paths map[string]string
	edges        []EdgeIr
	references   []EdgeIr
}

fn main() {
	args := if os.args.len > 1 && os.args[1] == 'agent_ir' {
		os.args[2..]
	} else {
		os.args[1..]
	}
	if args.len > 0 && args[0] == 'verify' {
		cmd_verify(args[1..])
		return
	}
	if args.len > 0 && args[0] == 'rewrite' {
		cmd_rewrite(args[1..])
		return
	}
	if args.len > 0 && args[0] == 'chop' {
		cmd_chop(args[1..])
		return
	}
	if args.len > 0 && args[0] == 'prove' {
		cmd_prove(args[1..])
		return
	}
	cmd_ir(args)
}

// cmd_ir is the `v agent_ir [ir]` entry point.
fn cmd_ir(args []string) {
	mut fp := flag.new_flag_parser(args)
	fp.application('v agent_ir')
	fp.description('Extract a compact Agent IR (call subgraph, constants, imports) from a V file.')
	fp.usage_example('v agent_ir --target-fn=handle examples/http_server.v')
	target_fn := fp.string('target-fn', 0, '', 'function to root the reachable subgraph at')
	out_path := fp.string('out', 0, '', 'write the IR here instead of stdout')
	do_check := fp.bool('check', 0, true, 'run the compiler checker before extracting the IR')
	pretty := fp.bool('pretty', 0, true, 'pretty print the JSON')
	fp.limit_free_args_to_at_least(1) or {
		eprintln('agent_ir: missing input file')
		exit(2)
	}
	params := fp.remaining_parameters()
	path := params[0]
	if !os.exists(path) {
		eprintln('agent_ir: `${path}` does not exist')
		exit(2)
	}

	ir := build_agent_ir(path, target_fn, do_check) or {
		eprintln('agent_ir: ${err.msg()}')
		exit(2)
	}
	encoded := json2.encode(ir, prettify: pretty, escape_unicode: true)
	if out_path != '' {
		os.write_file(out_path, encoded) or {
			eprintln('agent_ir: cannot write `${out_path}`: ${err.msg()}')
			exit(1)
		}
	} else {
		println(encoded)
	}
}

// build_agent_ir parses a file, optionally checks it, and assembles its IR.
fn build_agent_ir(path string, target_fn string, do_check bool) !AgentIr {
	content := os.read_file(path)!
	mut check_result := CheckIr{
		requested: do_check
	}
	if do_check {
		check_result = run_check(path)
	}
	a := astjson.parse(path)
	mut c := Collector{}
	for raw_id in a.file_node_ids {
		collect(a, flat.NodeId(raw_id), mut c)
	}
	return build_ir(path, content, target_fn, c, check_result)
}

// run_check runs the compiler's checker and turns its JSON diagnostics into IR records.
fn run_check(path string) CheckIr {
	vexe := os.getenv_opt('VEXE') or { @VEXE }
	res := os.exec([vexe, '-check', '-json-errors', path])
	mut diags := []DiagnosticIr{}
	for line in res.output.split_into_lines() {
		trimmed := line.trim_space()
		if !trimmed.starts_with('{') {
			continue
		}
		raw := json2.decode[RawDiagnostic](trimmed) or { continue }
		diags << DiagnosticIr{
			file:     raw.file
			line:     raw.line
			column:   raw.col
			severity: raw.severity
			message:  raw.message
		}
	}
	return CheckIr{
		requested:   true
		ok:          res.exit_code == 0
		exit_code:   res.exit_code
		diagnostics: diags
	}
}

// collect walks the flat AST and records declarations, constants and imports.
fn collect(a &flat.FlatAst, id flat.NodeId, mut c Collector) {
	node := a.node(id)
	match node.kind {
		.module_decl {
			c.module_name = node.value_text()
		}
		.import_decl {
			path := node.value_text()
			// The parser stores the local name (explicit alias or final path segment).
			c.import_paths[node.typ_text()] = path
			if path !in c.imports {
				c.imports << path
			}
		}
		.struct_decl {
			caller := '${c.module_name}.${node.value_text()}'
			c.initializers[caller] = NodeIr{ id: caller, kind: 'struct', reachable: true, line: pos_line(a, node.pos) }
			for field in a.children_of(node) {
				if a.node(field).kind == .field_decl {
					for init in a.children_of(a.node(field)) {
						collect_calls(a, init, caller, mut c)
					}
				}
			}
			return
		}
		.const_decl {
			collect_consts(a, id, mut c)
			return
		}
		.fn_decl {
			collect_fn(a, node, mut c)
			return
		}
		else {}
	}
	for child in a.children_of(node) {
		collect(a, child, mut c)
	}
}

// collect_consts renders every field of a const block as `name = value`.
fn collect_consts(a &flat.FlatAst, id flat.NodeId, mut c Collector) {
	for child in a.children_of(a.node(id)) {
		node := a.node(child)
		if node.kind != .const_field {
			continue
		}
		name := node.value_text()
		kids := a.children_of(node)
		value := if kids.len > 0 { render_expr(a, kids[0]) } else { '?' }
		c.consts << ConstIr{
			name:  name
			value: value
		}
		caller := '${c.module_name}.${name}'
		c.initializers[caller] = NodeIr{ id: caller, kind: 'const', reachable: true, line: pos_line(a, node.pos) }
		for kid in kids {
			collect_calls(a, kid, caller, mut c)
		}
	}
}

// collect_fn records one function and every call in its body.
fn collect_fn(a &flat.FlatAst, node &flat.Node, mut c Collector) {
	fn_id := '${c.module_name}.${node.value_text()}'
	mut params := []ParamIr{}
	for child in a.children_of(node) {
		child_node := a.node(child)
		if child_node.kind == .param {
			params << ParamIr{
				name: child_node.value_text()
				typ:  child_node.typ_text()
			}
		}
	}
	c.fns << FnInfo{
		id:     fn_id
		line:   pos_line(a, node.pos)
		params: params
		ret:    node.typ_text()
	}
	for child in a.children_of(node) {
		collect_calls(a, child, fn_id, mut c)
	}
}

// collect_calls records calls and possible function values in a body or initializer.
fn collect_calls(a &flat.FlatAst, id flat.NodeId, caller string, mut c Collector) {
	collect_expr(a, id, caller, false, mut c)
}

fn collect_expr(a &flat.FlatAst, id flat.NodeId, caller string, direct_callee bool, mut c Collector) {
	node := a.node(id)
	if node.kind == .call {
		c.edges << EdgeIr{
			caller:       caller
			callee:       callee_name(a, id)
			resolution:   'unresolved'
			line:         pos_line(a, node.pos)
			arg_literals: call_arg_literals(a, id)
		}
	} else if !direct_callee && node.kind in [.ident, .selector] {
		// A callback can be declared later in the file. Resolve it after collection.
		c.references << EdgeIr{
			caller: caller
			callee: callee_target_name(a, id)
			line:   pos_line(a, node.pos)
		}
	}
	for i, child in a.children_of(node) {
		collect_expr(a, child, caller, node.kind == .call && i == 0, mut c)
	}
}

// callee_name names the function a call node invokes.
fn callee_name(a &flat.FlatAst, call_id flat.NodeId) string {
	kids := a.children_of(a.node(call_id))
	if kids.len == 0 {
		return '?'
	}
	return callee_target_name(a, kids[0])
}

// callee_target_name resolves the callee expression of a call.
fn callee_target_name(a &flat.FlatAst, id flat.NodeId) string {
	node := a.node(id)
	match node.kind {
		.ident {
			return node.value_text()
		}
		.selector {
			kids := a.children_of(node)
			if kids.len > 0 {
				return '${callee_target_name(a, kids[0])}.${node.value_text()}'
			}
			return node.value_text()
		}
		.paren, .index {
			kids := a.children_of(node)
			if kids.len > 0 {
				return callee_target_name(a, kids[0])
			}
			return node.value_text()
		}
		else {
			return node.value_text()
		}
	}
}

// call_arg_literals renders only the arguments that are compile-time literals.
fn call_arg_literals(a &flat.FlatAst, call_id flat.NodeId) []string {
	kids := a.children_of(a.node(call_id))
	mut args := []string{}
	for i in 1 .. kids.len {
		node := a.node(kids[i])
		if node.kind in [.string_literal, .int_literal, .float_literal, .bool_literal, .char_literal] {
			args << render_expr(a, kids[i])
		}
	}
	return args
}

// render_expr prints a constant expression as a V literal.
fn render_expr(a &flat.FlatAst, id flat.NodeId) string {
	node := a.node(id)
	kids := a.children_of(node)
	match node.kind {
		.string_literal {
			return strconv.quote(node.value_text())
		}
		.char_literal {
			return "'${node.value_text()}'"
		}
		.int_literal, .float_literal, .bool_literal, .ident {
			return node.value_text()
		}
		.selector {
			if kids.len > 0 {
				return '${render_expr(a, kids[0])}.${node.value_text()}'
			}
			return node.value_text()
		}
		.paren {
			if kids.len > 0 {
				return '(${render_expr(a, kids[0])})'
			}
			return ''
		}
		.prefix {
			operand := if kids.len > 0 { render_expr(a, kids[0]) } else { '?' }
			return '${op_symbol(node.op)}${operand}'
		}
		.infix {
			if kids.len >= 2 {
				return '(${render_expr(a, kids[0])} ${op_symbol(node.op)} ${render_expr(a, kids[1])})'
			}
			return '?'
		}
		.struct_init {
			mut fields := []string{}
			for child in kids {
				fields << render_expr(a, child)
			}
			return '${node.value_text()}{${fields.join(', ')}}'
		}
		.field_init {
			if kids.len > 0 {
				return '${node.value_text()}: ${render_expr(a, kids[0])}'
			}
			return node.value_text()
		}
		.array_literal {
			mut items := []string{}
			for child in kids {
				items << render_expr(a, child)
			}
			return '[${items.join(', ')}]'
		}
		.call {
			mut items := []string{}
			for i in 1 .. kids.len {
				items << render_expr(a, kids[i])
			}
			return '${callee_name(a, id)}(${items.join(', ')})'
		}
		else {
			return '?'
		}
	}
}

// op_symbol maps the flat operator enum to the V spelling.
fn op_symbol(op flat.Op) string {
	return match op {
		.plus { '+' }
		.minus { '-' }
		.mul { '*' }
		.div { '/' }
		.mod { '%' }
		.eq { '==' }
		.ne { '!=' }
		.lt { '<' }
		.gt { '>' }
		.le { '<=' }
		.ge { '>=' }
		.amp { '&' }
		.pipe { '|' }
		.xor { '^' }
		.left_shift { '<<' }
		.right_shift { '>>' }
		.logical_and { '&&' }
		.logical_or { '||' }
		.not { '!' }
		.bit_not { '~' }
		else { '?' }
	}
}

// pos_line returns the 1-based source line of a token position, or 0.
fn pos_line(a &flat.FlatAst, pos token.Pos) int {
	p := a.source_position(pos) or { return 0 }
	return p.line
}

// compare_edges orders edges by caller, callee and line.
fn compare_edges(x &EdgeIr, y &EdgeIr) int {
	if x.caller != y.caller {
		return x.caller.compare(y.caller)
	}
	if x.callee != y.callee {
		return x.callee.compare(y.callee)
	}
	return x.line - y.line
}

// compare_nodes orders nodes by id and line.
fn compare_nodes(x &NodeIr, y &NodeIr) int {
	if x.id != y.id {
		return x.id.compare(y.id)
	}
	return x.line - y.line
}

// build_ir resolves the call graph, computes reachability and assembles the document.
fn build_ir(path string, content string, target_fn string, c Collector, check CheckIr) !AgentIr {
	module_name := if c.module_name == '' { 'main' } else { c.module_name }
	mut local := map[string]string{}
	mut methods := map[string][]string{}
	for f in c.fns {
		local[f.id] = f.id
		// Strip only the module name so Item.show never claims a bare show().
		name := f.id.all_after_first('.')
		local[name] = f.id
		if name.contains('.') {
			methods[name.all_after_last('.')] << f.id
		}
	}
	mut edges := c.edges.clone()
	for reference in c.references {
		if reference.callee in local || (reference.callee.contains('.')
			&& reference.callee.all_before('.') !in c.import_paths
			&& reference.callee.all_after_last('.') in methods) {
			edges << reference
		}
	}
	for i in 0 .. edges.len {
		if local_id := local[edges[i].callee] {
			edges[i].resolution = 'local'
			edges[i].callee = local_id
		} else if edges[i].callee in builtin_callees {
			edges[i].resolution = 'external'
		} else if edges[i].callee.contains('.')
			&& edges[i].callee.all_before_last('.') in c.import_paths {
			edges[i].resolution = 'external'
		} else if edges[i].callee.contains('.') {
			// Without receiver type information, keep every plausible local method.
			candidates := methods[edges[i].callee.all_after_last('.')] or { continue }
			edges[i].resolution = 'local'
			edges[i].callee = candidates[0]
			for candidate in candidates[1..] {
				edges << EdgeIr{
					...edges[i]
					callee: candidate
				}
			}
		}
	}
	edges.sort_with_compare(compare_edges)
	mut roots := []string{}
	mut node_map := map[string]NodeIr{}
	// Constants and struct field defaults remain in the residual source.
	for edge in edges {
		if edge.caller in c.initializers && edge.caller !in node_map {
			roots << edge.caller
			node_map[edge.caller] = c.initializers[edge.caller]
		}
	}
	target_id := if target_fn == '' {
		''
	} else {
		wanted := if target_fn.contains('.') { target_fn } else { '${module_name}.${target_fn}' }
		if id := local[wanted] {
			id
		} else if target_fn in local {
			local[target_fn] or { target_fn }
		} else {
			mut names := []string{}
			for f in c.fns {
				names << f.id
			}
			names.sort()
			return error('target function `${target_fn}` not found; available: ${names.join(', ')}')
		}
	}
	mut target_params := []ParamIr{}
	mut target_ret := ''
	if target_id != '' {
		roots << target_id
		for f in c.fns {
			if f.id == target_id {
				target_params = f.params.clone()
				target_ret = f.ret
				break
			}
		}
	} else {
		for f in c.fns {
			roots << f.id
		}
	}
	mut reachable := map[string]bool{}
	mut queue := roots.clone()
	mut head := 0
	for head < queue.len {
		current := queue[head]
		head++
		if current in reachable {
			continue
		}
		reachable[current] = true
		for e in edges {
			if e.caller != current {
				continue
			}
			if e.resolution == 'local' {
				if e.callee !in reachable {
					queue << e.callee
				}
			} else {
				reachable[e.callee] = true
			}
		}
	}
	for f in c.fns {
		node_map[f.id] = NodeIr{
			id:        f.id
			kind:      'fn'
			reachable: f.id in reachable
			line:      f.line
		}
	}
	mut external_ids := map[string]bool{}
	for e in edges {
		if e.resolution != 'local' {
			external_ids[e.callee] = true
			if e.callee !in node_map {
				node_map[e.callee] = NodeIr{
					id:        e.callee
					kind:      e.resolution
					external:  true
					reachable: e.callee in reachable
					line:      e.line
				}
			}
		}
	}
	mut nodes := node_map.values()
	nodes.sort_with_compare(compare_nodes)
	mut used_imports := map[string]bool{}
	for ext, _ in external_ids {
		if ext in reachable && ext.contains('.') {
			if imp := c.import_paths[ext.all_before('.')] {
				used_imports[imp] = true
			}
		}
	}
	mut import_list := []ImportIr{}
	for imp in c.imports {
		import_list << ImportIr{
			path: imp
			used: imp in used_imports
		}
	}
	import_list.sort(a.path < b.path)
	mut consts := c.consts.clone()
	consts.sort(a.name < b.name)
	mut reachable_list := reachable.keys()
	reachable_list.sort()
	mut external_list := external_ids.keys()
	external_list.sort()
	hash := @VHASH
	compiler := if hash == '' { 'V' } else { 'V ${hash}' }
	return AgentIr{
		schema:    tool_version
		tool:      'v agent_ir'
		compiler:  compiler
		source:    SourceIr{
			path:   path
			module: module_name
			sha256: sha256.hexhash(content)
			lines:  content.count('\n') + int(content != '' && !content.ends_with('\n'))
		}
		target:    TargetIr{
			fn:     target_id
			found:  target_id != ''
			params: target_params
			ret:    target_ret
		}
		constants: consts
		imports:   import_list
		nodes:     nodes
		edges:     edges
		reachable: reachable_list
		external:  external_list
		check:     check
	}
}
