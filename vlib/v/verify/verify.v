// Copyright (c) 2019-2026 Alexander Medvednikov. All rights reserved.
// Use of this source code is governed by an MIT license
// that can be found in the LICENSE file.
module verify

import v.flat
import v.parser
import v.pref
import v.scanner
import v.token

// Input maps a symbolic function parameter to its SMT identifier.
pub struct Input {
pub:
	name      string
	symbol    string
	type_name string
}

// Obligation is a standalone satisfiability query for one potentially failing assertion.
// An unsatisfiable query proves the assertion for every input that reaches it.
pub struct Obligation {
pub:
	function_name string
	file          string
	line          int
	column        int
	description   string
	smtlib        string
	inputs        []Input
}

// Program contains the assertions generated from all functions in one source file.
pub struct Program {
pub:
	functions   int
	obligations []Obligation
}

enum Scalar {
	boolean
	integer
	void
}

struct Value {
	term            string
	typ             Scalar
	is_literal      bool
	literal_integer i64
}

struct Binding {
	value  Value
	is_mut bool
}

struct State {
mut:
	bindings map[string]Binding
	path     string = 'true'
}

struct Generator {
	a         &flat.FlatAst
	file      string
	source    string
	word_bits int
mut:
	function_name string
	return_type   Scalar
	inputs        []Input
	definitions   []string
	next_symbol   int
	obligations   []Obligation
}

// generate translates the supported bool/int subset into independent SMT-LIB queries.
// word_bits is the target width of V's int, either 32 or 64. Unsupported syntax,
// including syntax in unreachable branches, is an error. No solver is run here.
// Callers must also use the V compiler's checker before claiming verification of a V program.
pub fn generate(file string, source string, word_bits int) !Program {
	if word_bits !in [32, 64] {
		return error('verification requires a 32-bit or 64-bit int target')
	}
	mut prefs := pref.new_preferences()
	prefs.preserve_comptime_conditionals = true
	preflight(file, source, prefs)!
	mut p := parser.Parser.new(prefs)
	a := p.parse_text(file, source)
	for diagnostic in p.diagnostics {
		if diagnostic.severity !in ['warning:', 'notice:'] {
			return error('${file}:${diagnostic.line}:${diagnostic.column}: ${diagnostic.message}')
		}
	}
	mut g := Generator{
		a:         a
		file:      file
		source:    source
		word_bits: word_bits
	}
	mut functions := 0
	mut names := map[string]bool{}
	for raw_id in a.file_node_ids {
		file_node := a.node(flat.NodeId(raw_id))
		for id in a.children_of(file_node) {
			node := a.node(id)
			match node.kind {
				.module_decl {}
				.fn_decl {
					if node.value in names {
						return g.failure(node, 'duplicate function `${node.value}`')
					}
					names[node.value] = true
					g.function(node)!
					functions++
				}
				else {
					return g.failure(node, 'unsupported top-level construct `${node.kind}`')
				}
			}
		}
	}
	if g.obligations.len == 0 {
		return error('${file}: no assertions to verify')
	}
	return Program{
		functions:   functions
		obligations: g.obligations
	}
}

// Reject constructs the parser can expand, omit, or normalize before inspecting
// the AST. In particular, an attribute can turn a function into an empty stub.
fn preflight(file string, source string, prefs &pref.Preferences) ! {
	mut s := scanner.new_scanner(prefs, .normal)
	s.init(&token.File{
		name: file
		size: source.len
	}, source)
	for {
		tok := s.scan()
		if tok == .eof {
			break
		}
		if tok in [.dollar, .attribute, .hash, .lsbr, .key_unsafe, .key_static, .key_shared,
			.key_atomic, .key_volatile] || (tok == .name && s.lit.starts_with('@')) {
			line, column := source_position(source, s.pos)
			return error('${file}:${line}:${column}: unsupported verification syntax `${tok}`')
		}
	}
	for diagnostic in s.diagnostics {
		if diagnostic.severity !in ['warning:', 'notice:'] {
			line, column := source_position(source, diagnostic.offset)
			return error('${file}:${line}:${column}: ${diagnostic.message}')
		}
	}
}

fn source_position(source string, offset int) (int, int) {
	mut line := 1
	mut column := 1
	end := if offset < 0 {
		0
	} else if offset > source.len {
		source.len
	} else {
		offset
	}
	for i in 0 .. end {
		if source[i] == `\n` {
			line++
			column = 1
		} else {
			column++
		}
	}
	return line, column
}

fn (g &Generator) failure(node &flat.Node, message string) IError {
	line, column := source_position(g.source, node.pos.offset)
	return error('${g.file}:${line}:${column}: ${message}')
}

fn (g &Generator) scalar(node &flat.Node, name string) !Scalar {
	return match name {
		'bool' { Scalar.boolean }
		'int' { Scalar.integer }
		'void' { Scalar.void }
		else {
			return g.failure(node, 'unsupported verification type `${name}`; expected bool or int')
		}
	}
}

fn (g &Generator) sort(typ Scalar) string {
	return if typ == .boolean { 'Bool' } else { '(_ BitVec ${g.word_bits})' }
}

fn (mut g Generator) define(term string, typ Scalar) Value {
	symbol := 's${g.next_symbol}'
	g.next_symbol++
	g.definitions << '(define-fun ${symbol} () ${g.sort(typ)} ${term})'
	return Value{
		term: symbol
		typ:  typ
	}
}

fn (mut g Generator) function(node &flat.Node) ! {
	if node.generic_params().len > 0 || node.is_static_type_method() || node.is_mut {
		return g.failure(node, 'unsupported function declaration')
	}
	g.function_name = node.value
	g.return_type = g.scalar(node, node.typ_text())!
	g.inputs = []Input{}
	g.definitions = []string{}
	g.next_symbol = 0
	mut state := State{}
	mut body := []flat.NodeId{}
	for id in g.a.children_of(node) {
		child := g.a.node(id)
		if child.kind != .param {
			body << id
			continue
		}
		if body.len > 0 || child.is_mut || child.op != .none || child.children_count != 0 {
			return g.failure(child, 'unsupported parameter declaration')
		}
		if child.value == '_' || child.value in state.bindings {
			return g.failure(child, 'unsupported or duplicate parameter `${child.value}`')
		}
		typ := g.scalar(child, child.typ_text())!
		if typ == .void {
			return g.failure(child, 'a parameter cannot have type void')
		}
		symbol := 'p${g.inputs.len}'
		g.inputs << Input{
			name:      child.value
			symbol:    symbol
			type_name: child.typ_text()
		}
		g.definitions << '(declare-fun ${symbol} () ${g.sort(typ)})'
		state.bindings[child.value] = Binding{
			value: Value{
				term: symbol
				typ:  typ
			}
		}
	}
	g.statements(body, mut state)!
	if g.return_type != .void && state.path != 'false' {
		return g.failure(node, 'non-void function must return on every path')
	}
}

fn (mut g Generator) statements(ids []flat.NodeId, mut state State) ! {
	for id in ids {
		g.statement(id, mut state)!
	}
}

fn (mut g Generator) statement(id flat.NodeId, mut state State) ! {
	node := g.a.node(id)
	match node.kind {
		.decl_assign, .assign {
			g.assignment(node, mut state)!
		}
		.assert_stmt {
			if node.children_count != 1 {
				return g.failure(node, 'assertion messages are unsupported in verification')
			}
			condition := g.expression(g.a.child(node, 0), state)!
			if condition.typ != .boolean {
				return g.failure(node, 'assertion condition must have type bool')
			}
			g.assertion(node, condition.term, state.path)
			// Execution only continues when a preceding assertion succeeded. Its
			// obligation was emitted before adding this assumption.
			state.path = g.path_and(state.path, condition.term)
		}
		.if_expr {
			g.branch(node, mut state)!
		}
		.block {
			if node.value != '' {
				return g.failure(node, 'unsupported block `${node.value}`')
			}
			outer_names := state.bindings.keys()
			g.statements(g.a.children_of(node), mut state)!
			for name in state.bindings.keys() {
				if name !in outer_names {
					state.bindings.delete(name)
				}
			}
		}
		.return_stmt {
			if g.return_type == .void {
				if node.children_count != 0 {
					return g.failure(node, 'void function cannot return a value')
				}
			} else {
				if node.children_count != 1 {
					return g.failure(node, 'return requires one value')
				}
				value := g.expression(g.a.child(node, 0), state)!
				if value.typ != g.return_type {
					return g.failure(node, 'return value has the wrong type')
				}
			}
			state.path = 'false'
		}
		else {
			return g.failure(node, 'unsupported verification statement `${node.kind}`')
		}
	}
}

fn (mut g Generator) assignment(node &flat.Node, mut state State) ! {
	if node.children_count != 2 || node.value != '' {
		return g.failure(node, 'only single-variable assignments are supported')
	}
	lhs := g.a.child_node(node, 0)
	if lhs.kind != .ident || lhs.value == '_' {
		return g.failure(lhs, 'assignment requires a local variable')
	}
	value := g.expression(g.a.child(node, 1), state)!
	if node.kind == .decl_assign {
		if lhs.value in state.bindings {
			return g.failure(lhs, 'variable `${lhs.value}` is already declared')
		}
		state.bindings[lhs.value] = Binding{
			value:  Value{
				term: value.term
				typ:  value.typ
			}
			is_mut: node.is_mut || lhs.is_mut
		}
		return
	}
	previous := state.bindings[lhs.value] or {
		return g.failure(lhs, 'unknown variable `${lhs.value}`')
	}
	if !previous.is_mut {
		return g.failure(lhs, 'cannot assign to immutable variable `${lhs.value}`')
	}
	if value.typ != previous.value.typ {
		return g.failure(node, 'assignment changes the type of `${lhs.value}`')
	}
	mut result := value
	if node.op != .assign {
		op := match node.op {
			.plus_assign { flat.Op.plus }
			.minus_assign { flat.Op.minus }
			.mul_assign { flat.Op.mul }
			.amp_assign { flat.Op.amp }
			.pipe_assign { flat.Op.pipe }
			.xor_assign { flat.Op.xor }
			else { return g.failure(node, 'unsupported assignment operator `${node.op}`') }
		}
		result = g.binary(node, op, previous.value, value)!
	}
	state.bindings[lhs.value] = Binding{
		value:  Value{
			term: result.term
			typ:  result.typ
		}
		is_mut: true
	}
}

fn (mut g Generator) branch(node &flat.Node, mut state State) ! {
	if node.children_count !in [2, 3] {
		return g.failure(node, 'unsupported conditional')
	}
	condition := g.expression(g.a.child(node, 0), state)!
	if condition.typ != .boolean {
		return g.failure(node, 'if condition must have type bool')
	}
	mut yes := State{
		bindings: state.bindings.clone()
		path:     g.path_and(state.path, condition.term)
	}
	g.statement(g.a.child(node, 1), mut yes)!
	mut no := State{
		bindings: state.bindings.clone()
		path:     g.path_and(state.path, negate(condition.term))
	}
	if node.children_count == 3 {
		g.statement(g.a.child(node, 2), mut no)!
	}
	// Only names already in the outer scope survive a branch. SSA definitions
	// keep both branch values independent, including when one branch returns.
	for name, original in state.bindings.clone() {
		left := yes.bindings[name] or { return g.failure(node, 'lost branch binding `${name}`') }
		right := no.bindings[name] or { return g.failure(node, 'lost branch binding `${name}`') }
		value := if left.value.term == right.value.term {
			left.value
		} else {
			g.define('(ite ${condition.term} ${left.value.term} ${right.value.term})',
				original.value.typ)
		}
		state.bindings[name] = Binding{
			value:  value
			is_mut: original.is_mut
		}
	}
	state.path = g.path_or(yes.path, no.path)
}

fn negate(term string) string {
	return match term {
		'true' { 'false' }
		'false' { 'true' }
		else { '(not ${term})' }
	}
}

fn (mut g Generator) path_and(left string, right string) string {
	if left == 'false' || right == 'false' { return 'false' }
	if left == 'true' { return right }
	if right == 'true' || left == right { return left }
	return g.define('(and ${left} ${right})', .boolean).term
}

fn (mut g Generator) path_or(left string, right string) string {
	if left == 'true' || right == 'true' { return 'true' }
	if left == 'false' { return right }
	if right == 'false' || left == right { return left }
	return g.define('(or ${left} ${right})', .boolean).term
}

fn (mut g Generator) assertion(node &flat.Node, condition string, path string) {
	line, column := source_position(g.source, node.pos.offset)
	start := int(node.pos.offset)
	end := int(node.pos.end)
	description := if start >= 0 && end > start && end <= g.source.len {
		g.source[start..end].trim_space()
	} else {
		'assertion in ${g.function_name}'
	}
	g.obligations << Obligation{
		function_name: g.function_name
		file:          g.file
		line:          line
		column:        column
		description:   description
		smtlib:        '(set-logic QF_BV)\n' + g.definitions.join('\n') +
			'\n(assert ${path})\n(assert (not ${condition}))\n(check-sat)\n'
		inputs:        g.inputs.clone()
	}
}
