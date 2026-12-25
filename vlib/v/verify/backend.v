module verify

import v.flat
import v.parser
import v.pref

// CTranslation holds the source side of an unsigned expression translation check.
pub struct CTranslation {
	signature   string
	file        string
	line        int
	column      int
	inputs      []Input
	definitions string
	result      string
pub:
	function_name string
}

// prepare_c_translation models a single unsigned expression function. The caller
// must type-check and emit C from the same snapshot before calling obligation.
pub fn prepare_c_translation(file string, source string) !CTranslation {
	mut prefs := pref.new_preferences()
	prefs.preserve_comptime_conditionals = true
	prefs.preserve_fn_contracts = true
	preflight(file, source, prefs)!
	mut p := parser.Parser.new(prefs)
	a := p.parse_text(file, source)
	check_parse_diagnostics(p)!
	mut g := Generator{ a: a, file: file, source: source, word_bits: int(sizeof(int)) * 8 }
	mut decl := flat.empty_node
	for raw in a.file_node_ids {
		for id in a.children_of(a.node(flat.NodeId(raw))) {
			node := a.node(id)
			if node.kind == .module_decl && node.value == 'main' { continue }
			if node.kind != .fn_decl || decl != flat.empty_node {
				return g.failure(node, 'C backend check expects one function in module main')
			}
			decl = id
		}
	}
	if decl == flat.empty_node { return error('missing function for C backend check') }
	f := g.collect_function(decl)!
	node := a.node(decl)
	if f.result_type !in [.unsigned, .unsigned64] || f.parameters.len == 0
		|| f.parameters.any(it.typ != f.result_type) || f.body.len != 1
		|| f.requires.len + f.ensures.len != 0 {
		return g.failure(node, 'expected one return and uniform u32 or u64 parameters and result')
	}
	ret := a.node(f.body[0])
	if ret.kind != .return_stmt || ret.children_count != 1 {
		return g.failure(ret, 'C backend check requires a single return expression')
	}
	mut state := State{}
	mut args := []string{}
	for i, param in f.parameters {
		value := g.parameter_value(param, 'p${i}', mut state)
		state.bindings[param.name] = Binding{ value: value }
		args << '${param.typ.name()} ${param.name}'
	}
	expr := a.child(ret, 0)
	g.check_unsigned_expr(expr, state, 0)!
	value := g.expression(expr, mut state)!
	line, column := source_position(source, ret.pos.offset)
	return CTranslation{
		function_name: f.name
		signature:     '${f.result_type.name()} ${f.name}(${args.join(', ')})'
		file:          file
		line:          line
		column:        column
		inputs:        g.inputs
		definitions:   g.definitions.join('\n')
		result:        value.term
	}
}

fn (g &Generator) check_unsigned_expr(id flat.NodeId, state State, depth int) ! {
	node := g.a.node(id)
	if depth > 64 { return g.failure(node, 'unsigned expression is too deep') }
	if node.kind == .ident && node.value in state.bindings { return }
	if !(node.kind == .paren || (node.kind == .prefix && node.op == .bit_not)
		|| (node.kind == .infix && node.op in [.amp, .pipe, .xor, .plus, .minus, .mul])) {
		return g.failure(node, 'C backend check supports only bitwise expressions and +, - and * over parameters')
	}
	for child in g.a.children_of(node) { g.check_unsigned_expr(child, state, depth + 1)! }
}

// obligation compares the complete function printed by -printfn with the
// source expression for all inputs. Reject unfamiliar output without guessing.
pub fn (t CTranslation) obligation(emitted string) !Obligation {
	body := emitted.trim_space()
	header := t.signature + ' {'
	if t.result == '' || !body.starts_with(header) || !body.ends_with('}') {
		return error('C backend check could not match the emitted function signature')
	}
	statement := body[header.len..body.len - 1].trim_space()
	if !statement.starts_with('return ') || !statement.ends_with(';') {
		return error('C backend check expects a single C return statement')
	}
	expr := statement[7..statement.len - 1]
	if expr.contains('++') || expr.contains('--') {
		return error('unexpected C increment or decrement')
	}
	tokens := expr.replace_each(['(', ' ( ', ')', ' ) ', '~', ' ~ ', '&', ' & ', '^', ' ^ ', '|',
		' | ', '+', ' + ', '-', ' - ', '*', ' * ']).fields()
	if tokens.len > 256 { return error('C backend expression exceeds 256 tokens') }
	mut reader := UnsignedReader{ tokens: tokens }
	for input in t.inputs { reader.parameters[input.name] = input.symbol }
	actual := reader.parse(1)!
	if reader.pos != tokens.len { return error('unexpected trailing C tokens') }
	return Obligation{
		function_name: t.function_name
		file:          t.file
		line:          t.line
		column:        t.column
		description:   if tokens.any(it in ['+', '-', '*']) {
			'C backend unsigned equivalence'
		} else {
			'C backend bitwise equivalence'
		}
		inputs:        t.inputs
		smtlib:        '(set-logic QF_BV)\n${t.definitions}\n(assert (not (= ${t.result} ${actual})))\n(check-sat)\n'
	}
}

struct UnsignedReader {
	tokens []string
mut:
	parameters map[string]string
	pos        int
}

// Parse the emitted expression independently using C precedence, highest
// first: complement, product, sum, AND, XOR, OR. Only parameter symbols enter the SMT.
fn (mut r UnsignedReader) parse(min_precedence int) !string {
	token := r.tokens[r.pos] or { return error('missing C operand') }
	r.pos++
	mut term := ''
	if token == '(' {
		term = r.parse(1)!
		if r.pos >= r.tokens.len || r.tokens[r.pos] != ')' { return error('missing C parenthesis') }
		r.pos++
	} else if token == '~' {
		operand := r.parse(6)!
		term = '(bvnot ${operand})'
	} else {
		term = r.parameters[token] or { return error('unknown C operand `${token}`') }
	}
	for r.pos < r.tokens.len {
		op := r.tokens[r.pos]
		precedence := match op {
			'*' { 5 }
			'+', '-' { 4 }
			'&' { 3 }
			'^' { 2 }
			'|' { 1 }
			else { 0 }
		}
		if precedence < min_precedence { break }
		r.pos++
		right := r.parse(precedence + 1)!
		operator := match op {
			'*' { 'bvmul' }
			'+' { 'bvadd' }
			'-' { 'bvsub' }
			'&' { 'bvand' }
			'^' { 'bvxor' }
			else { 'bvor' }
		}
		term = '(${operator} ${term} ${right})'
	}
	return term
}
