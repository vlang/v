module verify

import v.flat

struct Parameter {
	node         flat.NodeId
	name         string
	typ          Scalar
	element_type Scalar
	fixed_length int = -1
}

struct Function {
	node        flat.NodeId
	name        string
	file        string
	parameters  []Parameter
	result_type Scalar
	requires    []flat.NodeId
	ensures     []flat.NodeId
	body        []flat.NodeId
	calls       []string
}

fn (g &Generator) collect_function(id flat.NodeId) !Function {
	node := g.a.node(id)
	if node.generic_params().len > 0 || node.is_static_type_method() || node.is_mut {
		return g.failure(node, 'unsupported function declaration')
	}
	mut parameters := []Parameter{}
	mut requires := []flat.NodeId{}
	mut ensures := []flat.NodeId{}
	mut body := []flat.NodeId{}
	mut names := map[string]bool{}
	mut ignored_receiver := ''
	for child_id in g.a.children_of(node) {
		child := g.a.node(child_id)
		match child.kind {
			.param {
				if child.op == .dot && (node.flags & flat.node_flag_inherited_spec_contract) != 0
					&& parameters.len == 0 && !child.is_mut && ignored_receiver == '' {
					ignored_receiver = child.value
					continue
				}
				if body.len > 0 || requires.len + ensures.len > 0 || child.is_mut
					|| child.op != .none || child.children_count != 0 {
					return g.failure(child, 'unsupported parameter declaration')
				}
				if child.value == '_' || child.value in names {
					return g.failure(child, 'unsupported or duplicate parameter `${child.value}`')
				}
				parameter := g.parameter(child_id)!
				if parameter.typ == .void {
					return g.failure(child, 'a parameter cannot have type void')
				}
				parameters << parameter
				names[child.value] = true
			}
			.fn_contract {
				if body.len > 0 || child.children_count != 1 {
					return g.failure(child, 'unsupported function contract')
				}
				match child.value {
					'requires' { requires << child_id }
					'ensures' { ensures << child_id }
					else { return g.failure(child, 'unknown function contract `${child.value}`') }
				}
			}
			else { body << child_id }
		}
	}
	if requires.len + ensures.len > 0 && 'result' in names {
		return g.failure(node, '`result` is reserved for the postcondition return value')
	}
	if ignored_receiver != '' {
		for child in body {
			if g.mentions_receiver(child, ignored_receiver) {
				return g.failure(node, 'inherited method verification currently requires a receiver-independent body')
			}
		}
	}
	mut calls := []string{}
	g.collect_calls(id, mut calls)!
	result_type := g.scalar(node, node.typ_text())!
	if result_type in [.array, .text] {
		return g.failure(node, 'container return values are unsupported')
	}
	return Function{
		node:        id
		name:        node.value
		parameters:  parameters
		result_type: result_type
		requires:    requires
		ensures:     ensures
		body:        body
		calls:       calls
	}
}

fn (g &Generator) collect_calls(id flat.NodeId, mut calls []string) ! {
	if id == flat.empty_node { return }
	if int(id) < 0 || int(id) >= g.a.nodes.len { return error('invalid verification AST child') }
	node := g.a.node(id)
	if node.kind == .call {
		if node.children_count < 1 { return g.failure(node, 'malformed call expression') }
		callee := g.a.child_node(node, 0)
		if callee.kind != .ident || callee.children_count != 0 || node.value_text() != '' {
			return g.failure(node, 'only direct calls to resolved supported functions are supported')
		}
		if !scalar_cast_name(callee.value) && callee.value !in calls {
			calls << callee.value
		}
	}
	for child in g.a.children_of(node) { g.collect_calls(child, mut calls)! }
}

fn (mut g Generator) order_function(name string, mut colors map[string]int) ! {
	if colors[name] == 2 { return }
	function := g.functions[name] or { return error('unknown verification function `${name}`') }
	if colors[name] == 1 {
		return g.failure(g.a.node(function.node), 'recursive calls require a termination proof and are unsupported')
	}
	colors[name] = 1
	for callee in function.calls {
		if callee !in g.functions {
			return g.failure(g.a.node(function.node), 'call to unsupported or unknown function `${callee}`')
		}
		g.order_function(callee, mut colors)!
	}
	colors[name] = 2
	g.order << name
}

fn (g &Generator) function_dependencies(name string, mut dependencies []string) {
	function := g.functions[name]
	for callee in function.calls {
		if callee !in dependencies {
			dependencies << callee
			g.function_dependencies(callee, mut dependencies)
		}
	}
}

fn (mut g Generator) function(function Function) ! {
	if function.file != '' {
		g.file = function.file
		g.source = g.sources[function.file]
	}
	node := g.a.node(function.node)
	g.function_name = function.name
	g.return_type = function.result_type
	g.ensures = function.ensures
	g.inputs = []Input{}
	g.definitions = []string{}
	g.next_symbol = 0
	g.uses_arrays = false
	g.constant_values = map[string]Value{}
	g.constant_stack = []string{}
	mut dependencies := []string{}
	g.function_dependencies(function.name, mut dependencies)
	g.dependencies = dependencies
	mut state := State{}
	for index, parameter in function.parameters {
		symbol := 'p${index}'
		value := g.parameter_value(parameter, symbol, mut state)
		state.bindings[parameter.name] = Binding{ value: value }
	}
	g.entry_bindings = state.bindings.clone()
	for clause_id in function.requires {
		condition := g.contract_condition(clause_id, mut state, false)!
		state.path = g.path_and(state.path, condition.term)
	}
	if function.requires.len > 0 { g.precondition_feasibility(node, state.path) }
	g.statements(function.body, mut state)!
	if g.return_type != .void && state.path != 'false' {
		return g.failure(node, 'non-void function must return on every path')
	}
	if g.return_type == .void && state.path != 'false' {
		g.check_return(node, Value{ typ: .void }, state)!
	}
}

fn (mut g Generator) contract_condition(clause_id flat.NodeId, mut state State, assume_safety bool) !Value {
	saved_contract := g.in_contract
	saved_assume := g.assume_safety
	g.in_contract = true
	g.assume_safety = assume_safety
	defer {
		g.in_contract = saved_contract
		g.assume_safety = saved_assume
	}
	clause := g.a.node(clause_id)
	condition := g.expression(g.a.child(clause, 0), mut state)!
	if condition.typ != .boolean {
		return g.failure(clause, 'contract condition must have type bool')
	}
	return condition
}

fn (mut g Generator) check_return(return_node &flat.Node, value Value, state State) ! {
	mut post := State{
		bindings: g.entry_bindings.clone()
		path:     state.path
	}
	if value.typ != .void { post.bindings['result'] = Binding{ value: g.stored_value(value) } }
	for clause_id in g.ensures {
		clause := g.a.node(clause_id)
		condition := g.contract_condition(clause_id, mut post, false)!
		line, _ := source_position(g.source, return_node.pos.offset)
		site := if return_node.kind == .fn_decl { 'fallthrough' } else { 'return line ${line}' }
		g.obligation(clause, 'postcondition of `${g.function_name}` at ${site}: ${g.source_text(clause)}',
			condition.term, post.path)
		post.path = g.path_and(post.path, condition.term)
	}
}

fn (mut g Generator) call(node &flat.Node, mut state State) !Value {
	if g.in_contract { return g.failure(node, 'calls inside contract expressions are unsupported') }
	if g.constant_stack.len > 0 {
		return g.failure(node, 'calls inside constant initializers are unsupported')
	}
	callee := g.a.child_node(node, 0)
	if callee.kind != .ident || node.value_text() != '' {
		return g.failure(node, 'unsupported indirect or generic call')
	}
	if callee.value in state.bindings {
		return g.failure(node, 'calls through local bindings are unsupported')
	}
	function := g.functions[callee.value] or {
		return g.failure(node, 'unknown function `${callee.value}`')
	}
	if node.children_count != function.parameters.len + 1 {
		return g.failure(node, 'wrong argument count for `${function.name}`')
	}
	mut has_value_branch := false
	for argument in g.a.children_of(node)[1..] {
		if g.contains_value_branch(argument) { has_value_branch = true }
	}
	mut argument_bindings := map[string]Binding{}
	for index, parameter in function.parameters {
		value := g.expression(g.a.child(node, index + 1), mut state)!
		if has_value_branch && value.promoted {
			return g.failure(node, 'promoted narrow call arguments beside value branches require explicit typed variables')
		}
		converted := g.coerce(node, value, parameter.typ, false)!
		if parameter.typ in [.array, .text] && (converted.element_type != parameter.element_type
			|| (parameter.typ == .array && converted.fixed_length != parameter.fixed_length)) {
			return g.failure(node, 'array argument shape does not match `${parameter.name}`')
		}
		argument_bindings[parameter.name] = Binding{ value: g.stored_value(converted) }
	}
	mut contract := State{ bindings: argument_bindings, path: state.path }
	for clause_id in function.requires {
		clause := g.a.node(clause_id)
		condition := g.contract_condition(clause_id, mut contract, false)!
		g.obligation(node, 'precondition of `${function.name}`: ${g.source_text(clause)}',
			condition.term, contract.path)
		contract.path = g.path_and(contract.path, condition.term)
	}
	mut result := Value{ typ: .void }
	if function.result_type != .void {
		symbol := 'c${g.next_symbol}'
		g.next_symbol++
		g.definitions << '(declare-fun ${symbol} () ${g.sort(function.result_type)})'
		result = Value{ term: symbol, typ: function.result_type }
		line, column := source_position(g.source, node.pos.offset)
		g.inputs << Input{
			name:      'result of ${function.name} at ${line}:${column}'
			symbol:    symbol
			type_name: function.result_type.name()
		}
		contract.bindings['result'] = Binding{ value: result }
	}
	// These hypotheses are usable only when every callee obligation has been
	// proved. The public dependency list lets the solver runner enforce this.
	for clause_id in function.ensures {
		condition := g.contract_condition(clause_id, mut contract, true)!
		contract.path = g.path_and(contract.path, condition.term)
	}
	state.path = contract.path
	return result
}

fn (g &Generator) mentions_receiver(id flat.NodeId, name string) bool {
	if id == flat.empty_node || int(id) < 0 || int(id) >= g.a.nodes.len { return false }
	node := g.a.node(id)
	if node.kind == .ident && node.value == name { return true }
	for child in g.a.children_of(node) {
		if g.mentions_receiver(child, name) { return true }
	}
	return false
}
