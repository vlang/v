module verify

import v.flat

// function_literal checks the body of `fn [x] (a int) int { ... }` for all arguments and
// gives an unmodeled function value. The body runs later, any number of times,
// so what it captures is unknown and can change with every unseen call.
fn (mut g Generator) function_literal(id flat.NodeId, mut state State) !Value {
	node := g.a.node(id)
	if g.in_contract || g.in_induction || g.constant_stack.len > 0 || node.value != ''
		|| g.in_literal || g.validating_defer || g.in_defer {
		return g.failure(node, 'unsupported function literal in this context')
	}
	function := g.collect_function_mode(id, true)!
	result := node.typ_text()
	if function.requires.len + function.ensures.len + function.return_bindings.len > 0
		|| function.parameters.any(it.name in state.bindings && it.typ == .reference)
		|| result.trim_left('?!').starts_with('(') || g.has_checked_parameter(function)
		|| g.declares_checked_types() {
		return g.failure(node, 'unsupported function literal')
	}
	mut body := State{
		path: state.path
	}
	mut statements := []flat.NodeId{}
	for child_id in function.body {
		child := g.a.node(child_id)
		if child.kind != .ident {
			statements << child_id
			continue
		}
		// A capture, as `x` or `mut x`.
		binding := state.bindings[child.value] or {
			return g.failure(child, 'unknown captured variable `${child.value}`')
		}
		body.bindings[child.value] = Binding{
			is_mut: child.is_mut
			value:  g.captured_value(child, binding.value, state, mut body)!
		}
		g.escaped[child.value] = true
	}
	g.shares_locals = true
	if function.aliased { g.aliases_memory = true }
	for parameter in function.parameters {
		g.next_symbol++
		value := g.parameter_value(parameter, 'q${g.next_symbol}', mut body)
		body.bindings[parameter.name] = Binding{
			value:  value
			is_mut: parameter.is_mut
		}
		// Unseen code can write what the caller passes.
		g.escaped[parameter.name] = true
		if parameter.is_mut { g.escaped_headers[parameter.name] = true }
		if value.typ == .array && value.fixed_length < 0 && value.term != '' {
			g.escaped_terms[value.term] = true
		}
	}
	g.literal_body(node, function, statements, mut body)!
	return Value{ typ: .opaque }
}

// captured_value gives what a function literal finds in a captured variable.
fn (mut g Generator) captured_value(node &flat.Node, value Value, state State, mut body State) !Value {
	if value.typ in [.dictionary, .channel, .worker] || value.interface_name != ''
		|| value.record_name in g.interfaces {
		return g.failure(node, 'unsupported captured variable')
	}
	g.escape_value(value, state)
	if value.typ == .reference {
		target := (state.bindings[value.target] or { return g.failure(node, 'reference target is out of scope') }).value
		g.escape_local(value.target, state)
		return Value{
			typ:       .opaque
			pointer:   true
			type_name: if target.typ == .record { '&${target.record_name}' } else { '' }
		}
	}
	fresh := g.havoc_value(node.value, value, mut body)
	if fresh.typ == .array && fresh.term != '' && fresh.fixed_length < 0 {
		g.escaped_terms[fresh.term] = true
	}
	return Value{
		...fresh
		enum_name:  value.enum_name
		alias_name: value.alias_name
		type_name:  value.type_name
	}
}

// literal_body translates the statements of a function literal, whose `return`
// leaves the literal only.
fn (mut g Generator) literal_body(node &flat.Node, function Function, statements []flat.NodeId, mut body State) ! {
	saved_mode := g.return_mode
	saved_type := g.return_type
	saved_element := g.return_element
	saved_fixed := g.return_fixed
	saved_bindings := g.return_bindings
	saved_record := g.return_record
	saved_enum := g.return_enum
	saved_payload := g.return_payload
	saved_scope := g.comptime_scope
	saved_generics := g.current_generics
	saved_deferred := g.deferred.clone()
	saved_frames := g.loop_frames.clone()
	saved_errors := g.err_scopes.clone()
	saved_scopes := g.jump_scopes.clone()
	saved_owner := g.loop_array_owner
	saved_expected := g.expected_enum
	saved_discards := g.discards_payload
	saved_outcome := g.outcome_call
	g.next_symbol++
	g.comptime_scope = g.next_symbol.str()
	g.return_mode = function.return_mode
	g.return_type = function.result_type
	g.return_payload = g.payload_type_name(function)
	g.return_element = function.result_element
	g.return_fixed = function.result_fixed
	g.return_bindings = []ReturnBinding{}
	g.return_record = function.result_record
	g.return_enum = function.result_enum
	g.current_generics = saved_generics.clone()
	g.current_generics << function.generic_names
	g.deferred = []DeferredBlock{}
	g.loop_frames = []LoopFrame{}
	g.err_scopes = []ErrScope{}
	g.jump_scopes = []JumpScope{}
	g.loop_array_owner = ''
	g.expected_enum = ''
	g.discards_payload = false
	g.outcome_call = -1
	g.in_literal = true
	g.memory_write()
	defer {
		g.return_mode = saved_mode
		g.return_type = saved_type
		g.return_payload = saved_payload
		g.return_element = saved_element
		g.return_fixed = saved_fixed
		g.return_bindings = saved_bindings
		g.return_record = saved_record
		g.return_enum = saved_enum
		g.comptime_scope = saved_scope
		g.current_generics = saved_generics
		g.deferred = saved_deferred
		g.loop_frames = saved_frames
		g.err_scopes = saved_errors
		g.jump_scopes = saved_scopes
		g.loop_array_owner = saved_owner
		g.expected_enum = saved_expected
		g.discards_payload = saved_discards
		g.outcome_call = saved_outcome
		g.in_literal = false
		g.memory_write()
	}
	if statements.any(g.a.node(it).kind == .defer_stmt) {
		return g.failure(node, 'a defer in a function literal is unsupported')
	}
	g.statements(statements, mut body)!
	if function.result_type != .void && body.path != 'false' {
		return g.failure(node, 'non-void function must return on every path')
	}
}
