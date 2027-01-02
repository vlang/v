module verify

import v.flat

struct Parameter {
	record_name  string
	node         flat.NodeId
	name         string
	typ          Scalar
	element_type Scalar
	fixed_length int = -1
	enum_name    string
	// The alias a parameter is declared with, which resolves its methods.
	type_name string
	// The alias of an array parameter, such as `strings.Builder` for `[]u8`.
	alias_name string
	// A `mut` parameter is a mutable local of the callee. Its updates reach the
	// caller, so calls to such functions are not modeled yet.
	is_mut bool
}

struct ReturnBinding {
	name string
	typ  Scalar
}

struct Function {
	template_name string
	// The type parameters of a generic function checked once with every
	// type parameter unmodeled; calls to it are not translated.
	generic_names   []string
	measure         string
	return_mode     string
	return_bindings []ReturnBinding
	result_record   string
	result_enum     string
	node            flat.NodeId
	name            string
	file            string
	parameters      []Parameter
	// Two parameters, one of them `mut`, can name the same memory.
	aliased     bool
	result_type Scalar
	// Element type and fixed length of a string or scalar array result.
	result_element Scalar
	result_fixed   int = -1
	// The declared type of an array or unmodeled result, which types its
	// unmodeled elements and resolves its methods.
	result_type_name string
	requires         []flat.NodeId
	ensures          []flat.NodeId
	frame            WriteFrame
	body             []flat.NodeId
	calls            []string
	generic_calls    map[string][]Scalar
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

fn (g &Generator) collect_function(id flat.NodeId) !Function {
	// A method of a generic struct uses the struct's type parameters; it is
	// checked with them unmodeled.
	if declared_generics(g.a, g.a.node(id)).len > g.a.node(id).generic_params().len {
		return g.collect_function_mode(id, true)
	}
	return g.collect_function_mode(id, false) or {
		generics := g.a.node(id).generic_params()
		if generics.len == 0 { return err }
		// A generic function outside the scalar instantiation scheme is
		// checked once for every instantiation, with each type parameter
		// unmodeled.
		g.collect_function_mode(id, true) or { return err }
	}
}

fn (g &Generator) collect_function_mode(id flat.NodeId, opaque_generics bool) !Function {
	node := g.a.node(id)
	generics := if opaque_generics { declared_generics(g.a, node) } else { node.generic_params() }
	template_name := if opaque_generics { '' } else { generics[0] or { '' } }
	if (generics.len > 1 && !opaque_generics) || node.is_mut {
		return g.failure(node, 'unsupported function declaration')
	}
	mut parameters := []Parameter{}
	mut return_bindings := []ReturnBinding{}
	mut requires := []flat.NodeId{}
	mut ensures := []flat.NodeId{}
	mut frame := WriteFrame{}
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
				// The captures of a function literal come before its parameters.
				// `mut p &T` rebinds a pointer of the caller.
				rebinds := child.op == .amp && child.is_mut && template_name == ''
				if (body.len > 0 && node.kind != .fn_literal)
					|| requires.len + ensures.len + return_bindings.len > 0
					|| (child.op !in [.none, .dot] && !rebinds) || child.children_count != 0 {
					return g.failure(child, 'unsupported parameter declaration')
				}
				if child.value != '_' && child.value in names {
					return g.failure(child, 'unsupported or duplicate parameter `${child.value}`')
				}
				// The body sees a variadic parameter `...T` as `[]T`.
				variadic := child.typ_text().starts_with('...')
				declared := if variadic { '[]' + child.typ_text()[3..] } else { child.typ_text() }
				parameter := if rebinds {
					Parameter{ node: child_id, name: child.value, typ: .opaque }
				} else if template_name != '' && child.typ_text() == template_name {
					Parameter{ node: child_id, name: child.value, typ: .type_parameter }
				} else if opaque_generics && type_names(declared).any(it in generics) {
					// Any type that mentions a type parameter is unmodeled; `[]T` is
					// an array of unmodeled elements.
					text := own_type_names(declared.trim_left('&'), generics)
					if text.starts_with('[]') && !text[2..].starts_with('[') {
						Parameter{
							node:         child_id
							name:         child.value
							typ:          .array
							element_type: .opaque
							fixed_length: -1
							type_name:    text
						}
					} else {
						Parameter{
							node:      child_id
							name:      child.value
							typ:       .opaque
							type_name: text
						}
					}
				} else {
					g.parameter(child_id) or {
						// A value the body never reads or writes cannot affect its
						// proofs. Reads and writes are rejected where they occur.
						file, _ := g.node_source(child)
						Parameter{
							node:      child_id
							name:      child.value
							typ:       .opaque
							type_name: if variadic {
								g.type_name_in(g.modules[file], declared)
							} else {
								''
							}
						}
					}
				}
				// Calls still resolve methods through struct receivers only, but any
				// receiver type is an ordinary parameter of the method's own body.
				if child.op == .dot && parameters.len != 0 {
					return g.failure(child, 'a receiver must be the first parameter')
				}
				if parameter.typ == .void {
					return g.failure(child, 'a parameter cannot have type void')
				}
				if child.is_mut && (template_name != '' || parameter.record_name in g.interfaces
					|| !(parameter.typ in [.record, .opaque, .array] || parameter.typ.is_scalar())) {
					return g.failure(child, 'mut parameters must be scalars, plain structs or scalar arrays')
				}
				parameters << Parameter{
					...parameter
					// The body cannot name a parameter `_`.
					name:   if child.value == '_' { '_${parameters.len}' } else { child.value }
					is_mut: child.is_mut
				}
				names[child.value] = true
			}
			.fn_contract {
				if child.value == 'returns' {
					if body.len > 0 || requires.len + ensures.len + return_bindings.len > 0
						|| child.children_count < 2 {
						return g.failure(child, 'unsupported named return declaration')
					}
					for rid in g.a.children_of(child) {
						binding := g.a.node(rid)
						if binding.kind != .ident || binding.value in names {
							return g.failure(binding, 'duplicate or invalid named return binding')
						}
						typ := g.scalar(binding, binding.typ_text())!
						if typ != .boolean && !typ.is_integer() {
							return g.failure(binding, 'named return bindings require scalar types')
						}
						return_bindings << ReturnBinding{ name: binding.value, typ: typ }
						names[binding.value] = true
					}
					continue
				}
				if body.len > 0 || child.children_count !in [1, 2] {
					return g.failure(child, 'unsupported function contract')
				}
				if child.children_count == 2 {
					message := g.a.child_node(child, 1)
					if message.kind != .string_literal || message.children_count != 0 {
						return g.failure(message, 'unsupported function contract message')
					}
				}
				match child.value {
					'decreases' {}
					'modifies' { frame.paths << g.write_path(g.a.child(child, 0))! }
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
	mut aliased := false
	if parameters.any(it.is_mut) {
		// Two `mut` parameters, or a `mut` and a `&` parameter, can name
		// overlapping caller memory, so an update through one can change the
		// other. An immutable array parameter can share a `mut` array's buffer.
		// Every write then changes all memory of the caller. An invariant could
		// be broken through the other name, which no check would see.
		for i, first in parameters {
			for second in parameters[i + 1..] {
				if (first.is_mut || second.is_mut) && g.parameters_may_alias(first, second) {
					if g.holds_invariant(first) || g.holds_invariant(second) {
						return g.failure(node, 'a mut parameter beside another mut or reference parameter can alias a struct with an invariant')
					}
					aliased = true
				}
			}
		}
		if ensures.len + return_bindings.len != 0 {
			return g.failure(node, 'mut parameters do not support postconditions or named returns')
		}
	}
	if parameters.any(it.typ == .reference) && requires.len + ensures.len + return_bindings.len != 0 {
		return g.failure(node, 'reference parameters do not support contracts or named returns')
	}
	result_name := node.typ_text()
	if return_bindings.len == 0 && result_name.starts_with('(') && result_name.ends_with(')') {
		// Unnamed slots are numbered. Contracts cannot name them.
		for i, part in result_name[1..result_name.len - 1].split(',') {
			typ := g.scalar(node, part.trim_space()) or { Scalar.opaque }
			if typ != .boolean && !typ.is_integer() && !typ.is_float() {
				// The values are checked when they are returned; callers know
				// nothing about them.
				return_bindings = []
				break
			}
			return_bindings << ReturnBinding{ name: i.str(), typ: typ }
		}
		if return_bindings.len < 2 {
			return_bindings = []
			if ensures.len > 0 {
				return g.failure(node, 'postconditions cannot name unmodeled results')
			}
		}
	}
	mode := if result_name.starts_with('?') || result_name.starts_with('!') {
		result_name[..1]
	} else {
		''
	}
	generic_result := opaque_generics && type_names(result_name).any(it in generics)
	result_record := if generic_result { '' } else { g.record_type(node, result_name) }
	mut result_element := Scalar.void
	mut result_fixed := -1
	result_type := if template_name != '' && result_name[mode.len..] == template_name {
		Scalar.type_parameter
	} else if generic_result {
		Scalar.opaque
	} else if return_bindings.len > 0 {
		// Named multiple returns are handled as independent scalar slots.
		Scalar.void
	} else if result_record != '' {
		Scalar.record
	} else if mode == '' && result_name.starts_with('[') {
		if element, fixed := g.array_shape(node, result_name) {
			result_element, result_fixed = element, fixed
			Scalar.array
		} else {
			Scalar.opaque
		}
	} else if mode == '' && result_name.starts_with('(') {
		Scalar.opaque
	} else if mode == '' {
		// A result of an unmodeled type is opaque: only opaque values, such as
		// abstract call results, can be returned, and callers cannot read it.
		g.scalar(node, result_name) or { Scalar.opaque }
	} else if result_name[mode.len..] == '' {
		Scalar.void
	} else {
		// An unmodeled option or result payload is opaque; the presence is modeled.
		// A string payload is checked when returned, then forgotten: expanded
		// calls do not join string results.
		payload := g.scalar(node, result_name[mode.len..]) or { Scalar.opaque }
		if payload == .text { Scalar.opaque } else { payload }
	}
	if mode != '' && (return_bindings.len + requires.len + ensures.len != 0
		|| (!result_type.is_integer() && !result_type.is_float() && result_type !in [
			.boolean,
			.void,
			.opaque,
		])) {
		return g.failure(node, 'expected an option or result with a scalar payload and no contracts')
	}
	if parameters.any(it.record_name in g.interfaces) && requires.len + ensures.len + return_bindings.len != 0 {
		return g.failure(node, 'interface parameters do not support contracts or named returns')
	}
	if result_record in g.interfaces { return g.failure(node, 'interface returns are unsupported') }
	if template_name != '' && (requires.len + ensures.len + return_bindings.len != 0
		|| !parameters.any(it.typ == .type_parameter) || parameters.any(it.typ in [
		.record,
		.array,
		.text,
		.opaque,
	])
		|| result_type in [.void, .record, .opaque]) {
		return g.failure(node, 'generic verification requires scalar parameters and a single scalar result without contracts')
	}
	if frame.paths.len > 0 { g.collect_frame_checks(body, mut frame) }
	return Function{
		frame:            frame
		generic_names:    if opaque_generics { generics } else { []string{} }
		template_name:    template_name
		return_mode:      mode
		node:             id
		name:             node.value
		parameters:       parameters
		aliased:          aliased
		result_type:      result_type
		requires:         requires
		ensures:          ensures
		body:             body
		result_record:    result_record
		result_enum:      g.enum_key(node, result_name)
		result_element:   if result_type == .text { Scalar.unsigned8 } else { result_element }
		result_fixed:     result_fixed
		return_bindings:  return_bindings
		result_type_name: if result_type in [.array, .opaque] && !generic_result {
			file, _ := g.node_source(node)
			g.type_name_in(g.modules[file], result_name)
		} else {
			''
		}
	}
}

// opaque_argument passes a value to an unmodeled parameter of a checked
// callee: an unmodeled value as it is, or any other value after checking it.
fn (mut g Generator) opaque_argument(call &flat.Node, id flat.NodeId, mut state State) !Value {
	argument := g.a.node(id)
	if argument.kind == .ident && argument.children_count == 0 && !argument.is_mut {
		if binding := state.bindings[argument.value] {
			if binding.value.typ == .opaque { return binding.value }
		}
	}
	if argument.is_mut {
		return g.failure(call, 'an argument of a type outside the verification model must forward an unmodeled parameter')
	}
	// Any other value, such as `none` or a field, is checked and then not
	// modeled in the callee; locals it points to escape.
	if value := g.opaque_operand(id, state) { return value }
	g.forget_value(id, mut state)!
	return Value{
		typ: .opaque
	}
}

fn (mut g Generator) order_function(name string, mut colors map[string]int) ! {
	if colors[name] == 2 { return }
	function := g.functions[name] or { return error('unknown verification function `${name}`') }
	if colors[name] == 1 {
		return g.failure(g.a.node(function.node), 'mutually recursive calls are unsupported')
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

// function_dependencies finds the callees whose proofs the goals of a function use, also
// through the functions that a call expands.
fn (g &Generator) function_dependencies(name string) []string {
	every := g.policies[name].len > 0 || g.declares_checked_types()
	mut visited := map[string]bool{}
	mut dependencies := []string{}
	g.collect_dependencies(name, every, mut visited, mut dependencies)
	return dependencies
}

fn (g &Generator) collect_dependencies(name string, every bool, mut visited map[string]bool, mut dependencies []string) {
	for callee in g.functions[name].calls {
		if visited[callee] { continue }
		visited[callee] = true
		if every || g.supplies_facts(callee) { dependencies << callee }
		g.collect_dependencies(callee, every, mut visited, mut dependencies)
	}
}

// supplies_facts reports whether a caller assumes something that the proof of a function
// establishes. Without a contract, a call either expands the body, whose goals are then
// checked again for the arguments, or gives an unknown value of the result type.
fn (g &Generator) supplies_facts(name string) bool {
	function := g.functions[name] or { return true }
	return function.ensures.len > 0 || function.frame.paths.len > 0 || g.policies[name].len > 0
}

fn (mut g Generator) check_body(function Function) ! {
	g.current_generics = function.generic_names
	g.smart_cast_roots = map[string]bool{}
	defer {
		g.current_generics = []string{}
	}
	if function.file != '' {
		g.file = function.file
		g.source = g.sources[function.file]
	}
	node := g.a.node(function.node)
	g.current_node = function.node
	g.comptime_scope = ''
	g.function_name = function.name
	g.return_mode = function.return_mode
	g.return_type = function.result_type
	g.return_payload = g.payload_type_name(function)
	g.return_element = function.result_element
	g.return_fixed = function.result_fixed
	g.return_bindings = function.return_bindings
	g.return_record = function.result_record
	g.return_enum = function.result_enum
	g.inline_steps_left = max_inline_steps
	g.ensures = function.ensures
	g.inputs = []Input{}
	g.definitions = []string{}
	g.next_symbol = g.version.next_symbol
	if g.with_context {
		g.source_facts.clear()
		g.loop_repairs.clear()
		g.conjunctions.clear()
	}
	g.range_steps_left = max_range_steps
	g.loop_passes_left = max_loop_translations
	g.describes_calls = false
	g.in_arbitrary = false
	g.avoids_expansion = false
	g.deferred = []DeferredBlock{}
	g.in_defer = false
	g.validating_defer = false
	g.validation_constants = []DeferredConstant{}
	g.uses_arrays = false
	g.uses_floats = false
	g.uses_reals = false
	g.constant_values = map[string]Value{}
	g.text_function_parts.clear()
	g.text_literals.clear()
	g.literal_classes.clear()
	g.mixed_comparisons = 0
	g.text_reads.clear()
	g.text_comparisons.clear()
	g.text_classes.clear()
	g.text_links.clear()
	g.constant_stack = []string{}
	g.escaped = map[string]bool{}
	g.escaped_headers = map[string]bool{}
	g.escaped_terms = map[string]bool{}
	g.shares_locals = false
	g.aliases_memory = false
	g.err_scopes = []ErrScope{}
	g.jump_scopes = []JumpScope{}
	g.array_ranges = map[string]ArrayRange{}
	g.array_copies = map[string]ArrayCopy{}
	g.array_buffers.clear()
	g.array_spare.clear()
	g.array_choices.clear()
	g.array_searches.clear()
	g.record_arrays.clear()
	g.array_cells.clear()
	g.sequence_bounds = map[string]int{}
	g.snapshots = map[string]Value{}
	g.read_scope = ''
	g.it_scope = ''
	g.snapshot_roots = map[string]bool{}
	g.mutable_array_roots.clear()
	g.memory_epoch++
	g.dependencies = g.function_dependencies(function.name)
	mut state := State{}
	for index, parameter in function.parameters {
		symbol := 'p${index}'
		value := g.parameter_value(parameter, symbol, mut state)
		if value.typ == .record { g.record_invariant(node, value, mut state, true)! }
		param := g.a.node(parameter.node)
		if value.typ == .array && parameter.name !in ['', '_'] {
			g.register_array_range(param, value)
		}
		if condition := g.range_condition(param, param.typ_text(), value) {
			state.path = g.path_and(state.path, condition)
		}
		// `p++` moves a pointer parameter.
		moves := value.typ == .reference && g.is_reassigned(node, parameter.name)
			&& !g.declares_checked_types()
		state.bindings[parameter.name] = Binding{
			value:            if moves {
				g.pointer_value(value, state) or { value }
			} else {
				value
			}
			is_mut:           parameter.is_mut || moves
			array_alias_decl: if parameter.typ == .array && parameter.alias_name != '' {
				.parameter
			} else {
				.none
			}
		}
	}
	g.entry_bindings = state.bindings.clone()
	g.shares_locals = g.parameters_share_memory(function, state)
	if function.aliased {
		g.shares_locals = true
		g.aliases_memory = true
		for parameter in function.parameters {
			if parameter.is_mut || parameter.typ == .array {
				g.escape_local(parameter.name, state)
			}
		}
	}
	if g.version.contracts {
		// Both snapshots quantify over the same arbitrary result, independent of the body.
		g.definitions << '(declare-fun candidate_result () ${g.sort(function.result_type)})'
		g.inputs << Input{ name: 'result', symbol: 'candidate_result', type_name: function.result_type.name() }
	}
	for clause_id in function.requires {
		condition := g.contract_condition(clause_id, mut state, false)!
		g.record_fact(condition.term, g.a.child_node(g.a.node(clause_id), 0))
		state.path = g.path_and(state.path, condition.term)
	}
	if function.requires.len > 0 { g.precondition_feasibility(node, state.path) }
	if g.version.enabled { g.version.pre = state.path }
	if g.version.contracts {
		mut post := State{ bindings: state.bindings.clone(), path: state.path }
		post.bindings['result'] = Binding{ value: Value{ typ: function.result_type, term: 'candidate_result' } }
		for clause in function.ensures {
			condition := g.contract_condition(clause, mut post, false)!
			post.path = g.path_and(post.path, condition.term)
		}
		g.version.post = post.path
	}
	if g.implementation != '' && function.name == g.implementation {
		g.expected_result = g.evaluate_reference(function, state.path)!
	}
	g.goto_frames = []GotoFrame{}
	g.open_labels(function.body)
	for index, id in function.body {
		if g.labels_loop(function.body, index) {
			g.reach_label(g.a.node(id), mut state)!
			continue
		}
		if int(id) >= 0 && int(id) < g.a.nodes.len && g.a.node(id).kind == .defer_stmt {
			g.register_defer(g.a.node(id), mut state)!
		} else {
			g.statement(id, mut state)!
		}
	}
	if (g.return_type != .void || g.return_bindings.len > 0) && state.path != 'false' {
		// Complementary `$if` blocks can return on every path together, and so do the
		// arms of a match over every member of an enum. A cast can give another value.
		g.obligation(node, 'function returns on every path', 'false', state.path)
		return
	}
	if g.return_type == .void && g.return_bindings.len == 0 && state.path != 'false' {
		// Reaching the end of a `!` or `?` function without a payload succeeds.
		present := if g.return_mode != '' { 'true' } else { '' }
		g.check_return(node, Value{ typ: .void, present: present }, state)!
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
	if g.in_literal {
		if g.deferred.len > 0 && !g.inline_exit.active { g.run_defers(state)! }
		return
	}
	if g.inline_exit.active {
		g.capture_inline_exit(state.path, value)
		return
	}
	if 'isolated' in g.policies[g.function_name] {
		for name, binding in state.bindings {
			if binding.value.typ == .worker {
				g.obligation(return_node, 'worker `${name}` is joined before return', binding.value.joined, state.path)
			}
		}
	}
	// The return value is already captured. User defers run before
	// the postcondition, with the bindings visible at their declaration.
	mut return_state := state
	mut returned := value
	if value.typ == .array {
		g.check_array_range(return_node, g.a.node(g.functions[g.function_name].node), value, 'return', mut return_state)
	}
	mark := g.order_mark(g.deferred.len > 0, return_state)
	mut after := g.run_defers(return_state)!
	if g.deferred.len > 0 {
		effects := g.effects_since(mark, after)
		if effects.changed.len > 0 || effects.memory {
			// A defer can write the buffer of the array or string it returns.
			returned = g.rewritten_buffers(value)
		}
	}
	if value.typ == .record && g.return_mode == '' {
		g.record_invariant(return_node, value, mut after, false)!
	}
	for param in g.functions[g.function_name].parameters {
		if param.is_mut && param.typ == .record {
			updated := after.bindings[param.name].value
			g.record_invariant(return_node, updated, mut after, false)!
			frame := g.functions[g.function_name].frame
			if frame.paths.len > 0 {
				g.check_frame_exit(return_node, frame, param, updated, after.path)
			}
		}
	}
	mut post := State{
		bindings: g.exit_parameters(after)
		path:     after.path
	}
	if value.typ != .void { post.bindings['result'] = Binding{ value: g.stored_value(returned) } }
	if g.functions[g.function_name].result_type.is_float() && 'no_nan' in g.policies[g.function_name] {
		// Nothing is known about a value that the proof does not model.
		number := if returned.typ.is_float() {
			'(not (fp.isNaN ${returned.term}))'
		} else {
			'false'
		}
		g.obligation(return_node, 'returned value is not NaN', number, post.path)
	}
	if g.version.enabled {
		g.record_version_return(post.path, post.bindings['result'].value.term, returned.typ)
	}
	if g.implementation != '' && g.function_name == g.implementation {
		g.obligation(return_node, 'result equals `${g.reference}`', '(= ${post.bindings['result'].value.term} ${g.expected_result})', post.path)
		g.mark_replay(g.reference)
	}
	g.check_postconditions(return_node, mut post)!
}

// parameters_share_memory reports whether a string that a caller passes, also
// inside another value, can be a view of memory that the function writes
// directly through a parameter. A write then refreshes every string.
fn (g &Generator) parameters_share_memory(function Function, state State) bool {
	for writable in function.parameters {
		if !writable.is_mut { continue }
		target := (state.bindings[writable.name] or { continue }).value
		if target.typ == .opaque { continue }
		for other in function.parameters {
			if other.name == writable.name { continue }
			value := (state.bindings[other.name] or { continue }).value
			if value.typ == .text || value.typ in [.record, .opaque, .reference, .array] {
				return true
			}
		}
		if target.typ == .record && g.holds_buffer(target) && g.record_leaves(target.record_name,
			'', 0).any(it.field.typ == .array) {
			return true
		}
	}
	return false
}

// exit_parameters returns the parameters as a postcondition sees them. V
// evaluates it on exit: an immutable array or string parameter still has its
// length, but code can have written the caller's buffer behind it.
fn (g &Generator) exit_parameters(after State) map[string]Binding {
	mut bindings := g.entry_bindings.clone()
	for name, entry in g.entry_bindings {
		if entry.is_mut { continue }
		current := after.bindings[name] or { continue }
		if current.value.typ == entry.value.typ && entry.value.typ in [.array, .text, .record] {
			bindings[name] = current
		}
	}
	return bindings
}

// rewritten_buffers forgets the contents, but not the lengths, of a dynamic
// array, a string or the string fields of a struct.
fn (mut g Generator) rewritten_buffers(value Value) Value {
	if value.slots.len > 0 {
		return Value{ ...value, slots: value.slots.map(g.rewritten_buffers(it)) }
	}
	if value.typ == .text || (value.typ == .array && value.fixed_length < 0) {
		return Value{
			...value
			term:         g.fresh_array(value.element_type)
			fixed_length: -1
			text_parts:   0
		}
	}
	if value.typ != .record { return value }
	mut fields := value.fields.clone()
	for leaf in g.record_leaves(value.record_name, '', 0) {
		if leaf.field.typ == .text { fields[leaf.key] = g.fresh_array(.unsigned8) }
	}
	return Value{
		...value
		fields: fields
	}
}

// collect_return_arms follows only the result of each branch. A destructuring
// assignment in a condition or earlier statement does not return from the function.
fn (mut g Generator) collect_return_arms(id flat.NodeId) {
	node := g.a.node(id)
	if (node.kind == .block && node.value == 'comma_exprs')
		|| (node.kind == .expr_stmt && node.children_count == 1 && g.a.child_node(node, 0).kind == .call) {
		g.return_arms << id
		return
	}
	if node.children_count == 0 { return }
	match node.kind {
		.if_expr, .match_stmt {
			for child in g.a.children_of(node)[1..] { g.collect_return_arms(child) }
		}
		.comptime_if {
			for child in g.a.children_of(node) { g.collect_return_arms(child) }
		}
		.block, .match_branch { g.collect_return_arms(g.a.children_of(node).last()) }
		else {}
	}
}

fn (mut g Generator) check_named_return(node &flat.Node, mut state State) ! {
	if node.children_count == 1
		&& g.a.child_node(node, 0).kind in [.if_expr, .match_stmt, .comptime_if] {
		id := g.a.child(node, 0)
		// Numbered slots have no names for a postcondition to observe.
		if g.return_bindings[0].name == '0' && g.ensures.len == 0 {
			g.expression(id, mut state)!
			g.check_return(node, Value{ typ: .void }, state)!
			return
		}
		count := g.return_arms.len
		defer { g.return_arms.trim(count) }
		g.collect_return_arms(id)
		g.expression(id, mut state)!
		if state.path != 'false' {
			// An enum cast can miss every arm of a match without an else.
			// On any path left over, nothing is known about the returned slots.
			mut unknown := []Value{}
			for slot in g.return_bindings {
				unknown << g.fresh_scalar('unmatched result ${slot.name}', slot.typ)
			}
			g.check_result_postconditions(node, unknown, state)!
		}
		return
	}
	if node.children_count == 1 && g.a.child_node(node, 0).kind == .call {
		// Forward every slot of a multiple-return call.
		mut outputs := []Value{}
		g.call_with_results(g.a.child_node(node, 0), mut state, true, false, mut outputs)!
		if outputs.len != g.return_bindings.len {
			return g.failure(node, 'forwarded call returns the wrong number of values')
		}
		for i, slot in g.return_bindings {
			if outputs[i].typ != slot.typ {
				return g.failure(node, 'forwarded call returns different slot types')
			}
		}
		g.check_result_postconditions(node, outputs, state)!
		return
	}
	// A comma block wraps each operand in an expression statement.
	operands := if node.kind == .block {
		g.a.children_of(node).map(g.a.child(g.a.node(it), 0))
	} else {
		g.a.children_of(node)
	}
	if operands.len != g.return_bindings.len {
		return g.failure(node, 'multiple returns require one explicit expression per slot')
	}
	// V can run the statements of `if c { ...; x }` before the other results.
	has_value_branch := operands.any(g.contains_value_branch(it))
	active := operands.any(g.can_change(it))
	mut marks := [g.order_mark(active, state)]
	mut values := []Value{}
	for i, slot in g.return_bindings {
		value := g.expression(operands[i], mut state)!
		if active {
			marks << g.order_mark(true, state)
			restart_operand(marks, mut state)
		}
		if has_value_branch && value.promoted {
			return g.failure(node, 'promoted narrow returns beside value branches require typed locals')
		}
		values << g.convert_value(node, value, slot.typ, '')!
	}
	if active {
		g.join_operands(operands, marks, mut state)
		values = g.settle_operands(operands, values, marks, state)!
	}
	g.check_result_postconditions(node, values, state)!
}

fn (mut g Generator) check_result_postconditions(node &flat.Node, values []Value, state State) ! {
	mut bindings := g.entry_bindings.clone()
	slots := g.return_bindings.map(it.name)
	for i, slot in g.return_bindings { bindings[slot.name] = Binding{ value: values[i] } }
	// Capture every slot before running user defers.
	after := g.run_defers(state)!
	for name, binding in g.exit_parameters(after) {
		if name !in slots { bindings[name] = binding }
	}
	mut post := State{ bindings: bindings, path: after.path }
	g.check_postconditions(node, mut post)!
}

fn (mut g Generator) check_postconditions(return_node &flat.Node, mut post State) ! {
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

// The type of an option value whose payload type is not recorded.
const option_type_name = '?'

fn (g &Generator) is_array_copy_call(node &flat.Node) bool {
	if node.kind != .call || node.children_count != 1 || node.is_mut { return false }
	callee := g.a.child_node(node, 0)
	return callee.kind == .selector && callee.value in ['clone', 'reverse'] && callee.children_count == 1
}

fn (mut g Generator) call(node &flat.Node, mut state State) !Value {
	return g.call_into(node, '', mut state)
}

// Pass the destination only to the outer call. Method resolution still
// decides whether clone() or reverse() is the built-in array operation.
fn (mut g Generator) call_into(node &flat.Node, local string, mut state State) !Value {
	if !g.in_contract && node.children_count > 0
		&& g.a.child_node(node, 0).value == '__v_isreftype' {
		return g.fresh_scalar(g.source_text(node), .boolean)
	}
	mut outputs := []Value{}
	value := g.translate_call(node, local, mut state, false, false, mut outputs)!
	if value.present != '' {
		if g.in_contract || g.constant_stack.len > 0
			|| value.typ in [.dictionary, .channel, .worker, .reference] || value.interface_name != '' {
			return g.failure(node, 'fallible call requires a handler')
		}
		// V accepts the call without a handler only as a value of an option type.
		g.escape_value(value, state)
		return Value{ typ: .opaque, type_name: option_type_name }
	}
	return value
}

fn (mut g Generator) call_with_results(node &flat.Node, mut state State, named bool, worker bool, mut outputs []Value) !Value {
	return g.translate_call(node, '', mut state, named, worker, mut outputs)
}

fn (mut g Generator) translate_call(node &flat.Node, local string, mut state State, named bool, worker bool, mut outputs []Value) !Value {
	// The callee can write unmodeled memory, once the arguments were read, and an
	// expanded body reuses names of the caller.
	defer {
		if !g.reads_field_endpoint(node, state) { g.memory_write() }
	}
	wanted := g.outputs_wanted
	g.outputs_wanted = 0
	if g.in_contract { return g.failure(node, 'calls inside contract expressions are unsupported') }
	if g.constant_stack.len > 0 {
		return g.failure(node, 'calls inside constant initializers are unsupported')
	}
	callee_id := g.callee_id(node)
	callee := g.a.node(callee_id)
	instantiated := callee_id != g.a.child(node, 0)
	mut argument_ids := []flat.NodeId{}
	mut target := callee.value
	mut concrete := Scalar.void
	if callee.kind == .index && !g.is_computed_callee(callee) {
		target, concrete = g.generic_target(callee)!
		if target in state.bindings {
			return g.failure(node, 'calls through local bindings are unsupported')
		}
	} else if callee.kind == .selector && callee.children_count == 2 && callee.value == '$' {
		if named || worker { return g.failure(node, 'unsupported compile-time method call') }
		return g.reflected_call(node, callee, mut state)
	} else if g.is_enum_parser(callee, state) {
		// `Color.from(x)!`: V generates the function.
		if named || worker { return g.failure(node, 'unsupported call of a generated function') }
		return g.unknown_call(node, mut state)
	} else if callee.kind == .selector {
		if int(callee_id) !in g.method_targets
			&& g.conditional_functions.keys().any(it.ends_with('.${callee.value}')) {
			// The method can be one that some builds do not call.
			if named || worker || callee.children_count != 1 || g.in_contract {
				return g.failure(node, 'unsupported call of a function with an `if` attribute')
			}
			return g.conditional_method_call(node, callee, mut state)
		}
		if callee.children_count == 1 {
			if root := g.address_root(g.a.child(callee, 0)) {
				if g.smart_cast_roots[root] {
					if worker {
						return g.failure(node, 'methods of a value checked with `is` are unsupported')
					}
					receiver_id := g.a.child(callee, 0)
					start := g.order_mark(true, state)
					receiver := g.forgotten_value(receiver_id, mut state)!
					result := g.unknown_method_call(node, receiver_id, receiver, callee.value,
						start, mut state)!
					if !named { return result }
					// `a, b := x.f()`
					for _ in 0 .. wanted { outputs << Value{ typ: .opaque } }
					g.abstract_present = g.fresh_scalar('the call succeeded', .boolean).term
					return Value{ typ: .void }
				}
			}
		}
		target = g.method_targets[int(callee_id)] or {
			// Decide before evaluating the receiver. An override goes
			// through ordinary dispatch and must evaluate it only once.
			if callee.value == 'clone' && node.children_count == 1 && callee.children_count == 1
				&& (g.array_copy_override(g.a.child_node(callee, 0), 'clone', state) or {
					unresolved_type
				}) == '' {
				receiver := g.a.child_node(callee, 0)
				if source := g.scalar_slice_source(receiver, state) {
					return g.array_view(receiver, source.value, '', true, mut state)
				}
				capture := local != '' && !receiver.is_mut
				value := if capture {
					g.array_copy_receiver(g.a.child(callee, 0), local, mut state)!
				} else {
					g.expression(g.a.child(callee, 0), mut state)!
				}
				if value.typ == .array && value.fixed_length < 0 {
					// A named receiver and its clone have independent buffers.
					// A temporary snapshot already belongs to the destination.
					if capture && value.element_type == .opaque {
						if records := g.local_records(receiver, state) {
							term := g.array_term(value.element_type, value.term)
							g.record_arrays['${local} ${term}'] = records
							return Value{ ...value, term: term }
						}
						if '${local} ${value.term}' in g.record_arrays { return value }
					}
					return Value{ ...value, term: g.copied_array_term(value, true) }
				}
				if value.typ == .opaque && container_kind(value.type_name) in ['array', 'map']
					&& !value.pointer {
					return value
				}
				// A string clone has the same bytes in a new buffer.
				if value.typ == .text {
					return value
				}
			}
			if method := g.abstract_methods[int(callee_id)] {
				if value := g.flag_enum_zero(node, state) { return value }
				if !named {
					return g.abstract_method_call(node, callee, local, method, worker, false, mut state)
				}
				g.abstract_outputs = []
				g.named_wanted = wanted
				defer { g.named_wanted = 0 }
				g.abstract_method_call(node, callee, local, method, worker, true, mut state)!
				outputs << g.abstract_outputs
				return Value{
					typ: .void
				}
			}
			if value := g.flag_enum_zero(node, state) { return value }
			if !named && !worker && callee.children_count == 1 {
				return g.abstract_method_call(node, callee, local, callee.value, false, false, mut state)
			}
			return g.failure(node, 'unresolved method')
		}
		if target.starts_with('C.') {
			if named || worker {
				return g.failure(node, 'abstract calls cannot be spawned or destructured')
			}
			if g.is_unknown_function(target) { return g.unknown_call(node, mut state) }
			return g.abstract_call(node, target, g.a.children_of(node)[1..], mut state)
		}
		argument_ids << g.a.child(callee, 0)
	} else if callee.value in state.bindings {
		if named && !worker {
			return g.unknown_results(node, wanted, mut state, mut outputs)
		}
		return g.function_value_call(node, state.bindings[callee.value].value, named || worker, mut
			state)
	}
	if g.is_computed_callee(callee) {
		if worker || (g.can_change(callee_id) && callee.kind == .cast_expr) {
			return g.failure(node, 'unsupported indirect call')
		}
		if callee.kind == .call && g.a.children_of(node)[1..].any(g.can_change(it)) {
			return g.failure(node, 'unsupported indirect call')
		}
		g.forget_value(callee_id, mut state)!
		if named { return g.unknown_results(node, wanted, mut state, mut outputs) }
		return g.unknown_call(node, mut state)
	}
	if g.is_unknown_function(target) && callee.kind == .ident {
		if worker { return g.failure(node, 'an unknown function cannot be spawned') }
		if named { return g.unknown_results(node, wanted, mut state, mut outputs) }
		return g.unknown_call(node, mut state)
	}
	if g.is_interface_method(target)
		&& g.has_checked_function(g.signatures[target].parameters.len) {
		return g.failure(node, 'interface methods with range or invariant parameters are unsupported')
	}
	argument_ids << g.a.children_of(node)[1..]
	argument_ids = argument_ids.map(g.unwrap_value(it))
	if g.conditional_functions[target] {
		return g.conditional_call(node, target, argument_ids, named || worker, mut state)
	}
	for id in argument_ids { g.forward_arrays(id, state)! }
	if instantiated {
		if named || worker || !g.can_abstract(target) {
			return g.failure(node, 'unsupported generic method call')
		}
		return g.abstract_call(node, target, argument_ids, mut state)
	}
	if callee.kind == .index && concrete == .void {
		// An explicit instantiation other than a scalar one uses the generic
		// signature only, whose type parameters are unmodeled.
		// A template body was proved for every instantiation only if some
		// call made it check the type parameter unmodeled.
		if worker || !g.can_abstract(target) || (g.functions[target].template_name != ''
			&& !g.template_is_opaque(target)) {
			return g.failure(node, 'unsupported generic call target')
		}
		if named { return g.abstract_results(node, target, argument_ids, mut state, mut outputs) }
		return g.abstract_call(node, target, argument_ids, mut state)
	}
	if target in g.abstract_targets || (target in g.functions && !worker && concrete == .void
		&& !g.arguments_fit(g.functions[target], argument_ids, state) && g.can_abstract(target)
		&& !g.has_checked_parameter(g.functions[target])) || (target !in g.functions && target !in g.override_groups
		&& g.can_abstract(target)) || (target in g.functions && !named && !worker
		&& concrete == .void && g.can_abstract(target)
		&& (g.has_element_address_argument(g.functions[target], argument_ids)
			|| g.has_opaque_reference_argument(g.functions[target], argument_ids, state))
		&& !g.has_checked_parameter(g.functions[target])) || (named && target in g.functions
		&& (g.functions[target].return_bindings.len == 0
			|| g.functions[target].parameters.any(it.typ == .reference || it.is_mut))
		&& g.can_abstract(target) && !g.has_checked_parameter(g.functions[target])) {
		// A skipped template is called through its generic signature, even
		// with a scalar type argument.
		if worker {
			return g.failure(node, 'abstract calls cannot be spawned')
		}
		if named {
			return g.abstract_results(node, target, argument_ids, mut state, mut outputs)
		}
		return g.abstract_call(node, target, argument_ids, mut state)
	}
	is_group := target in g.override_groups
	declaration := if is_group {
		g.override_function(node, target)!
	} else {
		g.functions[target] or { return g.failure(node, 'unknown function `${target}`') }
	}
	if declaration.template_name != '' && concrete == .void {
		// An inferred call such as `same(x)` makes the template be checked
		// with its type parameter unmodeled; the call uses its signature.
		if worker || !g.can_abstract(target) || !g.template_is_opaque(target) {
			return g.failure(node, 'generic calls require an explicit scalar type argument')
		}
		if named { return g.abstract_results(node, target, argument_ids, mut state, mut outputs) }
		return g.abstract_call(node, target, argument_ids, mut state)
	}
	if declaration.generic_names.len > 0 {
		// The body was checked with unmodeled type parameters; a call uses the
		// declared signature only.
		if worker || concrete != .void || !g.can_abstract(target) {
			return g.failure(node, 'calls to generic functions with unmodeled type parameters are unsupported')
		}
		if named { return g.abstract_results(node, target, argument_ids, mut state, mut outputs) }
		return g.abstract_call(node, target, argument_ids, mut state)
	}
	if !is_group && !named && !worker && concrete == .void && declaration.requires.len == 0
		&& g.can_abstract(target) && g.omits_or_names_arguments(declaration, argument_ids)
		&& !g.has_checked_parameter(declaration) {
		// Defaults and named fields of a trailing `@[params]` struct, or a
		// variadic tail, are matched to the declared signature only.
		return g.abstract_call(node, target, argument_ids, mut state)
	}
	function := if concrete == .void { declaration } else { declaration.specialize(concrete) }
	if !named && !worker && function.return_bindings.len > 0 {
		// `f(x)` as a statement, or as the last one of a branch that gives several values.
		mut results := []Value{}
		g.call_with_results(node, mut state, true, false, mut results)!
		for result in results { g.escape_value(result, state) }
		return Value{ typ: .opaque }
	}
	if named != (function.return_bindings.len > 0) {
		return g.failure(node, 'multiple returns require direct destructuring or forwarding of the call')
	}
	if argument_ids.len != function.parameters.len {
		return g.failure(node, 'wrong argument count for `${function.name}`')
	}
	// A call to a function with a `mut` parameter is never expanded. The
	// caller's variable gets a fresh value after the call.
	mut_call := function.parameters.any(it.is_mut)
	mut mut_targets := []string{}
	if mut_call {
		if function.return_mode != '' && !worker && !named && concrete == .void
			&& g.can_abstract(target) && !g.has_checked_parameter(function) {
			// A fallible call is not expanded; through its signature, its `mut`
			// arguments get fresh values and its outcome is unknown.
			return g.abstract_call(node, target, argument_ids, mut state)
		}
		if function.return_mode != '' || worker || named {
			return g.failure(node, 'fallible, spawned or multiple-return calls with mut parameters are unsupported')
		}
		g.check_local_effect(node)!
	}
	mut has_value_branch := false
	for argument in argument_ids {
		if g.contains_value_branch(argument) { has_value_branch = true }
	}
	if has_value_branch && function.parameters.any(it.typ in [.record, .reference]) {
		if !named && !worker && !is_group && concrete == .void && g.can_abstract(target)
			&& !g.has_checked_parameter(function) {
			return g.abstract_call(node, target, argument_ids, mut state)
		}
		return g.failure(node, 'struct or reference arguments beside value branches require explicit local snapshots')
	}
	if is_group && !named && !worker && concrete == .void && !g.has_checked_parameter(function)
		&& (function.return_mode != '' || !g.arguments_fit(function, argument_ids, state) || (!mut_call && (callee.kind in [
			.selector,
			.index,
		]
			|| function.parameters.any(it.typ == .reference || it.record_name in g.interfaces)))) {
		// The call uses what the declarations for all targets have in common.
		if signature := g.group_signature(target) {
			return g.abstract_call_with(node, target, signature, argument_ids, mut state)
		}
	}
	// An earlier argument can round to f32 before it reaches an f64 parameter.
	mut snapshot_before := 0
	if argument_ids.len > 1 && function.parameters.any(it.typ == .float64) {
		for i := argument_ids.len - 1; i > 0; i-- {
			if g.snapshots_earlier_arguments(argument_ids[i]) {
				snapshot_before = i
				break
			}
		}
	}
	mut argument_bindings := map[string]Binding{}
	// Copies of the caller's reference targets, by the callee's binding name.
	mut reference_targets := map[string]string{}
	// A body that cannot be expanded is described by its signature instead, which
	// evaluates the arguments again.
	repeats := argument_ids.any(g.can_change(it))
	unbound := if repeats { g.checkpoint(state) } else { Checkpoint{} }
	active := argument_ids.len > 1 && repeats
	mut marks := [g.order_mark(active, state)]
	for index, parameter in function.parameters {
		if active && index > 0 {
			marks << g.order_mark(true, state)
			restart_operand(marks, mut state)
		}
		if parameter.is_mut {
			name, value := g.mut_argument(node, parameter, argument_ids[index], state)!
			if value.typ == .record { g.record_invariant(node, value, mut state, false)! }
			g.check_array_range(node, g.a.node(parameter.node), value, 'argument', mut state)
			mut_targets << name
			argument_bindings[parameter.name] = Binding{ value: value, is_mut: true }
			continue
		}
		if parameter.typ == .opaque {
			argument_bindings[parameter.name] = Binding{
				value: g.opaque_argument(node, argument_ids[index], mut state)!
			}
			continue
		}
		if parameter.typ == .reference {
			binding, referenced := g.reference_argument(parameter, argument_ids[index], mut state, mut
				argument_bindings)!
			argument_bindings[parameter.name] = Binding{ value: binding }
			if pointed := state.bindings[referenced] {
				if pointed.value.typ == .record {
					g.record_invariant(node, pointed.value, mut state, false)!
				}
			}
			if referenced in reference_targets.values() {
				// Two parameters would alias one local; each copy is independent.
				return g.failure(node, 'the same local is passed by reference twice')
			}
			reference_targets[binding.target] = referenced
			continue
		}
		mut value := if unmodeled := g.scalar_argument(parameter, argument_ids[index], state) {
			unmodeled
		} else if parameter.typ.is_float() {
			g.float_initializer(argument_ids[index], parameter.typ, index < snapshot_before, mut state)!
		} else {
			g.expecting_enum(argument_ids[index], parameter.enum_name, mut state)!
		}
		if index == 0 && callee.kind == .selector && value.interface_name != '' {
			if callee.value !in g.interfaces[value.interface_name] {
				return g.failure(node, 'method is not a member of this interface')
			}
			value = Value{ ...value, interface_name: '' }
		}
		if has_value_branch && value.promoted {
			return g.failure(node, 'promoted narrow call arguments beside value branches require explicit typed variables')
		}
		if parameter.typ == .record && value.typ == .reference {
			value = g.dereference(node, value, state)!
		}
		value = g.adopt_shape(node, value, parameter.typ, parameter.record_name, parameter.element_type,
			parameter.fixed_length, parameter.type_name, state)!
		mut converted := g.convert_value(node, value, parameter.typ, parameter.record_name)!
		if converted.typ.is_integer() || converted.typ.is_float() || converted.typ == .boolean {
			// The body sees the declared type, such as `time.Duration`.
			converted = Value{
				...converted
				alias_name: parameter.type_name
			}
		}
		if converted.typ == .record { g.record_invariant(node, converted, mut state, false)! }
		param := g.a.node(parameter.node)
		if condition := g.range_condition(param, param.typ_text(), converted) {
			g.safety(node, 'argument in ${param.typ_text()} range', condition, mut state)
		}
		if parameter.typ == .array && converted.typ == .array && converted.element_type == .opaque
			&& parameter.element_type != .opaque
			&& converted.fixed_length == parameter.fixed_length && !g.in_contract && !g.declares_checked_types() {
			// The elements are not modeled here, but the callee knows their type.
			g.escape_value(converted, state)
			term := g.fresh_array(parameter.element_type)
			if parameter.fixed_length < 0 { g.escaped_terms[term] = true }
			converted = Value{ ...converted, element_type: parameter.element_type, term: term }
		}
		if parameter.typ in [.array, .text] && (converted.element_type != parameter.element_type
			|| (parameter.typ == .array && converted.fixed_length != parameter.fixed_length)) {
			return g.failure(node, 'array argument shape does not match `${parameter.name}`')
		}
		g.check_array_range(node, param, converted, 'argument', mut state)
		argument_bindings[parameter.name] = Binding{ value: converted }
	}
	if active {
		// C compilers evaluate arguments in either direction.
		marks << g.order_mark(true, state)
		g.join_operands(argument_ids, marks, mut state)
		for changer in 0 .. argument_ids.len {
			effects := g.order_effects(marks[changer], marks[changer + 1])
			if effects.changed.len == 0 && !effects.memory { continue }
			for index, parameter in function.parameters {
				if index == changer || parameter.is_mut || parameter.typ == .reference { continue }
				argument_bindings[parameter.name] = Binding{
					value: g.settle_operand(argument_ids[index],
						argument_bindings[parameter.name].value,
						OperandGoals{marks[0], marks[index], marks[index + 1]}, effects, state)!
				}
			}
		}
		// The callee reads a `mut` argument or the target of a reference through
		// a pointer, after every argument was evaluated.
		for index, parameter in function.parameters {
			if parameter.is_mut {
				_, value := g.mut_argument(node, parameter, argument_ids[index], state)!
				if value.typ == .record { g.record_invariant(node, value, mut state, false)! }
				g.check_array_range(node, g.a.node(parameter.node), value, 'argument', mut state)
				argument_bindings[parameter.name] = Binding{ value: value, is_mut: true }
			} else if parameter.typ == .reference {
				copy := argument_bindings[parameter.name].value.target
				pointed := state.bindings[reference_targets[copy]] or { continue }
				if pointed.value.typ == .record {
					g.record_invariant(node, pointed.value, mut state, false)!
				}
				argument_bindings[copy] = Binding{ value: pointed.value }
			}
		}
	}
	// The callee's body and contract name its own parameters, which can
	// spell the same paths as the caller's arguments.
	g.memory_epoch++
	saved_read_scope := g.read_scope
	g.next_symbol++
	g.read_scope = g.next_symbol.str()
	defer { g.read_scope = saved_read_scope }
	mut contract := State{ bindings: argument_bindings, path: state.path }
	expand := !mut_call && (callee.kind in [.selector, .index]
		|| function.parameters.any(it.typ == .reference || it.record_name in g.interfaces)
		|| (worker && function.requires.len + function.ensures.len == 0))
	if is_group && (function.return_mode != '' || expand) {
		return g.failure(node, 'calls to target-specific declarations cannot be expanded')
	}
	container_result := function.result_type in [.array, .text, .opaque]
	// `same(r)` of a view `r` is a view of the same memory.
	passes_shared := argument_bindings.values().any(g.escaped_terms[it.value.term]
		|| it.value.fields.values().any(g.escaped_terms[it]))
	shares_argument := function.result_type == .array && function.result_fixed < 0
		&& g.check_array_result_sharing(node, argument_ids, state)!
	// A call with reference parameters is expanded even without a result: its
	// body, or C code it reaches, can write through them.
	if function.return_mode != '' || (expand && (function.result_type != .void
		|| reference_targets.len > 0) && !container_result) {
		saved_obligations := g.obligations.len
		saved_steps := g.range_steps_left
		// A body that cannot be expanded here, as when it exceeds a budget, is
		// described by its signature only.
		describable := !named && !worker && concrete == .void
			&& !is_group && g.can_abstract(target) && !g.has_checked_parameter(function)
		if describable && g.unexpandable[target] {
			if repeats { g.restore(unbound, mut state) }
			return g.abstract_call(node, target, argument_ids, mut state)
		}
		saved_describes := g.describes_calls
		g.describes_calls = saved_describes || describable
		mut value := g.inline_result(function, mut contract) or {
			g.describes_calls = saved_describes
			if !describable { return err }
			if g.inline_steps_left > 0 { g.unexpandable[target] = true }
			g.obligations = g.obligations[..saved_obligations].clone()
			g.range_steps_left = saved_steps
			if repeats {
				steps := g.inline_steps_left
				g.restore(unbound, mut state)
				g.inline_steps_left = steps
			}
			return g.abstract_call(node, target, argument_ids, mut state)
		}
		g.describes_calls = saved_describes
		if value.typ == .opaque && value.present != '' && value.type_name == 'string' {
			// The caller sees a string of unknown bytes, which can be a view of
			// memory that the arguments reach.
			value = Value{
				...g.fresh_text('result of ${function.name}')
				present: value.present
			}
			g.share_result(node, value, state)!
		}
		state.path = contract.path
		// Write the callee's view of each reference target back to the caller.
		for copy, target in reference_targets {
			updated := contract.bindings[copy] or { continue }
			previous := state.bindings[target] or { continue }
			if updated.value.term != previous.value.term || updated.value.fields != previous.value.fields
				|| updated.value.length != previous.value.length {
				g.check_local_effect(node)!
				state.bindings[target] = Binding{
					value:  updated.value
					is_mut: previous.is_mut
				}
			}
		}
		if g.callee_writes_shared(target) {
			g.call_effects(node, argument_ids, mut state)!
		}
		if g.holds_buffer(value) && g.callee_summary(g.escapes, target) {
			g.check_array_result_sharing(node, argument_ids, state)!
			g.share_result(node, value, state)!
		}
		if g.shares_locals && reference_targets.len > 0 { g.refresh_shared(node, mut state)! }
		g.unseen_call_effects(node, target, argument_ids, mut state)!
		return value
	}
	for clause_id in function.requires {
		clause := g.a.node(clause_id)
		condition := g.contract_condition(clause_id, mut contract, false)!
		g.obligation(node, 'precondition of `${function.name}`: ${g.source_text(clause)}',
			condition.term, contract.path)
		contract.path = g.path_and(contract.path, condition.term)
	}
	if target == g.function_name {
		// Establish the induction hypothesis before assuming postconditions.
		g.check_descent(node, function.measure, mut contract)!
	}
	mut result := Value{ typ: .void }
	if named {
		line, column := source_position(g.source, node.pos.offset)
		for slot in function.return_bindings {
			value := g.fresh_scalar('result of ${function.name}.${slot.name} at ${line}:${column}',
				slot.typ)
			outputs << value
			contract.bindings[slot.name] = Binding{ value: value }
		}
	} else if function.result_type == .record {
		result = g.symbolic_record(function.result_record, 'result of ${function.name}')
		if !is_group && function.body.len > 0 {
			g.record_invariant(node, result, mut contract, true)!
		}
		contract.bindings['result'] = Binding{ value: result }
	} else if function.result_type == .opaque {
		result = Value{
			typ:       .opaque
			type_name: function.result_type_name
			pointer:   is_pointer_type(g.a.node(function.node).typ_text())
			pointee:   scalar_pointee(g.a.node(function.node).typ_text())
		}
		contract.bindings['result'] = Binding{ value: result }
	} else if container_result {
		// Calls to container-returning functions are never expanded.
		line, column := source_position(g.source, node.pos.offset)
		result = g.loop_sequence('result of ${function.name} at ${line}:${column}', Value{
			typ:          function.result_type
			element_type: function.result_element
			fixed_length: function.result_fixed
			type_name:    function.result_type_name
		}, true, mut contract)
		// A defer could change the buffer after the return guard.
		if result.typ == .array && function.body.len > 0 && !function.body.any(g.contains_defer(it)) {
			g.register_array_range(g.a.node(function.node), result)
		}
		contract.bindings['result'] = Binding{ value: result }
	} else if function.result_type.is_float() {
		line, column := source_position(g.source, node.pos.offset)
		result = g.fresh_scalar('result of ${function.name} at ${line}:${column}', function.result_type)
		contract.bindings['result'] = Binding{ value: result }
	} else if function.result_type != .void {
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
	// The callee proves its postconditions for what its arrays and strings hold
	// at the return, which it can have written.
	if function.ensures.len > 0 && g.callee_writes_shared(target) {
		for name, binding in contract.bindings {
			if !binding.is_mut && name != 'result' {
				contract.bindings[name] = Binding{ value: g.rewritten_buffers(binding.value) }
			}
		}
	}
	// Other callees must be proved independently. For a self-call these
	// are induction hypotheses for the strictly smaller argument.
	for clause_id in function.ensures {
		condition := g.contract_condition(clause_id, mut contract, true)!
		contract.path = g.path_and(contract.path, condition.term)
	}
	state.path = contract.path
	// A call that is not expanded can still write through its reference
	// parameters, by itself or through C code it calls.
	for _, referenced in reference_targets {
		previous := state.bindings[referenced] or { continue }
		g.check_local_effect(node)!
		state.bindings[referenced] = Binding{
			is_mut: previous.is_mut
			value:  g.havoc_value(referenced, previous.value, mut state)
		}
	}
	if mut_call && !is_group && function.frame.paths.len > 0 {
		g.apply_write_frame(function, mut_targets, mut contract, mut state)!
	} else {
		for name in mut_targets {
			state.bindings[name] = Binding{
				is_mut: true
				value:  g.havoc_value(name, state.bindings[name].value, mut state)
			}
		}
	}
	// The callee checks its mutable records after running defers. Apply the
	// invariant to the new fields, before any unrelated alias effects.
	if mut_call && !is_group && function.body.len > 0 {
		for name in mut_targets {
			updated := state.bindings[name].value
			if updated.typ == .record { g.record_invariant(node, updated, mut state, true)! }
		}
	}
	if mut_targets.len > 0 {
		g.share_targets(node, target, true, mut_targets, argument_ids.len > 1, state)!
	}
	if g.callee_writes_shared(target) {
		g.call_effects(node, argument_ids, mut state)!
	}
	if g.holds_buffer(result) && g.callee_summary(g.escapes, target) {
		g.check_array_result_sharing(node, argument_ids, state)!
		g.share_result(node, result, state)!
	} else if (shares_argument || passes_shared) && result.term != '' {
		g.escaped_terms[result.term] = true
	}
	if result.typ == .array && result.term != '' { g.escaped_terms[result.term] = true }
	if g.shares_locals && (mut_targets.len > 0 || reference_targets.len > 0) {
		g.refresh_shared(node, mut state)!
	}
	g.unseen_call_effects(node, target, argument_ids, mut state)!
	return result
}

// callee_summary reads a per-function summary of a checked callee, or of any
// declaration of a target-specific group. A summary that is not known yet,
// as for a recursive call, counts as true.
fn (g &Generator) callee_summary(summary map[string]bool, target string) bool {
	names := g.override_groups[target] or { [target] }
	for name in names {
		value := summary[name] or { return true }
		if value { return true }
	}
	return false
}

// A concrete record passed by value can share array elements, but the
// callee gets its own copies of the field headers.
fn (g &Generator) copies_record_argument(argument &flat.Node, parameter Parameter, value Value) bool {
	return argument.kind == .ident && !argument.is_mut && !parameter.is_mut
		&& parameter.typ == .record && value.typ == .record
		&& parameter.record_name == value.record_name && value.record_name !in g.interfaces
}

// unseen_call_effects applies the effects of a checked callee that lets its
// arguments escape, as by storing them in an unmodeled field, or that calls
// unseen code, which can write through any pointer kept by an earlier call.
fn (mut g Generator) unseen_call_effects(node &flat.Node, target string, argument_ids []flat.NodeId, mut state State) ! {
	if g.callee_summary(g.escapes, target) {
		parameters := g.functions[target].parameters
		for index, id in argument_ids {
			argument := g.a.node(id)
			if index < parameters.len && parameters.len == argument_ids.len
				&& parameters[index].typ.is_scalar() && !parameters[index].is_mut {
				// The callee keeps a copy of a number.
				continue
			}
			operand := if argument.kind == .prefix && argument.op == .amp
				&& argument.children_count == 1 {
				g.a.child(argument, 0)
			} else {
				id
			}
			root := g.address_root(operand) or { continue }
			binding := state.bindings[root] or { continue }
			if binding.array_lengths.len > 0 && parameters.len == argument_ids.len
				&& g.copies_record_argument(argument, parameters[index], binding.value) {
				continue
			}
			target_name := if binding.value.typ == .reference { binding.value.target } else { root }
			g.escape_local(target_name, state)
		}
	}
	if g.callee_summary(g.calls_unseen, target) {
		g.current_calls_unseen = true
		g.havoc_written(node, []string{}, map[string]bool{}, false, false, mut state)!
	}
}

// escape_local marks a local, and every array sharing its buffer, as escaped.
fn (mut g Generator) escape_local(name string, state State) {
	g.escaped[name] = true
	binding := state.bindings[name] or { return }
	if binding.value.typ == .array && binding.value.fixed_length < 0 {
		for other, shared in state.bindings {
			if shared.value.typ == .array && shared.value.term == binding.value.term {
				g.escaped[other] = true
			}
		}
	}
}

// callee_writes_shared reports whether a checked callee, or any declaration of
// a target-specific group, can write memory it shares with its caller, such as
// an array argument's buffer that it hands to C. A summary that is not known
// yet, as for a recursive call, counts as writing.
fn (g &Generator) callee_writes_shared(target string) bool {
	names := g.override_groups[target] or { [target] }
	for name in names {
		writes := g.writes_shared[name] or { return true }
		if writes { return true }
	}
	return false
}

// mut_argument resolves the caller variable passed to a `mut` parameter. Only
// a mutable local of the parameter's type can be passed.
fn (g &Generator) mut_argument(call &flat.Node, parameter Parameter, id flat.NodeId, state State) !(string, Value) {
	argument := g.a.node(id)
	if argument.kind != .ident || argument.children_count != 0 {
		return g.failure(call, 'a mut argument must be a mutable local variable')
	}
	binding := state.bindings[argument.value] or {
		return g.failure(argument, 'unknown variable `${argument.value}`')
	}
	value := binding.value
	if !binding.is_mut || value.typ != parameter.typ || value.record_name != parameter.record_name
		|| value.interface_name != '' || (parameter.typ == .array
		&& (value.element_type != parameter.element_type
			|| value.fixed_length != parameter.fixed_length)) {
		return g.failure(argument, 'a mut argument must be a mutable local of the parameter type')
	}
	return argument.value, value
}

// havoc_value returns a fresh value of the same shape after a callee could
// have changed it through a `mut` parameter.
fn (mut g Generator) havoc_value(name string, value Value, mut state State) Value {
	return match value.typ {
		.record { g.symbolic_record(value.record_name, '${name} after call') }
		.array, .text { g.loop_sequence('${name} after call', value, true, mut state) }
		// Unseen code cannot change which local a reference names.
		.opaque, .reference { value }
		else { g.fresh_scalar('${name} after call', value.typ) }
	}
}

// Compare stored arguments at their declared width, before using the callee's
// summary. An unsigned decrease already has a lower bound of zero.
fn (mut g Generator) check_descent(node &flat.Node, measure string, mut contract State) ! {
	previous := g.entry_bindings[measure] or { return g.failure(node, 'missing recursive measure') }
	next := contract.bindings[measure] or { return g.failure(node, 'missing recursive argument') }
	typ := previous.value.typ
	before := previous.value.term
	after := next.value.term
	condition := if typ.is_unsigned() {
		'(bvult ${after} ${before})'
	} else {
		'(and (bvsge ${after} (_ bv0 ${g.width(typ)})) (bvslt ${after} ${before}))'
	}
	g.obligation(node, 'recursive call decreases `${measure}` within the nonnegative integers', condition, contract.path)
	contract.path = g.path_and(contract.path, condition)
}

// is_builtin_panic reports a direct call of V's builtin `panic` with one argument.
// Declaring another `panic` in module main is a compiler error; other modules'
// declarations are qualified before translation.
fn (g &Generator) is_builtin_panic(call &flat.Node, local bool) bool {
	if call.kind != .call || call.children_count != 2 || local || 'panic' in g.functions {
		return false
	}
	callee := g.a.child_node(call, 0)
	return callee.kind == .ident && callee.value == 'panic' && callee.children_count == 0
}

// arguments_fit reports whether the `mut` and reference arguments of a call
// name locals of exactly the parameters' types, as a call of a checked function
// needs. Other calls only use the signature.
fn (g &Generator) arguments_fit(function Function, argument_ids []flat.NodeId, state State) bool {
	if argument_ids.len != function.parameters.len { return true }
	mut targets := map[string]bool{}
	for index, parameter in function.parameters {
		argument := g.a.node(argument_ids[index])
		if parameter.typ == .reference {
			// Two parameters that name one local are not independent.
			mut target := g.address_root(if argument.kind == .prefix && argument.op == .amp {
				g.a.child(argument, 0)
			} else {
				argument_ids[index]
			}) or { '' }
			if binding := state.bindings[target] {
				if binding.value.typ == .reference { target = binding.value.target }
			}
			if target != '' && targets[target] { return false }
			targets[target] = true
		}
		if parameter.is_mut {
			g.mut_argument(argument, parameter, argument_ids[index], state) or { return false }
		} else if parameter.typ == .reference && argument.kind == .ident {
			binding := state.bindings[argument.value] or { return true }
			if binding.value.typ == .opaque { return false }
		} else if parameter.typ == .reference && argument.kind == .prefix && argument.op == .amp
			&& argument.children_count == 1 && g.a.child_node(argument, 0).kind == .ident {
			// `&counter` of a `static` variable, whose value is not modeled.
			binding := state.bindings[g.a.child_node(argument, 0).value] or { continue }
			if binding.value.typ == .opaque { return false }
		}
	}
	return true
}

// Match the transformer's operand_hoists_value_branch and operand_writes_storage.
// Calls without mutable arguments do not by themselves force a snapshot.
fn (g &Generator) snapshots_earlier_arguments(id flat.NodeId) bool {
	if int(id) < 0 || int(id) >= g.a.nodes.len { return false }
	node := g.a.node(id)
	match node.kind {
		.fn_literal, .lambda_expr, .spawn_expr { return false }
		.if_expr, .match_stmt, .or_expr, .assign, .selector_assign, .index_assign { return true }
		.call {
			for i in 1 .. node.children_count {
				if g.a.child_node(node, i).is_mut { return true }
			}
		}
		else {}
	}
	return g.a.children_of(node).any(g.snapshots_earlier_arguments(it))
}

// scalar_argument returns an unmodeled argument of a scalar parameter, such as
// a local set from `C.errno`, which the conversion makes an unknown scalar.
fn (g &Generator) scalar_argument(parameter Parameter, id flat.NodeId, state State) ?Value {
	if !parameter.typ.is_integer() && !parameter.typ.is_float() && parameter.typ != .boolean {
		return none
	}
	return g.opaque_operand(id, state)
}

// contains_comptime_branch reports whether a node contains a `$if`.
fn (g &Generator) contains_comptime_branch(node &flat.Node) bool {
	return node.kind == .comptime_if || g.a.children_of(node).any(int(it) >= 0
		&& int(it) < g.a.nodes.len && g.contains_comptime_branch(g.a.node(it)))
}

// is_builtin_exit reports a direct call of V's builtin `exit`.
fn (g &Generator) is_builtin_exit(call &flat.Node, local bool) bool {
	if call.kind != .call || call.children_count != 2 || local
		|| 'exit' in g.functions || g.in_contract || g.constant_stack.len != 0 {
		return false
	}
	callee := g.a.child_node(call, 0)
	return callee.kind == .ident && callee.value == 'exit' && callee.children_count == 0
}

// builtin_panic evaluates the message and ends the path. A panic terminates the
// program without running defers or postconditions; it is a specified outcome,
// not a safety goal. Use a precondition to show that a panic is unreachable.
fn (mut g Generator) builtin_panic(call &flat.Node, mut state State) ! {
	if g.in_contract || g.constant_stack.len != 0 {
		return g.failure(call, 'panic is unsupported in contracts and constants')
	}
	message := g.expression(g.a.child(call, 1), mut state)!
	if message.typ !in [.text, .opaque] {
		return g.failure(call, 'panic requires a string message')
	}
	if g.forbids_panic() {
		g.obligation(call, 'explicit panic is unreachable', 'false', state.path)
		g.mark_replay('')
	}
	state.path = 'false'
}

// override_function returns the shared interface of a function's target-specific
// declarations. Callers use only this interface, never one particular body.
fn (g &Generator) override_function(node &flat.Node, name string) !Function {
	members := g.override_groups[name]
	first := g.functions[members[0]] or {
		return g.failure(node, 'unavailable declaration of `${name}`')
	}
	for member in members[1..] {
		other := g.functions[member] or {
			return g.failure(node, 'unavailable declaration of `${name}`')
		}
		if !g.same_interface(first, other) {
			return g.failure(node, 'target-specific declarations of `${name}` differ in signature or contract')
		}
	}
	return Function{
		...first
		name: name
	}
}

fn (g &Generator) same_interface(a Function, b Function) bool {
	if a.template_name != '' || b.template_name != '' || a.return_mode != b.return_mode
		|| a.result_type != b.result_type || a.result_record != b.result_record
		|| a.parameters.len != b.parameters.len || a.return_bindings != b.return_bindings
		|| a.requires.len != b.requires.len || a.ensures.len != b.ensures.len {
		return false
	}
	// Only a contract uses the names of the parameters.
	has_contract := a.requires.len + a.ensures.len > 0
	for i, p in a.parameters {
		q := b.parameters[i]
		if (has_contract && p.name != q.name) || p.typ != q.typ || p.record_name != q.record_name
			|| p.element_type != q.element_type || p.fixed_length != q.fixed_length {
			return false
		}
	}
	for i, clause in a.requires {
		if g.source_text(g.a.node(clause)) != g.source_text(g.a.node(b.requires[i])) {
			return false
		}
	}
	for i, clause in a.ensures {
		if g.source_text(g.a.node(clause)) != g.source_text(g.a.node(b.ensures[i])) { return false }
	}
	return true
}

// payload_type_name names the declared payload type of a fallible function.
fn (g &Generator) payload_type_name(function Function) string {
	node := g.a.node(function.node)
	text := node.typ_text()
	if !text.starts_with('?') && !text.starts_with('!') { return '' }
	file, _ := g.node_source(node)
	return g.type_name_in(g.modules[file], text[1..]).trim_left('&')
}

// function_type returns the text of a function type and the module whose names
// it uses, following aliases such as `type Handler = fn (int) bool`.
fn (g &Generator) function_type(module_name string, text string) ?(string, string) {
	mut current := text
	mut current_module := module_name
	for _ in 0 .. 8 {
		if current.starts_with('fn ') || current.starts_with('fn(') {
			return current, current_module
		}
		key := g.type_name_in(current_module, current)
		target := g.aliases[key] or { return none }
		file, _ := g.node_source(g.a.node(g.alias_nodes[key]))
		current_module = g.modules[file]
		current = target
	}
	return none
}

// function_field returns a value for the function-typed field `name` of a
// struct value, through which `s.name(x)` is an abstract call.
fn (g &Generator) function_field(owner Value, name string) ?Value {
	key := match owner.typ {
		.record { owner.record_name }
		.opaque { owner.type_name.trim_left('&').all_before('[') }
		else { owner.record_name }
	}
	id := g.struct_nodes[key] or { return none }
	decl := g.a.node(id)
	file, _ := g.node_source(decl)
	module_name := g.modules[file]
	generics := decl.generic_params()
	mut embedded := []string{}
	for field_id in g.a.children_of(decl) {
		field := g.a.node(field_id)
		if field.kind != .field_decl { continue }
		flags := field.generic_params()[0] or { '' }
		if flags.contains('e') {
			if field.typ_text() != '' { embedded << field.typ_text() }
			continue
		}
		if field.value != name { continue }
		// The call would not check a precondition of the default function.
		if field.children_count > 0 && !g.is_nil(g.a.child(field, 0)) {
			default_value := g.a.child_node(field, 0)
			signature := g.signatures[qualified_function(module_name, default_value.value)] or {
				return none
			}
			if default_value.kind != .ident || signature.has_requires { return none }
		}
		// A type parameter of the struct names no type.
		text := if generics.len > 0 {
			replace_type_names(field.typ_text(), generics, unresolved_type)
		} else {
			field.typ_text()
		}
		fn_type, fn_module := g.function_type(module_name, text)?
		return Value{
			typ:       .opaque
			fn_type:   fn_type
			fn_module: fn_module
		}
	}
	for text in embedded {
		inner := Value{
			typ:       .opaque
			type_name: g.type_name_in(module_name, text)
		}
		if found := g.function_field(inner, name) { return found }
	}
	return none
}

// takes_checked_type reports whether a parameter of a signature has a type
// whose values need a check that an abstract call does not make: an integer
// range, or a struct `invariant`. The proof of the function that runs, such
// as an interface implementation, assumes them.
fn (g &Generator) takes_checked_type(signature Signature) bool {
	for parameter in signature.parameters {
		// `T` can be any such type that the program declares.
		names := type_names(parameter.typ)
		if names.any(it.contains(unresolved_type) || it in g.current_generics)
			&& g.declares_checked_types() {
			return true
		}
		if g.checked_type(signature.module_name, parameter.typ, true) { return true }
	}
	return false
}

// has_checked_function reports whether a function with as many parameters takes a
// range or a struct with an `invariant`. V accepts it for a function type or an
// interface method that declares the plain type.
fn (g &Generator) has_checked_function(count int) bool {
	if !g.declares_checked_types() { return false }
	for name, signature in g.signatures {
		if signature.parameters.len == count && !name.starts_with('fn value ')
			&& g.takes_checked_type(signature) {
			return true
		}
	}
	return false
}

// declares_checked_types reports whether any loaded source declares an integer
// range or a struct with an `invariant`.
fn (g &Generator) declares_checked_types() bool {
	for _, id in g.alias_nodes {
		if g.a.node(id).integer_range() != '' { return true }
	}
	for name, _ in g.struct_nodes {
		if g.has_invariant(name) { return true }
	}
	return false
}

// mentions_range reports whether a type names an integer range, also as a
// type argument, as in `Box[Percent]`.
fn (g &Generator) mentions_range(module_name string, typ string) bool {
	for name in type_names(typ) {
		if name in builtin_type_names { continue }
		if (name in g.alias_nodes && g.range_alias(name))
			|| g.checked_type(module_name, name, false) {
			return true
		}
	}
	return false
}

// checked_type reports whether a type is or contains, as `[]T` does, an
// integer range or, with `invariants`, a struct with an `invariant`.
fn (g &Generator) checked_type(module_name string, typ string, invariants bool) bool {
	mut text := typ
	for text != '' {
		if text.starts_with('...') {
			text = text[3..]
		} else if text[0] in [`&`, `?`, `!`] {
			text = text[1..]
		} else if text[0] == `[` {
			text = text.all_after_first(']')
		} else {
			break
		}
	}
	if text in builtin_type_names { return false }
	key := g.type_name_in(module_name, text)
	if key in g.alias_nodes && g.range_alias(key) { return true }
	return invariants
		&& (g.has_invariant(key) || g.has_invariant(g.resolved_type_text(module_name, text)))
}

// function_value_call translates a call through a function-typed parameter or
// field, such as `predicate(x)`, as an abstract call through the declared type. The
// function value can be any function or closure of the caller's, so it can
// write any memory the caller exposed, like an opaque argument.
fn (mut g Generator) function_value_call(node &flat.Node, callee Value, restricted bool, mut state State) !Value {
	if callee.fn_type == '' && !restricted && callee.typ == .opaque && !g.in_contract
		&& !g.declares_checked_types() {
		return g.unknown_call(node, mut state)
	}
	if callee.fn_type == '' || restricted {
		return g.failure(node, 'calls through local bindings are unsupported')
	}
	signature := fn_type_signature(callee.fn_type, callee.fn_module) or {
		return g.failure(node, 'unsupported function type `${callee.fn_type}`')
	}
	if g.takes_checked_type(signature) || g.has_checked_function(signature.parameters.len) {
		return g.failure(node, 'function values with range or invariant parameters are unsupported')
	}
	// Results resolve in the module that spells the type.
	name := 'fn value ${callee.fn_module} ${callee.fn_type}'
	g.signatures[name] = signature
	g.receiver_carries_pointers = true
	return g.abstract_call_with(node, name, signature, g.a.children_of(node)[1..], mut state)
}

// unknown_call translates a call of a function that is not known: it can be any
// function, so its result has the kind that the use of the call needs.
fn (mut g Generator) unknown_call(node &flat.Node, mut state State) !Value {
	if g.in_contract || g.constant_stack.len > 0 || g.declares_checked_types() {
		return g.failure(node, 'unsupported call of an unknown function')
	}
	arguments := g.a.children_of(node)[1..]
	active := arguments.len > 1 && arguments.any(g.can_change(it))
	mut marks := [g.order_mark(active, state)]
	for index, argument in arguments {
		if active { restart_operand(marks, mut state) }
		g.hand_over(argument, mut state)!
		g.expose_argument(argument, g.a.child_node(node, 0), index, state)!
		if active { marks << g.order_mark(true, state) }
	}
	if active {
		g.join_operands(arguments, marks, mut state)
		g.check_operand_goals(arguments, marks, state)!
	}
	g.unseen_effect(node, true, mut state)!
	return Value{
		typ:     .opaque
		present: if g.outcome_call == int(g.a.child(node, 0)) {
			g.fresh_scalar('the call succeeded', .boolean).term
		} else {
			''
		}
	}
}

// reflected_call translates `x.$method(a)`: it can call any method.
fn (mut g Generator) reflected_call(node &flat.Node, callee &flat.Node, mut state State) !Value {
	conditional := g.conditional_functions.keys().any(it.contains('.') && !is_c_type(it))
	if g.declares_checked_types()
		|| (conditional && g.a.children_of(node)[1..].any(g.can_change(it))) {
		return g.failure(node, 'unsupported compile-time method call')
	}
	for name, signature in g.signatures {
		// Only a method can be called this way.
		if !name.contains('.') || is_c_type(name) { continue }
		if signature.has_requires || g.takes_checked_type(signature) {
			return g.failure(node, 'a compile-time method call can have preconditions')
		}
	}
	receiver := g.a.child(callee, 0)
	root := g.address_root(receiver) or { '' }
	if root !in state.bindings || g.can_change(receiver) {
		return g.failure(node, 'a compile-time method call requires a local receiver')
	}
	g.forget_value(receiver, mut state)!
	g.expose_place(callee, receiver, state)!
	if g.a.node(receiver).kind == .ident {
		g.share_targets(callee, '', false, [root], true, state)!
		if state.bindings[root].value.typ == .reference {
			g.release_reference(g.a.node(receiver), mut state)!
		}
	}
	return g.unknown_call(node, mut state)
}

// conditional_method_call translates `x.log(a)` where some method `log` has an `if`
// attribute. A build that leaves out the call does not evaluate the operands either.
fn (mut g Generator) conditional_method_call(node &flat.Node, callee &flat.Node, mut state State) !Value {
	for name, signature in g.signatures {
		if name.ends_with('.${callee.value}') && signature.result !in ['', 'void'] {
			return g.failure(node, 'unsupported call of a function with an `if` attribute')
		}
	}
	called := g.fresh_scalar('the build calls ${callee.value}', .boolean).term
	mut yes := State{
		bindings: state.bindings.clone()
		path:     g.path_and(state.path, called)
	}
	no := State{
		bindings: state.bindings.clone()
		path:     g.path_and(state.path, negate(called))
	}
	start := g.order_mark(true, yes)
	receiver_id := g.unwrap_value(g.a.child(callee, 0))
	receiver := g.forgotten_value(receiver_id, mut yes)!
	g.expose_place(callee, receiver_id, yes)!
	g.unknown_method_call(node, receiver_id, receiver, callee.value, start, mut yes)!
	g.merge_states(node, called, yes, no, mut state)!
	return Value{ typ: .void }
}

// abstract_results is `abstract_call` for a call with several results.
fn (mut g Generator) abstract_results(node &flat.Node, target string, argument_ids []flat.NodeId, mut state State, mut outputs []Value) !Value {
	g.abstract_outputs_wanted = true
	g.abstract_outputs = []
	defer { g.abstract_outputs_wanted = false }
	g.abstract_call(node, target, argument_ids, mut state)!
	outputs << g.abstract_outputs
	return Value{
		typ: .void
	}
}

// unknown_results is `unknown_call` for a call with several results, of any types.
fn (mut g Generator) unknown_results(node &flat.Node, wanted int, mut state State, mut outputs []Value) !Value {
	g.unknown_call(node, mut state)!
	for _ in 0 .. wanted { outputs << Value{ typ: .opaque } }
	g.abstract_present = g.fresh_scalar('the call succeeded', .boolean).term
	return Value{
		typ: .void
	}
}

// is_enum_parser reports whether a call names the function `from` that V generates for
// an enum.
fn (g &Generator) is_enum_parser(callee &flat.Node, state State) bool {
	if callee.kind != .selector || callee.value != 'from' || callee.children_count != 1 {
		return false
	}
	owner := g.a.child_node(callee, 0)
	name := if owner.kind == .selector && owner.children_count == 1
		&& g.a.child_node(owner, 0).kind == .ident {
		'${g.a.child_node(owner, 0).value}.${owner.value}'
	} else if owner.kind == .ident {
		owner.value
	} else {
		return false
	}
	if name.all_before('.') in state.bindings { return false }
	key := g.type_key_at(owner, name)
	return (key in g.enums || g.computed_enums[key]) && '${key}.from' !in g.functions
		&& '${key}.from' !in g.signatures
}

// is_computed_callee reports whether a call names no function, but a value: a cast, the
// result of a call or a function literal, also one with type arguments.
fn (g &Generator) is_computed_callee(callee &flat.Node) bool {
	if callee.kind == .index && callee.children_count > 0 {
		return g.a.child_node(callee, 0).kind == .fn_literal
	}
	return callee.kind in [.cast_expr, .call, .fn_literal]
}

// is_unknown_function reports whether a call names no function of the loaded files,
// but a function-typed global, a C function whose declarations disagree, or a function
// that only another build of `builtin` declares, as below `$if vlibc ?`. None of
// them has a `requires` clause that the call would have to prove.
fn (g &Generator) is_unknown_function(name string) bool {
	if name.starts_with('C.') {
		signature := g.signatures[name] or { return true }
		return signature.ambiguous && !signature.has_requires
	}
	return name !in g.functions && name !in g.signatures && name !in g.override_groups
		&& name !in g.hidden_functions && !name.contains('.') && !name.contains('[')
		&& !g.selective_imports.values().any(name in it)
}

// fn_type_signature parses a function type such as `fn (a int, mut b []u8) bool`.
fn fn_type_signature(text string, module_name string) ?Signature {
	if !text.starts_with('fn') { return none }
	rest := text[2..].trim_space()
	if !rest.starts_with('(') { return none }
	mut depth := 0
	mut close := -1
	for i, c in rest {
		if c in [`(`, `[`] {
			depth++
		} else if c in [`)`, `]`] {
			depth--
			if depth == 0 && c == `)` {
				close = i
				break
			}
		}
	}
	if close < 0 { return none }
	inner := rest[1..close].trim_space()
	mut parameters := []SignatureParameter{}
	if inner != '' {
		for part in split_type_arguments(inner) {
			mut item := part.trim_space()
			is_mut := item.starts_with('mut ')
			if is_mut { item = item[4..].trim_space() }
			typ := if item.starts_with('fn ') || item.starts_with('fn(') || !item.contains(' ') {
				item
			} else {
				item.all_after(' ').trim_space()
			}
			if typ == '' { return none }
			parameters << SignatureParameter{
				typ:    typ
				is_mut: is_mut
			}
		}
	}
	return Signature{
		parameters:  parameters
		result:      rest[close + 1..].trim_space()
		module_name: module_name
	}
}

// omits_or_names_arguments reports whether a call leaves out trailing
// parameters, passes extra variadic arguments or names struct fields.
fn (g &Generator) omits_or_names_arguments(function Function, argument_ids []flat.NodeId) bool {
	// Arguments of a variadic tail `...T` form an array only at the call.
	if function.parameters.len > 0
		&& g.a.node(function.parameters.last().node).typ_text().starts_with('...') {
		return true
	}
	return argument_ids.len != function.parameters.len
		|| argument_ids.any(g.a.node(it).kind == .field_init)
}

// has_checked_parameter reports whether an argument needs a check that only
// an expanded call makes: a range-typed value, or a struct with an
// `invariant` that the callee's proof assumes.
fn (g &Generator) has_checked_parameter(function Function) bool {
	if g.has_range_parameter(function) { return true }
	for parameter in function.parameters {
		if parameter.record_name != '' && g.has_invariant(parameter.record_name) { return true }
	}
	return false
}

// has_invariant reports whether a struct declares an `invariant`.
fn (g &Generator) has_invariant(record string) bool {
	decl_id := g.struct_nodes[record] or { return false }
	decl := g.a.node(decl_id)
	if decl.children_count == 0 { return false }
	clause := g.a.child_node(decl, decl.children_count - 1)
	return clause.kind == .fn_contract && clause.value == 'invariant'
}

// has_range_parameter reports whether a parameter has an integer range type,
// whose bounds only a checked call proves for the argument.
fn (g &Generator) has_range_parameter(function Function) bool {
	for parameter in function.parameters {
		param := g.a.node(parameter.node)
		if parameter.typ == .array && g.array_range(param) != '' { return true }
		_, decl := g.alias_resolution(param, param.typ_text()) or { continue }
		if g.a.node(decl).integer_range() != '' { return true }
	}
	return false
}

// has_opaque_reference_argument reports whether a reference parameter
// receives an unmodeled pointer, such as `s.str`, or an implicit address of a
// value, which only abstract calls translate.
fn (g &Generator) has_opaque_reference_argument(function Function, argument_ids []flat.NodeId, state State) bool {
	for index, parameter in function.parameters {
		if parameter.typ != .reference || index >= argument_ids.len { continue }
		if value := g.opaque_operand(argument_ids[index], state) {
			if value.pointer { return true }
		}
		argument := g.a.node(argument_ids[index])
		if argument.kind == .selector && argument.value in ['str', 'data'] {
			return true
		}
		// V passes the address of a struct value without `&`, as in
		// `c.ensure_active()` for a `&Conn` receiver.
		if argument.kind == .prefix && argument.op == .amp { continue }
		if argument.kind == .ident && argument.children_count == 0 {
			binding := state.bindings[argument.value] or { continue }
			if binding.value.typ == .reference { continue }
		}
		return true
	}
	return false
}

// has_element_address_argument reports whether a reference parameter receives
// an address such as `&s.items[i]`, which only abstract calls translate.
fn (g &Generator) has_element_address_argument(function Function, argument_ids []flat.NodeId) bool {
	for index, parameter in function.parameters {
		if parameter.typ != .reference || index >= argument_ids.len { continue }
		argument := g.a.node(argument_ids[index])
		if argument.kind == .prefix && argument.op == .amp && argument.children_count == 1
			&& g.a.child_node(argument, 0).kind !in [.ident, .struct_init] {
			return true
		}
	}
	return false
}

// holds_invariant reports whether a parameter names a struct with an `invariant`,
// or an interface value that can point to one.
fn (g &Generator) holds_invariant(parameter Parameter) bool {
	if parameter.record_name == '' { return false }
	if parameter.record_name in g.interfaces {
		return g.declares_checked_types()
	}
	return g.record_holds_invariant(parameter.record_name, 0)
}

fn (g &Generator) record_holds_invariant(record string, depth int) bool {
	if depth > 8 || g.has_invariant(record) { return true }
	for _, field in g.structs[record] {
		if field.typ == .record && g.record_holds_invariant(field.record_name, depth + 1) {
			return true
		}
	}
	return false
}

// parameters_may_alias reports whether two parameters, one of them `mut`, can
// share memory that both model. Struct values only overlap with their own type
// or a nested struct, fixed array or scalar field; dynamic arrays only with
// arrays of the same element type. Unmodeled parts are never read, so overlap
// with them does not matter, and V's types rule out other sharing.
fn (g &Generator) parameters_may_alias(first Parameter, second Parameter) bool {
	if first.typ == .opaque || second.typ == .opaque { return false }
	// An immutable array of unmodeled elements, as `args []string`, is only
	// read: its elements read as fresh values and its length is a copy, so a
	// shared buffer changes nothing the proof uses.
	if (!first.is_mut && first.typ == .array && first.element_type == .opaque)
		|| (!second.is_mut && second.typ == .array && second.element_type == .opaque) {
		return false
	}
	// An interface value points to the caller's object, which a `mut`
	// parameter can name or contain.
	if (first.typ == .record && first.record_name in g.interfaces)
		|| (second.typ == .record && second.record_name in g.interfaces) {
		return true
	}
	// A `mut` scalar parameter names a scalar of the caller, like a reference.
	a := scalar_as_reference(first)
	b := scalar_as_reference(second)
	if !a.is_mut && !b.is_mut { return false }
	// An immutable struct or scalar parameter is a copy.
	if !a.is_mut && a.typ !in [.reference, .array] { return false }
	if !b.is_mut && b.typ !in [.reference, .array] { return false }
	return g.region_contains(a, b) || g.region_contains(b, a)
}

// region_contains reports whether the memory `outer` names can contain the
// memory `inner` names.
fn (g &Generator) region_contains(outer Parameter, inner Parameter) bool {
	// An array of unmodeled elements, such as `[]T`, can share memory with any
	// array or reference of an instantiation.
	if (outer.typ == .array && outer.element_type == .opaque)
		|| (inner.typ == .array && inner.element_type == .opaque) {
		return true
	}
	outer_record := if outer.typ == .record {
		outer.record_name
	} else if outer.typ == .reference && outer.element_type == .record {
		outer.record_name
	} else {
		''
	}
	if outer.typ == .array && inner.typ == .array {
		return outer.element_type == inner.element_type
	}
	if outer.typ == .array && inner.typ == .reference {
		return outer.element_type == inner.element_type
	}
	if outer_record == '' {
		if outer.typ == .reference && inner.typ == .reference {
			return outer.element_type == inner.element_type
				&& outer.record_name == inner.record_name
		}
		return false
	}
	inner_record := if inner.typ == .record || (inner.typ == .reference
		&& inner.element_type == .record) {
		inner.record_name
	} else {
		''
	}
	if inner_record != '' && inner_record == outer_record { return true }
	for leaf in g.record_leaves(outer_record, '', 0) {
		field := leaf.field
		if inner_record != '' && leaf.key.contains('.') {
			// A nested struct of the inner type is a prefix of a leaf key.
			if g.record_has_nested(outer_record, inner_record, 0) { return true }
		}
		match inner.typ {
			.array {
				if field.typ == .array && field.element_type == inner.element_type
					&& field.fixed_length == inner.fixed_length {
					return true
				}
			}
			.reference {
				if inner.element_type != .record && (field.typ == inner.element_type
					|| (field.typ == .array && field.element_type == inner.element_type)) {
					return true
				}
			}
			else {}
		}
	}
	return false
}

fn (g &Generator) record_has_nested(outer string, inner string, depth int) bool {
	if depth > 8 || outer !in g.structs { return false }
	for _, field in g.structs[outer] {
		if field.typ == .record && (field.record_name == inner
			|| g.record_has_nested(field.record_name, inner, depth + 1)) {
			return true
		}
	}
	return false
}

fn scalar_as_reference(parameter Parameter) Parameter {
	if parameter.is_mut && (parameter.typ.is_scalar() || parameter.typ.is_float()) {
		return Parameter{
			...parameter
			typ:          .reference
			element_type: parameter.typ
		}
	}
	return parameter
}
