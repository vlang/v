module verify

import v.flat

// A struct alias has its target's fields but can declare its own methods.
// Keep the declared receiver name until we know which method is called.
fn (g &Generator) record_receiver(node &flat.Node, written string, layout string) string {
	if layout == '' { return '' }
	alias := g.alias_key(node, written.trim_left('&'))
	return if alias != '' { alias } else { layout }
}

fn (g &Generator) result_receiver(function &Function) string {
	if function.result_record == '' { return '' }
	node := g.a.node(function.node)
	return g.record_receiver(node, node.typ_text(), function.result_record)
}

// Follow aliases to the field layout, stopping at the first override for a
// method call. Use the same chain limit as alias_resolution.
fn (g &Generator) receiver_owner(owner string, method string) string {
	mut key := owner.trim_left('&')
	for _ in 0 .. 8 {
		if key !in g.aliases { break }
		if method != '' {
			target := '${key}.${method}'
			if target in g.functions || target in g.signatures || target in g.override_groups {
				break
			}
		}
		key = g.qualified_alias(key)
	}
	return key
}

// Resolve after collecting all signatures so a receiver can be a forward call's result.
// Translation checks the actual argument types again, including the receiver.
fn (mut g Generator) resolve_calls(name string) ! {
	function := g.functions[name]
	// Track record values and references separately; an empty name is not a record.
	mut locals := map[string]string{}
	for param in function.parameters {
		node := g.a.node(param.node)
		owner := g.record_receiver(node, node.typ_text(), param.record_name)
		locals[param.name] = if param.typ == .reference && owner != '' {
			'&${owner}'
		} else {
			owner
		}
	}
	mut calls := []string{}
	mut generic_calls := map[string][]Scalar{}
	g.collect_calls(function.node, mut locals, mut calls, mut generic_calls)!
	// A direct recursive edge uses induction within this function. Keep
	// other edges in the graph so mutual cycles still fail ordering.
	mut measure := ''
	if name in calls {
		for param in function.parameters {
			if g.a.node(param.node).op == .dot { break }
			if param.typ.is_integer() {
				measure = param.name
				break
			}
		}
		for id in g.a.children_of(g.a.node(function.node)) {
			clause := g.a.node(id)
			if clause.kind == .fn_contract && clause.value == 'decreases' {
				measure = g.a.child_node(clause, 0).value
			}
		}
		// Without a measure, the function calls itself through its signature.
		if measure == '' && !g.can_abstract(name) {
			return g.failure(g.a.node(function.node), 'recursion requires an ordinary function with an integer parameter')
		}
	}
	g.functions[name] = Function{
		...function
		calls:         if measure == '' { calls } else { calls.filter(it != name) }
		generic_calls: generic_calls
		measure:       measure
	}
}

// Implicit comparisons need checked bodies and effect summaries even when
// only the caller is selected. Array searches use the underlying struct.
fn (g &Generator) collect_equality(owner string, search bool, mut calls []string) {
	if owner == '' || owner.starts_with('&') { return }
	layout := g.receiver_owner(owner, '')
	target := '${layout}.=='
	if search && target in g.functions {
		if target !in calls { calls << target }
	} else if fields := g.comparison_fields(layout, '', 0) {
		for leaf in fields {
			if leaf.field.typ != .record { continue }
			nested := '${leaf.field.record_name}.=='
			if nested in g.functions && nested !in calls { calls << nested }
		}
	}
}

fn (mut g Generator) collect_calls(id flat.NodeId, mut locals map[string]string, mut calls []string, mut generic_calls map[string][]Scalar) !string {
	if id == flat.empty_node { return '' }
	if int(id) < 0 || int(id) >= g.a.nodes.len { return error('invalid verification AST child') }
	node := g.a.node(id)
	if node.kind == .ident { return locals[node.value] }
	if node.kind == .paren && node.children_count == 1 {
		return g.collect_calls(g.a.child(node, 0), mut locals, mut calls, mut generic_calls)
	}
	if node.kind == .cast_expr && node.children_count == 1 && g.record_type(node, node.value_text()) in g.interfaces {
		return g.collect_calls(g.a.child(node, 0), mut locals, mut calls, mut generic_calls)
	}
	if node.kind == .prefix && node.children_count == 1 {
		owner := g.collect_calls(g.a.child(node, 0), mut locals, mut calls, mut generic_calls)!
		if node.op == .amp && owner != '' && !owner.starts_with('&') {
			return '&${owner}'
		}
		if node.op == .mul && owner.starts_with('&') {
			return owner[1..]
		}
		return ''
	}
	membership := node.kind == .in_expr && g.overloads['==']
	if (membership || node.kind in [.infix, .assign]) && node.children_count == 2 && g.overloads.len > 0 {
		op := if membership {
			flat.Op.eq
		} else if node.kind == .assign {
			infix_operator(node.op)
		} else {
			node.op
		}
		symbol := operator_symbol(op)
		left := g.collect_calls(g.a.child(node, 0), mut locals, mut calls, mut generic_calls)!
		right := g.collect_calls(g.a.child(node, 1), mut locals, mut calls, mut generic_calls)!
		// Direct comparisons use the declared types. Array searches
		// look up equality on the underlying struct of the needle.
		if left == '' || (!membership && left != right) || left.starts_with('&') || !g.overloads[symbol] {
			return ''
		}
		target := '${left}.${symbol}'
		if membership || (symbol == '==' && target !in g.signatures) {
			g.collect_equality(left, membership, mut calls)
			return ''
		}
		if target !in g.signatures || target in g.override_groups { return '' }
		if target !in calls { calls << target }
		g.operator_targets[node.children_start] = target
		return g.result_receiver(g.functions[target])
	}
	if node.kind == .selector && node.children_count == 1 {
		owner := g.collect_calls(g.a.child(node, 0), mut locals, mut calls, mut generic_calls)!
		layout := g.receiver_owner(owner, '')
		field := g.structs[layout][node.value] or { return '' }
		if field.typ != .record { return '' }
		decl := g.struct_nodes[layout] or { return '' }
		return g.record_receiver(g.a.node(decl), field.type_text, field.record_name)
	}
	if node.kind == .decl_assign && node.children_count == 2 {
		name := g.a.child_node(node, 0).value
		locals[name] = g.collect_calls(g.a.child(node, 1), mut locals, mut calls, mut generic_calls)!
		return ''
	}
	if node.kind == .comptime_if {
		if is_proof_block(node) {
			// Lemmas must be checked before their callers even in erased code.
			mut proof_locals := locals.clone()
			for child in g.a.children_of(node) {
				g.collect_calls(child, mut proof_locals, mut calls, mut generic_calls)!
			}
			return ''
		}
		// Branches the host target cannot compile are not part of the program.
		for branch in g.comptime_live_branches(id)! {
			g.collect_calls(branch, mut locals, mut calls, mut generic_calls)!
		}
		return ''
	}
	if node.kind == .for_in_stmt && node.children_count > 2 {
		for index in 0 .. 2 {
			binding_id := g.a.child(node, index)
			if int(binding_id) < 0 { continue }
			binding := g.a.node(binding_id)
			if binding.kind == .ident && binding.value !in locals { locals[binding.value] = '' }
		}
	}
	if node.kind == .select_branch && node.value == 'recv' && node.children_count > 1
		&& g.a.child_node(node, 0).value !in locals {
		locals[g.a.child_node(node, 0).value] = ''
	}
	if node.kind == .comptime_for {
		locals[node.value.all_before('|')] = ''
	}
	if node.kind == .call {
		if node.value == '__v_compile_error' { return '' }
		// `isreftype(x)` asks for a type and does not evaluate `x`.
		if node.children_count > 0 && g.a.child_node(node, 0).value == '__v_isreftype' { return '' }
		if node.children_count < 1 || node.value_text() != '' {
			return g.failure(node, 'unsupported call expression')
		}
		callee_id := g.callee_id(node)
		callee := g.a.node(callee_id)
		mut target := callee.value
		if _ := g.c_builtin_call(callee) {
			for child in g.a.children_of(node)[1..] {
				g.collect_calls(child, mut locals, mut calls, mut generic_calls)!
			}
			return ''
		}
		if callee.kind == .index && g.is_computed_callee(callee) {
			// `fn [T]() { ... }[T]()`
			for child in g.a.children_of(node) {
				g.collect_calls(child, mut locals, mut calls, mut generic_calls)!
			}
			return ''
		}
		if callee.kind == .index {
			name, typ := g.generic_target(callee)!
			target = name
			if typ != .void && typ !in generic_calls[name] { generic_calls[name] << typ }
		} else if callee.kind == .selector && callee.children_count == 1
			&& g.a.child_node(callee, 0).kind == .ident && g.a.child_node(callee, 0).value == 'C'
			&& 'C' !in locals {
			// `C.name(...)` calls a C prototype; it is translated as an abstract call.
			target = 'C.${callee.value}'
			g.method_targets[int(callee_id)] = target
		} else if callee.kind == .selector && callee.children_count == 1 {
			owner := g.collect_calls(g.a.child(callee, 0), mut locals, mut calls, mut generic_calls)!
			if owner == '' && callee.value in ['clone', 'wait'] && node.children_count == 1 {
				// Translation checks that the receiver really is a dynamic array,
				// or consumes the thread handle in the assignment translator.
				return ''
			}
			if owner == '' {
				// Resolved against builtin signatures once the receiver type is known.
				g.abstract_methods[int(callee_id)] = callee.value
				for child in g.a.children_of(node)[1..] {
					arg := g.collect_calls(child, mut locals, mut calls, mut generic_calls)!
					if node.children_count == 2 && g.overloads['==']
						&& callee.value in ['contains', 'index', 'last_index'] {
						g.collect_equality(arg, true, mut calls)
					}
				}
				return ''
			}
			// A method through a reference names the struct's method; the call
			// dereferences the receiver for a value receiver.
			receiver := g.receiver_owner(owner, callee.value)
			target = '${receiver}.${callee.value}'
			record := Value{
				typ:         .record
				record_name: receiver
			}
			if target !in g.functions && target !in g.signatures && target !in g.override_groups
				&& g.function_field(record, callee.value) != none {
				// `s.callback(x)` calls the function that a field holds.
				g.abstract_methods[int(callee_id)] = callee.value
				for child in g.a.children_of(node)[1..] {
					g.collect_calls(child, mut locals, mut calls, mut generic_calls)!
				}
				return ''
			}
			g.method_targets[int(callee_id)] = target
		} else if callee.kind != .ident || callee.children_count != 0 {
			if callee.kind == .selector && callee.children_count == 2 && callee.value == '$' {
				// `x.$method(a)`
				for child in g.a.children_of(node)[1..] {
					g.collect_calls(child, mut locals, mut calls, mut generic_calls)!
				}
				return ''
			}
			if g.is_computed_callee(callee) {
				// `Handler(p)(x)` calls whatever the pointer `p` names.
				for child in g.a.children_of(node) {
					g.collect_calls(child, mut locals, mut calls, mut generic_calls)!
				}
				return ''
			}
			return g.failure(node, 'unsupported indirect call')
		}
		if target == 'error' && target !in g.functions && target !in locals && is_literal_error(g.a, node) {
			return ''
		}
		if g.is_builtin_panic(node, callee.value in locals)
			|| g.is_builtin_exit(node, callee.value in locals) {
			for child in g.a.children_of(node)[1..] {
				g.collect_calls(child, mut locals, mut calls, mut generic_calls)!
			}
			return ''
		}
		if members := g.override_groups[target] {
			// Every target-specific declaration must be checked before its use.
			for member in members {
				if member !in calls { calls << member }
			}
			for child in g.a.children_of(node)[1..] {
				g.collect_calls(child, mut locals, mut calls, mut generic_calls)!
			}
			return g.result_receiver(g.functions[members[0]])
		}
		// A call through a local or parameter, such as `predicate(x)`, names
		// no declared function.
		// A function of the same name is still a dependency: locals here are not
		// scoped, so the local can be one of an inner block.
		if callee.kind == .ident && callee.value in locals && target !in g.functions
			&& target !in g.signatures && target !in g.override_groups {
			for child in g.a.children_of(node)[1..] {
				g.collect_calls(child, mut locals, mut calls, mut generic_calls)!
			}
			return ''
		}
		if !scalar_cast_name(target) && target !in calls { calls << target }
		for child in g.a.children_of(node)[1..] {
			g.collect_calls(child, mut locals, mut calls, mut generic_calls)!
		}
		return g.result_receiver(g.functions[target])
	}
	// A method on []Alias can differ from one on []Struct even though
	// the elements share a field layout. Only the first operand supplies
	// the inferred element type. Visit every operand for nested calls.
	literal := node.kind == .array_literal && node.children_count <= max_copied_elements
		&& g.aliases.len > 0
	for i, child in g.a.children_of(node) {
		owner := g.collect_calls(child, mut locals, mut calls, mut generic_calls)!
		if literal && i == 0 && node.typ == 0 && owner != '' {
			g.literal_elements[int(child)] = owner
		}
	}
	if node.kind in [.struct_init, .assoc] {
		return g.record_receiver(node, node.value_text(), g.record_type(node, node.value_text()))
	}
	return ''
}

// Bound expansion of branching call graphs even though recursive methods are rejected.
const max_inline_steps = 64

struct InlineExit {
	active bool
	path   string = 'false'
	value  Value
}

// Expand methods, fallible functions, scalar specializations, interface consumers,
// reference readers and uncontracted workers with their own locals and collect
// guarded return values, keeping the caller's SSA namespace.
fn (mut g Generator) inline_result(function Function, mut state State) !Value {
	if g.inline_steps_left == 0 {
		return g.failure(g.a.node(function.node), 'call expansion budget exceeded')
	}
	g.inline_steps_left--
	saved_exit := g.inline_exit
	saved_mode := g.return_mode
	saved_type := g.return_type
	saved_element := g.return_element
	saved_fixed := g.return_fixed
	saved_bindings := g.return_bindings
	saved_record := g.return_record
	saved_enum := g.return_enum
	saved_payload := g.return_payload
	saved_defer := g.in_defer
	saved_scope := g.comptime_scope
	g.next_symbol++
	g.comptime_scope = g.next_symbol.str()
	g.inline_exit = InlineExit{ active: true }
	g.return_mode = function.return_mode
	g.return_type = function.result_type
	g.return_payload = g.payload_type_name(function)
	g.return_element = function.result_element
	g.return_fixed = function.result_fixed
	g.return_bindings = function.return_bindings
	g.return_record = function.result_record
	g.return_enum = function.result_enum
	g.in_defer = false
	defer {
		g.inline_exit = saved_exit
		g.return_mode = saved_mode
		g.return_type = saved_type
		g.return_payload = saved_payload
		g.return_element = saved_element
		g.return_fixed = saved_fixed
		g.return_bindings = saved_bindings
		g.return_record = saved_record
		g.return_enum = saved_enum
		g.in_defer = saved_defer
		g.comptime_scope = saved_scope
	}
	for index, id in function.body {
		if g.labels_loop(function.body, index) { continue }
		// The standalone body proof checks defers. They cannot change
		// the returned snapshot or any caller binding in this subset.
		if g.a.node(id).kind != .defer_stmt { g.statement(id, mut state)! }
	}
	// A void body, or a `!`/`?` body without a payload, can also end without
	// `return`; that path exits too, successfully for a fallible function.
	if function.result_type == .void && function.return_bindings.len == 0
		&& state.path != 'false' {
		present := if function.return_mode != '' { 'true' } else { '' }
		g.capture_inline_exit(state.path, Value{ typ: .void, present: present })
	}
	state.path = g.inline_exit.path
	if g.inline_exit.path == 'false' && function.result_type != .void
		&& function.return_bindings.len == 0 {
		// The body always panics or loops, so any value of the type will do.
		return Value{
			...if function.result_type == .record {
				g.symbolic_record(function.result_record, function.name)
			} else if function.result_type == .text {
				g.fresh_text(function.name)
			} else if function.result_type.is_scalar() || function.result_type.is_float() {
				g.fresh_scalar(function.name, function.result_type)
			} else {
				Value{ typ: .opaque }
			}
			present: if function.return_mode != '' { 'false' } else { '' }
		}
	}
	result := if function.body.any(g.contains_defer(it)) {
		g.rewritten_buffers(g.inline_exit.value)
	} else {
		g.inline_exit.value
	}
	if result.typ == .opaque && result.type_name == ''
		&& !is_pointer_type(g.a.node(function.node).typ_text().trim_left('?!')) {
		// The payload keeps the declared type, not that of one returned value.
		return Value{
			...result
			type_name: g.return_payload
		}
	}
	return result
}

fn (mut g Generator) capture_inline_exit(path string, value Value) {
	previous := g.inline_exit
	result := if previous.path == 'false' {
		value
	} else if g.return_mode != '' {
		present := g.define('(ite ${path} ${value.present} ${previous.value.present})', .boolean)
		if value.typ in [.void, .opaque] {
			Value{ typ: value.typ, present: present.term }
		} else {
			payload := g.define('(ite ${path} ${value.term} ${previous.value.term})', value.typ)
			Value{ ...payload, present: present.term }
		}
	} else if value.typ == .void {
		value
	} else if value.typ == .record {
		g.merge_record(path, value, previous.value)
	} else {
		g.define('(ite ${path} ${value.term} ${previous.value.term})', value.typ)
	}
	g.inline_exit = InlineExit{ active: true, path: g.path_or(previous.path, path), value: result }
}
