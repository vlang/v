module verify

import v.flat

fn is_literal_error(a &flat.FlatAst, node &flat.Node) bool {
	return node.kind == .call && node.children_count == 2 && a.child_node(node, 0).kind == .ident
		&& a.child_node(node, 0).value == 'error' && a.child_node(node, 1).kind == .string_literal
}

// The payload is never observed on failure, but needs a well-sorted term
// for the conditional that joins the exits of an expanded call.
fn (g &Generator) absent(typ Scalar) Value {
	if typ in [.void, .opaque] { return Value{ typ: typ, present: 'false' } }
	return Value{ typ: typ, term: g.zero_term(typ), present: 'false' }
}

fn (mut g Generator) fallible_return(node &flat.Node, mut state State) ! {
	if node.children_count == 0 && g.return_type == .void {
		g.check_return(node, Value{ typ: .void, present: 'true' }, state)!
		return
	}
	if g.returns_several() && (node.children_count > 1 || g.a.child_node(node, 0).kind == .call) {
		g.return_several(node, mut state)!
		return
	}
	if node.children_count != 1 { return g.failure(node, 'expected one option or result value') }
	id := g.unwrap_value(g.a.child(node, 0))
	expr := g.a.node(id)
	if (g.return_mode == '?' && expr.kind == .none_expr)
		|| (g.return_mode == '!' && is_literal_error(g.a, expr) && 'error' !in g.functions && 'error' !in state.bindings) {
		g.check_return(node, g.absent(g.return_type), state)!
		return
	}
	// `return err` in a handler of a `!T` function fails with the callee's
	// error. A `?T` function whose payload can hold the error returns it.
	if g.return_mode == '!' && expr.kind == .ident && expr.children_count == 0
		&& expr.value == 'err' {
		if binding := state.bindings['err'] {
			if binding.value.typ == .opaque && binding.value.type_name == 'IError' {
				g.check_return(node, g.absent(g.return_type), state)!
				return
			}
		}
	}
	if g.return_mode == '!' && expr.kind == .none_expr {
		return g.failure(node, 'a result function cannot return `none`')
	}
	if g.return_mode == '!' && !(expr.kind == .call && expr.children_count > 0
		&& g.a.child_node(expr, 0).value in state.bindings) && g.returns_error(expr) {
		// `return error('... ${x}')` or `return my_error(x)`: the call is
		// checked, and the function fails.
		g.expression(id, mut state)!
		g.check_return(node, g.absent(g.return_type), state)!
		return
	}
	if g.call_is_fallible(expr) {
		// `return f(x)` forwards the callee's success or failure.
		outcome := g.outcome(id, mut state)!
		payload := if g.return_type in [.void, .opaque] {
			Value{
				typ: g.return_type
			}
		} else {
			g.convert_value(node, Value{ ...outcome, present: '' }, g.return_type, '')!
		}
		g.check_return(node, Value{ ...payload, present: outcome.present }, state)!
		return
	}
	if g.return_mode != '' && expr.kind == .call && expr.children_count > 0
		&& int(g.callee_id(expr)) !in g.method_targets
		&& (int(g.callee_id(expr)) in g.abstract_methods
			|| (g.a.child_node(expr, 0).kind == .ident
				&& g.a.child_node(expr, 0).value in state.bindings)) && !g.in_contract
		&& g.constant_stack.len == 0 && !expr.is_mut {
		// `return c.exec(q)` of a method that only the receiver's value
		// resolves forwards a failure like a known fallible call.
		mut outputs := []Value{}
		called := g.call_with_results(expr, mut state, false, false, mut outputs)!
		present := if called.present != '' { called.present } else { g.payload_presence(called) }
		payload := if present == 'false' {
			g.absent(g.return_type)
		} else if called.present != '' && g.return_type in [.void, .opaque] {
			Value{
				typ: g.return_type
			}
		} else {
			g.convert_value(node, Value{ ...called, present: '' }, g.return_type, '')!
		}
		g.check_return(node, Value{ ...payload, present: present }, state)!
		return
	}
	value := if g.return_type == .opaque {
		g.forwarded_opaque(id, state) or { g.expression(id, mut state)! }
	} else {
		g.expression(id, mut state)!
	}
	present := g.payload_presence(value)
	if present == 'false' {
		if g.return_mode != '!' {
			return g.failure(node, 'an option function cannot return an error')
		}
		g.check_return(node, g.absent(g.return_type), state)!
		return
	}
	// The caller receives the array or the reference itself.
	if g.return_type == .opaque { g.escape_value(value, state) }
	payload := g.convert_value(node, value, g.return_type, '')!
	g.check_return(node, Value{ ...payload, present: present }, state)!
}

// returns_several reports whether the function being checked returns several
// results whose values are not modeled, such as `(string, int)`.
fn (g &Generator) returns_several() bool {
	if g.return_type != .opaque || g.inline_exit.active { return false }
	node := g.a.node(g.functions[g.function_name].node)
	return node.typ_text().trim_left('?!').starts_with('(')
}

// return_several checks explicit results, value branches and forwarded calls.
fn (mut g Generator) return_several(node &flat.Node, mut state State) ! {
	function := g.a.node(g.functions[g.function_name].node)
	file, _ := g.node_source(function)
	if g.mentions_range(g.modules[file], function.typ_text()) {
		return g.failure(node, 'unsupported return of several values')
	}
	children := g.a.children_of(node)
	mut present := if g.return_mode == '' { '' } else { 'true' }
	if children.len == 1 {
		expr := g.a.node(children[0])
		if expr.kind in [.if_expr, .match_stmt, .comptime_if] {
			g.expression(children[0], mut state)!
		} else if expr.kind != .call {
			return g.failure(node, 'unsupported return of several values')
		} else if g.returns_error(expr) || (g.return_mode == '!' && g.returns_error_struct(expr)) {
			g.expression(children[0], mut state)!
			present = 'false'
		} else {
			mut outputs := []Value{}
			g.abstract_present = ''
			g.call_with_results(expr, mut state, true, false, mut outputs)!
			if g.abstract_present != '' { present = g.abstract_present }
			g.abstract_present = ''
		}
	} else {
		g.result_operands(children, false, mut state)!
	}
	g.check_return(node, Value{ typ: .opaque, present: present }, state)!
}

// result_operands checks each result without assuming any evaluation order.
// Keep scalar and string results for branch assignments. Other slots remain unknown.
fn (mut g Generator) result_operands(children []flat.NodeId, keep bool, mut state State) ![]Value {
	active := children.any(g.can_change(it))
	mut marks := [g.order_mark(active, state)]
	mut values := []Value{}
	for id in children {
		value := g.forgotten_value(id, mut state)!
		if keep {
			known := value.typ.is_scalar() || value.typ.is_float()
				|| (value.typ == .text && value.length != '')
			values << if known && value.term != '' && value.present == '' && !value.pointer
				&& value.interface_name == '' && !value.promoted && !value.unknown_literal {
				g.stored_value(value)
			} else {
				Value{ typ: .opaque }
			}
		}
		if active {
			marks << g.order_mark(true, state)
			restart_operand(marks, mut state)
		}
	}
	if active {
		g.join_operands(children, marks, mut state)
		if keep { return g.settle_operands(children, values, marks, state) }
		g.check_operand_goals(children, marks, state)!
	}
	return values
}

// payload_presence tells whether returning `value` from a fallible function is
// a success. An unmodeled value can also be an `IError`, a struct that
// implements it, or an option that is `none`, so only a value of exactly the
// payload type is known to succeed.
fn (mut g Generator) payload_presence(value Value) string {
	if g.return_type != .opaque {
		// `return Eof{}` in a function that returns a scalar, a string, an array
		// or nothing: a struct can only be the error.
		if value.typ == .record { return 'false' }
		if g.return_type == .void && g.return_mode == '!' && value.typ != .void { return 'false' }
		if value.typ != .opaque { return 'true' }
		name := value.type_name.trim_left('&')
		if name == 'IError' || name.all_before('[') in g.struct_nodes { return 'false' }
		return g.fresh_scalar('the return value is not an error', .boolean).term
	}
	name := if value.typ == .record {
		value.record_name
	} else if value.typ == .opaque {
		value.type_name.trim_left('&')
	} else if value.typ.is_integer() || value.typ.is_float()
		|| value.typ in [.boolean, .text, .array] {
		// Scalars, strings and arrays do not implement `IError` unless an alias
		// does.
		if value.alias_name == '' { return 'true' }
		''
	} else {
		''
	}
	if name != '' && name == g.return_payload && name != 'IError'
		&& g.alias_method(name, 'msg') == '' && !name.starts_with('?') && !name.starts_with('!') {
		return 'true'
	}
	return g.fresh_scalar('the return value is not an error', .boolean).term
}

// call_is_fallible reports whether `node` calls a `?` or `!` function.
fn (g &Generator) call_is_fallible(node &flat.Node) bool {
	if node.kind != .call || node.children_count < 1 { return false }
	callee_id := g.callee_id(node)
	callee := g.a.node(callee_id)
	target := if callee.kind == .index {
		// `decode[T](x)`
		name, _ := g.generic_target(callee) or { return false }
		name
	} else {
		g.method_targets[int(callee_id)] or {
			if callee.kind != .ident || callee.children_count != 0 { return false }
			callee.value
		}
	}
	if function := g.functions[target] {
		return function.return_mode != ''
	}
	signature := g.signatures[target] or { return false }
	return signature.result.starts_with('?') || signature.result.starts_with('!')
}

// Only the immediate handler can see the presence flag. Ordinary expressions
// cannot accidentally use the dummy payload of a failed call or lookup.
fn (mut g Generator) outcome(id flat.NodeId, mut state State) !Value {
	inner := g.unwrap_value(id)
	if inner != id { return g.outcome(inner, mut state) }
	node := g.a.node(id)
	if g.in_contract || g.constant_stack.len > 0 || node.is_mut {
		return g.failure(node, 'unsupported fallible expression')
	}
	if node.kind == .index && node.children_count == 2 && node.op == .none && node.value == '' {
		if unmodeled := g.opaque_operand(g.a.child(node, 0), state) {
			if container_kind(unmodeled.type_name) == 'map' {
				return g.opaque_map_read(node, unmodeled, mut state)
			}
		}
		owner := g.expression(g.a.child(node, 0), mut state)!
		if owner.typ == .dictionary {
			return g.map_lookup(g.a.child(node, 0), owner, g.a.child(node, 1), mut state)
		}
		if owner.typ in [.array, .text, .opaque] && !owner.pointer {
			// `a[i] or { ... }` fails out of bounds, and a map of a type that is not
			// known here fails for a missing key.
			index := g.forgotten_value(g.a.child(node, 1), mut state)!
			present := g.fresh_scalar('${g.source_text(node)} exists', .boolean).term
			if owner.typ != .opaque && index.typ != .opaque && !index.typ.is_integer() {
				return g.failure(node, 'an element index must be an integer')
			}
			value := if owner.typ == .text {
				g.fresh_scalar(g.source_text(node), .unsigned8)
			} else if owner.typ == .array && owner.element_type != .opaque {
				g.fresh_scalar(g.source_text(node), owner.element_type)
			} else {
				name := element_type_name(owner.type_name)
				if name == '' { Value{ typ: .opaque } } else { g.unknown_value(node, name)! }
			}
			return Value{
				...value
				present: present
			}
		}
	}
	if node.kind == .prefix && node.op == .arrow && node.children_count == 1 {
		if channel := g.opaque_operand(g.a.child(node, 0), state) {
			// `<-ch or { ... }` fails once the channel is closed and empty. Other
			// threads run while it waits.
			g.unseen_effect(node, true, mut state)!
			name := container_text_after(channel.type_name, 'chan ')
			value := if name == '' { Value{ typ: .opaque } } else { g.unknown_value(node, name)! }
			return Value{
				...value
				present: g.fresh_scalar('${g.source_text(node)} succeeded', .boolean).term
			}
		}
	}
	// `x or { ... }` and `if y := x { ... }` of an option variable or field.
	if option := g.opaque_operand(id, state) {
		if payload := option_payload(option.type_name) {
			label := g.source_text(node)
			value := g.fresh_of_type(node, payload, label)!
			return Value{
				...value
				present: g.fresh_scalar('${label} has a value', .boolean).term
			}
		}
		if option.type_name == '' && !option.pointer && node.kind in [.ident, .selector] {
			// V only accepts an option here; its type is not known.
			return Value{
				typ:     .opaque
				present: g.fresh_scalar('${g.source_text(node)} has a value', .boolean).term
			}
		}
	}
	if node.kind == .prefix && node.op == .amp && node.children_count == 1
		&& g.a.child_node(node, 0).kind == .index {
		// `&m[key] or { ... }` points into the map, or fails.
		place := g.a.child(node, 0)
		found := g.outcome(place, mut state)!
		if g.address_root(place) != none { g.expose_place(node, place, state)! }
		return Value{
			typ:     .opaque
			pointer: true
			present: found.present
		}
	}
	if node.kind == .sql_expr { return g.query(node, mut state)! }
	if node.kind == .cast_expr || (node.kind == .call && node.children_count == 2
		&& g.a.child_node(node, 0).kind == .ident && scalar_cast_name(g.a.child_node(node, 0).value)) {
		// `int(read()!)!`: a cast itself never fails.
		return Value{
			...g.expression(id, mut state)!
			present: 'true'
		}
	}
	if node.kind == .call && node.children_count > 0 {
		mut outputs := []Value{}
		saved := g.outcome_call
		g.outcome_call = int(g.a.child(node, 0))
		defer { g.outcome_call = saved }
		value := g.call_with_results(node, mut state, false, false, mut outputs)!
		if value.present != '' { return value }
		if value.typ in [.opaque, .void] && !g.in_contract {
			// V accepted the handler: the call returns an option of an unknown type.
			return Value{
				typ:     .opaque
				present: g.fresh_scalar('${g.source_text(node)} succeeded', .boolean).term
			}
		}
	}
	if node.kind in [.ident, .selector] && !g.in_contract && g.constant_stack.len == 0 {
		// The first result of `a, b := f()` with `fn f() (?string, int)` can be bound as
		// a plain string. V only accepts an option here.
		if g.forgotten_value(id, mut state)!.typ in [.opaque, .text, .array, .record] {
			return Value{
				typ:     .opaque
				present: g.fresh_scalar('${g.source_text(node)} has a value', .boolean).term
			}
		}
	}
	return g.failure(node, 'expected a fallible call or map lookup')
}

// query translates `sql db { ... }`, which runs code of the database driver. The syntax
// tree has only the text of the query, so one that computes something is unsupported: V
// checks its divisions and indexes.
fn (mut g Generator) query(node &flat.Node, mut state State) !Value {
	if node.children_count == 0 || g.declares_checked_types()
		|| node.value.replace('!=', '').contains_any('+-/%[(!?') {
		return g.failure(node, 'unsupported database query')
	}
	for id in g.a.children_of(node) { g.forget_value(id, mut state)! }
	mut word := ''
	for index := 0; index <= node.value.len; index++ {
		c := if index < node.value.len { node.value[index] } else { u8(` `) }
		if c.is_letter() || c.is_digit() || c == `_` {
			word += c.ascii_str()
			continue
		}
		if word in state.bindings {
			// The driver receives the local, and can write to it.
			binding := state.bindings[word]
			if binding.value.typ in [.dictionary, .channel, .worker] {
				return g.failure(node, 'unsupported database query')
			}
			if binding.value.typ != .opaque {
				g.escape_value(binding.value, state)
				g.escape_local(word, state)
			}
		}
		word = ''
	}
	g.unseen_effect(node, true, mut state)!
	return Value{
		typ:     .opaque
		present: g.fresh_scalar('the query succeeded', .boolean).term
	}
}

// container_text_after returns `T` for a type such as `chan T` or `mod.chan T`.
fn container_text_after(type_name string, prefix string) string {
	if !type_name.contains(prefix) { return '' }
	before := type_name.all_before(prefix)
	name := type_name.all_after_first(prefix)
	if before == '' || name in builtin_type_names || name == 'string' || name.contains('.') {
		return name
	}
	return if before.ends_with('.') && !before.contains(' ') { before + name } else { '' }
}

// ErrScope is what `err` named outside a failure handler, and how many loops
// were open there: a jump out of the handler sees that `err` again.
struct ErrScope {
	had   bool
	outer Binding
	loops int
}

// option_payload returns `mod.Foo` for the option type `mod.?Foo`.
fn option_payload(type_name string) ?string {
	mark := type_name.index('?') or { return none }
	prefix := type_name[..mark]
	payload := type_name[mark + 1..]
	if payload == '' || (prefix != '' && !prefix.ends_with('.')) { return none }
	return if payload in builtin_type_names || payload.all_before('[').contains('.') {
		payload
	} else {
		prefix + payload
	}
}

fn restore_err(mut state State, had bool, outer Binding) {
	if had { state.bindings['err'] = outer } else { state.bindings.delete('err') }
}

// error_value is the implicit `err` of a failure handler.
fn error_value() Value {
	return Value{
		typ:       .opaque
		type_name: 'IError'
	}
}

// An implicit err binding must never resolve to an outer variable or constant.
fn (g &Generator) reject_error_access(id flat.NodeId) ! {
	if id == flat.empty_node { return }
	node := g.a.node(id)
	if node.kind == .ident && node.value == 'err' {
		return g.failure(node, 'inspecting error details is unsupported')
	}
	for child in g.a.children_of(node) { g.reject_error_access(child)! }
}

fn (mut g Generator) handle_outcome(node &flat.Node, mut state State) !Value {
	if node.children_count != 2 { return g.failure(node, 'unsupported failure handler') }
	discarded := g.discards_payload
	g.discards_payload = false
	value := g.outcome(g.a.child(node, 0), mut state)!
	payload := Value{ ...value, present: '' }
	handler := g.a.child_node(node, 1)
	mut failed := State{ bindings: state.bindings.clone(), path: g.path_and(state.path, negate(value.present)) }
	success := State{ bindings: state.bindings.clone(), path: g.path_and(state.path, value.present) }
	if node.value != '' {
		// A failure leaves the current function with a failure, whatever the
		// callee; V's checker validates the combination of `?` and `!`.
		if g.in_defer || handler.kind != .empty {
			return g.failure(node, 'propagation requires an option or result function')
		}
		g.propagate(node, failed)!
		state.path = success.path
		return payload
	}
	if handler.kind != .block || (handler.children_count == 0 && payload.typ != .void && !discarded) {
		return g.failure(handler, 'expected a fallback expression or return')
	}
	// The implicit `err` is the callee's `IError`, an unmodeled value; it
	// shadows a local `err` only inside the handler.
	outer_err := failed.bindings['err'] or { Binding{} }
	had_err := 'err' in failed.bindings
	g.err_scopes << ErrScope{ had: had_err, outer: outer_err, loops: g.loop_frames.len }
	defer { g.err_scopes.delete_last() }
	failed.bindings['err'] = Binding{
		value: error_value()
	}
	if payload.typ == .void || (discarded && !g.ends_in_value(handler)) {
		// A handler of a call without a payload is a statement block, and so is
		// one of a statement `f() or { ... }` that does not end in a value.
		g.statements(g.a.children_of(handler), mut failed)!
		restore_err(mut failed, had_err, outer_err)
		g.merge_states(node, value.present, success, failed, mut state)!
		return Value{ typ: .void }
	}
	if g.never_continues(handler, failed) {
		// `return`, `break`, `continue`, `panic(...)` and `exit(...)`.
		g.statement(g.a.child(node, 1), mut failed)!
		if failed.path != 'false'
			&& g.a.child_node(handler, int(handler.children_count) - 1).kind != .if_expr {
			return g.failure(handler, 'expected a fallback expression or return')
		}
		state.path = success.path
		return payload
	}
	if payload.typ == .opaque {
		// The fallback must itself be an unmodeled value, such as a forwarded one.
		count := int(handler.children_count)
		inner := g.a.child_node(handler, count - 1)
		last_id := if inner.kind == .block && inner.value == 'unsafe' {
			g.a.child(handler, count - 1)
		} else if inner.kind == .expr_stmt && inner.children_count == 1 {
			g.a.child(inner, 0)
		} else {
			flat.empty_node
		}
		if last_id == flat.empty_node {
			return g.failure(handler, 'expected an unmodeled fallback value')
		}
		if g.a.children_of(handler).any(g.a.node(it).kind == .defer_stmt) {
			return g.failure(handler, 'a defer in a value branch is unsupported')
		}
		g.statements(g.a.children_of(handler)[..count - 1], mut failed)!
		g.forget_value(last_id, mut failed)!
		restore_err(mut failed, had_err, outer_err)
		g.merge_states(node, value.present, success, failed, mut state)!
		return payload
	}
	fallback := g.value_branch(g.a.child(node, 1), mut failed)!
	shaped := g.adopt_shape(node, fallback, payload.typ, payload.record_name, payload.element_type,
		payload.fixed_length, payload.type_name, failed)!
	other := g.convert_value(node, shaped, payload.typ, '')!
	restore_err(mut failed, had_err, outer_err)
	g.merge_states(node, value.present, success, failed, mut state)!
	if payload.typ in [.text, .array] {
		if payload.typ == .array && (other.element_type != payload.element_type
			|| other.fixed_length != payload.fixed_length) {
			return g.failure(node, 'fallback array shape does not match the payload')
		}
		return g.merge_sequence(node, value.present, payload, other)
	}
	return g.define('(ite ${value.present} ${payload.term} ${other.term})', payload.typ)
}

// returns_error reports whether `node` calls a function declared to return
// `IError`, such as `error`, `error_with_code` or a helper building an error.
fn (g &Generator) returns_error(node &flat.Node) bool {
	if node.kind != .call || node.children_count < 1 { return false }
	callee_id := g.callee_id(node)
	callee := g.a.node(callee_id)
	target := g.method_targets[int(callee_id)] or {
		if callee.kind != .ident || callee.children_count != 0 { return false }
		callee.value
	}
	signature := g.signatures[target] or { return false }
	return !signature.ambiguous && signature.result == 'IError'
}

// returns_error_struct reports whether the result of a call is one struct. Where several
// results are expected, V only accepts it as the error.
fn (g &Generator) returns_error_struct(node &flat.Node) bool {
	if node.kind != .call || node.children_count < 1 { return false }
	callee := g.a.child_node(node, 0)
	if callee.kind != .ident || callee.children_count != 0 { return false }
	signature := g.signatures[callee.value] or { return false }
	return !signature.ambiguous && signature.result.trim_left('&') in g.struct_nodes
}

// destructure_outcome translates a call of a `!(A, B)` or `?(A, B)` function
// whose failure is propagated or handled by a block that leaves. The outputs
// are the results of a successful call.
fn (mut g Generator) destructure_outcome(node &flat.Node, mut state State, mut outputs []Value) ! {
	if node.children_count != 2 { return g.failure(node, 'unsupported failure handler') }
	source := g.a.child_node(node, 0)
	handler := g.a.child_node(node, 1)
	if source.kind != .call { return g.failure(node, 'expected a call with several results') }
	g.abstract_present = ''
	g.call_with_results(source, mut state, true, false, mut outputs)!
	present := g.abstract_present
	g.abstract_present = ''
	if present == '' { return g.failure(node, 'expected a fallible call with several results') }
	mut failed := State{ bindings: state.bindings.clone(), path: g.path_and(state.path, negate(present)) }
	state.path = g.path_and(state.path, present)
	if node.value != '' {
		if g.in_defer || handler.kind != .empty {
			return g.failure(node, 'propagation requires an option or result function')
		}
		g.propagate(node, failed)!
		return
	}
	if handler.kind != .block || handler.children_count == 0 {
		return g.failure(handler, 'expected a handler that leaves the block')
	}
	gives_values := !g.never_continues(handler, failed)
	if gives_values && g.in_contract {
		return g.failure(handler, 'expected a handler that leaves the block')
	}
	g.err_scopes << ErrScope{
		had:   'err' in failed.bindings
		outer: failed.bindings['err'] or { Binding{} }
		loops: g.loop_frames.len
	}
	defer { g.err_scopes.delete_last() }
	failed.bindings['err'] = Binding{
		value: error_value()
	}
	if gives_values {
		// `f() or { 1, 2 }`: which of the values the targets get is not known.
		outer_names := failed.bindings.keys()
		value := g.value_statements(handler, g.a.children_of(handler), mut failed)!
		if value.typ !in [.opaque, .void] {
			return g.failure(handler, 'expected a handler that leaves the block')
		}
		for name in failed.bindings.keys() {
			if name !in outer_names { failed.bindings.delete(name) }
		}
		restore_err(mut failed, g.err_scopes.last().had, g.err_scopes.last().outer)
		for index, output in outputs {
			if output.typ in [.dictionary, .channel, .worker] {
				return g.failure(handler, 'a map or handle cannot become an unmodeled value')
			}
			g.escape_value(output, state)
			outputs[index] = Value{ typ: .opaque }
		}
		succeeded := State{ bindings: state.bindings.clone(), path: state.path }
		g.merge_states(node, present, succeeded, failed, mut state)!
		return
	}
	g.statement(g.a.child(node, 1), mut failed)!
	if failed.path != 'false' {
		return g.failure(handler, 'expected a handler that leaves the block')
	}
}

// propagate leaves the function for `x!` and `x?` in the state `failed`. In a function
// without an option or result type, such as `main`, the failure panics.
fn (mut g Generator) propagate(node &flat.Node, failed State) ! {
	if g.return_mode != '' {
		g.check_return(node, g.absent(g.return_type), failed)!
		return
	}
	if g.in_contract || g.constant_stack.len > 0 {
		return g.failure(node, 'propagation requires an option or result function')
	}
	if g.forbids_panic() {
		g.obligation(node, 'explicit panic is unreachable', 'false', failed.path)
	}
}

// never_continues reports whether a handler block ends by leaving it.
fn (g &Generator) never_continues(handler &flat.Node, state State) bool {
	if handler.children_count == 0 { return false }
	// The `if` of an `else if` is no block.
	last := if handler.kind == .if_expr {
		handler
	} else {
		g.a.child_node(handler, int(handler.children_count) - 1)
	}
	if last.kind in [.return_stmt, .break_stmt, .continue_stmt] { return true }
	if last.kind == .if_expr {
		// `if err is A { return x } else { return y }`
		return last.children_count == 3 && g.never_continues(g.a.child_node(last, 1), state)
			&& g.never_continues(g.a.child_node(last, 2), state)
	}
	if last.kind != .expr_stmt || last.children_count != 1 { return false }
	call := g.a.child_node(last, 0)
	return g.is_builtin_panic(call, 'panic' in state.bindings) || g.is_builtin_exit(call, 'exit' in state.bindings)
}

// ends_in_value reports whether a handler block ends in an expression that
// cannot be a statement.
fn (g &Generator) ends_in_value(handler &flat.Node) bool {
	if handler.children_count == 0 { return false }
	// The `if` of an `else if` is no block.
	last := if handler.kind == .if_expr {
		handler
	} else {
		g.a.child_node(handler, int(handler.children_count) - 1)
	}
	if last.kind != .expr_stmt || last.children_count != 1 { return false }
	expr := g.a.child_node(last, 0)
	return expr.kind !in [.call, .postfix, .or_expr]
		&& !(expr.kind == .infix && expr.op in [.left_shift, .arrow])
}
