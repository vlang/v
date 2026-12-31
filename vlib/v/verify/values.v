module verify

import strconv
import v.flat

fn (mut g Generator) cast(node &flat.Node, operand_id flat.NodeId, target Scalar, mut state State) !Value {
	// `int(C.SIGPIPE)`: a C constant or global has an unknown value.
	if g.is_c_global(operand_id, state) && (target.is_integer() || target.is_float()
		|| target == .boolean) {
		return g.fresh_scalar(g.source_text(g.a.node(operand_id)), target)
	}
	// `u64(p)` of a pointer or another unmodeled value is any integer.
	if target.is_integer() {
		if value := g.opaque_operand(operand_id, state) {
			return g.cast_unmodeled(node, operand_id, value, target, mut state)
		}
	}
	if target.is_float() {
		if wide := g.wide_float_operand(operand_id) {
			return g.integer_as_float(wide, target)
		}
		value := if g.a.node(operand_id).kind in [.infix, .paren, .prefix] {
			g.expression_for_storage(operand_id, target, mut state)!
		} else {
			g.size_or_value(operand_id, mut state)!
		}
		if value.typ.is_integer() {
			// A negation can leave an unknown magnitude in a symbolic int.
			// Its signed range need not contain the actual cast operand.
			if value.unknown_literal || (!value.is_literal && g.signed_literal_kind(operand_id) == .int_literal) {
				return g.fresh_scalar(g.source_text(node), target)
			}
			return g.integer_as_float(value, target)
		}
		if value.typ == .opaque || (value.typ == .boolean && !g.in_contract
			&& g.constant_stack.len == 0) {
			return g.fresh_scalar(g.source_text(g.a.node(operand_id)), target)
		}
		if !value.typ.is_float() {
			return g.failure(node, 'float casts require a floating-point operand')
		}
		if target == value.typ { return value }
		return g.define('((_ to_fp ${target.fp_format()}) RNE ${value.term})', target)
	}
	if target in [.boolean, .text] && !g.in_contract && g.constant_stack.len == 0 {
		value := g.forgotten_value(operand_id, mut state)!
		if value.typ == target { return value }
		if value.typ != .opaque || value.pointer {
			return g.failure(node, 'only integer casts are supported')
		}
		if target == .boolean { return g.fresh_scalar(g.source_text(node), .boolean) }
		result := g.fresh_text(g.source_text(node))
		g.share_result(node, result, state)!
		return result
	}
	if !target.is_integer() {
		return g.failure(node, 'only integer casts are supported')
	}
	operand := g.a.node(operand_id)
	if operand.kind == .int_literal {
		return g.literal_cast(node, operand, false, target, mut state)
	}
	if operand.kind == .prefix && operand.op == .minus && operand.children_count == 1 {
		literal := g.a.child_node(operand, 0)
		if literal.kind == .int_literal {
			return g.literal_cast(node, literal, true, target, mut state)
		}
	}
	value := g.size_or_value(operand_id, mut state)!
	if value.typ == .boolean || value.typ.is_float() {
		result := if value.typ == .boolean {
			// C converts a Boolean to 0 or 1.
			width := g.width(target)
			g.define('(ite ${value.term} (_ bv1 ${width}) (_ bv0 ${width}))', target)
		} else {
			g.float_to_integer(node, value, target, mut state)!
		}
		return Value{
			...result
			typed_integer_constant: g.is_static_constant(operand_id, g.constants, 0)
		}
	}
	if value.typ == .opaque {
		return g.cast_unmodeled(node, operand_id, value, target, mut state)
	}
	if value.typ == .reference {
		// The address is any number, which a cast can turn into a pointer again.
		g.escape_local(value.target, state)
		return g.fresh_scalar(g.source_text(node), target)
	}
	if !value.typ.is_integer() {
		return g.failure(node, 'integer casts require an integer operand')
	}
	if value.typ == target && !value.promoted {
		return Value{ ...g.stored_value(value), typed_integer_constant: value.is_integer_constant() }
	}
	g.safety(node, 'cast to ${target.name()} is in range', g.cast_condition(value, target), mut state)
	result := g.define(g.resize(value.term, g.actual_type(value), target), target)
	return Value{ ...result, typed_integer_constant: value.is_integer_constant() }
}

// cast_unmodeled casts an unmodeled value to an integer. The bits of a pointer and
// the values of C are any integer. Another number has a type and a value that are
// not known, as a field below `x is T`, so nothing shows that it fits.
fn (mut g Generator) cast_unmodeled(node &flat.Node, operand_id flat.NodeId, value Value, target Scalar, mut state State) !Value {
	text := g.source_text(g.a.node(operand_id))
	if value.pointer || is_pointer_type(value.type_name) || is_c_type(value.type_name)
		|| g.computed_enums[value.type_name]
		|| g.is_c_call(operand_id) {
		return g.fresh_scalar(text, target)
	}
	if value.type_name in ['f32', 'f64'] {
		number := g.fresh_scalar(text, if value.type_name == 'f32' {
			Scalar.float32
		} else {
			.float64
		})
		return g.float_to_integer(node, number, target, mut state)
	}
	g.open_goal(node, 'cast to ${target.name()} is in range', '${text} fits', mut state)
	return g.fresh_scalar(text, target)
}

// is_c_type reports whether a type name is the one of a C type or value.
fn is_c_type(name string) bool {
	return name.starts_with('C.')
}

// is_c_call reports whether an expression is a call of a C function.
fn (g &Generator) is_c_call(id flat.NodeId) bool {
	node := g.a.node(g.unwrap_value(id))
	if node.kind != .call || node.children_count == 0 { return false }
	callee := g.a.child_node(node, 0)
	if callee.kind == .ident { return is_c_type(callee.value) }
	if callee.kind != .selector || callee.children_count != 1 { return false }
	owner := g.a.child_node(callee, 0)
	return owner.kind == .ident && owner.value == 'C'
}

// A literal can be wider than the target's signed int. Apply its sign at
// the C operand width before literal_value would replace it with an unknown int.
fn (g &Generator) wide_float_operand(id flat.NodeId) ?Value {
	mut child := g.a.node(g.unparenthesized(id))
	mut negative := false
	mut inner_plus := false
	for child.kind == .prefix && child.op in [.plus, .minus] && child.children_count == 1 {
		if child.op == .minus {
			if negative { return none }
			negative = true
		} else if negative {
			inner_plus = true
		}
		child = g.a.node(g.unparenthesized(g.a.child(child, 0)))
	}
	if child.kind != .int_literal { return none }
	magnitude := g.cast_magnitude(child) or { return none }
	if magnitude <= 2147483647 { return none }
	if !negative { return g.wide_value(magnitude, .unsigned64) }
	// cast_magnitude rejects decimal literals with leading zeros.
	nondecimal := child.value.starts_with('0')
	mut typ := Scalar.signed64
	if magnitude > g.maximum(.signed64) {
		// C gets an unsigned literal except for decimal 2^63, which the
		// backend leaves unsuffixed and whose type depends on the compiler.
		if !nondecimal && magnitude == u64(1) << 63 { return none }
		typ = .unsigned64
	} else if magnitude <= g.maximum(.unsigned) {
		// The backend adds LL through parentheses, but not through unary +.
		// A constant from a translated file also keeps C's unsigned type.
		if inner_plus && !nondecimal { return none }
		if nondecimal && (inner_plus || g.translated[g.node_source_file(child)]) {
			typ = .unsigned
		}
	}
	value := g.wide_value(magnitude, typ)?
	return Value{ ...value, term: '(bvneg ${value.term})' }
}

fn (g &Generator) cast_magnitude(literal &flat.Node) !u64 {
	text := literal.value.replace('_', '').to_lower_ascii()
	mut base := 10
	mut digits := text
	if text.starts_with('0x') {
		base = 16
		digits = text[2..]
	} else if text.starts_with('0o') {
		base = 8
		digits = text[2..]
	} else if text.starts_with('0b') {
		base = 2
		digits = text[2..]
	}
	if base == 10 && text.len > 1 && text.starts_with('0') {
		return g.failure(literal, 'leading-zero integer literals are unsupported in verification')
	}
	return strconv.parse_uint(digits, base, 64) or {
		return g.failure(literal, 'integer literal is outside the supported range')
	}
}

fn (mut g Generator) literal_cast(node &flat.Node, literal &flat.Node, negative bool, target Scalar, mut state State) !Value {
	magnitude := g.cast_magnitude(literal)!
	width := g.width(target)
	limit := g.maximum(target)
	in_range := if target.is_unsigned() {
		(!negative || magnitude == 0) && magnitude <= limit
	} else {
		magnitude <= limit || (negative && magnitude == limit + 1)
	}
	// The cast forces the intended storage width even when C gives the raw
	// source literal an unsigned type. Range checking remains a separate goal.
	constant := '(_ bv${magnitude} ${width})'
	term := if negative { '(bvneg ${constant})' } else { constant }
	g.safety(node, 'cast to ${target.name()} is in range', if in_range { 'true' } else { 'false' }, mut state)
	return Value{ ...g.define(term, target), typed_integer_constant: true }
}

fn (mut g Generator) if_value(node &flat.Node, mut state State) !Value {
	if node.children_count != 3 {
		return g.failure(node, 'if expressions require an else branch')
	}
	if g.a.child_node(node, 0).kind == .decl_assign { return g.guarded_value(node, mut state) }
	condition := g.known_condition(node, g.expression(g.a.child(node, 0), mut state)!)
	if condition.typ != .boolean { return g.failure(node, 'if condition must have type bool') }
	return g.join_value_branches(node, condition.term, g.a.child(node, 1), g.a.child(node, 2),
		false, mut state)
}

// known_condition gives a condition that the proof does not model, such as a
// field of a global, either Boolean value: V's checker accepts no other type.
fn (mut g Generator) known_condition(node &flat.Node, value Value) Value {
	if value.typ != .opaque || value.pointer || value.present != '' || g.in_contract {
		return value
	}
	return g.fresh_scalar('condition of ${g.source_text(node).all_before('{')}', .boolean)
}

// guarded_value translates `if x := f() { a } else { b }` used as a value.
fn (mut g Generator) guarded_value(node &flat.Node, mut state State) !Value {
	guard := g.a.child_node(node, 0)
	lhs := g.a.child_node(guard, 0)
	if guard.children_count != 2 || guard.value != '' || lhs.kind != .ident || lhs.value == ''
		|| lhs.value in state.bindings {
		return g.failure(guard, 'expected one fresh guard binding')
	}
	outcome := g.outcome(g.a.child(guard, 1), mut state)!
	g.check_guard_payload(guard, lhs, outcome, state)!
	mut yes := State{
		bindings: state.bindings.clone()
		path:     g.path_and(state.path, outcome.present)
	}
	mut no := State{
		bindings: state.bindings.clone()
		path:     g.path_and(state.path, negate(outcome.present))
	}
	if lhs.value != '_' {
		yes.bindings[lhs.value] = Binding{
			is_mut: guard.is_mut || lhs.is_mut
			value:  Value{
				...outcome
				present: ''
			}
		}
	}
	left := g.value_branch(g.a.child(node, 1), mut yes)!
	had_err := 'err' in no.bindings
	outer_err := no.bindings['err'] or { Binding{} }
	no.bindings['err'] = Binding{
		value: error_value()
	}
	g.err_scopes << ErrScope{
		had:   had_err
		outer: outer_err
		loops: g.loop_frames.len
	}
	right := g.value_branch(g.a.child(node, 2), mut no) or {
		g.err_scopes.delete_last()
		return err
	}
	g.err_scopes.delete_last()
	restore_err(mut no, had_err, outer_err)
	return g.join_branches(node, outcome.present, left, right, yes, no, mut state)
}

// check_guard_payload checks the payload that `if mut x := f()` binds. A payload
// that is a pointer names memory of its own.
fn (mut g Generator) check_guard_payload(guard &flat.Node, lhs &flat.Node, payload Value, state State) ! {
	if !guard.is_mut && !lhs.is_mut { return }
	if payload.typ in [.channel, .worker, .dictionary, .reference] || payload.interface_name != ''
		|| payload.record_name in g.interfaces {
		return g.failure(guard, 'unsupported mutable guard binding')
	}
	if payload.typ == .array && payload.fixed_length < 0 { g.alias_array(guard, payload, state)! }
}

// join_branches selects the value of the branch that `condition` takes. A branch
// that leaves the function, as `else { return }`, has no value.
fn (mut g Generator) join_branches(node &flat.Node, condition string, left Value, right Value, yes State, no State, mut state State) !Value {
	g.merge_states(node, condition, yes, no, mut state)!
	if left.typ == .void && yes.path == 'false' { return right }
	if right.typ == .void && no.path == 'false' { return left }
	return g.join_values(node, condition, left, right, state)
}

// join_value_branches evaluates two branches of a conditional expression and
// selects the value of the one that `condition` takes. V gives both branches of
// an `if` one type, but it compiles only one branch of an `$if`, whose value
// keeps its own type, so `same_type` requires that the types agree.
fn (mut g Generator) join_value_branches(node &flat.Node, condition string, then_id flat.NodeId, else_id flat.NodeId, same_type bool, mut state State) !Value {
	mut yes := State{ bindings: state.bindings.clone(), path: g.path_and(state.path, condition) }
	mut no := State{ bindings: state.bindings.clone(), path: g.path_and(state.path, negate(condition)) }
	left := g.value_branch(then_id, mut yes)!
	right := g.value_branch(else_id, mut no)!
	leaves := (left.typ == .void && yes.path == 'false')
		|| (right.typ == .void && no.path == 'false')
	if same_type && !leaves && (left.typ != right.typ || left.enum_name != right.enum_name
		|| left.alias_name != right.alias_name || left.rune_literal != right.rune_literal) {
		if g.in_contract || g.constant_stack.len > 0 {
			return g.failure(node, 'the branches of a compile-time conditional value have different types')
		}
		// V compiles one of them, so nothing is known about the type of the value.
		g.merge_states(node, condition, yes, no, mut state)!
		for value in [left, right] {
			if value.typ in [.dictionary, .channel, .worker, .void] || value.interface_name != '' {
				return g.failure(node, 'the branches of a compile-time conditional value have different types')
			}
			g.escape_value(value, state)
		}
		return Value{
			typ: .opaque
		}
	}
	return g.join_branches(node, condition, left, right, yes, no, mut state)
}

// join_values selects one of two branch values of one V type.
fn (mut g Generator) join_values(node &flat.Node, condition string, left_value Value, right_value Value, state State) !Value {
	mut left := left_value
	mut right := right_value
	if left.slots.len > 0 || right.slots.len > 0 {
		// Without both lists of results, no slot can be paired reliably.
		if left.slots.len != right.slots.len { return Value{ typ: .opaque } }
		mut slots := []Value{cap: left.slots.len}
		for i, a in left.slots {
			b := right.slots[i]
			// Different widths can have different storage types across builds.
			slots << if a.typ == b.typ && a.enum_name == b.enum_name && a.alias_name == b.alias_name {
				g.join_values(node, condition, a, b, state)!
			} else {
				Value{ typ: .opaque }
			}
		}
		return Value{ typ: .opaque, slots: slots }
	}
	if left.typ == .opaque || right.typ == .opaque {
		// One branch is not modeled, or both are: nothing is known.
		for value in [left, right] {
			if value.typ in [.dictionary, .channel, .worker] {
				return g.failure(node, 'a map or handle cannot become an unmodeled value')
			}
			// The result can still hold the buffer of a local array.
			g.escape_value(value, state)
		}
		same := left.typ == right.typ && left.type_name == right.type_name
			&& left.pointer == right.pointer && left.fn_type == right.fn_type
		return if same { left } else { Value{ typ: .opaque } }
	}
	if left.typ != right.typ {
		if left.is_literal && (right.typ.is_integer() || right.typ.is_float()) {
			left = g.coerce(node, left, right.typ, false)!
		} else if right.is_literal && (left.typ.is_integer() || left.typ.is_float()) {
			right = g.coerce(node, right, left.typ, false)!
		} else if !g.in_contract && g.constant_stack.len == 0
			&& (left.typ.is_integer() || left.typ.is_float())
			&& (right.typ.is_integer() || right.typ.is_float()) {
			// Numbers of different widths. The type that V gives the result is not known.
			return Value{ typ: .opaque }
		} else {
			return g.failure(node, 'if expression branches have different types')
		}
	}
	if left.typ == .text {
		// Either string, byte by byte, with the length of the taken branch.
		return g.merge_sequence(node, condition, left, right)
	}
	if left.typ == .array && right.typ == .array && left.fixed_length < 0
		&& right.fixed_length < 0 && left.element_type == right.element_type
		&& left.alias_name == right.alias_name {
		// Either array, which keeps sharing its buffer.
		if left.element_bounds != right.element_bounds {
			return g.failure(node, 'if expression must produce a scalar value')
		}
		joined := g.merge_sequence(node, condition, left, right)!
		g.escape_value(left, state)
		g.escape_value(right, state)
		g.escaped_terms[joined.term] = true
		// A typed array and a literal can agree on rows without a shared type name.
		name := if left.type_name == right.type_name { left.type_name } else { '' }
		return Value{
			...joined
			type_name:     name
			inferred_rows: name == '' && g.is_dynamic_row_array(left) && g.is_dynamic_row_array(right)
		}
	}
	if left.typ == .record && left.record_name == right.record_name && left.interface_name == ''
		&& right.interface_name == '' {
		return g.merge_record(condition, left, right)
	}
	if left.typ == .array && right.typ == .array && left.fixed_length >= 0
		&& left.fixed_length == right.fixed_length && left.element_type == right.element_type
		&& left.element_bounds == right.element_bounds && left.alias_name == right.alias_name {
		// Fixed arrays are copied.
		return g.merge_sequence(node, condition, left, right)
	}
	if !left.typ.is_scalar() && !left.typ.is_float() {
		return g.failure(node, 'if expression must produce a scalar value')
	}
	left = g.stored_value(left)
	right = g.stored_value(right)
	joined := g.define('(ite ${condition} ${left.term} ${right.term})', left.typ)
	return Value{
		...joined
		enum_name:  if left.enum_name == right.enum_name { left.enum_name } else { '' }
		alias_name: if left.alias_name == right.alias_name { left.alias_name } else { '' }
	}
}

fn (mut g Generator) value_branch(id flat.NodeId, mut state State) !Value {
	node := g.a.node(id)
	if node.kind == .if_expr { return g.if_value(node, mut state) }
	if node.kind == .match_stmt { return g.scalar_match(node, true, mut state) }
	if node.kind == .comptime_if { return g.comptime_value(node, mut state) }
	if node.kind != .block || node.value != '' || node.children_count == 0 {
		return g.failure(node, 'unsupported value branch')
	}
	return g.value_statements(node, g.a.children_of(node), mut state)
}

fn (mut g Generator) value_statements(node &flat.Node, children []flat.NodeId, mut state State) !Value {
	if children.len == 0 { return g.failure(node, 'empty value branch') }
	if !children.any(g.a.node(it).kind == .defer_stmt) {
		g.statements(children[..children.len - 1], mut state)!
		return g.last_value(children, mut state)
	}
	count := g.deferred.len
	g.block_statements(children[..children.len - 1], mut state)!
	value := g.last_value(children, mut state) or {
		g.deferred = g.deferred[..count].clone()
		return err
	}
	// The defers run after the value is known, and can write the buffer that it names.
	mark := g.order_mark(true, state)
	g.finish_block(count, mut state)!
	effects := g.effects_since(mark, state)
	return if effects.changed.len > 0 || effects.memory {
		g.rewritten_buffers(value)
	} else {
		value
	}
}

// last_value gives the value of the last statement of a value branch.
fn (mut g Generator) last_value(children []flat.NodeId, mut state State) !Value {
	last := g.a.node(children.last())
	if last.kind == .if_expr { return g.if_value(last, mut state) }
	if last.kind == .match_stmt { return g.scalar_match(last, true, mut state) }
	if last.kind == .comptime_if { return g.comptime_value(last, mut state) }
	if children.last() in g.return_arms && !g.ends_program(last, state) {
		g.check_named_return(last, mut state)!
		state.path = 'false'
		return Value{ typ: .void }
	}
	if last.kind == .block && last.value == 'comma_exprs' && !g.in_contract {
		// A branch can supply several results to a return or an assignment.
		operands := g.a.children_of(last).map(g.a.child(g.a.node(it), 0))
		return Value{
			typ:   .opaque
			slots: g.result_operands(operands, true, mut state)!
		}
	}
	if last.kind == .block && last.value == 'unsafe' && last.children_count > 0 {
		if g.is_nil(children.last()) {
			return Value{
				typ:     .opaque
				pointer: true
			}
		}
		outer_names := state.bindings.keys()
		value := g.value_statements(last, g.a.children_of(last), mut state)!
		for name in state.bindings.keys() {
			if name !in outer_names { state.bindings.delete(name) }
		}
		return value
	}
	if last.kind in [.return_stmt, .break_stmt, .continue_stmt] || g.ends_program(last, state) {
		g.statement(children.last(), mut state)!
		return Value{
			typ: .void
		}
	}
	if last.kind != .expr_stmt || last.children_count != 1 {
		return g.failure(last, 'value branch must end in a scalar expression')
	}
	return g.expression(g.a.child(last, 0), mut state)
}

// ends_program reports whether a statement is a call of V's `panic` or `exit`, or a
// `$compile_error`.
fn (g &Generator) ends_program(node &flat.Node, state State) bool {
	if node.kind != .expr_stmt || node.children_count != 1 { return false }
	call := g.a.child_node(node, 0)
	return call.kind == .call && (call.value == '__v_compile_error'
		|| g.is_builtin_panic(call, 'panic' in state.bindings)
		|| g.is_builtin_exit(call, 'exit' in state.bindings))
}

// float_to_integer translates `int(x)` of a float, which C truncates toward
// zero. A value whose truncation does not fit the target, NaN or an infinity
// is undefined behavior in C, so the cast obligates that it fits.
fn (mut g Generator) float_to_integer(node &flat.Node, value Value, target Scalar, mut state State) !Value {
	width := g.width(target)
	format := value.typ.fp_format()
	power := fn [format] (bits int) string {
		return '((_ to_fp_unsigned ${format}) RNE (_ bv${u64(1) << u64(bits)} ${bits + 1}))'
	}
	truncated := '(fp.roundToIntegral RTZ ${value.term})'
	lower := if target.is_unsigned() {
		'((_ to_fp_unsigned ${format}) RNE (_ bv0 1))'
	} else {
		'(fp.neg ${power(width - 1)})'
	}
	upper := if target.is_unsigned() && width < 64 {
		power(width)
	} else if target.is_unsigned() {
		// 2^64 does not fit a 64-bit literal; double 2^63.
		'(fp.add RNE ${power(63)} ${power(63)})'
	} else {
		power(width - 1)
	}
	g.safety(node, 'float conversion to ${target.name()} is in range', '(and (fp.geq ${truncated} ${lower}) (fp.lt ${truncated} ${upper}))', mut
		state)
	conversion := if target.is_unsigned() { 'fp.to_ubv' } else { 'fp.to_sbv' }
	return g.define('((_ ${conversion} ${width}) RTZ ${value.term})', target)
}
