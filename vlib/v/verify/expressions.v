module verify

import strconv
import v.flat

fn (mut g Generator) expression(id flat.NodeId, mut state State) !Value {
	return g.expression_for_storage(id, .void, mut state)
}

// Pass storage precision only to the outer operation, through parentheses
// and unary signs. Negation commutes with rounding to nearest, ties to even.
// .void leaves the expression unstored and .opaque infers a local's type.
fn (mut g Generator) expression_for_storage(id flat.NodeId, storage Scalar, mut state State) !Value {
	return g.expression_with_storage(id, storage, .ordinary, mut state)
}

fn (mut g Generator) expression_with_storage(id flat.NodeId, storage Scalar, use FloatUse, mut state State) !Value {
	if int(id) < 0 || int(id) >= g.a.nodes.len {
		return error('${g.file}: missing or invalid verification expression')
	}
	node := g.a.node(id)
	if node.is_mut && int(id) != g.mut_place_id {
		return g.failure(node, 'unsupported mutable expression')
	}
	match node.kind {
		.ident {
			if node.children_count != 0 {
				return g.failure(node, 'unsupported identifier expression')
			}
			if node.value in string_pseudo_variables {
				return g.fresh_text(node.value)
			}
			if node.value.starts_with('$') && node.value.contains('(') {
				return g.comptime_call_value(node, mut state)
			}
			if binding := state.bindings[node.value] {
				if binding.value.typ == .opaque && (g.in_contract || g.constant_stack.len > 0) {
					return g.failure(node, '`${node.value}` has a type outside the verification model')
				}
				if binding.value.typ == .opaque && g.smart_cast_roots[node.value] {
					// Where `x is T` holds, `x` has another type.
					return Value{ typ: .opaque }
				}
				return binding.value
			}
			return g.constant_value(node, node.value)
		}
		.bool_literal {
			if node.value !in ['true', 'false'] {
				return g.failure(node, 'invalid boolean literal')
			}
			return Value{
				term: node.value
				typ:  .boolean
			}
		}
		.float_literal { return g.float_literal(node) }
		.int_literal {
			return g.literal_value(node, node, false)
		}
		.paren {
			if node.children_count != 1 || node.value !in ['', '_likely_', '_unlikely_'] {
				return g.failure(node, 'unsupported parenthesized expression')
			}
			return g.expression_with_storage(g.a.child(node, 0), storage, use, mut state)
		}
		.prefix {
			if node.children_count != 1 {
				return g.failure(node, 'unsupported prefix expression')
			}
			child := g.a.child_node(node, 0)
			// A direct negated literal has a different C promotion path than
			// negating a composed, untyped constant expression.
			if node.op == .minus && child.kind == .int_literal {
				return g.literal_value(node, child, true)
			}
			if node.op == .arrow && !g.names_channel(child, state) {
				return g.unmodeled_receive(node, mut state)
			}
			if node.value == '...' && !g.in_contract && g.constant_stack.len == 0 {
				// `f(...values)` of a function that is not known.
				g.forget_value(g.a.child(node, 0), mut state)!
				return Value{ typ: .opaque }
			}
			if name, target := g.reinterpretation(node, state) {
				return g.bit_cast(node, name, target, mut state)
			}
			if node.op == .amp && child.kind == .struct_init {
				// `&Foo{...}` is a new object on the heap, not modeled.
				literal := g.expression(g.a.child(node, 0), mut state)!
				return Value{
					typ:       .opaque
					type_name: if literal.typ == .record {
						literal.record_name
					} else {
						literal.type_name
					}
					pointer:   true
				}
			}
			if node.op in [.minus, .bit_not] && g.has_wide_size(g.a.child(node, 0)) {
				return g.failure(node, 'the C type of `sizeof` is wider than its V type here')
			}
			if node.op == .amp && !g.in_contract && g.constant_stack.len == 0 {
				// The address of a local, or of a part of one, that is passed on.
				return g.forgotten_value(id, mut state)
			}
			if node.op == .mul {
				if pointer := g.opaque_operand(g.a.child(node, 0), state) {
					return g.pointer_target(node, pointer)
				}
			}
			value := if node.op in [.plus, .minus] {
				g.expression_with_storage(g.a.child(node, 0), storage, use, mut state)!
			} else {
				g.expression(g.a.child(node, 0), mut state)!
			}
			if node.op == .mul && value.typ == .opaque { return g.pointer_target(node, value) }
			if node.op == .mul && value.typ == .reference {
				return g.dereference(node, value, state)
			}
			if value.typ.is_float() && node.op in [.plus, .minus] {
				if node.op == .plus { return value }
				negated := g.define('(fp.neg ${value.term})', value.typ)
				return Value{
					...negated
					captured_f32:    value.captured_f32
					comparison_type: value.comparison_type
				}
			}
			if node.op == .not && value.typ == .boolean {
				return g.define('(not ${value.term})', .boolean)
			}
			if value.typ.is_integer() {
				match node.op {
					.plus {
						if g.width(value.typ) < 32 {
							result := g.define_promoted(g.promoted_term(value), value.typ)
							return Value{ ...result, typed_integer_constant: value.typed_integer_constant }
						}
						return value
					}
					.minus {
						if value.is_literal {
							if value.literal_integer < -2147483647 || value.literal_integer > 2147483647 {
								return g.literal_arithmetic_error(node)
							}
							result := g.define('(bvneg ${value.term})', .integer)
							return Value{
								...result
								is_literal:      true
								literal_integer: -value.literal_integer
							}
						}
						// The C backend casts a narrow negation back to its own type.
						result := if g.width(value.typ) < 32 {
							g.stored_value(g.define_promoted('(bvneg ${g.promoted_term(value)})',
								value.typ))
						} else {
							g.define('(bvneg ${value.term})', value.typ)
						}
						zero := Value{ term: '(_ bv0 ${g.width(value.typ)})', typ: value.typ }
						g.arithmetic_safety(node, .minus, zero, value, result, mut state)
						return Value{ ...result, typed_integer_constant: value.typed_integer_constant }
					}
					.bit_not {
						if value.is_literal {
							g.check_literal_result(node, ~value.literal_integer)!
						}
						// The C backend casts a narrow complement back to its own type.
						result := if g.width(value.typ) < 32 {
							g.stored_value(g.define_promoted('(bvnot ${g.promoted_term(value)})',
								value.typ))
						} else {
							g.define('(bvnot ${value.term})', value.typ)
						}
						return Value{
							...result
							is_literal:             value.is_literal
							typed_integer_constant: value.typed_integer_constant
							literal_integer:        ~value.literal_integer
						}
					}
					else {}
				}
			}
			if node.op == .mul && value.typ in [.array, .text, .record] && !g.in_contract
				&& g.constant_stack.len == 0 && value.interface_name == '' {
				// `*p` of a pointer that is modeled by the value it points to.
				if value.typ == .text { return value }
				g.escape_value(value, state)
				return Value{
					typ:       .opaque
					type_name: if value.typ == .record {
						value.record_name
					} else {
						value.type_name
					}
				}
			}
			if value.typ == .opaque && !value.pointer && !g.in_contract && g.constant_stack.len == 0 {
				if node.op == .not { return g.fresh_scalar(g.source_text(node), .boolean) }
				if node.op in [.minus, .plus] {
					if node.op == .minus { g.step_unknown(node, mut state) }
					return Value{ typ: .opaque, type_name: value.type_name }
				}
				if node.op == .bit_not {
					return Value{
						typ:       .opaque
						type_name: if is_c_type(value.type_name) { value.type_name } else { '' }
					}
				}
			}
			return g.failure(node, 'unsupported prefix operator `${node.op}` for this type')
		}
		.infix {
			if node.children_count != 2 {
				return g.failure(node, 'unsupported binary expression')
			}
			if result := g.wide_literal_infix(node, mut state) { return result }
			if node.op in [.eq, .ne] {
				left_node := g.a.child_node(node, 0)
				right_node := g.a.child_node(node, 1)
				// `f() != none` tests whether an option call has a value.
				fallible := if right_node.kind == .none_expr && left_node.kind in [
					.call,
					.index,
				] {
					g.a.child(node, 0)
				} else if left_node.kind == .none_expr && right_node.kind in [.call, .index] {
					g.a.child(node, 1)
				} else {
					flat.empty_node
				}
				if fallible != flat.empty_node {
					outcome := g.outcome(fallible, mut state)!
					if outcome.present == '' {
						return g.failure(node, 'only an option call compares with `none`')
					}
					return g.define(if node.op == .ne {
						outcome.present
					} else {
						negate(outcome.present)
					}, .boolean)
				}
			}
			if result := g.opaque_nil_comparison(node, state) { return result }
			if result := g.c_global_comparison(node, mut state) { return result }
			if node.op in [.pipe, .amp, .xor] && g.is_c_flags(id, state) {
				// `C.O_RDWR | C.O_CREAT` is a value of a type that only C knows.
				return Value{
					typ:       .opaque
					type_name: 'C.flags'
				}
			}
			if node.op in [.pipe, .amp, .xor]
				&& g.is_c_flags(g.a.child(node, 0), state) != g.is_c_flags(g.a.child(node, 1), state) {
				// `flags | C.O_CLOEXEC`
				flags := g.a.child(node, 0)
				other := if g.is_c_flags(flags, state) { g.a.child(node, 1) } else { flags }
				value := g.expression(other, mut state)!
				if !value.typ.is_integer() && value.typ != .opaque {
					return g.failure(node, 'C flags combine with integers')
				}
				return Value{
					typ:       .opaque
					type_name: if value.typ.is_integer() || is_c_type(value.type_name) {
						'C.flags'
					} else {
						''
					}
				}
			}
			pointer := g.pointer_infix(node, mut state)!
			if pointer.typ != .void { return pointer }
			if node.op in [.eq, .ne, .lt, .le, .gt, .ge] {
				left_node := g.a.child_node(node, 0)
				right_node := g.a.child_node(node, 1)
				if left_node.kind == .enum_val && right_node.kind != .enum_val {
					// A `.member` has no effects, so the other side can go first.
					right := g.size_or_value(g.a.child(node, 1), mut state)!
					left := g.enum_member(left_node, right.enum_name)!
					return g.binary(node, node.op, left, right, mut state)
				}
				left_id := g.a.child(node, 0)
				right_id := g.a.child(node, 1)
				active := g.can_change(left_id) || g.can_change(right_id)
				start := g.order_mark(active, state)
				mut left := g.expression_with_storage(left_id, .void, .comparison, mut state)!
				middle := g.order_mark(active, state)
				if active { state.path = start.path }
				mut right := if right_node.kind == .enum_val {
					g.enum_member(right_node, left.enum_name)!
				} else {
					g.expression_with_storage(right_id, .void, .comparison, mut state)!
				}
				last := g.order_mark(active, state)
				if active {
					g.join_operands([left_id, right_id], [start, middle, last], mut state)
					left = g.settle_operand(left_id, left, OperandGoals{start, start, middle}, g.effects_since(middle, state), state)!
					right = g.settle_operand(right_id, right, OperandGoals{start, middle, last}, g.order_effects(start, middle), state)!
				}
				return g.binary(node, node.op, left, right, mut state)
			}
			left_id := g.a.child(node, 0)
			right_id := g.a.child(node, 1)
			if node.op == .left_shift && g.has_wide_size(left_id) {
				return g.failure(node, 'the C type of `sizeof` is wider than its V type here')
			}
			active := node.op !in [.logical_and, .logical_or]
				&& (g.can_change(left_id) || g.can_change(right_id))
			start := g.order_mark(active, state)
			mut left := g.expression(left_id, mut state)!
			if node.op in [.logical_and, .logical_or] {
				if left.typ == .opaque && !left.pointer && !g.in_contract {
					left = g.fresh_scalar(g.source_text(g.a.node(left_id)), .boolean)
				}
				if left.typ != .boolean {
					return g.failure(node, 'boolean operator requires bool operands')
				}
				guard := if node.op == .logical_and { left.term } else { negate(left.term) }
				skipped := State{ bindings: state.bindings.clone(), path: g.path_and(state.path, negate(guard)) }
				mut evaluated := State{ bindings: state.bindings.clone(), path: g.path_and(state.path, guard) }
				right := g.expression(g.a.child(node, 1), mut evaluated)!
				result := g.binary(node, node.op, left, right, mut evaluated)!
				g.merge_states(node, guard, evaluated, skipped, mut state)!
				return result
			}
			middle := g.order_mark(active, state)
			if active { state.path = start.path }
			mut right := g.expression(right_id, mut state)!
			last := g.order_mark(active, state)
			if active {
				g.join_operands([left_id, right_id], [start, middle, last], mut state)
				left = g.settle_operand(left_id, left, OperandGoals{start, start, middle}, g.effects_since(middle, state), state)!
				right = g.settle_operand(right_id, right, OperandGoals{start, middle, last}, g.order_effects(start, middle), state)!
			}
			if (storage != .void || use == .comparison) && left.typ.is_float()
				&& right.typ.is_float() && left.typ != right.typ {
				return g.float_binary(node, node.op, left, right, storage, use, mut state)
			}
			result := g.midpoint(node, g.binary(node, node.op, left, right, mut state)!, mut state)
			// Keep the operands after resolving evaluation order. A loop must
			// not evaluate them a second time to recover the byte boundary.
			if id == g.loop_join.source && left.typ == .text && right.typ == .text
				&& result.text_parts > 0 {
				g.loop_join = StringJoinLoop{ term: result.term, left: left, right: right }
			}
			// `Flag.a | Flag.b` is still a value of the flag enum.
			if node.op in [.pipe, .amp, .xor] && left.enum_name != ''
				&& left.enum_name == right.enum_name {
				return Value{
					...result
					enum_name: left.enum_name
				}
			}
			return result
		}
		.cast_expr {
			if node.children_count != 1 { return g.failure(node, 'unsupported cast expression') }
			view := g.record_type(node, node.value_text())
			if view in g.interfaces { return g.interface_cast(node, view, mut state) }
			if g.unmodeled_cast(node) { return g.unmodeled_cast_value(node, mut state) }
			target := g.scalar(node, node.value_text()) or {
				file, _ := g.node_source(node)
				if g.in_contract || g.constant_stack.len > 0
					|| g.mentions_range(g.modules[file], node.value_text())
					|| g.checked_type(g.modules[file], node.value_text(), true) {
					return err
				}
				if shape := g.array_alias_shape(node) {
					return g.array_alias_cast(node, shape, mut state)
				}
				// An alias of a function, an array or a map.
				return g.unmodeled_cast_value(node, mut state)
			}
			if wide := g.wide_literal(g.a.child(node, 0), target) {
				if _ := g.range_condition(node, node.value_text(), wide) {
				} else {
					return wide
				}
			}
			value := g.cast(node, g.a.child(node, 0), target, mut state)!
			if condition := g.range_condition(node, node.value_text(), value) {
				g.safety(node, 'value in ${node.value_text()} range', condition, mut state)
			}
			return Value{
				...value
				enum_name: g.enum_key(node, node.value_text())
			}
		}
		.call {
			callee := g.a.child_node(node, 0)
			if builtin := g.c_builtin_call(callee) { return g.c_builtin(node, builtin, mut state) }
			if callee.kind == .ident && scalar_cast_name(callee.value) && node.children_count == 2 {
				if wide := g.wide_literal(g.a.child(node, 1), g.scalar(callee, callee.value)!) {
					return wide
				}
				return g.cast(node, g.a.child(node, 1), g.scalar(callee, callee.value)!, mut state)
			}
			return g.call(node, mut state)
		}
		.if_expr { return g.if_value(node, mut state) }
		.match_stmt { return g.scalar_match(node, true, mut state) }
		.selector {
			if is_dynamic_field(node) { return g.dynamic_field(node, mut state) }
			if value := g.qualified_enum_member(node, state) { return value }
			if snapshot := g.snapshot(id, state) { return snapshot }
			if g.is_c_global(id, state) {
				// `C.stdout` or `C.SIG_IGN`: a C global or macro, not modeled.
				return Value{
					typ:       .opaque
					type_name: g.source_text(node)
				}
			}
			if !g.in_contract && g.constant_stack.len == 0 {
				if value := g.forwarded_opaque(id, state) {
					return if g.smart_cast_roots[g.address_root(id) or { '' }] {
						Value{ typ: .opaque }
					} else {
						value
					}
				}
			}
			return g.selector(node, mut state)
		}
		.struct_init { return g.struct_literal(node, mut state) }
		.assoc { return g.struct_update(node, mut state) }
		.comptime_if { return g.comptime_value(node, mut state) }
		.or_expr { return g.handle_outcome(node, mut state) }
		.map_init { return g.map_literal(node, mut state) }
		.in_expr { return g.map_contains(node, mut state) }
		.index { return g.sequence_index(node, mut state) }
		.array_init { return g.zero_array(node, mut state) }
		.array_literal { return g.array_literal(node, false, '', mut state) }
		.postfix {
			if node.op == .not && node.children_count == 1 && g.a.child_node(node, 0).kind == .array_literal {
				return g.array_literal(g.a.child_node(node, 0), true, '', mut state)
			}
			return g.failure(node, 'unsupported postfix expression')
		}
		.string_literal { return g.string_literal(node) }
		.enum_val { return g.enum_member(node, g.expected_enum) }
		.string_interp { return g.string_interpolation(node, mut state) }
		// `none` passed to an option parameter is not modeled.
		.none_expr { return Value{ typ: .opaque, type_name: 'none' } }
		// A `nil` pointer can be passed on, like any other unmodeled value.
		.nil_literal { return Value{ typ: .opaque, type_name: 'voidptr' } }
		.block {
			if node.value == 'unsafe' && node.children_count > 0 {
				return g.unsafe_value(node, mut state)
			}
			return g.failure(node, 'unsupported verification expression `block`')
		}
		.char_literal {
			if !g.source_text(node).starts_with('`') {
				// A C string literal is a pointer to constant bytes.
				return Value{
					typ:       .opaque
					type_name: 'charptr'
					pointer:   true
				}
			}
			return g.rune_literal(node)
		}
		.as_expr { return g.type_assertion(node, mut state) }
		.spawn_expr { return g.spawned_value(node, mut state) }
		.is_expr { return g.type_check(node, mut state) }
		.fn_literal { return g.function_literal(id, mut state) }
		.sizeof_expr { return g.size_or_value(id, mut state) }
		.lock_expr {
			return g.lock_value(node, mut state)
		}
		.dump_expr {
			if g.in_contract || node.children_count != 1 {
				return g.failure(node, 'unsupported verification expression `dump_expr`')
			}
			// `dump(x)` prints `x`, which can call its `str` method, and gives `x`.
			value := g.expression(g.a.child(node, 0), mut state)!
			if value.typ in [.dictionary, .channel, .worker, .void] {
				return g.failure(node, 'unsupported verification expression `dump_expr`')
			}
			g.escape_value(value, state)
			g.unseen_effect(node, true, mut state)!
			return g.rewritten_buffers(value)
		}
		.typeof_expr {
			if g.in_contract {
				return g.failure(node, 'unsupported verification expression `typeof_expr`')
			}
			// A string that the compiler knows. The operand does not run.
			return g.fresh_text(g.source_text(node))
		}
		else {
			return g.failure(node, 'unsupported verification expression `${node.kind}`')
		}
	}
}

// rune_literal models an ASCII rune literal. The C backend emits it as a C
// character constant, which compares and coerces like an untyped literal.
fn (g &Generator) rune_literal(node &flat.Node) !Value {
	text := node.value
	value := if text.len == 1 && text[0] < 0x80 {
		int(text[0])
	} else if text.len == 2 && text[0] == `\\` {
		match text[1] {
			`n` { 10 }
			`t` { 9 }
			`r` { 13 }
			`a` { 7 }
			`b` { 8 }
			`f` { 12 }
			`v` { 11 }
			`e` { 27 }
			`0` { 0 }
			`\\`, `'`, `"`, `\`` { int(text[1]) }
			else { -1 }
		}
	} else if text.len == 4 && text.starts_with('\\x') && text[2..].bytes().all(it.is_hex_digit()) {
		// `\x0c`; a larger one is a byte of an encoded rune.
		code := int(strconv.parse_uint(text[2..], 16, 8) or { 255 })
		if code < 0x80 { code } else { -1 }
	} else {
		-1
	}
	if value < 0 {
		return g.failure(node, 'only ASCII rune literals and simple escapes are supported in verification')
	}
	return Value{
		term:            '(_ bv${value} 32)'
		typ:             .unsigned
		is_literal:      true
		literal_integer: value
		literal_atom:    true
		rune_literal:    true
	}
}

// literal_value translates an integer literal in an expression. The C type of a large
// literal depends on the compiler, so outside contracts it gives an unknown value.
fn (mut g Generator) literal_value(node &flat.Node, literal &flat.Node, negative bool) !Value {
	return g.integer_literal(literal, negative) or {
		if g.in_contract || g.constant_stack.len > 0 { return err }
		return Value{
			...g.fresh_scalar(g.source_text(node), .integer)
			unknown_literal: true
		}
	}
}

fn (g &Generator) integer_literal(node &flat.Node, negative bool) !Value {
	text := node.value.replace('_', '').to_lower_ascii()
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
		return g.failure(node, 'leading-zero integer literals are unsupported in verification')
	}
	value := strconv.parse_uint(digits, base, 64) or {
		return g.failure(node, 'integer literal is outside the supported int range')
	}
	cutoff := u64(1) << u32(g.word_bits - 1)
	if value >= cutoff {
		if negative && value == cutoff {
			return g.failure(node, 'minimum-int literal is unsupported in verification; use the bitwise complement of the maximum-int literal')
		}
		return g.failure(node, 'integer literal is outside the ${g.word_bits}-bit int range')
	}
	// C gives nondecimal literals in this range unsigned 32-bit storage, even
	// on a 64-bit V target. For example ~0xffffffff evaluates to 0, not ~int(x).
	if base != 10 && value > 2147483647 {
		return g.failure(node, 'nondecimal literals above 2147483647 are unsupported in verification')
	}
	// MSVC can give these unsuffixed decimal literals unsigned 32-bit storage.
	// Reject both spellings of the magnitude instead of depending on whether
	// a particular surrounding operator causes the backend to append LL.
	if base == 10 && value > 2147483647 && value <= 4294967295 {
		return g.failure(node, 'literal magnitudes from 2147483648 through 4294967295 are unsupported in verification')
	}
	term := '(_ bv${value} ${g.word_bits})'
	return Value{
		term:            if negative { '(bvneg ${term})' } else { term }
		typ:             .integer
		is_literal:      true
		literal_integer: if negative { -i64(value) } else { i64(value) }
		literal_atom:    true
	}
}

// C gives a nondecimal literal above 2147483647 an unsigned or wider type.
fn (g &Generator) wide_magnitude(id flat.NodeId) ?u64 {
	node := g.a.node(id)
	if node.kind == .paren && node.children_count == 1 && node.value == '' {
		return g.wide_magnitude(g.a.child(node, 0))
	}
	if node.kind != .int_literal { return none }
	text := node.value.replace('_', '').to_lower_ascii()
	if text.len < 3 || text[0] != `0` || text[1] !in [
		`x`,
		`o`,
		`b`,
	] {
		return none
	}
	base := match text[1] {
		`x` { 16 }
		`o` { 8 }
		else { 2 }
	}
	value := strconv.parse_uint(text[2..], base, 64) or { return none }
	if value <= 2147483647 { return none }
	return value
}

fn (g &Generator) wide_literal(id flat.NodeId, typ Scalar) ?Value {
	return g.wide_value(g.wide_magnitude(id)?, typ)
}

fn (g &Generator) wide_value(value u64, typ Scalar) ?Value {
	if !typ.is_integer() || value > g.maximum(typ) { return none }
	return Value{
		term:                   '(_ bv${value} ${g.width(typ)})'
		typ:                    typ
		typed_integer_constant: true
	}
}

fn (g &Generator) is_wide_literal(id flat.NodeId) bool {
	g.wide_magnitude(id) or { return false }
	return true
}

// Keep the existing operand type when the literal fits. For a direct comparison
// with a stored scalar, C otherwise converts the scalar to the literal's type.
// In particular, i32(-1) compares equal to 0xffffffff, but i64(-1) does not.
fn (g &Generator) wide_operands(node &flat.Node, literal flat.NodeId, operand flat.NodeId, other Value, state State) ?(Value, Value) {
	magnitude := g.wide_magnitude(literal)?
	if value := g.wide_value(magnitude, other.typ) { return value, other }
	if node.op !in [.eq, .ne, .lt, .le, .gt, .ge] || g.in_contract || g.constant_stack.len > 0
		|| g.a.node(literal).kind != .int_literal || other.alias_name != '' || other.enum_name != '' {
		return none
	}
	peer := g.a.node(operand)
	if !(peer.kind == .ident && peer.value in state.bindings) && !g.is_local_array_pop(peer, state) {
		return none
	}
	if other.typ == .float64 {
		// Every u32 converts exactly to f64 in float_binary.
		return g.wide_value(magnitude, .unsigned)?, other
	}
	if !other.typ.is_integer() { return none }
	typ := if magnitude <= g.maximum(.unsigned) {
		Scalar.unsigned
	} else if magnitude <= g.maximum(.signed64) {
		Scalar.signed64
	} else {
		Scalar.unsigned64
	}
	return g.wide_value(magnitude, typ)?, g.widen_operand(other, typ)
}

// wide_literal_infix translates an operation of an integer and a wide literal, such
// as `word & 0x8080808080808080`. It gives none for other operations.
fn (mut g Generator) wide_literal_infix(node &flat.Node, mut state State) ?Value {
	if node.op !in [.plus, .minus, .mul, .div, .mod, .amp, .pipe, .xor, .eq, .ne, .lt, .le, .gt,
		.ge] {
		return none
	}
	for index in 0 .. 2 {
		literal := g.a.child(node, index)
		if !g.is_wide_literal(literal) { continue }
		other := g.a.child(node, 1 - index)
		if g.contains_value_branch(other) { return none }
		// The ordinary infix path retries both operands if the literal
		// does not fit. Undo effects such as a.pop() before that retry.
		if !g.can_change(other) { return g.try_wide_infix(node, literal, other, mut state) }
		start := g.checkpoint(state)
		return g.try_wide_infix(node, literal, other, mut state) or {
			g.restore(start, mut state)
			return none
		}
	}
	return none
}

fn (mut g Generator) try_wide_infix(node &flat.Node, literal flat.NodeId, operand flat.NodeId, mut state State) ?Value {
	other := g.expression(operand, mut state) or { return none }
	if other.is_literal || other.promoted { return none }
	value, converted := g.wide_operands(node, literal, operand, other, state)?
	if g.a.child(node, 0) == literal {
		return g.binary(node, node.op, value, converted, mut state) or { return none }
	}
	return g.binary(node, node.op, converted, value, mut state) or { return none }
}

// pointer_infix translates arithmetic and comparisons whose left operand is
// an unmodeled pointer local or field, as `p + i` or `p == q`. It returns a
// `void` value for other expressions.
// pointee_value gives any value of the type that a pointer to a number, or to another
// pointer, points to.
fn (mut g Generator) pointee_value(node &flat.Node, pointee string) !Value {
	if pointee.starts_with('&') {
		return Value{
			typ:       .opaque
			pointer:   true
			type_name: pointee
			pointee:   scalar_pointee(pointee)
		}
	}
	return g.fresh_scalar(g.source_text(node), g.scalar(node, pointee)!)
}

// pointer_target reads `*p` of an unmodeled pointer in `unsafe` code: any value
// of the type that it points to.
fn (mut g Generator) pointer_target(node &flat.Node, pointer Value) !Value {
	if pointer.pointee != '' { return g.pointee_value(node, pointer.pointee) }
	// Names of field and result types leave out the `&`.
	target := pointer.type_name.trim_string_left('&')
	if target == '' && !g.in_contract && g.constant_stack.len == 0 { return Value{ typ: .opaque } }
	if target == '' || !(pointer.pointer || pointer.type_name.starts_with('&'))
		|| target in ['voidptr', 'byteptr', 'charptr'] {
		if !g.in_contract && g.constant_stack.len == 0 {
			return Value{
				typ: .opaque
			}
		}
		return g.failure(node, 'the target type of this pointer is unknown')
	}
	if target == 'string' { return g.fresh_text(g.source_text(node)) }
	return Value{
		typ:       .opaque
		type_name: target
		pointer:   is_pointer_type(target)
		pointee:   scalar_pointee(target)
	}
}

// is_c_flags reports whether an expression only combines C constants, C globals
// and integer literals with `|`, `&` and `^`.
fn (g &Generator) is_c_flags(id flat.NodeId, state State) bool {
	node := g.a.node(g.unwrap_value(id))
	if node.kind == .infix && node.children_count == 2 && node.op in [.pipe, .amp, .xor] {
		left := g.a.child(node, 0)
		right := g.a.child(node, 1)
		return (g.is_c_flags(left, state) || g.a.node(left).kind == .int_literal)
			&& (g.is_c_flags(right, state) || g.a.node(right).kind == .int_literal)
			&& !(g.a.node(left).kind == .int_literal && g.a.node(right).kind == .int_literal)
	}
	return g.is_c_global(g.unwrap_value(id), state)
}

fn (mut g Generator) pointer_infix(node &flat.Node, mut state State) !Value {
	skip := Value{
		typ: .void
	}
	if node.op !in [.plus, .minus, .eq, .ne, .lt, .le, .gt, .ge] { return skip }
	left := g.opaque_operand(g.a.child(node, 0), state) or { return skip }
	right_id := g.a.child(node, 1)
	if !left.pointer {
		// Two unmodeled values, as generic `T` operands, compare to an
		// unknown result; `binary` runs a possible overload as unseen code.
		if node.op in [.plus, .minus] { return skip }
		right := g.opaque_operand(right_id, state) or { return skip }
		// An overload with `&` receivers would get the operands' addresses.
		g.escape_operand_roots(node, state)
		return g.binary(node, node.op, left, right, mut state)
	}
	if node.op in [.plus, .minus] {
		if _ := g.opaque_operand(right_id, state) {
			return skip
		}
		right := g.expression(right_id, mut state)!
		return g.binary(node, node.op, left, right, mut state)
	}
	right := g.opaque_operand(right_id, state) or { g.expression(right_id, mut state)! }
	return g.binary(node, node.op, left, right, mut state)
}

fn (g &Generator) points_somewhere(value Value) bool {
	return value.typ == .reference || (value.typ == .opaque && value.pointer)
}

// points_to_number reports whether a pointer has a target of a builtin number type.
fn (g &Generator) points_to_number(value Value, state State) bool {
	if value.typ != .reference { return is_plain_pointer(value) }
	target := state.bindings[value.target] or { return false }
	return target.value.typ.is_integer() || target.value.typ.is_float()
}

// is_plain_unknown reports whether nothing is known about an unmodeled value.
fn is_plain_unknown(value Value) bool {
	return value.typ == .opaque && !value.pointer && value.type_name == '' && value.present == ''
		&& value.fn_type == ''
}

// unknown_text gives any string, which can share its bytes with unmodeled memory.
fn (mut g Generator) unknown_text(node &flat.Node, state State) !Value {
	text := g.fresh_text(g.source_text(node))
	g.share_result(node, text, state)!
	return text
}

// unknown_operator translates an operator whose overload is not known, as in
// `time.utc() - started` for a value `started` of an unmodeled type.
fn (mut g Generator) unknown_operator(node &flat.Node, op flat.Op, left Value, right Value, mut state State) ?Value {
	symbol := operator_symbol(op)
	if op in [.plus, .minus] && left.typ == .opaque && left.pointer && right.typ == .opaque
		&& !right.pointer && right.present == '' && !g.in_contract && g.constant_stack.len == 0 {
		// `p - size` points to other unmodeled memory.
		return left
	}
	if symbol == '' || g.in_contract || g.constant_stack.len > 0 || g.declares_checked_types()
		|| (left.typ != .opaque && right.typ != .opaque) || left.typ in [.array, .reference]
		|| right.typ in [.array, .reference] {
		return none
	}
	for value in [left, right] {
		if value.typ in [.dictionary, .channel, .worker, .void] || value.pointer { return none }
	}
	for name, signature in g.signatures {
		if name.ends_with('.${symbol}') && signature.has_requires { return none }
	}
	g.escape_value(left, state)
	g.escape_value(right, state)
	g.unseen_effect(node, true, mut state) or { return none }
	if op in [.eq, .ne, .lt, .le, .gt, .ge] { return g.fresh_scalar(g.source_text(node), .boolean) }
	return Value{
		typ: .opaque
	}
}

// mixed_operands translates an operator on numbers whose common type in C is not the one
// that V gives the result. The result is unknown, and nothing shows that it fits.
fn (mut g Generator) mixed_operands(node &flat.Node, op flat.Op, left Value, right Value, mut state State) !Value {
	if g.in_contract || g.constant_stack.len > 0 || !(left.typ.is_integer() || left.typ.is_float())
		|| !(right.typ.is_integer() || right.typ.is_float()) {
		return g.failure(node, 'binary operands must have the same type; use an explicit scalar cast')
	}
	if op in [.eq, .ne, .lt, .le, .gt, .ge] { return g.fresh_scalar(g.source_text(node), .boolean) }
	if op !in [.amp, .pipe, .xor] {
		g.open_goal(node, 'the result fits its type', '${g.source_text(node)} fits', mut state)
	}
	return Value{
		typ: .opaque
	}
}

// known_operand gives an unmodeled operand whose type follows from its
// declaration or its use an unknown value of that type, so that the operation has
// its usual goals, such as a nonzero divisor.
fn (mut g Generator) known_operand(node &flat.Node, op flat.Op, value Value, other Value) Value {
	if value.typ != .opaque || value.pointer || value.present != '' { return value }
	if op in [.logical_and, .logical_or] {
		return g.fresh_scalar(g.source_text(node), .boolean)
	}
	if op == .plus && !other.pointer && ((value.type_name == '' && other.type_name == 'string')
		|| (value.type_name == 'string' && other.type_name == '')) {
		return g.fresh_text(g.source_text(node))
	}
	if value.type_name == '' && other.typ == .text && op == .plus {
		// V only adds a string to a string.
		return g.fresh_text(g.source_text(node))
	}
	if value.type_name == 'string' && (other.typ == .text || (other.typ == .opaque
		&& other.type_name == 'string' && !other.pointer)) {
		return g.fresh_text(g.source_text(node))
	}
	if value.type_name in ['f32', 'f64'] && other.typ == .opaque && !other.pointer
		&& other.type_name in ['f32', 'f64', ''] {
		return g.fresh_scalar(g.source_text(node), if value.type_name == 'f32' {
			Scalar.float32
		} else {
			.float64
		})
	}
	return value
}

// unmodeled_binary translates operations on unmodeled operands that cannot
// panic, or gives a `void` value. Arithmetic on values of an unknown type stays
// unsupported: it can overflow or divide by zero.
fn (mut g Generator) unmodeled_binary(node &flat.Node, op flat.Op, left Value, right Value, mut state State) !Value {
	unsupported := Value{ typ: .void }
	if g.in_contract { return unsupported }
	kinds := [Scalar.opaque, .reference, .text, .array, .record]
	if left.typ !in kinds || right.typ !in kinds { return unsupported }
	if left.present != '' || right.present != '' { return unsupported }
	if op in [.pipe, .amp, .xor] && left.typ == .opaque && right.typ == .opaque && !left.pointer
		&& !right.pointer {
		// Bitwise operators cannot be overloaded.
		return Value{
			typ:       .opaque
			type_name: if left.type_name == right.type_name
				|| (is_c_type(left.type_name) && is_c_type(right.type_name)) {
				left.type_name
			} else {
				''
			}
		}
	}
	if op in [.plus, .minus, .mul, .div, .mod] {
		if left.typ != .opaque || right.typ != .opaque || left.pointer || right.pointer
			|| left.interface_name != '' || g.declares_checked_types() {
			return unsupported
		}
		// Numbers of any type, or structs that overload the operator with unseen
		// code. Nothing shows that the numbers fit.
		name := if op in [.div, .mod] {
			'the divisor is nonzero and the result fits'
		} else {
			'the result fits its type'
		}
		g.open_goal(node, name, '${g.source_text(node)} fits', mut state)
		g.escape_operand_roots(node, state)
		g.unseen_effect(node, true, mut state)!
		return Value{
			typ:       .opaque
			type_name: if left.type_name == right.type_name { left.type_name } else { '' }
		}
	}
	if op !in [.eq, .ne, .lt, .le, .gt, .ge] { return unsupported }
	// The comparison can run an overload of the operands or their elements,
	// which is unseen code that can get their addresses.
	for value in [left, right] {
		if value.interface_name != '' { return unsupported }
		if value.typ == .record { g.record_invariant(node, value, mut state, false)! }
	}
	g.escape_operand_roots(node, state)
	g.unseen_effect(node, true, mut state)!
	return g.fresh_scalar(g.source_text(node), .boolean)
}

fn (mut g Generator) binary(node &flat.Node, op flat.Op, left_value Value, right_value Value, mut state State) !Value {
	mut left := left_value
	mut right := right_value
	if node.kind == .infix && node.children_count == 2 && left.typ != right.typ {
		left = g.adopt_shift(g.a.child(node, 0), op, left, right.typ)
		right = g.adopt_shift(g.a.child(node, 1), op, right, left.typ)
	}
	if left.typ in [.opaque, .text, .float32, .float64, .boolean]
		&& right.typ in [.opaque, .text, .float32, .float64, .boolean] && !g.in_contract {
		left = g.known_operand(node, op, left_value, right_value)
		right = g.known_operand(node, op, right_value, left_value)
	}
	if (left.promoted || right.promoted) && g.contains_value_branch(g.a.child(node, 1)) {
		return g.failure(node, 'promoted narrow operands beside value branches require explicit typed variables')
	}
	if (left.typ == .opaque) != (right.typ == .opaque) && op in [.eq, .ne, .lt, .le, .gt, .ge] {
		scalar := if left.typ == .opaque { right } else { left }
		if scalar.typ.is_integer() || scalar.typ.is_float() || scalar.typ == .boolean {
			// `C.read(fd, p, n) == 0` compares a value that is not known. An
			// alias can overload the operator, which runs unseen code.
			unmodeled := if left.typ == .opaque { left } else { right }
			if !is_plain_pointer(unmodeled) { g.unseen_effect(node, true, mut state)! }
			return g.fresh_scalar(g.source_text(node), .boolean)
		}
	}
	if left.typ.is_float() || right.typ.is_float() {
		return g.float_binary(node, op, left, right, .void, .ordinary, mut state)
	}
	if op in [.left_shift, .right_shift, .right_shift_unsigned] && left.typ == .opaque
		&& !left.pointer && !g.in_contract && (right.typ.is_integer() || right.typ == .opaque) {
		// Every integer has at least 8 bits.
		if !(right.is_literal && right.literal_integer >= 0 && right.literal_integer < 8) {
			g.open_goal(node, 'shift count is within the operand width', '${g.source_text(node)} fits', mut
				state)
		}
		return Value{
			typ:       .opaque
			type_name: left.type_name
		}
	}
	if op in [.left_shift, .right_shift, .right_shift_unsigned] && right.typ == .opaque
		&& !right.pointer && left.typ.is_integer() && !left.is_literal && !g.in_contract {
		return g.shift(node, op, left, g.fresh_scalar('shift count', .integer), mut state)
	}
	if op in [.left_shift, .right_shift, .right_shift_unsigned] {
		return g.shift(node, op, left, right, mut state)
	}
	if left.typ == .void || right.typ == .void {
		return g.failure(node, 'void expressions cannot be operands')
	}
	if left.typ == .text && right.typ == .text {
		return g.string_operation(node, op, left, right, mut state)
	}
	if left.typ == .record && right.typ == .record && left.record_name == right.record_name
		&& left.interface_name == '' && right.interface_name == '' {
		// An overload assumes the invariant of both operands.
		g.record_invariant(node, left, mut state, false)!
		g.record_invariant(node, right, mut state, false)!
		return g.operator_overload(node, op, left, right, mut state)
	}
	if left.typ == .opaque {
		// V only adds an integer to a pointer: `p + i` and `p - i` point
		// somewhere unmodeled again. Both operands were checked.
		if op in [.plus, .minus] && right.typ.is_integer() && (left.pointer
			|| is_pointer_type(left.type_name)) {
			return Value{
				typ:       .opaque
				type_name: left.type_name
				pointer:   left.pointer
				pointee:   left.pointee
			}
		}
		if op == .plus && left.pointer && right.typ == .opaque && !right.pointer
			&& !is_pointer_type(right.type_name) {
			// An integer of a type that is not known here.
			return Value{
				typ:       .opaque
				type_name: left.type_name
				pointer:   true
				pointee:   left.pointee
			}
		}
		if op in [.eq, .ne, .lt, .le, .gt, .ge] && right.typ == .opaque {
			// Two pointers to scalars compare to an unknown result. Other
			// values, also references to structs, can run an operator
			// overload, unseen like an abstract call.
			if !is_plain_pointer(left) || !is_plain_pointer(right) {
				g.unseen_effect(node, true, mut state)!
			}
			return g.fresh_scalar(g.source_text(node), .boolean)
		}
	}
	if (left.typ == .opaque) != (right.typ == .opaque) && !g.in_contract
		&& op in [.plus, .minus, .mul, .div, .mod, .pipe, .amp, .xor] {
		scalar := if left.typ == .opaque { right } else { left }
		unmodeled := if left.typ == .opaque { left } else { right }
		if scalar.typ.is_integer() && !unmodeled.pointer && !is_pointer_type(unmodeled.type_name) {
			// A number of a type that is not known here, as a field below `x is T`.
			// Checked with the width of the other operand, an operation that never
			// overflows is one that cannot overflow in a wider type either. The
			// result can have the wider type, so nothing is known about it.
			typ := if scalar.is_literal { Scalar.integer } else { scalar.typ }
			known := g.coerce(node, scalar, typ, true)!
			any := g.fresh_scalar(g.source_text(node), typ)
			before := g.obligations.len
			if left.typ == .opaque {
				g.binary(node, op, any, known, mut state)!
			} else {
				g.binary(node, op, known, any, mut state)!
			}
			if scalar.is_literal { g.hold_for_all(before) }
			return Value{
				typ:       .opaque
				// A result with a C value stays one.
				type_name: if is_c_type(unmodeled.type_name) { unmodeled.type_name } else { '' }
			}
		}
	}
	if op == .minus && !g.in_contract && g.points_somewhere(left) && g.points_somewhere(right) {
		// The distance of two pointers, unless their targets overload `-`.
		if !g.points_to_number(left, state) || !g.points_to_number(right, state) {
			g.escape_operand_roots(node, state)
			g.unseen_effect(node, true, mut state)!
		}
		return Value{ typ: .opaque }
	}
	if left.typ == .opaque && !left.pointer && right.typ != .reference && !g.in_contract
		&& g.constant_stack.len == 0 && op in [.plus, .minus, .mul, .div, .mod] {
		// An overload of the declared type of the left operand.
		record := left.type_name.all_before('[')
		if g.signatures['${record}.${operator_symbol(op)}'] or { Signature{} }.parameters.len == 2 {
			return g.operator_overload(node, op, Value{ ...left, record_name: record }, right, mut state)
		}
	}
	if op in [.plus, .minus] && left.typ == .reference && right.typ.is_integer() && !g.in_contract {
		if target := state.bindings[left.target] {
			if target.value.typ.is_integer() || target.value.typ.is_float() {
				// `p + n` points somewhere unmodeled, maybe at the target again.
				g.escape_local(left.target, state)
				return Value{
					typ:       .opaque
					type_name: target.value.typ.name()
					pointer:   true
					pointee:   target.value.typ.name()
				}
			}
		}
	}
	if !(left.typ.is_scalar() || left.typ.is_float()) || !(right.typ.is_scalar()
		|| right.typ.is_float()) {
		if op in [.plus, .eq, .ne, .lt, .le, .gt, .ge] && !g.in_contract && g.constant_stack.len == 0
			&& !g.alias_defines_method(operator_symbol(op)) && ((left.typ == .text
			&& is_plain_unknown(right)) || (right.typ == .text && is_plain_unknown(left))) {
			// V accepted the operator, so both operands are strings.
			if left.typ != .text { left = g.unknown_text(node, state)! }
			if right.typ != .text { right = g.unknown_text(node, state)! }
			return g.string_operation(node, op, left, right, mut state)
		}
		value := g.unmodeled_binary(node, op, left, right, mut state)!
		if value.typ != .void { return value }
		if other := g.unknown_operator(node, op, left, right, mut state) { return other }
		return g.failure(node, 'container comparisons and operators are unsupported')
	}
	if op in [.eq, .ne, .lt, .le, .gt, .ge] && left.typ != right.typ {
		// The C backend compares an untyped constant expression by its exact
		// value, so a composed literal that fits the other operand's type
		// compares like an atom. Arithmetic still requires an explicit cast.
		if left.is_literal && right.typ.is_integer() { left = Value{ ...left, literal_atom: true } }
		if right.is_literal && left.typ.is_integer() {
			right = Value{ ...right, literal_atom: true }
		}
	}
	if left.typ != right.typ {
		if op !in [.eq, .ne, .lt, .le, .gt, .ge] && left.typ.is_integer() && right.typ.is_integer()
			&& !left.is_literal && !right.is_literal
			&& left.typ.is_unsigned() != right.typ.is_unsigned()
			&& g.width(left.typ) >= 32 && g.width(right.typ) >= 32 {
			// V gives `u32 + int` the type `u32`, although C computes it as `int`.
			return g.mixed_operands(node, op, left, right, mut state)!
		}
		if left.is_literal && right.typ.is_integer() {
			left = g.coerce(node, left, right.typ, true) or {
				return g.mixed_operands(node, op, left, right, mut state)!
			}
		} else if right.is_literal && left.typ.is_integer() {
			right = g.coerce(node, right, left.typ, true) or {
				return g.mixed_operands(node, op, left, right, mut state)!
			}
		} else if left.typ.is_integer() && right.typ.is_integer()
			&& left.typ.is_unsigned() == right.typ.is_unsigned() {
			if g.width(left.typ) < g.width(right.typ) {
				left = g.widen_operand(left, right.typ)
			} else {
				right = g.widen_operand(right, left.typ)
			}
		} else if left.typ.is_integer() && right.typ.is_integer() && !g.in_contract
			&& g.widens(left.typ, right.typ) {
			// `i32(a) + b` of a `u8` `b`: the signed type has every value of `b`.
			left = g.widen_operand(left, right.typ)
		} else if left.typ.is_integer() && right.typ.is_integer() && !g.in_contract
			&& g.widens(right.typ, left.typ) {
			right = g.widen_operand(right, left.typ)
		} else {
			return g.mixed_operands(node, op, left, right, mut state)!
		}
	}
	narrow := left.typ.is_integer() && g.width(left.typ) < 32
	if op in [.eq, .ne] {
		left_term := if narrow { g.promoted_term(left) } else { left.term }
		right_term := if narrow { g.promoted_term(right) } else { right.term }
		equal := '(= ${left_term} ${right_term})'
		return g.define(if op == .eq { equal } else { '(not ${equal})' }, .boolean)
	}
	if left.typ == .boolean {
		// expression() has already guarded the RHS's safety conditions and calls.
		smt_op := match op {
			.logical_and { 'and' }
			.logical_or { 'or' }
			else { return g.failure(node, 'unsupported boolean operator `${op}`') }
		}
		return g.define('(${smt_op} ${left.term} ${right.term})', .boolean)
	}
	if !left.typ.is_integer() {
		return g.failure(node, 'binary operands must have scalar types')
	}
	if op in [.div, .mod] {
		if left.is_literal && right.is_literal {
			dividend, divisor := left.literal_integer, right.literal_integer
			if left.typ != .integer || right.typ != .integer || divisor == 0 || dividend < -max_i32
				|| dividend > max_i32 || divisor < -max_i32 || divisor > max_i32 {
				return g.failure(node, 'literal-only division and remainder are unsupported; use typed variables')
			}
			// Both are 32-bit `int` values in C, which divides like V here.
			quotient := if op == .div { dividend / divisor } else { dividend % divisor }
			magnitude := if quotient < 0 { -quotient } else { quotient }
			term := '(_ bv${magnitude} ${g.word_bits})'
			return Value{
				term:            if quotient < 0 { '(bvneg ${term})' } else { term }
				typ:             .integer
				is_literal:      true
				literal_integer: quotient
			}
		}
		left = g.stored_value(left)
		right = g.stored_value(right)
	}
	unsigned := left.typ.is_unsigned() && (!narrow || op in [.div, .mod])
	smt_op := match op {
		.plus { 'bvadd' }
		.minus { 'bvsub' }
		.mul { 'bvmul' }
		.div {
			if unsigned { 'bvudiv' } else { 'bvsdiv' }
		}
		.mod {
			if unsigned { 'bvurem' } else { 'bvsrem' }
		}
		.amp { 'bvand' }
		.pipe { 'bvor' }
		.xor { 'bvxor' }
		.lt {
			if unsigned { 'bvult' } else { 'bvslt' }
		}
		.le {
			if unsigned { 'bvule' } else { 'bvsle' }
		}
		.gt {
			if unsigned { 'bvugt' } else { 'bvsgt' }
		}
		.ge {
			if unsigned { 'bvuge' } else { 'bvsge' }
		}
		else { return g.failure(node, 'unsupported integer operator `${op}`') }
	}
	typ := if op in [.lt, .le, .gt, .ge] { Scalar.boolean } else { left.typ }
	if op in [.div, .mod] && left.is_literal && right.is_literal {
		return g.failure(node, 'literal-only division and remainder are unsupported; use typed variables')
	}
	if typ == .integer && left.is_literal && right.is_literal {
		value := g.literal_binary(node, op, left.literal_integer, right.literal_integer) or {
			if g.in_contract || g.constant_stack.len > 0 { return err }
			// The C type of the operands, and so the result, depends on the compiler.
			g.open_goal(node, 'the literal result fits its type', '${g.source_text(node)} fits', mut state)
			return Value{
				...g.fresh_scalar(g.source_text(node), .integer)
				unknown_literal: true
			}
		}
		result := g.define('(${smt_op} ${left.term} ${right.term})', typ)
		g.arithmetic_safety(node, op, left, right, result, mut state)
		return Value{
			...result
			is_literal:      true
			literal_integer: value
		}
	}
	left_term := if narrow && op !in [.div, .mod] { g.promoted_term(left) } else { left.term }
	right_term := if narrow && op !in [.div, .mod] { g.promoted_term(right) } else { right.term }
	result := if narrow && op in [.plus, .minus, .mul] {
		// The C backend casts narrow `+`, `-` and `*` back to their own type, so the
		// result wraps like a stored value (#34768).
		g.stored_value(g.define_promoted('(${smt_op} ${left_term} ${right_term})', typ))
	} else if narrow && typ != .boolean && op !in [.div, .mod] {
		g.define_promoted('(${smt_op} ${left_term} ${right_term})', typ)
	} else {
		g.define('(${smt_op} ${left_term} ${right_term})', typ)
	}
	if typ != .boolean { g.arithmetic_safety(node, op, left, right, result, mut state) }
	return Value{
		...result
		typed_integer_constant: typ.is_integer() && left_value.is_integer_constant()
			&& right_value.is_integer_constant()
	}
}

fn (g &Generator) literal_arithmetic_error(node &flat.Node) IError {
	return g.failure(node, 'literal-only arithmetic outside the signed 32-bit range is unsupported; assign operands to int variables first')
}

fn (g &Generator) check_literal_result(node &flat.Node, value i64) ! {
	if value > 2147483647 && value <= 4294967295 {
		return g.failure(node, 'literal-only values from 2147483648 through 4294967295 are unsupported; use int variables instead')
	}
}

fn (g &Generator) literal_binary(node &flat.Node, op flat.Op, left i64, right i64) !i64 {
	if op in [.amp, .pipe, .xor] {
		value := match op {
			.amp { left & right }
			.pipe { left | right }
			else { left ^ right }
		}
		g.check_literal_result(node, value)!
		return value
	}
	if g.word_bits == 32 {
		return g.failure(node, 'literal-only arithmetic on 32-bit targets is unsupported; assign operands to int variables first')
	}
	// The C backend widens some, but not all, untyped literal expression trees.
	// Constrain every arithmetic subtree, not just its final result. Checking
	// the operands first also makes evaluating their product in i64 overflow-free.
	if left < -2147483648 || left > 2147483647 || right < -2147483648 || right > 2147483647 {
		return g.literal_arithmetic_error(node)
	}
	value := match op {
		.plus { left + right }
		.minus { left - right }
		.mul { left * right }
		else { return g.failure(node, 'unsupported literal operator `${op}`') }
	}
	if value < -2147483648 || value > 2147483647 {
		return g.literal_arithmetic_error(node)
	}
	return value
}
