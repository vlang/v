module eval

import math.big
import strconv
import v.flat
import v.token
import v.types as vtypes
import v.util

const comptime_default_limit = u64(1_000_000)
const comptime_max_depth = 64

fn (mut e Eval) register_comptime_specializations() {
	for id, _ in e.a.specialized_fn_nodes {
		if id < 0 || id >= e.a.nodes.len || e.a.nodes[id].kind != .fn_decl { continue }
		module_name := e.a.specialized_fn_modules[id] or { 'main' }
		file_name := e.a.specialized_fn_files[id] or { '' }
		e.ensure_module_maps(module_name)
		e.modules[module_name] = true
		e.register_function(module_name, file_name, flat.NodeId(id), e.node(flat.NodeId(id)))
	}
}

// prepare_comptime registers a parsed program for compile-time evaluation. Runtime
// globals, init functions and main are deliberately not executed.
pub fn (mut e Eval) prepare_comptime(a &flat.FlatAst) ! {
	e.reset(a)
	e.comptime_mode = true
	e.capture_output = true
	e.comptime_steps = 0
	e.comptime_limit = comptime_default_limit
	e.comptime_result_type = 0
	e.comptime_functions = map[int]bool{}
	for attr in a.nodes {
		if attr.kind == .directive && attr.value.starts_with('@attributes:')
			&& 'comptime' in attr.generic_params() {
			e.comptime_functions[attr.value.all_after(':').int()] = true
		}
	}
	e.prepare_comptime_types()
	e.register_files()!
}

// is_comptime_call reports whether a call resolves to an @[comptime] declaration.
// Resolution uses the call site's imports and does not execute its arguments.
pub fn (mut e Eval) is_comptime_call(id flat.NodeId, module_name string, file_name string) bool {
	if isnil(e.a) || int(id) < 0 || int(id) >= e.a.nodes.len {
		return false
	}
	node := e.node(id)
	if node.kind != .call || node.children_count == 0 {
		return false
	}
	e.call_stack << CallFrame{ module_name: module_name, file_name: file_name }
	defer {
		e.call_stack.delete(e.call_stack.len - 1)
	}
	callee := e.child_node(node, 0)
	mut target_id := flat.empty_node
	if callee.kind == .ident {
		if target := e.function_def(e.unqualified_call_module(callee.value_text()), callee.value_text()) {
			target_id = target.node
		}
	} else if callee.kind == .selector && callee.children_count > 0 {
		base := e.child_node(callee, 0)
		if base.kind == .ident {
			if target := e.function_def(e.resolve_module_name(base.value_text()), callee.value_text()) {
				target_id = target.node
			}
		}
		if target_id == flat.empty_node {
			if type_id := e.type_value_name_from_expr(e.child(callee, 0)) {
				name := flat.encode_static_type_method_name(flat.source_type_name(flat.source_type_syntax(type_id).unqualified()), callee.value_text())
				if target := e.function_def(e.type_value_module_name(TypeValue{ name: type_id }), name) {
					target_id = target.node
				}
			} else {
				if target := e.resolve_method_target(e.infer_sizeof_operand_type_name(e.child(callee, 0), [], false), callee.value_text()) {
					target_id = target.node
				}
			}
		}
	} else if callee.kind == .index {
		if target := e.comptime_generic_target(callee) {
			target_id = target.node
		}
	}
	if target_id == flat.empty_node {
		return false
	}
	return e.comptime_functions[int(target_id)]
}

// evaluate_comptime evaluates an expression in its declaration's module and file.
// A zero budget selects the default limit. The inferred source type is published
// in comptime_result_type; callers retain it when materializing the value.
pub fn (mut e Eval) evaluate_comptime(id flat.NodeId, module_name string, file_name string, budget u64) !Value {
	if !e.comptime_mode || isnil(e.a) {
		return error('vmeta: prepare_comptime must be called before evaluation')
	}
	e.comptime_steps = 0
	e.comptime_limit = if budget == 0 { comptime_default_limit } else { budget }
	e.comptime_result_type = 0
	e.scopes.clear()
	e.call_stack.clear()
	e.open_scope()
	e.call_stack << CallFrame{
		module_name: module_name
		file_name:   file_name
		fn_name:     '<comptime>'
		scope_idx:   0
	}
	defer {
		e.scopes.clear()
		e.call_stack.clear()
	}
	e.comptime_result_type = e.infer_expr_type_name(id)
	e.comptime_reads_c = false
	value := e.eval_expr(id) or {
		// The stack keeps the failing frame. Only a C value read by the requested
		// expression itself, not by a function it calls, is reported to the caller.
		e.comptime_reads_c = err is CInteropError && err.c_value && e.call_stack.len == 1
		return error('${err.msg()}\ncompile-time call stack: ${e.call_stack_trace()}')
	}
	return value
}

// comptime_generic_field_type returns the concrete type of a field in a generic struct.
pub fn (e &Eval) comptime_generic_field_type(struct_type u32, name string) ?u32 {
	if isnil(e.comptime_type_checker) || !flat.source_type_syntax(struct_type).application_valid() {
		return none
	}
	return e.comptime_type_checker.struct_field_type_name(struct_type, name)
}

fn (mut e Eval) comptime_step() ! {
	if !e.comptime_mode {
		return
	}
	if e.comptime_steps >= e.comptime_limit {
		return error('vmeta: compile-time evaluation exceeded ${e.comptime_limit} steps')
	}
	e.comptime_steps++
}

fn (mut e Eval) comptime_call_step() ! {
	if !e.comptime_mode {
		return
	}
	e.comptime_step()!
	if e.call_stack.len >= comptime_max_depth {
		return error('vmeta: compile-time call depth exceeded ${comptime_max_depth}')
	}
}

fn (e &Eval) comptime_scope_start() int {
	if e.call_stack.len > 0 {
		start := e.call_stack[e.call_stack.len - 1].scope_idx
		return if start >= 0 { start } else { e.scopes.len }
	}
	return 0
}

fn comptime_integer_literal(text string) !i64 {
	clean := clean_number_literal(text)
	base := util.v_literal_parse_base(text)
	if clean.starts_with('-') {
		return strconv.parse_int(clean, base, 64)!
	}
	// V's unsigned literals retain all 64 bits in the evaluator's integer slot.
	return i64(strconv.common_parse_uint(clean, base, 64, true, true)!)
}

fn custom_integer_width(typ u32) int {
	if typ == 0 || !flat.source_type_shape(typ).has(.builtin_alias) { return 0 }
	name := flat.source_type_name(typ)
	if !flat.is_custom_integer_name(name) { return 0 }
	width := int(flat.integer_width(name))
	return if width < 64 { width } else { 0 }
}

fn is_unsigned_integer_type(typ u32) bool {
	return typ in [flat.source_type_u8, flat.source_type_u16, flat.source_type_u32,
		flat.source_type_u64, flat.source_type_uint, flat.source_type_char]
		|| (custom_integer_width(typ) > 0 && flat.source_type_name(typ)[0] == `u`)
}

fn comptime_is_integer_type(typ u32) bool {
	return typ in [flat.source_type_int, flat.source_type_i8, flat.source_type_i16,
		flat.source_type_i32, flat.source_type_i64, flat.source_type_u8, flat.source_type_u16,
		flat.source_type_u32, flat.source_type_u64, flat.source_type_isize, flat.source_type_uint,
		flat.source_type_rune, flat.source_type_char] || custom_integer_width(typ) > 0
}

fn (e &Eval) comptime_integer_cast(value i64, typ u32) i64 {
	match typ {
		flat.source_type_i8 { return i64(i8(value)) }
		flat.source_type_u8, flat.source_type_char { return i64(u8(value)) }
		flat.source_type_i16 { return i64(i16(value)) }
		flat.source_type_u16 { return i64(u16(value)) }
		flat.source_type_i32, flat.source_type_rune { return i64(i32(value)) }
		flat.source_type_u32 { return i64(u32(value)) }
		flat.source_type_int, flat.source_type_isize {
			return if e.sizeof_type_layout(typ, 'builtin', []).size == 4 {
				i64(i32(value))
			} else {
				value
			}
		}
		flat.source_type_uint {
			return if e.sizeof_type_layout(typ, 'builtin', []).size == 4 {
				i64(u32(value))
			} else {
				value
			}
		}
		else {
			width := custom_integer_width(typ)
			if width == 0 { return value }
			bits := u64(value) & ((u64(1) << width) - 1)
			if flat.source_type_name(typ)[0] == `u` { return i64(bits) }
			sign := u64(1) << (width - 1)
			return i64((bits ^ sign) - sign)
		}
	}
}

fn (e &Eval) comptime_numeric_type(typ u32) u32 {
	mut resolved := typ
	mut seen := map[u32]bool{}
	for resolved != 0 && resolved !in seen {
		seen[resolved] = true
		if alias := e.type_alias_info_in_module(resolved, e.current_module_name()) {
			resolved = e.qualify_type_name(alias.module_name, alias.target)
		} else if backing := e.enum_types[resolved] {
			resolved = backing.target
		} else {
			return resolved
		}
	}
	return resolved
}

fn (e &Eval) comptime_unaliased_type(typ u32) u32 {
	mut resolved := e.qualify_nested_type_name(e.current_module_name(), e.comptime_bound_type(typ))
	mut seen := map[u32]bool{}
	for resolved != 0 && resolved !in seen {
		seen[resolved] = true
		if alias := e.type_alias_info_in_module(resolved, e.current_module_name()) {
			resolved = e.qualify_declared_type_name(alias.module_name, alias.file_name, alias.target)
		} else {
			return resolved
		}
	}
	return resolved
}

fn comptime_promoted_integer_type(typ u32) u32 {
	// The C backend promotes sub-int operands while evaluating arithmetic.
	// Assignment, parameter passing and return still convert to the V type.
	return if typ in [flat.source_type_i8, flat.source_type_u8, flat.source_type_i16,
		flat.source_type_u16, flat.source_type_char] {
		flat.source_type_i32
	} else {
		typ
	}
}

fn (e &Eval) comptime_comparison_operand(id flat.NodeId, value Value) Value {
	mut node := e.node(id)
	for node.kind == .paren && node.children_count > 0 {
		node = e.child_node(node, 0)
	}
	if node.kind == .infix && node.op in [.plus, .minus, .mul, .left_shift] {
		mut typ := e.comptime_numeric_type(e.infer_expr_type_name(id))
		if typ !in [flat.source_type_i8, flat.source_type_u8, flat.source_type_i16,
			flat.source_type_u16] && node.children_count == 2 {
			left := e.comptime_numeric_type(e.infer_expr_type_name(e.child(node, 0)))
			right := e.comptime_numeric_type(e.infer_expr_type_name(e.child(node, 1)))
			if left == right { typ = left }
		}
		if value is i64 && typ in [flat.source_type_i8, flat.source_type_u8, flat.source_type_i16,
			flat.source_type_u16] {
			// Cgen inserts this conversion specifically at comparison boundaries.
			return Value(e.comptime_integer_cast(value, typ))
		}
	}
	return value
}

fn (e &Eval) comptime_operand_type(left_id flat.NodeId, right_id flat.NodeId) u32 {
	left := e.comptime_numeric_type(e.infer_expr_type_name(left_id))
	right := e.comptime_numeric_type(e.infer_expr_type_name(right_id))
	if !e.comptime_mode {
		if typ := e.runtime_literal_operand_type(left_id, right) { return typ }
		if typ := e.runtime_literal_operand_type(right_id, left) { return typ }
		if comptime_is_integer_type(left) && comptime_is_integer_type(right) {
			if promoted := vtypes.infix_integer_promotion_type(vtypes.builtin_type_value_id(left),
				vtypes.builtin_type_value_id(right)) {
				return promoted.source_type_id()
			}
		}
	}
	if !isnil(e.comptime_type_checker) && comptime_is_integer_type(left)
		&& comptime_is_integer_type(right) {
		if left == right { return left }
		lt := e.comptime_type_checker.parse_type(left)
		rt := e.comptime_type_checker.parse_type(right)
		if left in [flat.source_type_int, flat.source_type_uint]
			|| right in [flat.source_type_int, flat.source_type_uint] {
			mut checker := *e.comptime_type_checker
			checker.cur_module = e.current_module_name()
			checker.cur_file = e.current_file_name()
			if promoted := checker.int_literal_promoted_infix_type(left_id, right_id, lt, rt) {
				return promoted.source_type_id()
			}
			if promoted := checker.int_literal_promoted_infix_type(right_id, left_id, rt, lt) {
				return promoted.source_type_id()
			}
		}
		if promoted := vtypes.infix_integer_promotion_type(lt, rt) {
			return promoted.source_type_id()
		}
	}
	if e.node(left_id).kind == .float_literal && right in [flat.source_type_f32, flat.source_type_f64] {
		return right
	}
	if e.node(right_id).kind == .float_literal && left in [flat.source_type_f32, flat.source_type_f64] {
		return left
	}
	if left == flat.source_type_f64 || right == flat.source_type_f64 {
		return flat.source_type_f64
	}
	if left == flat.source_type_f32 || right == flat.source_type_f32 {
		return flat.source_type_f32
	}
	return if left != 0 { left } else { right }
}

fn (e &Eval) runtime_literal_operand_type(id flat.NodeId, other_type u32) ?u32 {
	if other_type == flat.source_type_int
		|| (!comptime_is_integer_type(other_type) && other_type !in [
			flat.source_type_f32,
			flat.source_type_f64,
		]) {
		return none
	}
	value := e.runtime_integer_literal_value(id)?
	if other_type in [flat.source_type_i8, flat.source_type_u8, flat.source_type_char,
		flat.source_type_i16, flat.source_type_u16]
		&& e.comptime_integer_cast(value, other_type) != value {
		return flat.source_type_int
	}
	return other_type
}

fn (e &Eval) runtime_integer_literal_value(id flat.NodeId) ?i64 {
	node := e.node(id)
	if node.kind == .int_literal { return comptime_integer_literal(node.value) or { return none } }
	if node.kind == .paren && node.children_count == 1 {
		return e.runtime_integer_literal_value(e.child(node, 0))
	}
	if node.kind == .prefix && node.children_count == 1 && node.op in [.plus, .minus] {
		value := e.runtime_integer_literal_value(e.child(node, 0))?
		return if node.op == .minus { -value } else { value }
	}
	return none
}

fn (e &Eval) comptime_infix_operand_type(node &flat.Node) u32 {
	if node.op in [.left_shift, .right_shift, .right_shift_unsigned] {
		left := e.comptime_numeric_type(e.infer_expr_type_name(e.child(node, 0)))
		if node.op == .right_shift_unsigned {
			if custom_integer_width(left) > 0 {
				return flat.source_type_id('u' + flat.source_type_name(left)[1..])
			}
			return match left {
				flat.source_type_i8 { flat.source_type_u8 }
				flat.source_type_i16 { flat.source_type_u16 }
				flat.source_type_i32 { flat.source_type_u32 }
				flat.source_type_i64 { flat.source_type_u64 }
				flat.source_type_isize { flat.source_type_uint }
				flat.source_type_int {
					if e.sizeof_type_layout(left, 'builtin', []).size == 4 {
						flat.source_type_u32
					} else {
						flat.source_type_u64
					}
				}
				else { left }
			}
		}
		return left
	}
	return e.comptime_operand_type(e.child(node, 0), e.child(node, 1))
}

fn (e &Eval) comptime_mixed_sign_comparison(node &flat.Node, left Value, right Value) ?Value {
	if left !is i64 || right !is i64 { return none }
	left_id := e.child(node, 0)
	right_id := e.child(node, 1)
	left_type := e.comptime_numeric_type(e.infer_expr_type_name(left_id))
	right_type := e.comptime_numeric_type(e.infer_expr_type_name(right_id))
	if !comptime_is_integer_type(left_type) || !comptime_is_integer_type(right_type) { return none }
	left_unsigned := is_unsigned_integer_type(left_type)
	right_unsigned := is_unsigned_integer_type(right_type)
	if left_unsigned == right_unsigned { return none }
	// Untyped literals adopt the other operand's storage type. All other mixed
	// comparisons convert each operand separately, preserving negative signed
	// values instead of wrapping them into the unsigned operand's range.
	if (!left_unsigned && e.node(left_id).kind == .int_literal)
		|| (!right_unsigned && e.node(right_id).kind == .int_literal) {
		return none
	}
	lhs := e.comptime_integer_cast(left as i64, left_type)
	rhs := e.comptime_integer_cast(right as i64, right_type)
	if !left_unsigned && lhs < 0 { return Value(node.op in [.ne, .lt, .le]) }
	if !right_unsigned && rhs < 0 { return Value(node.op in [.ne, .gt, .ge]) }
	return Value(match node.op {
		.eq { u64(lhs) == u64(rhs) }
		.ne { u64(lhs) != u64(rhs) }
		.lt { u64(lhs) < u64(rhs) }
		.le { u64(lhs) <= u64(rhs) }
		.gt { u64(lhs) > u64(rhs) }
		.ge { u64(lhs) >= u64(rhs) }
		else { return none }
	})
}

// The evaluator stores u64 scalars in i64. Recover their magnitude before
// mixing them with values whose arithmetic uses arbitrary precision.
fn (e &Eval) wide_operand(id flat.NodeId, value Value) Value {
	if value is i64 && value < 0 {
		typ := e.comptime_numeric_type(e.infer_expr_type_name(id))
		if typ in [flat.source_type_u64, flat.source_type_uint] {
			return Value(WideInteger{flat.source_type_u64, big.integer_from_u64(u64(value))})
		}
	}
	return value
}

fn (mut e Eval) comptime_infix(node &flat.Node, left Value, right Value) !Value {
	if !e.comptime_mode && (left is ReferenceValue || right is ReferenceValue) {
		return e.apply_infix(node.op, left, right)
	}
	if (left is WideInteger || right is WideInteger)
		&& node.op !in [.left_shift, .right_shift, .right_shift_unsigned] {
		return wide_infix(node.op, e.wide_operand(e.child(node, 0), left),
			e.wide_operand(e.child(node, 1), right))
	}
	lhs := if node.op in [.eq, .ne, .lt, .le, .gt, .ge] {
		e.comptime_comparison_operand(e.child(node, 0), left)
	} else {
		left
	}
	rhs := if node.op in [.eq, .ne, .lt, .le, .gt, .ge] {
		e.comptime_comparison_operand(e.child(node, 1), right)
	} else {
		right
	}
	if node.op in [.eq, .ne, .lt, .le, .gt, .ge] {
		if value := e.comptime_mixed_sign_comparison(node, lhs, rhs) { return value }
	}
	return e.comptime_typed_infix(node.op, lhs, rhs, e.comptime_infix_operand_type(node))
}

fn (mut e Eval) comptime_typed_infix(op flat.Op, left Value, right Value, source_type u32) !Value {
	if left is i64 && right is WideInteger && op in [.left_shift, .right_shift, .right_shift_unsigned] {
		// Keep the left operand's precision. A high count must not wrap to zero.
		count := if right.number.bit_len() > 6 { i64(64) } else { i64(right.number.int()) }
		return e.comptime_typed_infix(op, left, Value(count), source_type)
	}
	if left is WideInteger || right is WideInteger { return wide_infix(op, left, right) }
	// Division and shifts use typed runtime helpers. Cgen wraps `+`, `-` and `*` on
	// i8, u8, i16 and u16 in their own type. Other scalar arithmetic keeps C's integer
	// promotions until a conversion boundary is reached.
	typ := if op in [.div, .mod, .left_shift, .right_shift, .right_shift_unsigned, .power]
		|| (op in [.plus, .minus, .mul] && source_type != flat.source_type_char) {
		source_type
	} else {
		comptime_promoted_integer_type(source_type)
	}
	if left is EnumValue { return e.comptime_typed_infix(op, Value(left.value), right, typ) }
	if right is EnumValue { return e.comptime_typed_infix(op, left, Value(right.value), typ) }
	if left is i64 && right is i64 && comptime_is_integer_type(typ) {
		unsigned := is_unsigned_integer_type(typ)
		if unsigned {
			lhs := u64(e.comptime_integer_cast(left, typ))
			rhs := u64(e.comptime_integer_cast(right, typ))
			match op {
				.eq { return Value(lhs == rhs) }
				.ne { return Value(lhs != rhs) }
				.lt { return Value(lhs < rhs) }
				.le { return Value(lhs <= rhs) }
				.gt { return Value(lhs > rhs) }
				.ge { return Value(lhs >= rhs) }
				.div, .mod {
					if rhs == 0 { return error('vmeta: division by zero') }
					return Value(i64(if op == .div { lhs / rhs } else { lhs % rhs }))
				}
				else {}
			}
		} else {
			lhs := e.comptime_integer_cast(left, typ)
			rhs := e.comptime_integer_cast(right, typ)
			match op {
				.eq { return Value(lhs == rhs) }
				.ne { return Value(lhs != rhs) }
				.lt { return Value(lhs < rhs) }
				.le { return Value(lhs <= rhs) }
				.gt { return Value(lhs > rhs) }
				.ge { return Value(lhs >= rhs) }
				.div, .mod {
					if rhs == 0 { return error('vmeta: division by zero') }
					if lhs == i64(-9223372036854775807) - 1 && rhs == -1 {
						return error('vmeta: signed division overflow')
					}
					result := if op == .div { lhs / rhs } else { lhs % rhs }
					return Value(e.comptime_integer_cast(result, typ))
				}
				else {}
			}
		}
		if op in [.left_shift, .right_shift, .right_shift_unsigned] {
			precision := custom_integer_width(typ)
			width := if precision > 0 {
				i64(precision)
			} else {
				e.sizeof_type_layout(typ, 'builtin', []).size * 8
			}
			lhs := e.comptime_integer_cast(left, typ)
			if right < 0 || right >= width {
				if precision > 0 && op == .right_shift && lhs < 0 { return Value(i64(-1)) }
				return Value(i64(0))
			}
			shifted := if op == .left_shift {
				i64(u64(lhs) << right)
			} else if unsigned || op == .right_shift_unsigned {
				u := if width < 64 { u64(lhs) & ((u64(1) << width) - 1) } else { u64(lhs) }
				i64(u >> right)
			} else {
				lhs >> right
			}
			return Value(e.comptime_integer_cast(shifted, typ))
		}
		if op == .plus { return Value(e.comptime_integer_cast(i64(u64(left) + u64(right)), typ)) }
		if op == .minus { return Value(e.comptime_integer_cast(i64(u64(left) - u64(right)), typ)) }
		if op == .mul { return Value(e.comptime_integer_cast(i64(u64(left) * u64(right)), typ)) }
	}
	value := e.apply_infix(op, left, right)!
	if value is i64 && comptime_is_integer_type(typ) {
		return Value(e.comptime_integer_cast(value, typ))
	}
	if value is f64 && typ == flat.source_type_f32 {
		return Value(f64(f32(value)))
	}
	return value
}

fn (e &Eval) comptime_prefix(op flat.Op, value Value, source_type u32) !Value {
	if !e.comptime_mode && custom_integer_width(source_type) == 0 {
		return e.apply_prefix(op, value)
	}
	// Cgen wraps a negation or complement of i8, u8, i16 and u16 in its own type.
	numeric_type := e.comptime_numeric_type(source_type)
	typ := if numeric_type == flat.source_type_char {
		comptime_promoted_integer_type(numeric_type)
	} else {
		numeric_type
	}
	if value is i64 && comptime_is_integer_type(typ) && op in [.minus, .bit_not] {
		result := if op == .minus { i64(u64(0) - u64(value)) } else { ~value }
		return Value(e.comptime_integer_cast(result, typ))
	}
	return e.apply_prefix(op, value)
}

fn (e &Eval) comptime_cast(value Value, target_type u32, source_type u32) !Value {
	if e.comptime_mode {
		e.comptime_check_error_interface_conversion(source_type, target_type)!
	}
	target := e.comptime_numeric_type(target_type)
	source := e.comptime_numeric_type(source_type)
	if value is i64 && source in [flat.source_type_u64, flat.source_type_uint] {
		// The i64 carrier stores all 64 unsigned bits. Preserve the magnitude
		// when extending it past the high bit of the carrier.
		name := flat.source_type_name(target)
		if flat.is_custom_integer_name(name) && flat.integer_width(name) > 64 {
			return wide_value(target, big.integer_from_u64(u64(value)))
		}
	}
	if value is i64 && source in [flat.source_type_u64, flat.source_type_uint]
		&& target in [flat.source_type_f32, flat.source_type_f64] {
		float_value := f64(u64(value))
		return Value(if target == flat.source_type_f32 {
			f64(f32(float_value))
		} else {
			float_value
		})
	}
	if value is f64 && target in [flat.source_type_u64, flat.source_type_uint] {
		if !(value >= 0.0 && value < 18446744073709551616.0) {
			prefix := if e.comptime_mode { 'vmeta' } else { 'v.eval' }
			return error('${prefix}: floating-point value is outside the unsigned integer range')
		}
		return Value(e.comptime_integer_cast(i64(u64(value)), target))
	}
	return e.cast_value(value, target_type)
}

fn (mut e Eval) comptime_display_string(value Value, source_type u32) !string {
	return e.comptime_string(value, source_type, .plain, [], 0)
}

fn (e &Eval) comptime_char_literal(raw string) !i64 {
	if raw.starts_with('c:') {
		return error('vmeta: C string pointers cannot execute at compile time')
	}
	mut value := raw
	if value.len >= 2 && value[0] == `\`` && value[value.len - 1] == `\`` {
		value = value[1..value.len - 1]
	}
	if value.starts_with('\\') {
		if value.len >= 2 && value[1] in [`x`, `u`, `U`] {
			hex := value[2..]
			code := strconv.parse_uint(hex, 16, 32)!
			if code > 0x10ffff || (code >= 0xd800 && code <= 0xdfff) {
				return error('vmeta: invalid rune literal')
			}
			return i64(code)
		}
		if value.len == 2 && value[1] in [`n`, `t`, `r`, `\\`, `\``, `'`, `"`, `$`, `0`, `a`, `b`,
			`f`, `v`] {
			return if value[1] == `\`` { i64(`\``) } else { e.char_literal_value(value) }
		}
		return error('vmeta: unsupported rune escape')
	}
	runes := value.runes()
	if runes.len != 1 { return error('vmeta: a rune literal must contain one code point') }
	return i64(runes[0])
}

fn (e &Eval) comptime_bound_type(typ u32) u32 {
	if e.call_stack.len == 0 {
		return typ
	}
	return comptime_substitute_type(typ, e.call_stack[e.call_stack.len - 1].type_bindings)
}

// comptime_is_interface_type reports whether a type id denotes an interface
// declared in the parsed program. Interface declarations have no function body,
// so method lookup must use the concrete value behind an interface instead.
fn (e &Eval) comptime_is_interface_type(type_name_id u32) bool {
	if !e.comptime_mode || type_name_id == 0 || isnil(e.comptime_type_checker) {
		return false
	}
	typ := e.comptime_unaliased_type(e.comptime_bound_type(type_name_id))
	if typ == 0 {
		return false
	}
	mut checker := *e.comptime_type_checker
	checker.cur_module = e.current_module_name()
	checker.cur_file = e.current_file_name()
	return checker.parse_type(typ) is vtypes.Interface
}

// comptime_interface_dynamic_type returns the concrete type carried by an
// interface-typed compile-time value, or 0 when the static type is not an interface.
// At compile time an interface value is stored with its concrete payload value
// (for example a StructValue with the implementing struct's type_name), never as
// an opaque runtime interface header.
fn (e &Eval) comptime_interface_dynamic_type(receiver Value, static_type_name u32) u32 {
	if !e.comptime_is_interface_type(static_type_name) {
		return 0
	}
	mut payload := receiver
	if payload is ReferenceValue {
		payload = e.reference_read(payload) or { return 0 }
	}
	if payload is StructValue && payload.wrapper != .none {
		payload = e.unwrap_option_like(payload)
	}
	return match payload {
		StructValue, EnumValue, SumValue { comptime_nominal_value_type(payload) }
		else { e.runtime_type_id(payload) }
	}
}

fn comptime_substitute_type(typ u32, bindings map[u32]u32) u32 {
	if typ == 0 || bindings.len == 0 { return typ }
	if bound := bindings[typ] { return bound }
	shape := flat.source_type_shape(typ)
	syntax := flat.source_type_syntax(typ)
	if shape.has(.pointer) || shape.has(.array_type) || shape.has(.optional) || shape.has(.variadic)
		|| shape.has(.mutable_type) {
		base := comptime_substitute_type(syntax.raw_base(), bindings)
		kind := if shape.has(.pointer) {
			flat.SourceTypeComposition.pointer
		} else if shape.has(.array_type) {
			flat.SourceTypeComposition.array
		} else if shape.has(.option_type) {
			flat.SourceTypeComposition.option
		} else if shape.has(.result_type) {
			flat.SourceTypeComposition.result
		} else if shape.has(.mutable_type) {
			flat.SourceTypeComposition.mutable_parameter
		} else {
			flat.SourceTypeComposition.variadic_parameter
		}
		return flat.source_type_composition_one(kind, base)
	}
	if shape.has(.map_type) {
		return flat.source_type_composition_two(.map,
			comptime_substitute_type(syntax.first_bracket_raw_inner(), bindings),
			comptime_substitute_type(syntax.first_bracket_base(), bindings))
	}
	if syntax.generic_app_valid() {
		mut parts := [syntax.generic_app_base()]
		for arg in syntax.generic_app_args() {
			parts << comptime_substitute_type(arg, bindings)
		}
		return flat.source_type_composition(.generic, parts)
	}
	if is_fixed_array_type_name(typ) {
		kind := if shape.has(.leading_bracket) {
			flat.SourceTypeComposition.fixed_array
		} else {
			flat.SourceTypeComposition.fixed_array_suffix
		}
		return flat.source_type_composition_two(kind, syntax.first_bracket_length(),
			comptime_substitute_type(fixed_array_elem_type_name(typ), bindings))
	}
	if shape.has(.function_compact) || shape.has(.function_spaced) {
		mut parts := []u32{}
		for param in syntax.function_params() {
			parts << comptime_substitute_type(param, bindings)
		}
		result := syntax.function_result()
		if result == 0 || result == flat.source_type_void {
			return flat.source_type_composition(.void_function_type, parts)
		}
		parts << comptime_substitute_type(result, bindings)
		return flat.source_type_composition(.function_type, parts)
	}
	parts := split_multi_return_types(typ)
	if parts.len > 0 {
		return flat.source_type_composition(.multi_return,
			parts.map(comptime_substitute_type(it, bindings)))
	}
	return typ
}

fn comptime_infer_binding(pattern u32, actual u32, params []string, mut bindings map[u32]u32) {
	if pattern == 0 || actual == 0 { return }
	if flat.source_type_name(pattern) in params {
		if pattern !in bindings && pattern != actual { bindings[pattern] = actual }
		return
	}
	ps := flat.source_type_shape(pattern)
	actual_shape := flat.source_type_shape(actual)
	if ps.has(.pointer) || ps.has(.mutable_type) {
		actual_base := if actual_shape.has(.pointer) || actual_shape.has(.mutable_type) {
			flat.source_type_syntax(actual).raw_base()
		} else {
			actual
		}
		comptime_infer_binding(flat.source_type_syntax(pattern).raw_base(), actual_base, params, mut bindings)
	} else if ps.has(.optional) && actual_shape.has(.optional) {
		comptime_infer_binding(flat.source_type_syntax(pattern).raw_base(), flat.source_type_syntax(actual).raw_base(), params, mut bindings)
	} else if ps.has(.variadic) {
		comptime_infer_binding(flat.source_type_syntax(pattern).raw_base(), actual, params, mut bindings)
	} else if ps.has(.array_type) && actual_shape.has(.array_type) {
		comptime_infer_binding(flat.source_type_syntax(pattern).raw_base(), flat.source_type_syntax(actual).raw_base(), params, mut bindings)
	} else if ps.has(.map_type) && actual_shape.has(.map_type) {
		p := flat.source_type_syntax(pattern)
		a := flat.source_type_syntax(actual)
		comptime_infer_binding(p.first_bracket_raw_inner(), a.first_bracket_raw_inner(), params, mut bindings)
		comptime_infer_binding(p.first_bracket_base(), a.first_bracket_base(), params, mut bindings)
	} else if flat.source_type_syntax(pattern).generic_app_valid()
		&& flat.source_type_syntax(actual).generic_app_valid() {
		p := flat.source_type_syntax(pattern)
		a := flat.source_type_syntax(actual)
		if flat.source_type_syntax(p.generic_app_base()).unqualified() !=
			flat.source_type_syntax(a.generic_app_base()).unqualified() {
			return
		}
		p_args := p.generic_app_args()
		a_args := a.generic_app_args()
		if p_args.len != a_args.len { return }
		for i, arg in p_args {
			comptime_infer_binding(arg, a_args[i], params, mut bindings)
		}
	} else if is_fixed_array_type_name(pattern) && is_fixed_array_type_name(actual) {
		comptime_infer_binding(fixed_array_elem_type_name(pattern), fixed_array_elem_type_name(actual), params, mut bindings)
	} else if (ps.has(.function_compact) || ps.has(.function_spaced))
		&& (actual_shape.has(.function_compact) || actual_shape.has(.function_spaced)) {
		p := flat.source_type_syntax(pattern)
		a := flat.source_type_syntax(actual)
		p_params := p.function_params()
		a_params := a.function_params()
		if p_params.len != a_params.len { return }
		for i, param in p_params {
			comptime_infer_binding(param, a_params[i], params, mut bindings)
		}
		comptime_infer_binding(p.function_result(), a.function_result(), params, mut bindings)
	}
}

fn (e &Eval) comptime_value_type(value Value) u32 {
	if value is ArrayValue {
		mut elem := value.elem_type_name
		if elem == 0 || (flat.source_type_name(elem).len == 1 && value.values.len > 0) {
			elem = if value.values.len > 0 {
				e.comptime_value_type(value.values[0])
			} else {
				u32(0)
			}
		}
		return flat.source_type_composition_one(.array, elem)
	}
	return if value is i64 { flat.source_type_int } else { e.runtime_type_id(value) }
}

fn (e &Eval) comptime_bind_function(node &flat.Node, args []Value, type_args []u32) map[u32]u32 {
	params := e.generic_function_params(node)
	if params.len == 0 { return map[u32]u32{} }
	mut bindings := map[u32]u32{}
	for i, param in node.generic_params() {
		if i < type_args.len && type_args[i] != 0 {
			bindings[flat.source_type_id(param)] = e.comptime_bound_type(type_args[i])
		}
	}
	for i in 0 .. node.children_count {
		param := e.child_node(node, i)
		if param.kind != .param { break }
		if i < args.len {
			comptime_infer_binding(param.typ, e.comptime_value_type(args[i]), params, mut bindings)
		}
	}
	return bindings
}

fn (e &Eval) comptime_generic_target(callee &flat.Node) ?FunctionDef {
	if callee.kind != .index || callee.children_count < 2 { return none }
	base := e.child_node(callee, 0)
	if base.kind == .ident {
		target := e.function_def(e.unqualified_call_module(base.value_text()), base.value_text())?
		if e.node(target.node).generic_params().len == 0 { return none }
		return target
	}
	if base.kind == .selector && base.children_count > 0 {
		module := e.child_node(base, 0)
		if module.kind == .ident {
			target := e.function_def(e.resolve_module_name(module.value_text()), base.value_text())?
			if e.node(target.node).generic_params().len == 0 { return none }
			return target
		}
	}
	return none
}

fn (e &Eval) comptime_type_argument(id flat.NodeId) !u32 {
	typ := e.generic_type_argument_source(id)!
	return e.qualify_nested_type_name(e.current_module_name(), e.comptime_bound_type(typ))
}

fn (e &Eval) comptime_generic_args(callee &flat.Node) ![]u32 {
	mut args := []u32{}
	for i in 1 .. callee.children_count {
		args << e.comptime_type_argument(e.child(callee, i))!
	}
	return args
}

fn (e &Eval) comptime_inferred_call_type_args(node &flat.Node, module_name string, fn_name string) []u32 {
	explicit := node.call_type_args()
	target := e.function_def(module_name, fn_name) or { return explicit.clone() }
	decl := e.node(target.node)
	params := decl.generic_params()
	if params.len == 0 { return explicit.clone() }
	mut bindings := map[u32]u32{}
	for i, param in params {
		if i < explicit.len {
			bindings[flat.source_type_id(param)] = e.qualify_nested_type_name(e.current_module_name(), e.comptime_bound_type(explicit[i]))
		}
	}
	for i in 0 .. decl.children_count {
		param := e.child_node(decl, i)
		if param.kind != .param || i + 1 >= node.children_count { break }
		comptime_infer_binding(param.typ, e.infer_expr_type_name(e.child(node, i + 1)), params, mut bindings)
	}
	mut args := []u32{cap: params.len}
	for param in params { args << bindings[flat.source_type_id(param)] or { u32(0) } }
	return args
}

fn (e &Eval) comptime_call_return_type(node &flat.Node) ?u32 {
	if typ := e.fn_value_call_return_type(node) { return typ }
	callee := e.child_node(node, 0)
	mut target := FunctionDef{}
	mut type_args := node.call_type_args().clone()
	mut receiver_type := u32(0)
	if callee.kind == .index {
		if function := e.comptime_generic_target(callee) {
			target = function
		} else {
			target = e.generic_method_call_target(callee)?
			selector := e.child_node(callee, 0)
			receiver_type = e.infer_expr_type_name(e.child(selector, 0))
		}
		type_args = e.comptime_generic_args(callee) or { return none }
	} else if callee.kind == .ident {
		target = e.function_def(e.unqualified_call_module(callee.value_text()), callee.value_text())?
	} else if callee.kind == .selector && callee.children_count > 0 {
		base := e.child_node(callee, 0)
		if base.kind == .ident && !e.lookup_var(base.value_text()).found {
			target = e.function_def(e.resolve_module_name(base.value_text()), callee.value_text())?
		} else {
			receiver_type = e.infer_expr_type_name(e.child(callee, 0))
			target = e.resolve_method_target(receiver_type, callee.value_text())?
		}
	} else {
		return none
	}
	decl := e.node(target.node)
	params := e.generic_function_params(decl)
	mut bindings := map[u32]u32{}
	for i, param in decl.generic_params() {
		if i < type_args.len {
			bindings[flat.source_type_id(param)] = e.qualify_nested_type_name(e.current_module_name(), e.comptime_bound_type(type_args[i]))
		}
	}
	for i in 0 .. decl.children_count {
		param := e.child_node(decl, i)
		if param.kind != .param { break }
		if receiver_type != 0 && i == 0 {
			comptime_infer_binding(param.typ, receiver_type, params, mut bindings)
			continue
		}
		arg_index := i + if receiver_type != 0 { 0 } else { 1 }
		if arg_index >= node.children_count { break }
		comptime_infer_binding(param.typ, e.infer_expr_type_name(e.child(node, arg_index)), params, mut bindings)
	}
	return e.qualify_declared_type_name(target.module_name, target.file_name, comptime_substitute_type(decl.typ, bindings))
}

fn (e &Eval) comptime_sizeof(typ u32) !i64 {
	if e.prefs.output_cross_c {
		return error('vmeta: target layout is not fixed for portable C output')
	}
	mut resolved := e.comptime_bound_type(typ)
	if local := e.lookup_var_type(flat.source_type_name(resolved)) { resolved = local }
	if resolved == 0 { return error('vmeta: cannot determine the type for sizeof') }
	e.comptime_check_layout(resolved, e.current_module_name(), []u32{})!
	return e.sizeof_type_layout(resolved, e.current_module_name(), []).size
}

fn (e &Eval) comptime_value_type_query(name string) ?u32 {
	if typ := e.lookup_var_type(name) { return typ }
	parts := name.split('.')
	if parts.len < 2 { return none }
	mut typ := e.lookup_var_type(parts[0]) or { return none }
	for field in parts[1..] {
		base := e.comptime_numeric_type(typ)
		shape := flat.source_type_shape(base)
		if (field == 'len' && (base == flat.source_type_string || shape.has(.array_type)
			|| shape.has(.map_type) || is_fixed_array_type_name(base)))
			|| (field == 'cap' && shape.has(.array_type)) {
			typ = flat.source_type_int
		} else {
			typ = e.struct_field_type_name_by_type(typ, field)
			if typ == 0 { return none }
		}
	}
	return typ
}

fn (e &Eval) comptime_check_layout(typ u32, module_name string, seen []u32) ! {
	name := e.qualify_nested_type_name(module_name, e.comptime_bound_type(typ))
	if name in seen { return }
	shape := flat.source_type_shape(name)
	if shape.has(.pointer) || comptime_is_integer_type(name)
		|| name in [flat.source_type_bool, flat.source_type_f16b, flat.source_type_f32,
			flat.source_type_f64, flat.source_type_string, flat.source_type_voidptr,
			flat.source_type_byteptr, flat.source_type_charptr, eval_type_i128, eval_type_u128,
			eval_type_ierror] {
		return
	}
	mut visited := seen.clone()
	visited << name
	if alias := e.type_alias_info_in_module(name, module_name) {
		return e.comptime_check_layout(alias.target, alias.module_name, visited)
	}
	if backing := e.enum_types[name] {
		return e.comptime_check_layout(backing.target, backing.module_name, visited)
	}
	if shape.has(.optional) || is_fixed_array_type_name(name) {
		inner := if shape.has(.optional) {
			flat.source_type_syntax(name).raw_base()
		} else {
			fixed_array_elem_type_name(name)
		}
		return e.comptime_check_layout(inner, module_name, visited)
	}
	if shape.has(.array_type) { return }
	if variants := e.sum_types.type_ids(name) {
		for variant in variants { e.comptime_check_layout(variant, module_name, visited)! }
		return
	}
	struct_name := if shape.has(.map_type) {
		flat.source_type_id('map')
	} else {
		e.resolve_struct_type_name_in_module(name, module_name)
	}
	if info := e.structs[struct_name] {
		if info.fields.len == 0 {
			return error('vmeta: empty aggregate layout depends on the target C compiler: `${flat.source_type_name(name)}`')
		}
		for field in info.fields { e.comptime_check_layout(field.typ, field.module_name, visited)! }
		return
	}
	return error('vmeta: target layout of `${flat.source_type_name(name)}` is not available at compile time')
}

fn comptime_condition_split(text string, operator string) ?(string, string) {
	mut depth := 0
	for i := 0; i + operator.len <= text.len; i++ {
		if text[i] == `(` { depth++ }
		if text[i] == `)` { depth-- }
		if depth == 0 && text[i..].starts_with(operator) {
			return text[..i].trim_space(), text[i + operator.len..].trim_space()
		}
	}
	return none
}

fn (e &Eval) comptime_type_condition(condition string) !bool {
	mut text := condition.trim_space()
	for text.starts_with('(') && text.ends_with(')') {
		mut depth := 0
		mut wraps := true
		for i, ch in text {
			if ch == `(` { depth++ }
			if ch == `)` { depth-- }
			if depth == 0 && i < text.len - 1 {
				wraps = false
				break
			}
		}
		if !wraps { break }
		text = text[1..text.len - 1].trim_space()
	}
	if left, right := comptime_condition_split(text, '||') {
		return e.comptime_type_condition(left)! || e.comptime_type_condition(right)!
	}
	if left, right := comptime_condition_split(text, '&&') {
		return e.comptime_type_condition(left)! && e.comptime_type_condition(right)!
	}
	if text.starts_with('!') { return !e.comptime_type_condition(text[1..])! }
	if text == 'true' { return true }
	if text == 'false' { return false }
	for operator in [' !is ', ' is '] {
		if left, right := comptime_condition_split(text, operator) {
			actual := e.comptime_bound_type(flat.source_type_id(left))
			matched := e.comptime_type_matches(actual, right)!
			return if operator == ' !is ' { !matched } else { matched }
		}
	}
	value := e.lookup_var(text)
	if value.found && value.value is bool { return value.value as bool }
	return error('vmeta: unsupported compile-time condition `${condition}`')
}

fn (e &Eval) comptime_type_matches(actual u32, expected string) !bool {
	// Type groups inspect the nominal kind after alias removal; an enum's
	// integer backing is only relevant when executing numeric operations.
	typ := e.comptime_unaliased_type(actual)
	shape := flat.source_type_shape(typ)
	if !expected.starts_with('$') {
		wanted := e.qualify_nested_type_name(e.current_module_name(), flat.source_type_id(expected))
		return e.type_name_matches(actual, wanted)
	}
	return match expected {
		'$int' { comptime_is_integer_type(typ) }
		'$float' { typ in [flat.source_type_f16b, flat.source_type_f32, flat.source_type_f64] }
		'$string' { typ == flat.source_type_string }
		'$array' { shape.has(.array_type) || is_fixed_array_type_name(typ) }
		'$map' { shape.has(.map_type) }
		'$enum' { typ in e.enum_types }
		'$struct' { e.struct_info(typ).name != 0 }
		'$sumtype' { e.sum_types.contains(typ) }
		'$pointer' { shape.has(.pointer) }
		else { return error('vmeta: unsupported compile-time type group `${expected}`') }
	}
}

fn (mut e Eval) exec_comptime_if(node &flat.Node) !FlowSignal {
	selected := if e.comptime_type_condition(node.value)! { 0 } else { 1 }
	if selected >= node.children_count { return normal_flow() }
	return e.exec_stmt(e.child(node, selected))
}

fn (mut e Eval) add_comptime_field(builder u32, node &flat.Node) ! {
	if node.children_count != 3 {
		return error('vmeta: `add_field` expects a name and a type')
	}
	name := e.eval_expr(e.child(node, 1))!
	if name !is string {
		return error('vmeta: field name must be a string')
	}
	if name.len == 0 || name == '_' || token.Token.from_string_tinyv(name) != .name {
		return error('vmeta: invalid field name `${name}`')
	}
	for i, ch in name {
		if !ch.is_letter() && ch != `_` && (i == 0 || !ch.is_digit()) {
			return error('vmeta: invalid field name `${name}`')
		}
	}
	typ := e.eval_expr(e.child(node, 2))!
	if typ !is TypeValue { return error('vmeta: expected a field type') }
	if typ.name == builder {
		return error('vmeta: a struct cannot contain itself')
	}
	if name in e.comptime_structs[builder] {
		return error('vmeta: duplicate field `${name}`')
	}
	e.comptime_structs[builder][name] = typ.name
}
