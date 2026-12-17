module types

import v.flat

// EnumInitializerContext supplies type and declaration information for enum folding.
pub interface EnumInitializerContext {
	enum_initializer_expr_type(id flat.NodeId) ?u32
	enum_initializer_selector_value(prefix string, enum_module string, field string) ?i64
	enum_comptime_call_value(id flat.NodeId, enum_module string, enum_name u32, mut field_values map[string]i64, field_exprs map[string]flat.NodeId, mut resolving map[string]bool) ?i64
}

// EnumInitializer folds enum expressions using the integer rules of C generation.
pub struct EnumInitializer {
pub:
	a           &flat.FlatAst
	tc          &TypeChecker
	context     EnumInitializerContext
	module_name string
	enum_name   u32
}

// EnumInitializerValues tracks folded members and the next implicit value.
pub struct EnumInitializerValues {
pub:
	field_names map[string]bool
mut:
	evaluator    EnumInitializer
	decl         flat.Node
	field_exprs  map[string]flat.NodeId
	field_values map[string]i64
	next_value   ?i64 = i64(0)
	index        int
}

// EnumInitializerMember gives a declaration and its folded value, if known.
pub struct EnumInitializerMember {
pub:
	field &flat.Node
	value ?i64
}

// members prepares an enum for folding in declaration order.
pub fn (e &EnumInitializer) members(decl &flat.Node) EnumInitializerValues {
	mut field_names := map[string]bool{}
	mut field_exprs := map[string]flat.NodeId{}
	for i in 0 .. decl.children_count {
		field := e.a.child_node(decl, i)
		field_names[field.value] = true
		if field.children_count > 0 {
			field_exprs[field.value] = e.a.child(field, 0)
		}
	}
	return EnumInitializerValues{
		field_names: field_names
		evaluator:   *e
		decl:        *decl
		field_exprs: field_exprs
	}
}

// next folds the next field in declaration order, including implicit values.
@[ignore_overflow]
pub fn (mut values EnumInitializerValues) next() ?EnumInitializerMember {
	if values.index >= values.decl.children_count { return none }
	field := values.evaluator.a.child_node(&values.decl, values.index)
	values.index++
	if field.children_count > 0 {
		mut resolving := map[string]bool{}
		values.next_value = values.evaluator.value(values.evaluator.a.child(field, 0), mut values.field_values, values.field_exprs, mut resolving)
	}
	folded := values.next_value
	if value := folded {
		values.field_values[field.value] = value
		values.next_value = value + 1
	}
	return EnumInitializerMember{ field: field, value: folded }
}

// value folds an enum initializer, or returns none when C must evaluate it.
@[ignore_overflow]
pub fn (e &EnumInitializer) value(id flat.NodeId, mut field_values map[string]i64, field_exprs map[string]flat.NodeId, mut resolving map[string]bool) ?i64 {
	if int(id) < 0 || int(id) >= e.a.nodes.len {
		return none
	}
	node := e.a.nodes[int(id)]
	match node.kind {
		.int_literal {
			return comptime_enum_integer_literal(node.value)
		}
		.ident, .enum_val {
			if ev := e.field_ref_value(node.value, mut field_values, field_exprs, mut resolving) {
				return ev
			}
			lookup_module := if e.module_name.len > 0 { e.module_name } else { e.tc.cur_module }
			return e.tc.const_int_value_in_module(node.value, lookup_module, []string{})
		}
		.paren {
			if node.children_count == 0 {
				return none
			}
			return e.value(e.a.child(&node, 0), mut field_values, field_exprs, mut resolving)
		}
		.cast_expr {
			if node.children_count == 0 {
				return none
			}
			value := e.value(e.a.child(&node, 0), mut field_values, field_exprs, mut resolving)?
			return e.integer_cast(value, node.source_value_id())
		}
		.call {
			return e.context.enum_comptime_call_value(id, e.module_name, e.enum_name, mut field_values, field_exprs, mut resolving)
		}
		.prefix {
			if node.children_count == 0 {
				return none
			}
			value := e.value(e.a.child(&node, 0), mut field_values, field_exprs, mut resolving)?
			return match node.op {
				.plus { value }
				.minus { -value }
				.bit_not { ~value }
				else { none }
			}
		}
		.infix {
			if node.children_count < 2 {
				return none
			}
			left := e.value(e.a.child(&node, 0), mut field_values, field_exprs, mut resolving)?
			right := e.value(e.a.child(&node, 1), mut field_values, field_exprs, mut resolving)?
			typ := if isnil(e.tc) {
				u32(0)
			} else {
				match node.op {
					.div, .mod { e.context.enum_initializer_expr_type(id)? }
					.right_shift, .right_shift_unsigned {
						e.context.enum_initializer_expr_type(e.a.child(&node, 0))?
					}
					else { u32(0) }
				}
			}
			return enum_initializer_infix(node.op, left, right, typ)
		}
		.selector {
			if field := enum_initializer_selector_field(e.a, id, e.module_name, e.enum_name) {
				return e.field_ref_value(field, mut field_values, field_exprs, mut resolving)
			}
			prefix := enum_initializer_selector_base_text(e.a, e.a.child(&node, 0))
			return e.context.enum_initializer_selector_value(prefix, e.module_name, node.value)
		}
		else {
			return none
		}
	}
}

@[ignore_overflow]
fn enum_initializer_infix(op flat.Op, lhs i64, rhs i64, typ u32) ?i64 {
	if op in [.div, .mod] {
		left := comptime_enum_integer_cast(lhs, typ)
		right := comptime_enum_integer_cast(rhs, typ)
		if right == 0 { return none }
		return comptime_enum_integer_division(left, right, typ, op == .mod)
	}
	if op in [.left_shift, .right_shift, .right_shift_unsigned] && (rhs < 0 || rhs >= 64) {
		return none
	}
	return match op {
		.plus { lhs + rhs }
		.minus { lhs - rhs }
		.mul { lhs * rhs }
		.power { enum_initializer_int_power(lhs, rhs) }
		.amp { lhs & rhs }
		.pipe { lhs | rhs }
		.xor { lhs ^ rhs }
		.left_shift { i64(u64(lhs) << rhs) }
		.right_shift {
			if typ in [flat.source_type_u64, flat.source_type_uint] {
				i64(u64(lhs) >> rhs)
			} else {
				lhs >> rhs
			}
		}
		.right_shift_unsigned { comptime_enum_unsigned_right_shift(lhs, rhs, typ) }
		else { none }
	}
}

fn (e &EnumInitializer) integer_cast(value i64, typ_id u32) i64 {
	resolved := if isnil(e.tc) || typ_id == 0 {
		typ_id
	} else {
		unalias_type(e.tc.parse_type(typ_id)).source_type_id()
	}
	return comptime_enum_integer_cast(value, resolved)
}

fn (e &EnumInitializer) field_ref_value(field_name string, mut field_values map[string]i64, field_exprs map[string]flat.NodeId, mut resolving map[string]bool) ?i64 {
	if field_name in field_values {
		return field_values[field_name]
	}
	expr_id := field_exprs[field_name] or { return none }
	if resolving[field_name] {
		return none
	}
	resolving[field_name] = true
	maybe_val := e.value(expr_id, mut field_values, field_exprs, mut resolving)
	resolving.delete(field_name)
	val := maybe_val?
	field_values[field_name] = val
	return val
}

// enum_initializer_selector_field identifies a qualified reference to this enum.
pub fn enum_initializer_selector_field(a &flat.FlatAst, id flat.NodeId, enum_module string, enum_name u32) ?string {
	if int(id) < 0 || int(id) >= a.nodes.len {
		return none
	}
	node := a.nodes[int(id)]
	if node.kind != .selector || node.children_count == 0 {
		return none
	}
	prefix := enum_initializer_selector_base_text(a, a.child(&node, 0))
	if !enum_ref_prefix_matches(prefix, enum_module, flat.source_type_name(enum_name)) {
		return none
	}
	return node.value
}

// enum_initializer_selector_base_text returns the dotted name before an enum member.
pub fn enum_initializer_selector_base_text(a &flat.FlatAst, id flat.NodeId) string {
	if int(id) < 0 || int(id) >= a.nodes.len {
		return ''
	}
	node := a.nodes[int(id)]
	match node.kind {
		.ident {
			return node.value_text()
		}
		.selector {
			if node.children_count == 0 {
				return node.value_text()
			}
			base := enum_initializer_selector_base_text(a, a.child(&node, 0))
			if base.len == 0 {
				return node.value_text()
			}
			return '${base}.${node.value_text()}'
		}
		else {
			return ''
		}
	}
}

fn enum_ref_prefix_matches(prefix string, enum_module string, enum_name string) bool {
	if prefix.len == 0 || enum_name.len == 0 {
		return false
	}
	short := enum_name.all_after_last('.')
	if prefix == enum_name || prefix == short {
		return true
	}
	if enum_module.len > 0 && prefix == '${enum_module}.${short}' {
		return true
	}
	return false
}

// enum_initializer_int_power evaluates integer exponentiation in i64.
@[ignore_overflow]
pub fn enum_initializer_int_power(base i64, exponent i64) i64 {
	mut exp := exponent
	mut power := base
	mut value := i64(1)
	if exp < 0 {
		if base == 0 {
			return -1
		}
		if base != 1 && base != -1 {
			return 0
		}
		return if exp & 1 != 0 { base } else { 1 }
	}
	for exp > 0 {
		if exp & 1 != 0 {
			value *= power
		}
		power *= power
		exp >>= 1
	}
	return value
}

fn (tc &TypeChecker) c_enum_member_value(enum_name u32, field_name string) ?i64 {
	indexes := tc.top_level_check_decl_indexes()
	if isnil(indexes) || !indexes.enum_decls_complete { return none }
	decl := indexes.enum_decls[enum_name] or { return none }
	node := tc.a.nodes[decl.idx]
	file := if source := tc.a.source_files[node.pos.id] { source.name } else { tc.cur_file }
	view := tc.shift_count_decl_view(file, decl.module_name)
	evaluator := EnumInitializer{
		a:           tc.a
		tc:          view
		context:     view
		module_name: decl.module_name
		enum_name:   enum_name
	}
	mut values := evaluator.members(&node)
	for {
		member := values.next() or { break }
		if member.field.value == field_name { return member.value }
	}
	return none
}

// enum_initializer_expr_type supplies the type used for arithmetic conversions in enum folding.
// C generation calls it too, so both fold every operand in the same type, an integer or not.
pub fn (tc &TypeChecker) enum_initializer_expr_type(id flat.NodeId) ?u32 {
	return tc.enum_initializer_operand_type(id).source_type_id()
}

// enum_initializer_operand_type gives the type in which enum folding converts an
// initializer operand, for C generation and the checker alike: the checker's type
// for it in its own file and module, without the caller's locals, and unaliased.
// The checker cannot read the types it records for the initializer: it may not
// have checked the enum yet, or another worker owns those nodes.
pub fn (tc &TypeChecker) enum_initializer_operand_type(id flat.NodeId) Type {
	if !tc.valid_node_id(id) {
		return unknown_type('missing node')
	}
	node := tc.a.node(id)
	file := if source := tc.a.source_files[node.pos.id] { source.name } else { tc.cur_file }
	view := tc.shift_count_decl_view(file, tc.file_modules[file] or { '' })
	return unalias_type(view.resolve_type(id))
}

// enum_initializer_selector_value resolves an initializer's reference to another enum.
pub fn (tc &TypeChecker) enum_initializer_selector_value(prefix string, enum_module string, field string) ?i64 {
	if !prefix.contains('.') && enum_module !in ['', 'main', 'builtin'] {
		if enum_type := tc.enum_initializer_base_type(flat.source_type_id('${enum_module}.${prefix}')) {
			return tc.comptime_enum_decl_field_value(enum_type, field)
		}
	}
	enum_type := tc.enum_initializer_base_type(flat.source_type_id(prefix))?
	return tc.comptime_enum_decl_field_value(enum_type, field)
}

fn (tc &TypeChecker) enum_initializer_base_type(name_id u32) ?u32 {
	if name_id in tc.enum_names || name_id in tc.flag_enums {
		return name_id
	}
	mut imported_id := u32(0)
	if flat.source_type_shape(name_id).has(.dotted) {
		syntax := flat.source_type_syntax(name_id)
		alias := flat.source_type_name(syntax.first_dot_prefix())
		if mod := tc.file_imports[file_import_key(tc.cur_file, alias)] {
			imported_id = flat.source_type_composition_two(.qualified, flat.source_type_id(mod), syntax.first_dot_suffix())
		} else if mod := tc.imports[alias] {
			// C can fall back to a dependency's alias. Its final import set can differ.
			if mod != alias { return none }
		}
	}
	return tc.enum_codegen_base_type(name_id, imported_id)
}

// enum_codegen_base_type applies C's enum lookup after direct and file import lookup.
pub fn (tc &TypeChecker) enum_codegen_base_type(name_id u32, imported_id u32) ?u32 {
	if imported_id != 0 {
		if imported_id in tc.enum_names || imported_id in tc.flag_enums {
			return imported_id
		}
		if target := tc.enum_codegen_alias_target(imported_id) {
			return target
		}
	}
	qualified_qname_id := tc.qualify_type_name(name_id)
	if qualified_qname_id in tc.enum_names || qualified_qname_id in tc.flag_enums {
		return qualified_qname_id
	}
	if target := tc.enum_codegen_alias_target(name_id) {
		return target
	}
	if target := tc.enum_codegen_alias_target(qualified_qname_id) {
		return target
	}
	if flat.source_type_shape(name_id).has(.dotted) || tc.cur_file.len == 0 {
		return none
	}
	candidates := tc.file_selective_import_ids(tc.cur_file, name_id) or { return none }
	for candidate in candidates {
		if candidate in tc.enum_names || candidate in tc.flag_enums {
			return candidate
		}
		if target := tc.enum_codegen_alias_target(candidate) {
			return target
		}
	}
	return none
}

fn (tc &TypeChecker) enum_codegen_alias_target(name_id u32) ?u32 {
	mut cur := name_id
	for _ in 0 .. 16 {
		target := tc.type_aliases.type_id(cur) or { return none }
		if target == cur { return none }
		if target in tc.enum_names || target in tc.flag_enums { return target }
		cur = target
	}
	return none
}

// enum_comptime_call_value evaluates a compile-time helper used by an enum initializer.
pub fn (tc &TypeChecker) enum_comptime_call_value(id flat.NodeId, enum_module string, enum_name u32, mut field_values map[string]i64, field_exprs map[string]flat.NodeId, mut resolving map[string]bool) ?i64 {
	return tc.comptime_enum_call_value(id, enum_module, enum_name, mut field_values, field_exprs, mut resolving)
}
