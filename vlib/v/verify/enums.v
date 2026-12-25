module verify

import v.flat

// EnumInfo is a V enum with literal member values. Enum values are modeled as
// integers of the backing type; casts such as `Color(5)` can produce any of
// them, so a value is not constrained to the members.
struct EnumInfo {
	base    Scalar
	members map[string]i64
}

fn (mut g Generator) collect_enum(node &flat.Node, name string) {
	is_flag := node.typ_text() == 'flag'
	backing := node.enum_backing_type_id()
	base := if backing == 0 {
		Scalar.signed32
	} else {
		g.scalar(node, flat.source_type_name(backing)) or { return }
	}
	if !base.is_integer() { return }
	mut members := map[string]i64{}
	mut next := if is_flag { i64(1) } else { i64(0) }
	for id in g.a.children_of(node) {
		field := g.a.node(id)
		if field.kind != .enum_field { continue }
		mut value := next
		if field.children_count > 0 {
			literal := g.a.child_node(field, 0)
			value = if literal.kind == .int_literal {
				(g.integer_literal(literal, false) or { return }).literal_integer
			} else if literal.kind == .prefix && literal.op == .minus && literal.children_count == 1
				&& g.a.child_node(literal, 0).kind == .int_literal {
				(g.integer_literal(g.a.child_node(literal, 0), true) or { return }).literal_integer
			} else {
				// Computed member values are not modeled; the enum stays opaque.
				g.computed_enums[name] = true
				return
			}
		}
		// `@continue` names the member `.continue`.
		members[field.value.trim_left('@')] = value
		next = if is_flag {
			if value <= 0 { i64(1) } else { value * 2 }
		} else {
			value + 1
		}
	}
	if is_flag { g.flag_enums[name] = true }
	g.enums[name] = EnumInfo{
		base:    base
		members: members
	}
}

// enum_key returns the qualified name of an enum type spelled at `node`.
fn (g &Generator) enum_key(node &flat.Node, name string) string {
	key := g.type_key_at(node, name)
	return if key in g.enums { key } else { '' }
}

fn (g &Generator) enum_info(node &flat.Node, name string) ?EnumInfo {
	key := g.enum_key(node, name)
	return if key == '' { none } else { g.enums[key] }
}

// enum_member returns the value of `.member` for the enum `enum_name`.
fn (g &Generator) enum_member(node &flat.Node, enum_name string) !Value {
	info := g.enums[enum_name] or {
		if enum_name == '' && !g.in_contract && g.constant_stack.len == 0 {
			// The context has a type that is not modeled; a member is a constant.
			return Value{
				typ: .opaque
			}
		}
		return g.failure(node, '`.${node.value}` needs an enum type from its context')
	}
	value := info.members[node.value.trim_left('@')] or {
		return g.failure(node, 'unknown enum member `${node.value}`')
	}
	width := g.width(info.base)
	bits := if value < 0 { (u64(1) << u32(width)) - u64(-value) } else { u64(value) }
	masked := if width >= 64 { bits } else { bits & ((u64(1) << u32(width)) - 1) }
	return Value{
		term:      '(_ bv${masked} ${width})'
		typ:       info.base
		enum_name: enum_name
	}
}

// qualified_enum_member resolves `Color.red` when `Color` is an enum type and
// not a local variable.
fn (g &Generator) qualified_enum_member(node &flat.Node, state State) ?Value {
	if node.children_count != 1 { return none }
	owner := g.a.child_node(node, 0)
	mut name := owner.value
	if owner.kind == .selector && owner.children_count == 1 {
		// `http.Status.ok`
		root := g.a.child_node(owner, 0)
		file, _ := g.node_source(owner)
		if root.kind != .ident || root.children_count != 0 || root.value in state.bindings
			|| root.value !in g.file_imports[file] {
			return none
		}
		name = '${root.value}.${owner.value}'
	} else if owner.kind != .ident || owner.children_count != 0 || owner.value in state.bindings {
		return none
	}
	mut key := g.enum_key(owner, name)
	if key == '' {
		// `type Method = http.Method` names the members of `http.Method` too.
		if target, decl := g.alias_resolution(owner, name) {
			key = g.enum_key(g.a.node(decl), target)
		}
	}
	if key == '' {
		// `Family.ip` with `ip = C.AF_INET`: a constant that only C knows.
		computed := g.type_key_at(owner, name)
		if g.in_contract || g.constant_stack.len > 0 { return none }
		// `AttributeKind.plain` of `builtin`, whose types are not loaded.
		if !g.computed_enums[computed] && !g.is_unloaded_type(name, computed) { return none }
		return Value{
			typ:       .opaque
			type_name: computed
		}
	}
	return g.enum_member(node, key) or { return none }
}

// is_unloaded_type reports whether a capitalized name is declared by no loaded file.
fn (g &Generator) is_unloaded_type(name string, key string) bool {
	return name != '' && name[0].is_capital() && name.len > 1 && !name.contains('.')
		&& key != unresolved_type && key !in g.struct_nodes && key !in g.alias_nodes
		&& key !in g.interfaces && key !in g.union_nodes && key !in g.enums
		&& name !in g.current_generics
}

// flag_enum_zero translates `Color.zero()`, which every flag enum has.
fn (g &Generator) flag_enum_zero(node &flat.Node, state State) ?Value {
	callee := g.a.node(g.callee_id(node))
	if callee.kind != .selector || callee.value != 'zero' || callee.children_count != 1
		|| node.children_count != 1 || g.in_contract {
		return none
	}
	owner := g.a.child_node(callee, 0)
	if owner.kind != .ident || owner.children_count != 0 || owner.value in state.bindings {
		return none
	}
	key := g.enum_key(owner, owner.value)
	if key == '' || !g.flag_enums[key] { return none }
	return Value{
		term:      '(_ bv0 ${g.width(g.enums[key].base)})'
		typ:       g.enums[key].base
		enum_name: key
	}
}

// expecting_enum evaluates an expression where `.member` names a member of
// `enum_name`, such as a field initializer or an argument.
fn (mut g Generator) expecting_enum(id flat.NodeId, enum_name string, mut state State) !Value {
	saved := g.expected_enum
	g.expected_enum = enum_name
	defer { g.expected_enum = saved }
	return g.expression(id, mut state)
}

// alias_target returns the target of a type alias such as `type Duration = i64`.
// V3 emits the target type, so the alias has the same values.
fn (g &Generator) alias_target(node &flat.Node, name string) ?string {
	target, _ := g.alias_resolution(node, name)?
	return target
}

// alias_resolution follows a chain of aliases. Each target is resolved in the
// module that declares its alias; the declaration of the last alias is the
// context in which the final target type must be resolved.
fn (g &Generator) alias_resolution(node &flat.Node, name string) ?(string, flat.NodeId) {
	mut key := g.alias_key(node, name)
	if key == '' { return none }
	mut target := ''
	mut context := flat.empty_node
	// Chains of aliases cannot be cyclic; the bound only guards the loop.
	for _ in 0 .. 8 {
		// An alias with an operator overload is not its target type: `a + b`
		// calls the overload, and arithmetic results would not keep the alias.
		for operator in overloadable_operators {
			if '${key}.${operator}' in g.signatures { return none }
		}
		target = g.aliases[key]
		context = g.alias_nodes[key]
		next := g.alias_key(g.a.node(context), target)
		if next == '' { break }
		key = next
	}
	return target, context
}

// alias_key returns the qualified name of an alias spelled at `node`.
fn (g &Generator) alias_key(node &flat.Node, name string) string {
	key := g.type_key_at(node, name)
	return if key in g.aliases { key } else { '' }
}

const overloadable_operators = ['+', '-', '*', '/', '%', '==', '!=', '<', '>', '<=', '>=', '^',
	'|', '&', '<<', '>>']

// hidden_method names a method of an enum or a type alias that takes the place of
// the builtin `method` if `value` has that type. Operations and merges forget
// the declared type of a scalar or a string, so that method can be the one that
// runs.
fn (g &Generator) hidden_method(value Value, method string) string {
	if value.typ == .array && value.alias_name == '' && value.element_type != .opaque {
		return g.hidden_method(Value{ typ: value.element_type }, method)
	}
	if value.alias_name != ''
		|| !(value.typ.is_scalar() || value.typ.is_float() || value.typ == .text) {
		return ''
	}
	if value.enum_name != '' {
		own := '${value.enum_name}.${method}'
		return if own in g.signatures { own } else { '' }
	}
	for key, info in g.enums {
		if info.base == value.typ && '${key}.${method}' in g.signatures {
			return '${key}.${method}'
		}
	}
	for key, _ in g.aliases {
		if '${key}.${method}' !in g.signatures { continue }
		mut target := key
		for _ in 0 .. 8 {
			declared := g.alias_nodes[target] or { break }
			node := g.a.node(declared)
			next := g.alias_key(node, g.aliases[target])
			if next != '' {
				target = next
				continue
			}
			if value.typ == .text {
				if g.aliases[target] == 'string' { return '${key}.${method}' }
				break
			}
			typ := g.scalar(node, g.aliases[target]) or { break }
			if typ == value.typ { return '${key}.${method}' }
			break
		}
	}
	return ''
}

// alias_defines_method reports whether any type alias declares `method`, which
// then takes the place of the builtin method of the same name.
fn (g &Generator) alias_defines_method(method string) bool {
	for key, _ in g.aliases {
		if '${key}.${method}' in g.signatures { return true }
	}
	return false
}
