// The meta module materializes values produced by compile-time evaluation.
module meta

import math
import v.eval
import v.flat
import v.token

// materialize replaces original with data produced by the compile-time evaluator.
// The caller supplies its inferred source type in original.typ when available.
// Positions are retained so subsequent diagnostics refer to the source expression.
pub fn materialize(mut a flat.FlatAst, value eval.Value, original flat.NodeId, runner &eval.Eval) ! {
	if int(original) < 0 || int(original) >= a.nodes.len {
		return error('vmeta: invalid materialization node')
	}
	source := a.nodes[int(original)]
	result := literal(mut a, value, source.typ, source.pos, 0, runner)!
	a.set_node(original, a.nodes[int(result)])
}

fn literal(mut a flat.FlatAst, value eval.Value, expected u32, pos token.Pos, depth int, runner &eval.Eval) !flat.NodeId {
	if depth > 128 {
		return error('vmeta: compile-time value is nested too deeply to materialize')
	}
	base_type := scalar_base_type(&a, expected)
	if base_type != expected {
		inner := literal(mut a, value, base_type, pos, depth + 1, runner)!
		return cast(mut a, inner, expected, pos)
	}
	if flat.source_type_shape(expected).has(.pointer)
		|| expected in [flat.source_type_voidptr, flat.source_type_byteptr, flat.source_type_charptr] {
		return error('vmeta: pointers cannot escape compile-time evaluation')
	}
	match value {
		bool {
			return a.add_node(flat.Node{ kind: .bool_literal, value: value.str(), typ: flat.source_type_bool, pos: pos })
		}
		i64 {
			unsigned := scalar_base_type(&a, expected) in [flat.source_type_u64, flat.source_type_uint]
			text := if unsigned { u64(value).str() } else { value.str() }
			id := a.add_node(flat.Node{ kind: .int_literal, value: text, pos: pos })
			return typed_scalar(mut a, id, expected, flat.source_type_int, pos)
		}
		f64 {
			if math.is_nan(value) || math.is_inf(value, 0) {
				return error('vmeta: a non-finite floating-point value cannot be materialized')
			}
			id := a.add_node(flat.Node{ kind: .float_literal, value: value.str(), pos: pos })
			return typed_scalar(mut a, id, expected, flat.source_type_f64, pos)
		}
		string {
			return a.add_node(flat.Node{
				kind:  .string_literal
				value: value
				typ:   flat.source_type_string
				flags: flat.node_flag_literal_interpolation_text
				pos:   pos
			})
		}
		eval.EnumValue {
			backing := enum_backing_type(&a, value.type_name)
			unsigned := scalar_base_type(&a, backing) in [flat.source_type_u64, flat.source_type_uint]
			id := a.add_node(flat.Node{
				kind:  .int_literal
				value: if unsigned {
					u64(value.value).str()
				} else {
					value.value.str()
				}
				pos:   pos
			})
			converted := cast(mut a, id, value.type_name, pos)
			statement := add_children_node(mut a, .expr_stmt, '', 0, [converted], pos)
			return add_children_node(mut a, .block, 'unsafe', value.type_name, [statement], pos)
		}
		eval.ArrayValue {
			// Native-backed arrays keep their elements outside `values`.
			items := runner.array_values(value)!
			mut typ := expected
			shape := flat.source_type_shape(typ)
			fixed := shape.has(.leading_bracket) && !shape.has(.array_type)
			mut elem := value.elem_type_name
			if shape.has(.array_type) {
				elem = flat.source_type_syntax(typ).raw_base()
			} else if fixed {
				elem = flat.source_type_syntax(typ).first_bracket_base()
			}
			if elem == 0 {
				if items.len == 0 {
					return error('vmeta: an empty array needs an element type')
				}
				elem = scalar_type(items[0])
			}
			if !fixed {
				typ = flat.source_type_composition_one(.array, elem)
			}
			mut children := []flat.NodeId{cap: items.len}
			for item in items {
				children << literal(mut a, item, elem, pos, depth + 1, runner)!
			}
			if items.len == 0 && !fixed {
				return a.add_node(flat.Node{ kind: .array_init, source_value: elem, typ: typ, pos: pos })
			}
			id := add_children_node(mut a, .array_literal, '', typ, children, pos)
			if fixed {
				return a.add_node(flat.Node{
					kind:           .postfix
					op:             .not
					typ:            typ
					children_start: append_children(mut a, [id])
					children_count: 1
					pos:            pos
				})
			}
			return id
		}
		eval.MapValue {
			mut key_type := value.key_type_name
			mut value_type := value.value_type_name
			if flat.source_type_shape(expected).has(.map_type) {
				syntax := flat.source_type_syntax(expected)
				key_type = syntax.first_bracket_raw_inner()
				value_type = syntax.first_bracket_base()
			}
			if key_type == 0 || value_type == 0 {
				return error('vmeta: a map needs concrete key and value types')
			}
			typ := flat.source_type_composition_two(.map, key_type, value_type)
			// Map entries live in shared storage, including writes through element references.
			entries := value.entries_snapshot()
			mut children := []flat.NodeId{cap: entries.len * 2}
			for entry in entries {
				children << literal(mut a, entry.key, key_type, pos, depth + 1, runner)!
				children << literal(mut a, entry.value, value_type, pos, depth + 1, runner)!
			}
			return add_children_node(mut a, .map_init, flat.source_type_name(typ), typ, children, pos)
		}
		eval.StructValue {
			if value.wrapper == .option {
				if !flat.source_type_shape(expected).has(.option_type) {
					return error('vmeta: an optional value needs a concrete result type')
				}
				if state := value.fields['state'] {
					if state is i64 && state != 0 {
						id := a.add_node(flat.Node{ kind: .none_expr, pos: pos })
						return cast(mut a, id, expected, pos)
					}
				}
				data := value.fields['data'] or { return error('vmeta: invalid optional value') }
				id := literal(mut a, data, flat.source_type_syntax(expected).raw_base(), pos, depth + 1, runner)!
				return cast(mut a, id, expected, pos)
			}
			if value.wrapper == .result {
				return error('vmeta: unwrap a Result before it leaves compile-time evaluation')
			}
			mut children := []flat.NodeId{cap: value.fields.len}
			for name, field in value.fields {
				field_type := runner.comptime_generic_field_type(value.type_name, name) or {
					struct_field_type(&a, value.type_name, name)
				}
				id := literal(mut a, field, field_type, pos, depth + 1, runner)!
				children << add_children_node(mut a, .field_init, name, 0, [id], pos)
			}
			mut typ := value.type_name
			syntax := flat.source_type_syntax(typ)
			if syntax.application_valid()
				&& !flat.source_type_shape(syntax.application_base()).has(.dotted) {
				// The evaluator uses bare names for main-module types. The generated
				// initializer needs the same qualified specialization as its declaration.
				typ = flat.source_type_composition_two(.qualified, flat.source_type_id('main'), typ)
			}
			id := add_children_node(mut a, .struct_init, flat.source_type_name(typ), typ, children, pos)
			// This is the value returned by the checked source expression, not an
			// additional constructor written by its caller. Retain the request's
			// position for diagnostics without reinterpreting it as type spelling.
			a.nodes[int(id)].flags |= flat.node_flag_meta_materialized_struct
			return id
		}
		eval.SumValue {
			id := literal(mut a, *value.payload, value.variant_name, pos, depth + 1, runner)!
			return cast(mut a, id, value.type_name, pos)
		}
		eval.InterfaceValue {
			id := literal(mut a, *value.payload, value.concrete_type, pos, depth + 1, runner)!
			return cast(mut a, id, value.type_name, pos)
		}
		eval.TypeValue {
			return error('vmeta: a type value cannot escape compile-time evaluation')
		}
		eval.VoidValue {
			if flat.source_type_shape(expected).has(.option_type) {
				id := a.add_node(flat.Node{ kind: .none_expr, pos: pos })
				return cast(mut a, id, expected, pos)
			}
			return a.add_node(flat.Node{ kind: .empty, typ: flat.source_type_void, pos: pos })
		}
		else {
			return error('vmeta: this value cannot escape compile-time evaluation')
		}
	}
}

fn scalar_type(value eval.Value) u32 {
	return match value {
		bool { flat.source_type_bool }
		i64 { flat.source_type_int }
		f64 { flat.source_type_f64 }
		string { flat.source_type_string }
		eval.EnumValue { value.type_name }
		eval.StructValue { value.type_name }
		else { u32(0) }
	}
}

fn typed_scalar(mut a flat.FlatAst, id flat.NodeId, expected u32, fallback u32, pos token.Pos) flat.NodeId {
	if expected != 0 && expected != fallback && expected != flat.source_type_void {
		return cast(mut a, id, expected, pos)
	}
	a.nodes[int(id)].typ = fallback
	return id
}

fn cast(mut a flat.FlatAst, value flat.NodeId, typ u32, pos token.Pos) flat.NodeId {
	return add_children_node(mut a, .cast_expr, flat.source_type_name(typ), typ, [value], pos)
}

fn append_children(mut a flat.FlatAst, children []flat.NodeId) i32 {
	start := i32(a.children.len)
	a.children << children
	return start
}

fn add_children_node(mut a flat.FlatAst, kind flat.NodeKind, value string, typ u32, children []flat.NodeId, pos token.Pos) flat.NodeId {
	return a.add_node(flat.Node{
		kind:           kind
		value:          value
		typ:            typ
		children_start: append_children(mut a, children)
		children_count: flat.child_count(children.len)
		pos:            pos
	})
}

fn struct_field_type(a &flat.FlatAst, typ u32, name string) u32 {
	for node in a.nodes {
		if node.kind != .struct_decl || !type_declaration_matches(a, &node, typ) {
			continue
		}
		for i in 0 .. node.children_count {
			field := a.child_node(&node, i)
			if field.kind == .field_decl && field.value == name {
				return qualify_declared_type(a, field.typ, declaration_module(a, &node))
			}
		}
	}
	return 0
}

fn enum_backing_type(a &flat.FlatAst, typ u32) u32 {
	for node in a.nodes {
		if node.kind == .enum_decl && type_declaration_matches(a, &node, typ) {
			backing := node.enum_backing_type_id()
			return if backing == 0 { flat.source_type_int } else { backing }
		}
	}
	return flat.source_type_int
}

fn scalar_base_type(a &flat.FlatAst, typ u32) u32 {
	if typ == 0 || typ in [flat.source_type_bool, flat.source_type_int, flat.source_type_i8,
		flat.source_type_i16, flat.source_type_i32, flat.source_type_i64, flat.source_type_u8,
		flat.source_type_u16, flat.source_type_u32, flat.source_type_u64, flat.source_type_uint,
		flat.source_type_isize, flat.source_type_char, flat.source_type_rune, flat.source_type_f32,
		flat.source_type_f64, flat.source_type_string] {
		return typ
	}
	mut result := typ
	mut seen := map[u32]bool{}
	for result != 0 && result !in seen {
		seen[result] = true
		mut found := false
		for node in a.nodes {
			if node.kind == .type_decl && node.children_count == 0 && node.typ != 0
				&& type_declaration_matches(a, &node, result) {
				result = qualify_declared_type(a, node.typ, declaration_module(a, &node))
				found = true
				break
			}
		}
		if !found { return result }
	}
	return result
}

fn type_declaration_matches(a &flat.FlatAst, node &flat.Node, typ u32) bool {
	if node.source_value_id() == typ { return true }
	name := flat.source_type_name(typ)
	if !name.contains('.') || name.all_after_last('.') != node.value_text() { return false }
	return name.all_before_last('.') == declaration_module(a, node)
}

fn declaration_module(a &flat.FlatAst, node &flat.Node) string {
	source := a.source_files[node.pos.id] or { return 'main' }
	for file in a.nodes {
		if file.kind != .file || file.value != source.name { continue }
		for i in 0 .. file.children_count {
			child := a.child_node(&file, i)
			if child.kind == .module_decl { return child.value }
		}
	}
	return 'main'
}

fn qualify_declared_type(a &flat.FlatAst, typ u32, module_name string) u32 {
	if module_name in ['', 'main', 'builtin'] || typ == 0 { return typ }
	shape := flat.source_type_shape(typ)
	syntax := flat.source_type_syntax(typ)
	if shape.has(.array_type) {
		return flat.source_type_composition_one(.array, qualify_declared_type(a, syntax.raw_base(), module_name))
	}
	if shape.has(.map_type) {
		return flat.source_type_composition_two(.map,
			qualify_declared_type(a, syntax.first_bracket_raw_inner(), module_name),
			qualify_declared_type(a, syntax.first_bracket_base(), module_name))
	}
	if shape.has(.leading_bracket) {
		return flat.source_type_composition_two(.fixed_array, syntax.first_bracket_length(),
			qualify_declared_type(a, syntax.first_bracket_base(), module_name))
	}
	for node in a.nodes {
		if node.kind in [.struct_decl, .enum_decl, .type_decl] && node.source_value_id() == typ
			&& declaration_module(a, &node) == module_name {
			return flat.source_type_composition_two(.qualified, flat.source_type_id(module_name), typ)
		}
	}
	return typ
}
