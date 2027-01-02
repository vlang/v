module transform

import v.flat { NodeId, Node, source_type_id, source_type_name, source_type_syntax, source_type_shape }
import v.types

// transform_field_init_expr transforms transform field init expr data for transform.
fn (mut t Transformer) transform_field_init_expr(id NodeId, node Node) NodeId {
	if node.children_count == 0 { return id }
	new_val := t.transform_expr(t.first_child(node))
	if t.rewrite_one_child_in_place(id, new_val) { return id }
	start := t.a.children.len
	t.a.children << new_val
	return t.rebuild_expr(node, .field_init, node.typ, start, 1)
}

struct PartialFieldCopy {
	array_buffer bool
	fn_name      string
	name         string
	typ          u32
}

// transform_struct_fields transforms struct initialization fields with enum resolution.
// For each .field_init child, transforms the value expression. If the struct field type
// is a known enum, resolves shorthand enum values (e.g. `.red` -> `Color.red`).
fn (mut t Transformer) transform_struct_fields(id NodeId, node Node) NodeId {
	if node.children_count == 0 { return t.add_missing_struct_defaults(id, node) }
	info := t.lookup_struct_info(node.source_value_id()) or {
		// Unknown struct: fall back to generic child transform
		return t.transform_struct_children(id, node)
	}
	struct_type := node.source_value_id()
	validate_fields := node.flags & flat.node_flag_specialized_struct_init != 0 && !isnil(t.tc)
	// Build a field name -> type lookup from the struct definition
	mut field_types := map[string]u32{}
	if !t.lean_struct_init_fields {
		for f in info.fields {
			field_types[f.name] = t.lookup_struct_field_type(struct_type, f.name) or { f.typ }
		}
	}
	mut field_ids := []NodeId{}
	mut promoted_fields := map[string][]NodeId{}
	mut promoted_paths := map[string][]FieldInfo{}
	mut prelude := []NodeId{}
	t.drain_pending(mut prelude)
	// Source (child) position of the last field whose value hoists a value branch. A preceding
	// field value is snapshotted before that field materializes its branch prelude, so struct
	// fields evaluate in source order — a nested block/`if`/`match` tail otherwise runs its
	// prelude before the struct initializer while earlier field values stay inline. The temps
	// that order a field's nested operands (`items: src(mut calls)[low(mut calls)..]`) are
	// declared before the struct initializer too.
	mut last_hoisting_field := -1
	mut last_leaving_field := -1
	mut field_guards := []NodeId{}
	for i in 0 .. node.children_count {
		child := t.child_value(node, i)
		if is_field_init(child) && t.operand_leaves_early(t.first_child(child)) {
			last_leaving_field = i
		}
		if is_field_init(child)
			&& (t.operand_hoists_value_branch(t.first_child(child))
				|| t.operand_spills_ordered_operands(t.first_child(child))) {
			last_hoisting_field = i
		}
	}
	for i in 0 .. node.children_count {
		child_id := t.child(node, i)
		child := t.node_value(child_id)
		if is_field_init(child) {
			val_id := t.first_child(child)
			val_node := t.node_value(val_id)
			mut field_name := if child.value.len > 0 {
				child.value
			} else if i < info.fields.len {
				info.fields[i].name
			} else {
				''
			}
			if child.value.starts_with('@') && flat.source_type_query(info.name).has(.c_prefix)
				&& !info.fields.any(it.name == child.value) {
				plain_name := child.value[1..]
				if info.fields.any(it.name == plain_name) {
					field_name = plain_name
				}
			}
			mut target_field_name := field_name
			mut field_type := if t.lean_struct_init_fields {
				t.lookup_struct_field_type(struct_type, field_name) or {
					struct_info_field_type(info, field_name)
				}
			} else {
				field_types[field_name] or { u32(0) }
			}
			mut promoted_key := ''
			if field_type == 0 {
				// An embed is initialized under its short name, as a field access
				// reads it: a cross-module one (`aa.Inner`) as `Outer{ Inner: ... }`
				// and a generic one (`Holder[int]`) as `IntHolder{ Holder: ... }`.
				for f in info.fields {
					if f.name != field_name && embedded_selector_matches(source_type_id(field_name), source_type_id(f.name)) {
						target_field_name = f.name
						field_type = if t.lean_struct_init_fields {
							t.lookup_struct_field_type(struct_type, f.name) or { f.typ }
						} else {
							field_types[f.name] or { f.typ }
						}
						break
					}
				}
			}
			if field_type == 0 {
				if path := t.struct_field_path_for_field(struct_type, field_name) {
					if path.len > 0 {
						promoted_key = promoted_field_path_key(path)
						promoted_paths[promoted_key] = path
						embedded_owner_id := path[path.len - 1].typ
						if field_name.starts_with('@') {
							if embedded_info := t.lookup_struct_info(embedded_owner_id) {
								plain_name := field_name[1..]
								if flat.source_type_query(embedded_info.name).has(.c_prefix)
									&& !embedded_info.fields.any(it.name == field_name)
									&& embedded_info.fields.any(it.name == plain_name) {
									target_field_name = plain_name
								}
							}
						}
						field_type = t.lookup_struct_field_type(embedded_owner_id, target_field_name) or {
							t.checker_struct_field_type_name(struct_type, field_name) or { u32(0) }
						}
					}
				}
			}
			if val_node.kind == .array_literal && t.is_fixed_array_type(field_type) {
				t.annotate(val_id, field_type)
			}
			value_type := t.node_type(val_id)
			mut numeric_field := false
			if t.validating_generic_spec && !isnil(t.tc) {
				expected := types.unalias_type(t.tc.parse_type(field_type))
				numeric_field = expected.is_integer() || expected.is_float()
			}
			numeric_payload := if numeric_field {
				t.or_expr_receiver_unwrapped_type(val_id) or { u32(0) }
			} else {
				u32(0)
			}

			sum_field_type := t.struct_field_sum_type(field_type, info.module)

			enum_field_type := if val_node.kind == .enum_val {
				t.enum_type_name_for_expected(field_type, info.module)
			} else {
				u32(0)
			}
			field_shape := source_type_shape(field_type)
			fixed_to_dynamic := field_shape.has(.array_type) && t.is_fixed_array_type(value_type)
			shared_interface_source := !isnil(t.tc) && t.is_interface_type(field_type)
				&& t.tc.struct_field_is_shared(node.source_value_id(), target_field_name)
				&& t.expr_is_shared_value(val_id)
			// Check if the value is an enum shorthand and the field type is an enum
			mut new_val := if shared_interface_source {
				// Keep the concrete shared source intact so cgen can make the interface
				// wrapper borrow both its value and its synchronization guard.
				t.transform_expr(val_id)
			} else if val_node.kind == .enum_val && enum_field_type != 0 {
				t.transform_enum_shorthand(val_id, val_node, enum_field_type)
			} else if fixed_to_dynamic {
				t.fixed_array_value_to_field_array(val_id, value_type, field_type)
			} else if sum_field_type != 0 {
				t.wrap_sum_value(val_id, sum_field_type)
			} else if field_shape.has(.pointer) {
				value := t.transform_expr_for_type(val_id, field_type)
				if field_type != value_type
					&& !(val_node.kind == .prefix && val_node.op == .amp) {
					// These inspections do not append nodes, so borrow the header.
					address := &t.a.nodes[value]
					if address.kind == .prefix && address.op == .amp
						&& t.first_child_node(address).kind == .ident
						&& !t.expr_can_take_address(val_id) {
						// A field can outlive the branch that materialized this implicit
						// reference. Give its temporary durable storage before retaining it.
						t.a.nodes[value].flags |= flat.node_flag_retained_reference
					}
				}
				value
			} else if numeric_field {
				// Resolve generic calls before checking their concrete result, while
				// retaining its source type before the numeric field conversion.
				if numeric_payload != 0 && !t.generic_arg_is_unresolved(numeric_payload) {
					t.transform_expr_for_type(val_id, numeric_payload)
				} else {
					t.transform_expr(val_id)
				}
			} else if field_type != 0 {
				t.transform_expr_for_type(val_id, field_type)
			} else {
				t.transform_expr(val_id)
			}
			if numeric_field || validate_fields {
				mut actual := if numeric_payload != 0 && !t.generic_arg_is_unresolved(numeric_payload) {
					numeric_payload
				} else {
					t.specialized_expr_type_name(new_val)
				}
				// A matching reference value is implicitly dereferenced in a value field.
				// Apply that existing conversion before validation, without allowing a
				// pointer to another numeric (or nonnumeric) type to bypass the check.
				if is_pointer_type(actual)
					&& t.normalize_type_alias(raw_base(actual)) == t.normalize_type_alias(field_type) {
					new_val = t.coerce_transformed_expr_to_type(new_val, val_id, field_type)
					actual = t.specialized_expr_type_name(new_val)
				}
				t.check_specialized_struct_field(child_id, val_id, new_val, field_name, actual, field_type)
			}
			if !shared_interface_source && sum_field_type == 0 && field_type != 0 {
				new_val = t.coerce_transformed_expr_to_type(new_val, val_id, field_type)
			}
			before_clone := new_val
			if !shared_interface_source && field_type != 0 && !fixed_to_dynamic {
				new_val = t.clone_borrowed_storage_projection(val_id, new_val, field_type)
			}
			// Snapshot a preceding field value before a later field hoists its branch prelude,
			// so this value is read in source order rather than after that prelude.
			if i < last_hoisting_field && !t.is_pure_constant_expr(new_val) {
				mut snap_typ := t.node_type(new_val)
				if snap_typ == 0 {
					snap_typ = field_type
				}
				copied := new_val != before_clone && !isnil(t.tc) && t.tc.autofree_mode
					&& !t.cur_fn_manualfree && t.borrowed_projection_clone_required(val_id, field_type)
				if i < last_leaving_field
					&& (copied || t.field_value_is_owned(val_id, new_val, snap_typ)) {
					// No struct has this value yet if a later field leaves the function.
					new_val = t.materialize_guarded_value(new_val, snap_typ, mut field_guards)
				} else {
					new_val = t.snapshot_transformed_expr_for_reuse(new_val, snap_typ, 'Sf')
				}
			}
			t.drain_pending(mut prelude)
			if i == last_leaving_field { prelude << field_guards }
			if int(child_id) in t.local_closure_field_cleanups {
				mut closure_type := field_type
				if closure_type == 0 {
					closure_type = t.node_type(new_val)
				}
				closure_name := t.new_temp('field_closure')
				t.set_var_type(closure_name, closure_type)
				prelude << t.make_decl_assign_typed(closure_name, new_val, closure_type)
				prelude << t.make_local_closure_cleanup_defer(closure_name)
				new_val = t.make_ident(closure_name)
				t.annotate(new_val, closure_type)
			}
			new_field := if t.inplace_struct_fields && target_field_name == child.value
				&& t.rewrite_one_child_in_place(child_id, new_val) {
				child_id
			} else {
				t.add_unary(new_val, Node{
					kind:  .field_init
					op:    child.op
					pos:   child.pos
					value: target_field_name
					typ:   child.typ
				})
			}
			if promoted_key.len > 0 {
				mut promoted := promoted_fields[promoted_key] or { []NodeId{} }
				promoted << new_field
				promoted_fields[promoted_key] = promoted
			} else {
				field_ids << new_field
			}
		} else {
			field_ids << child_id
		}
	}
	if promoted_fields.len > 0 {
		t.pending_stmts << prelude
		prelude.clear()
	}
	// Merge sibling paths before wrapping their shared parent. Emitting a whole
	// parent for each path would overwrite fields initialized through other paths.
	for {
		mut depth := 1
		for _, path in promoted_paths {
			if path.len > depth {
				depth = path.len
			}
		}
		if depth == 1 { break }
		for key in promoted_paths.keys() {
			path := promoted_paths[key]
			if path.len != depth { continue }
			parent_path := path[..depth - 1].clone()
			parent_key := promoted_field_path_key(parent_path)
			field := t.make_promoted_struct_field_init(path[depth - 1..], promoted_fields[key])
			mut siblings := promoted_fields[parent_key] or { []NodeId{} }
			siblings << field
			promoted_fields[parent_key] = siblings
			promoted_paths[parent_key] = parent_path
			promoted_fields.delete(key)
			promoted_paths.delete(key)
		}
	}
	for key, promoted in promoted_fields {
		path := promoted_paths[key] or { []FieldInfo{} }
		if path.len == 0 { continue }
		field := t.make_promoted_struct_field_init(path, promoted)
		field_ids << t.lower_promoted_struct_defaults(field)
	}
	output_typ := if node.typ != 0 { node.typ } else { struct_type }
	new_id := if t.inplace_struct_fields && t.rewrite_children_in_place(id, field_ids) {
		if output_typ != node.typ {
			t.annotate(id, output_typ)
		}
		id
	} else {
		t.rebuild_with_children(node, .struct_init, output_typ, field_ids)
	}
	final_id := t.add_missing_struct_defaults(new_id, t.a.nodes[new_id])
	t.pending_stmts << prelude
	return final_id
}

fn struct_info_field_type(info StructInfo, name string) u32 {
	for field in info.fields {
		if field.name == name { return field.typ }
	}
	return 0
}

fn promoted_field_path_key(path []FieldInfo) string {
	mut parts := []string{cap: path.len}
	for field in path {
		parts << field.name
	}
	return parts.join('\n')
}

fn (t &Transformer) promoted_struct_init_type(field FieldInfo) u32 {
	return t.trim_pointer_type(t.normalize_type_alias(field.typ))
}

struct PromotedStructDefaultMerge {
	init         NodeId
	materialized bool
}

fn (mut t Transformer) clone_promoted_default_in_decl_scope(id NodeId, module_name string, file string) NodeId {
	node := t.checked_node(id) or { return id }
	if node.kind in [.ident, .selector] {
		name := t.expr_key(id)
		if name.len > 0 {
			if key := t.const_type_key_in_context(name, module_name, file) {
				return t.a.add_node(Node{
					kind:   .ident
					op:     node.op
					pos:    node.pos
					value:  key
					typ:    node.typ
					is_mut: node.is_mut
					flags:  flat.node_flags(node.skip_ownership_drops(), false)
				})
			}
		}
	}
	mut children := []NodeId{cap: node.children_count}
	for i in 0 .. node.children_count {
		children << t.clone_promoted_default_in_decl_scope(t.child(node, i), module_name, file)
	}
	start := t.a.children.len
	t.a.children << children
	return t.a.add_node(Node{
		kind:           node.kind
		op:             node.op
		pos:            node.pos
		value:          node.value
		source_value:   node.source_value
		typ:            node.typ
		payload:        node.payload
		is_mut:         node.is_mut
		children_start: start
		children_count: flat.child_count(children.len)
		flags:          flat.node_flags(node.skip_ownership_drops(), false) |
			(node.flags & flat.node_flag_literal_interpolation_text)
	})
}

fn (mut t Transformer) promoted_struct_init_field_value(field FieldInfo, init NodeId, materialized bool) NodeId {
	normalized_type := t.normalize_type_alias(field.typ)
	normalized_type_shape := source_type_shape(normalized_type)
	if !normalized_type_shape.has(.pointer) { return init }
	value := t.make_prefix(.amp, init)
	if materialized {
		pointee_type := t.trim_pointer_type(normalized_type)

		dup := t.make_memdup_call_for_type(value, pointee_type)
		return t.cast_to(normalized_type, dup)
	}
	t.annotate(value, normalized_type)
	return value
}

fn (mut t Transformer) merge_promoted_struct_default(init_id NodeId, default_id NodeId, struct_type_id u32) PromotedStructDefaultMerge {
	if default_id < 0 {
		return PromotedStructDefaultMerge{
			init: init_id
		}
	}
	default_init := t.node_value(default_id)
	if default_init.kind != .struct_init {
		return PromotedStructDefaultMerge{
			init:         t.materialize_promoted_struct_default(init_id, default_id, struct_type_id)
			materialized: true
		}
	}
	init := t.node_value(init_id)
	mut provided := map[string]NodeId{}
	mut merged_provided := map[string]NodeId{}
	info := t.lookup_struct_info(struct_type_id) or { StructInfo{} }
	for i in 0 .. init.children_count {
		field_id := t.child(init, i)
		field := t.node_value(field_id)
		field_name := if field.value.len > 0 {
			field.value
		} else if i < info.fields.len {
			info.fields[i].name
		} else {
			''
		}
		if field_name.len > 0 {
			provided[field_name] = field_id
		}
	}
	mut missing_defaults := []NodeId{}
	old_module := t.cur_module
	old_file := t.cur_file
	t.cur_module = if info.module.len > 0 { info.module } else { 'main' }
	for i in 0 .. default_init.children_count {
		field_id := t.child(default_init, i)
		field := t.node_value(field_id)
		field_name := if field.value.len > 0 {
			field.value
		} else if i < info.fields.len {
			info.fields[i].name
		} else {
			''
		}
		if field_name.len == 0 { continue }
		if provided_id := provided[field_name] {
			provided_field := t.node_value(provided_id)
			if is_field_init(field)
				&& is_field_init(provided_field) {
				// A promoted child initializer is partial; recursively retain fields from
				// the parent aggregate's declared struct-literal default.
				default_value_id := t.first_child(field)
				provided_value_id := t.first_child(provided_field)
				default_value := t.node_value(default_value_id)
				provided_value := t.node_value(provided_value_id)
				if default_value.kind == .struct_init && provided_value.kind == .struct_init {
					field_type := t.lookup_struct_field_type(struct_type_id, field_name) or {
						field.typ
					}

					child_type := t.trim_pointer_type(t.normalize_type_alias(field_type))

					merged_child := t.merge_promoted_struct_default(provided_value_id,
						default_value_id, child_type)
					child_start := t.a.children.len
					t.a.children << merged_child.init
					merged_provided[field_name] = t.a.add_node(Node{
						kind:           .field_init
						op:             provided_field.op
						children_start: child_start
						children_count: 1
						pos:            provided_field.pos
						value:          field_name
						typ:            (if provided_field.typ != 0 {
							provided_field.typ
						} else {
							field_type
						})
					})
				}
			}
			continue
		}
		mut missing_id := field_id
		if is_field_init(field) {
			field_type_id := t.lookup_struct_field_type(struct_type_id, field_name) or { field.typ }

			default_value_id := t.first_child(field)
			if source_file := t.a.source_files[field.pos.id] {
				t.cur_file = source_file.name
			}
			decl_value_id := t.clone_promoted_default_in_decl_scope(default_value_id, info.module,
				t.cur_file)
			default_value := t.node_value(decl_value_id)
			enum_field_type := t.enum_type_name_for_expected(field_type_id, info.module)
			new_value := if default_value.kind == .enum_val && enum_field_type != 0 {
				t.transform_enum_shorthand(decl_value_id, default_value, enum_field_type)
			} else if t.is_sum_type_name(field_type_id) {
				t.wrap_sum_value(decl_value_id, field_type_id)
			} else {
				t.transform_expr_for_type(decl_value_id, field_type_id)
			}
			field_start := t.a.children.len
			t.a.children << new_value
			missing_id = t.a.add_node(Node{
				kind:           .field_init
				op:             field.op
				children_start: field_start
				children_count: 1
				pos:            field.pos
				value:          field_name
				typ:            (if field.typ != 0 {
					field.typ
				} else {
					field_type_id
				})
			})
		}
		missing_defaults << missing_id
		provided[field_name] = missing_id
	}
	t.cur_module = old_module
	t.cur_file = old_file
	if missing_defaults.len == 0 && merged_provided.len == 0 {
		return PromotedStructDefaultMerge{
			init: init_id
		}
	}
	start := t.a.children.len
	t.a.children << missing_defaults
	for i in 0 .. init.children_count {
		field_id := t.child(init, i)
		field := t.node_value(field_id)
		field_name := if field.value.len > 0 {
			field.value
		} else if i < info.fields.len {
			info.fields[i].name
		} else {
			''
		}
		t.a.children << (merged_provided[field_name] or { field_id })
	}
	return PromotedStructDefaultMerge{
		init: t.rebuild_expr(init, .struct_init, init.typ, start, missing_defaults.len + init.children_count)
	}
}

fn (mut t Transformer) materialize_promoted_struct_default(init_id NodeId, default_id NodeId, struct_type_id u32) NodeId {
	init := t.node_value(init_id)
	if init.kind != .struct_init { return init_id }
	info := t.lookup_struct_info(struct_type_id) or { return init_id }
	old_module := t.cur_module
	old_file := t.cur_file
	t.cur_module = if info.module.len > 0 { info.module } else { 'main' }
	if source_file := t.a.source_files[t.node_value(default_id).pos.id] {
		t.cur_file = source_file.name
		if !isnil(t.tc) {
			t.cur_module = t.tc.file_modules[t.cur_file] or { t.cur_module }
		}
	}
	decl_value := t.clone_promoted_default_in_decl_scope(default_id, t.cur_module, t.cur_file)
	default_value := t.transform_expr_for_type(decl_value, struct_type_id)
	t.cur_module = old_module
	t.cur_file = old_file
	tmp_name := t.new_temp('promoted_default')
	t.pending_stmts << t.make_decl_assign_typed(tmp_name, default_value, struct_type_id)
	for i in 0 .. init.children_count {
		field := t.a.child_node(init, i)
		if !is_field_init(field) { continue }
		field_name := if field.value.len > 0 {
			field.value
		} else if i < info.fields.len {
			info.fields[i].name
		} else {
			''
		}
		if field_name.len == 0 { continue }
		field_type := t.lookup_struct_field_type(struct_type_id, field_name) or { field.typ }

		value := t.first_child(field)
		selector := t.make_named_selector(tmp_name, field_name, field_type)
		t.pending_stmts << t.make_assign(selector, value)
	}
	return t.make_ident_typed(tmp_name, struct_type_id)
}

fn (mut t Transformer) make_promoted_struct_field_init(path []FieldInfo, leaf_fields []NodeId) NodeId {
	mut init_start := t.a.children.len
	t.a.children << leaf_fields
	mut cur_type := t.promoted_struct_init_type(path[path.len - 1])
	mut cur_init := t.a.add_node(Node{
		kind:           .struct_init
		children_start: init_start
		children_count: flat.child_count(leaf_fields.len)
		source_value:   cur_type
		typ:            cur_type
	})
	mut merged := t.merge_promoted_struct_default(cur_init, path[path.len - 1].default_expr,
		cur_type)
	cur_init = merged.init
	mut cur_init_materialized := merged.materialized
	for rev in 0 .. path.len - 1 {
		idx := path.len - 2 - rev
		parent := path[idx]
		child := path[idx + 1]
		field_value := t.promoted_struct_init_field_value(child, cur_init, cur_init_materialized)
		field := t.add_unary(field_value, Node{ kind: .field_init, value: child.name, typ: child.typ })
		init_start = t.a.children.len
		t.a.children << field
		cur_type = t.promoted_struct_init_type(parent)
		cur_init = t.a.add_node(Node{
			kind:           .struct_init
			children_start: init_start
			children_count: 1
			source_value:   cur_type
			typ:            cur_type
		})
		merged = t.merge_promoted_struct_default(cur_init, parent.default_expr, cur_type)
		cur_init = merged.init
		cur_init_materialized = merged.materialized
	}
	root := path[0]
	root_value := t.promoted_struct_init_field_value(root, cur_init, cur_init_materialized)
	return t.add_unary(root_value, Node{ kind: .field_init, value: root.name, typ: root.typ })
}

// lower_promoted_struct_defaults completes synthetic initializers after their
// promoted fields and explicit aggregate defaults have been merged.
fn (mut t Transformer) lower_promoted_struct_defaults(id NodeId) NodeId {
	node := t.node_value(id)
	if (is_field_init(node) || (node.kind == .prefix && node.op == .amp))
		&& node.children_count == 1 {
		child := t.first_child(node)
		lowered := t.lower_promoted_struct_defaults(child)
		return if lowered == child { id } else { t.copy_node_with_children(node, [lowered]) }
	}
	if node.kind != .struct_init { return id }
	info := t.lookup_struct_info(node.source_value_id()) or { return id }
	mut fields := []NodeId{cap: node.children_count}
	mut changed := false
	for i in 0 .. node.children_count {
		field_id := t.child(node, i)
		field := t.node_value(field_id)
		lowered := if is_field_init(field) && info.fields.any(it.is_embedded && it.name == field.value) {
			t.lower_promoted_struct_defaults(field_id)
		} else {
			field_id
		}
		fields << lowered
		changed = changed || lowered != field_id
	}
	init := if changed { t.copy_node_with_children(node, fields) } else { id }
	return t.add_missing_struct_defaults(init, t.node_value(init))
}

// transform_struct_children is a fallback for struct inits where the struct type is unknown.
// Transforms all field_init value expressions without enum resolution.
fn (mut t Transformer) transform_struct_children(id NodeId, node Node) NodeId {
	if node.children_count == 0 { return id }
	mut field_ids := []NodeId{}
	for i in 0 .. node.children_count {
		child_id := t.child(node, i)
		child := t.node_value(child_id)
		if is_field_init(child) {
			new_val := t.transform_expr(t.first_child(child))
			field_ids << if t.inplace_struct_fields
				&& t.rewrite_one_child_in_place(child_id, new_val) {
				child_id
			} else {
				fi_start := t.a.children.len
				t.a.children << new_val
				t.rebuild_expr(child, .field_init, child.typ, fi_start, 1)
			}
		} else {
			field_ids << child_id
		}
	}
	if t.inplace_struct_fields && t.rewrite_children_in_place(id, field_ids) {
		output_typ := (if node.typ != 0 { node.typ } else { node.source_value_id() })
		if output_typ != node.typ {
			t.annotate(id, output_typ)
		}
		return id
	}
	start := t.a.children.len
	t.a.children << field_ids
	return t.a.add_node(Node{
		kind:           .struct_init
		op:             node.op
		children_start: start
		children_count: flat.child_count(field_ids.len)
		pos:            node.pos
		value:          node.value
		source_value:   node.source_value
		typ:            (if node.typ != 0 {
			node.typ
		} else {
			node.source_value_id()
		})
	})
}

fn (mut t Transformer) infer_bare_generic_struct_init_type(node Node) ?u32 {
	if node.source_value_id() == 0 || has_shape(node.source_value_id(), .bracketed) {
		return none
	}
	params := t.generic_struct_param_names_for_base(node.value_text())
	if params.len == 0 { return none }
	info := t.lookup_struct_info(node.source_value_id()) or { return none }
	mut inferred := map[string]u32{}
	for i in 0 .. node.children_count {
		field := t.a.child_node(node, i)
		if !is_field_init(field) { continue }
		field_name := if field.value.len > 0 {
			field.value
		} else if i < info.fields.len {
			info.fields[i].name
		} else {
			continue
		}
		mut field_type_id := u32(0)
		for struct_field in info.fields {
			if struct_field.name == field_name {
				field_type_id = struct_field.typ
				break
			}
		}
		if field_type_id == 0 { continue }
		value_type := t.generic_struct_init_value_type(t.first_child(field))

		if value_type != 0 {
			t.infer_generic_type_args(field_type_id, value_type, mut inferred)
		}
	}
	mut parts := []u32{cap: params.len + 1}
	parts << node.source_value_id()
	for param in params {
		arg_id := inferred[param] or { return none }
		if arg_id == 0 || t.generic_arg_is_unresolved(arg_id) { return none }
		parts << arg_id
	}
	return flat.source_type_composition(.generic, parts)
}

fn (mut t Transformer) generic_struct_init_value_type(id NodeId) u32 {
	mut typ := t.generic_call_arg_type_for_inference(id)
	if typ == 0 {
		typ = t.node_type(id)
	}
	return match typ {
		transform_identity_int_literal { flat.source_type_int }
		transform_identity_float_literal { flat.source_type_f64 }
		else { typ }
	}
}

// qualify_struct_default_names gives the constants and globals of a module that its field
// defaults read their qualified names, as transform_ident_expr does in a function body. A
// default belongs to the scope of its declaration, but it is lowered or emitted where the
// struct is created, and there an import or a local variable can have the same name.
fn (mut t Transformer) qualify_struct_default_names() {
	if isnil(t.tc) { return }
	for _, info in t.structs {
		for field in info.fields {
			node := t.checked_node(field.default_expr) or { continue }
			source_file := t.a.source_files[node.pos.id] or { continue }
			short := info.module.all_after_last('.')
			if t.a.shared_import_names[short] {
				t.name_module_of_default_in_full(field.default_expr, short, t.file_import_module(source_file.name, short) or {
					info.module
				})
			}
			if node.kind != .ident && node.children_count == 0 { continue }
			t.qualify_default_names(field.default_expr, info.module, source_file.name, [])
		}
	}
}

// shared_imports_of_file returns the modules that `file` imports under names that mean other
// modules in other files.
fn (t &Transformer) shared_imports_of_file(file string) map[string]string {
	mut imports := map[string]string{}
	for name, _ in t.a.shared_import_names {
		imports[name] = t.file_import_module(file, name) or { continue }
	}
	return imports
}

// name_module_of_default_in_full writes `module_name` for `name`, the name of the module that
// declares the struct, in the field default `id`. An import can give that name to another module
// in the file of the default or in one that creates the struct.
fn (mut t Transformer) name_module_of_default_in_full(id NodeId, name string, module_name string) {
	node := t.checked_node(id) or { return }
	// A lambda parameter, a loop variable or the variable of an if guard can have the name too.
	mut declared := t.default_declared_idents(node)
	if node.children_count > 0 && t.a.node(t.first_child(node)).kind == .decl_assign {
		declared << t.default_declared_idents(t.a.node(t.first_child(node)))
	}
	if declared.any(t.a.node(it).value_text() == name) { return }
	names := {
		name: module_name
	}
	typ := types.type_with_full_modules(node.typ, names, true)
	if typ != node.typ {
		t.set_node_typ(int(id), typ)
	}
	value := types.type_with_full_modules(node.source_value, names, true)
	if value != node.source_value {
		t.set_node_source_value(int(id), value)
	}
	args := node.call_type_args()
	full_args := args.map(types.type_with_full_modules(it, names, true))
	if full_args != args {
		t.set_node_call_type_args(int(id), full_args)
	}
	if qualified := t.member_of_named_module(node, name, module_name) {
		t.set_node(int(id), Node{ kind: .ident, value: qualified, typ: node.typ, pos: node.pos })
		return
	}
	for i in 0 .. node.children_count {
		child_id := t.child(node, i)
		child := t.checked_node(child_id) or { continue }
		if i == 0 && node.kind == .selector && child.kind == .ident && child.value_text() == name {
			t.set_node_value(int(child_id), module_name)
			continue
		}
		t.name_module_of_default_in_full(child_id, name, module_name)
	}
}

// member_of_named_module returns the full name of the constant, global, function or static method
// that `node` reads through `name`: `zone.limit`, `zone.number` or `zone.State.make`.
fn (t &Transformer) member_of_named_module(node Node, name string, module_name string) ?string {
	if node.kind != .selector || node.children_count == 0 { return none }
	base := t.first_child_node(node)
	if base.kind == .ident && base.value_text() == name {
		if qualified := t.qualified_default_name(node.value, module_name) { return qualified }
		qualified := '${module_name}.${node.value}'
		return if t.is_known_fn_name(qualified) { qualified } else { none }
	}
	if base.kind != .selector || base.children_count == 0 { return none }
	inner := t.first_child_node(base)
	if inner.kind != .ident || inner.value_text() != name { return none }
	method := flat.encode_static_type_method_name('${module_name}.${base.value}', node.value)
	return if t.is_known_fn_name(method) { method } else { none }
}

// qualify_default_names qualifies the names in `id`, a part of a field default of `file`,
// except the names of local variables in `locals`.
fn (mut t Transformer) qualify_default_names(id NodeId, module_name string, file string, locals []string) {
	node := t.checked_node(id) or { return }
	if node.kind == .ident {
		name := node.value_text()
		if name in locals { return }
		if qualified := t.qualified_default_name(name, module_name) {
			if name == 'err' && t.tc.err_block_holds(id) { return }
			t.set_node_value(int(id), qualified)
		}
		return
	}
	// A function literal is lowered to a function of the declaring module, and the names in a
	// query are columns. A lambda in `.map(|x| x + size)` is lowered in place.
	if node.kind in [.fn_literal, .sql_expr] { return }
	if member := t.imported_default_member(node, file, locals) {
		t.set_node(int(id), member)
		return
	}
	if node.children_count == 0 { return }
	is_guard := node.kind == .if_expr && t.a.node(t.first_child(node)).kind == .decl_assign
	declared := t.default_declared_idents(node)
	implicit := t.default_implicit_names(id, node)
	mut names := locals.clone()
	if node.kind == .lambda_expr {
		names << declared.map(t.a.node(it).value_text())
		// `err_block_holds` does not look outside of a lambda, but its body sees the `err`.
		if t.tc.err_block_holds(id) {
			names << 'err'
		}
	}
	for i in 0 .. node.children_count {
		// The statements of a `for x in y` loop come after its header.
		if node.kind == .for_in_stmt && i == node.value.int() {
			names << declared.map(t.a.node(it).value_text())
		}
		child_id := t.child(node, i)
		if child_id in declared { continue }
		child := t.checked_node(child_id) or { continue }
		if i == 0 && child.kind == .ident {
			// `f()` names a function, and `mod.name` a declaration of an import of `file`.
			if node.kind == .call
				|| (node.kind == .selector && t.has_file_import(file, child.value_text())) {
				continue
			}
		}
		if i == 0 && node.kind == .call {
			// `mod.Enum.name()` calls a static method, which an enum value can share its name with.
			if member := t.imported_default_member(child, file, locals) {
				if member.kind == .enum_val { continue }
			}
		}
		binds_implicit := if node.kind == .call {
			i > 0 && child.kind != .lambda_expr
		} else {
			child.kind == .field_init && child.value == 'init'
		}
		mut bound := names.clone()
		if binds_implicit {
			bound << implicit
		}
		// The variable of a guard, `if x := f() {`, is not in the scope of the `else`.
		t.qualify_default_names(child_id, module_name, file, if is_guard && i == 2 {
			locals
		} else {
			bound
		})
		if child.kind == .decl_assign {
			names << t.default_declared_idents(child).map(t.a.node(it).value_text())
		}
	}
}

// imported_default_member returns the node that replaces `node`, a part of a field default of
// `file`, when it reads a constant or a global, `mod.name`, or an enum value, `mod.Enum.value`,
// of an import of `file`. The qualified name does not need the imports of `file`, and a local of
// the caller with the name of the import cannot take its place.
fn (t &Transformer) imported_default_member(node Node, file string, locals []string) ?Node {
	if node.kind != .selector || node.children_count == 0 { return none }
	base := t.first_child_node(node)
	if base.kind == .ident {
		imported_module := t.default_import_module(base, file, locals)?
		return Node{
			kind:  .ident
			value: t.qualified_default_name(node.value_text(), imported_module)?
			typ:   node.typ
			pos:   node.pos
		}
	}
	if base.kind != .selector || base.children_count == 0
		|| !t.enum_selector_may_match(node.value_text()) {
		return none
	}
	imported_module := t.default_import_module(t.first_child_node(base), file, locals)?
	type_id := flat.source_type_existing_id('${imported_module}.${base.value_text()}')?
	// The type can be an alias of an enum.
	enum_id := if type_id in t.enum_types { type_id } else { t.normalize_type_alias(type_id) }
	fields := t.enum_types[enum_id] or { return none }
	if node.value_text() !in fields { return none }
	return Node{
		kind:  .enum_val
		value: '${flat.source_type_name(enum_id)}.${node.value_text()}'
		typ:   if node.typ != 0 { node.typ } else { type_id }
		pos:   node.pos
	}
}

// default_import_module returns the module that the identifier `node`, a part of a field default,
// names through an import of `file`.
fn (t &Transformer) default_import_module(node Node, file string, locals []string) ?string {
	if node.kind != .ident || node.value_text() in locals { return none }
	return t.file_import_module(file, node.value_text())
}

// default_declared_idents returns the identifiers that `node`, a part of a field default,
// declares: a `:=`, a `for x in y` loop or a `|x| y` lambda.
fn (t &Transformer) default_declared_idents(node Node) []NodeId {
	if node.kind == .decl_assign { return t.multi_assign_lhs_ids(node) }
	if node.kind == .for_in_stmt {
		return [t.child(node, 0), t.child(node, 1)].filter(t.checked_node(it) != none)
	}
	if node.kind == .lambda_expr {
		return []NodeId{len: node.children_count - 1, init: t.child(node, index)}
	}
	return []
}

// default_implicit_names returns the names that `node` binds without a declaration: in the
// arguments of a builtin array method, or in the `init:` of an array.
fn (t &Transformer) default_implicit_names(id NodeId, node Node) []string {
	if node.kind == .array_init { return ['index', 'it'] }
	if node.kind != .call { return [] }
	if t.array_sort_call_binds_placeholders(id, node) { return ['a', 'b'] }
	return if t.tc.call_binds_implicit_it(node) { ['it'] } else { [] }
}

// qualified_default_name returns the qualified name of `name` when it is a constant or a
// global of `module_name`.
fn (t &Transformer) qualified_default_name(name string, module_name string) ?string {
	if name.len == 0 || name.contains('.') { return none }
	if qualifies_names(module_name) {
		if name !in t.global_qualified_names && !t.const_selector_may_match(name) { return none }
		qualified := '${module_name}.${name}'
		if qualified in t.globals.ids || qualified in t.tc.const_types { return qualified }
		return none
	}
	if module_name != 'builtin' && name in t.tc.const_types
		&& t.tc.const_owner_module(name) in ['', 'main'] {
		return 'main.${name}'
	}
	return none
}

fn (mut t Transformer) specialize_struct_default_expr(struct_type_id u32, default_id NodeId) NodeId {
	syntax := source_type_syntax(struct_type_id)
	args := syntax.generic_app_args()
	if !syntax.generic_app_valid() || args.len == 0 { return default_id }
	params := t.generic_struct_param_names_for_base_id(syntax.generic_app_base())
	if params.len == 0 || params.len != args.len { return default_id }
	old_params := t.active_generic_params.clone()
	mut old_main_types := t.active_specialization_main_types.clone()
	old_file := t.cur_file
	old_tc_file := t.tc.cur_file
	old_tc_module := t.tc.cur_module
	// The clone resolves the names that the default was written with in its own file. The
	// callers have set `t.cur_module` to the module of the struct.
	if source_file := t.a.source_files[t.node_value(default_id).pos.id] {
		t.cur_file = source_file.name
		t.tc.cur_file = source_file.name
		t.tc.cur_module = t.cur_module
	}
	t.clear_node_type_memo()
	t.active_generic_params = params
	// A type argument of the main module is not a type of that file with the same name.
	t.active_specialization_main_types = t.specialization_main_type_closure(args)
	clone_id := t.clone_generic_node(default_id, args)
	t.clear_node_type_memo()
	t.active_generic_params = old_params
	t.active_specialization_main_types = old_main_types.move()
	t.cur_file = old_file
	t.tc.cur_file = old_tc_file
	t.tc.cur_module = old_tc_module
	return clone_id
}

// struct_default_expr_needs_lowering finds defaults that need transform-generated
// code, including anonymous functions and array intrinsics.
fn (t &Transformer) struct_default_expr_needs_lowering(id NodeId) bool {
	mut visited := map[u32]bool{}
	return t.struct_default_expr_needs_lowering_with_seen(id, mut visited)
}

fn (t &Transformer) struct_default_expr_needs_lowering_with_seen(id NodeId, mut visited map[u32]bool) bool {
	node := t.checked_node(id) or { return false }
	if node.kind in [.fn_literal, .lambda_expr] { return true }
	if is_call(node) {
		callee := t.first_child_node(node)
		if callee.kind == .selector && callee.value == 'sorted' { return true }
	}
	if node.kind == .struct_init && t.struct_defaults_need_lowering(t.node_type(id), mut visited) {
		return true
	}
	for i in 0 .. node.children_count {
		if t.struct_default_expr_needs_lowering_with_seen(t.child(node, i), mut visited) {
			return true
		}
	}
	return false
}

// struct_defaults_need_lowering finds omitted value fields whose defaults need
// specialization or intrinsic lowering before the backend emits their values.
fn (t &Transformer) struct_defaults_need_lowering(type_name_id u32, mut visited map[u32]bool) bool {
	shape := source_type_shape(type_name_id)
	if type_name_id == 0 || shape.has(.pointer) || shape.has(.option_type)
		|| shape.has(.result_type) || shape.has(.map_type) || shape.has(.array_type)
		|| type_name_id in visited {
		return false
	}
	normalized_id := t.normalize_type_alias(type_name_id)
	normalized_shape := source_type_shape(normalized_id)
	if normalized_id == 0 || normalized_shape.has(.pointer)
		|| normalized_shape.has(.option_type) || normalized_shape.has(.result_type)
		|| normalized_shape.has(.map_type) || normalized_shape.has(.array_type) {
		return false
	}
	if t.is_fixed_array_type(normalized_id) {
		return t.struct_defaults_need_lowering(fixed_array_elem_type(normalized_id), mut visited)
	}
	if normalized_id in visited { return false }
	visited[type_name_id] = true
	visited[normalized_id] = true
	info := t.lookup_struct_info(normalized_id) or { return false }
	syntax := source_type_syntax(normalized_id)
	for field in info.fields {
		if field.default_expr >= 0 {
			if syntax.generic_app_valid() && syntax.generic_app_args().len > 0 { return true }
			if t.struct_default_expr_needs_lowering_with_seen(field.default_expr, mut visited) {
				return true
			}
			continue
		}
		field_type := t.lookup_struct_field_type(normalized_id, field.name) or { field.typ }

		if t.struct_defaults_need_lowering(field_type, mut visited) { return true }
	}
	return false
}

// default_needs_scope reports whether a default of a struct of `module`, that `user_module` creates,
// can name types that a file of another module names differently, see collect_default_type_locks.
fn (t &Transformer) default_needs_scope(module string, user_module string) bool {
	return t.default_type_locks.len > 0 && !qualifies_names(module) && qualifies_names(user_module)
}

// lower_struct_default lowers the default `id` of a struct field in the module and file that wrote
// it, `t.cur_module` and `t.cur_file`. `user_module` is the module that creates the struct.
fn (mut t Transformer) lower_struct_default(id NodeId, field_type u32, enum_type u32, sum_type u32, user_module string) NodeId {
	node := t.node_value(id)
	if t.default_needs_scope(t.cur_module, user_module) {
		is_literal := node.kind in [.int_literal, .float_literal, .bool_literal, .char_literal,
			.string_literal]
		if !is_literal || !types.is_builtin_type_name_id(field_type) {
			return t.lift_struct_default(id, node, field_type)
		}
	}
	if node.kind == .enum_val && enum_type != 0 {
		return t.transform_enum_shorthand(id, node, enum_type)
	}
	if sum_type != 0 { return t.wrap_sum_value(id, sum_type) }
	return t.transform_expr_for_type(id, field_type)
}

// lift_struct_default makes a function of the main module that returns the default `id`, and returns
// a call of it. The names of the default have their own types there.
fn (mut t Transformer) lift_struct_default(id NodeId, node Node, field_type u32) NodeId {
	old_tc_file := t.tc.cur_file
	old_tc_module := t.tc.cur_module
	t.tc.cur_file = t.cur_file
	t.tc.cur_module = t.cur_module
	old_params := t.active_generic_params.clone()
	t.clear_node_type_memo()
	t.active_generic_params = []string{}
	// Other literals of the struct use the nodes of the declaration.
	value := t.clone_generic_node(id, []u32{})
	return_type := t.unshared_type_id(field_type)
	body := t.add_unary(value, Node{ kind: .return_stmt, pos: node.pos })
	literal := t.add_unary(body, Node{ kind: .fn_literal, typ: return_type, pos: node.pos })
	name := t.a.node(t.lift_fn_literal(literal, t.node_value(literal))).value
	t.clear_node_type_memo()
	t.active_generic_params = old_params
	t.tc.cur_file = old_tc_file
	t.tc.cur_module = old_tc_module
	return t.make_call_typed(name, []NodeId{}, t.lock_default_type(return_type))
}

// add_missing_struct_defaults lowers omitted defaults, including nested generic fields.
fn (mut t Transformer) add_missing_struct_defaults(id NodeId, node Node) NodeId {
	if node.source_value_id() == 0 { return id }
	info := t.lookup_struct_info(node.source_value_id()) or { return id }
	mut provided := map[string]bool{}
	mut field_ids := []NodeId{cap: node.children_count + info.fields.len}
	mut prelude := []NodeId{}
	t.drain_pending(mut prelude)
	for i in 0 .. node.children_count {
		child_id := t.child(node, i)
		child := t.node_value(child_id)
		if child.kind == .field_init {
			provided[child.value] = true
		}
		field_ids << child_id
	}
	mut missing_defaults := map[string]NodeId{}
	resolved_node_type := t.normalize_type_alias(node.source_value_id())
	// A union's members share their storage. Defaults of the other members
	// would be emitted after the provided one and overwrite it in C.
	if provided.len > 0
		&& (t.type_is_union(node.source_value_id()) || t.type_is_union(resolved_node_type)) {
		t.pending_stmts << prelude
		return id
	}
	syntax := source_type_syntax(resolved_node_type)
	mut lower_defaults := syntax.generic_app_valid() && syntax.generic_app_args().len > 0
	for field in info.fields {
		if field.name in provided { continue }
		if field.default_expr >= 0 {
			missing_defaults[field.name] = field.default_expr
			if t.struct_default_expr_needs_lowering(field.default_expr) {
				lower_defaults = true
			}
			continue
		}
		declared_type := t.lookup_struct_field_type(node.source_value_id(), field.name) or { field.typ }
		field_type := t.default_field_type(declared_type, info.module, t.cur_module)
		mut visited := map[u32]bool{}
		if t.struct_defaults_need_lowering(field_type, mut visited) {
			normalized_field_type := t.normalize_type_alias(field_type)

			missing_defaults[field.name] = if t.is_fixed_array_type(normalized_field_type) {
				t.make_fixed_array_init(normalized_field_type)
			} else {
				t.a.add_node(Node{
					kind:         .struct_init
					source_value: field_type
					typ:          field_type
					pos:          node.pos
				})
			}
			lower_defaults = true
		}
	}
	if missing_defaults.len == 0 {
		t.pending_stmts << prelude
		// The node passes through untouched, but downstream consumers (e.g.
		// the sum-wrap decision for `return SNull{}`) need its type text.
		if node.typ == 0 && node.source_value_id() != 0 {
			t.annotate(id, node.source_value_id())
		}
		return id
	}
	old_module := t.cur_module
	old_file := t.cur_file
	// Imported defaults must retain their declaration module while resolving consts, globals,
	// and function names. Cgen can emit ordinary defaults itself, but callable literals need
	// transform-time lowering into named functions before cgen sees them.
	imported_decl := qualifies_names(info.module)
		&& info.module != old_module
	mut has_missing_callable_default := false
	if imported_decl {
		for field in info.fields {
			if field.name in provided || field.default_expr < 0 { continue }
			default_node := t.node_value(field.default_expr)
			if default_node.kind in [.fn_literal, .lambda_expr] {
				has_missing_callable_default = true
				break
			}
		}
	}
	if imported_decl && !has_missing_callable_default && !lower_defaults {
		t.pending_stmts << prelude
		return id
	}
	decl_module := if info.module.len > 0 { info.module } else { 'main' }
	t.cur_module = decl_module
	// Field defaults are declaration-scope expressions. Caller locals with the same
	// name as an imported module (for example `seed`) must not turn module calls in a
	// reused default into receiver calls.
	saved_var_types := t.var_types.clone()
	saved_fn_value_locals := t.fn_value_locals.clone()
	saved_mut_param_values := t.mut_param_values.clone()
	saved_fixed_array_param_values := t.fixed_array_param_values.clone()
	saved_interface_var_concrete_types := t.interface_var_concrete_types.clone()
	saved_addr_lvalue_pointer_locals := t.addr_lvalue_pointer_locals.clone()
	saved_orm_initialized_fields := t.orm_initialized_fields.clone()
	saved_sql_query_data_aliases := t.sql_query_data_aliases.clone()
	t.reset_var_types()
	mut added := false
	for field in info.fields {
		if field.name !in missing_defaults { continue }
		t.cur_file = old_file
		field_type_id := t.lookup_struct_field_type(node.source_value_id(), field.name) or { field.typ }

		default_id := t.specialize_struct_default_expr(resolved_node_type, missing_defaults[field.name])
		default_node := t.node_value(default_id)
		t.cur_module = decl_module
		if field.default_expr < 0 && t.default_needs_scope(info.module, old_module) {
			// The caller creates this struct, which has a locked type, and its defaults in turn.
			t.cur_module = old_module
		} else if source_file := t.a.source_files[default_node.pos.id] {
			t.cur_file = source_file.name
		}
		if imported_decl && !lower_defaults && default_node.kind !in [
			.fn_literal,
			.lambda_expr,
		] {
			continue
		}
		enum_field_type := t.enum_type_name_for_expected(field_type_id, info.module)
		// A sum-type field default (e.g. `typ_expr Expr = EmptyExpr{}`) must be
		// wrapped into the sum, not emitted as the bare variant. wrap_sum_value
		// is a no-op when the value already is the sum type.
		sum_field_type := if t.is_sum_type_name(field_type_id) { field_type_id } else { u32(0) }
		new_val := t.lower_struct_default(default_id, field_type_id, enum_field_type, sum_field_type, old_module)
		t.drain_pending(mut prelude)
		set_type := t.default_field_type(field_type_id, info.module, old_module)
		field_ids << t.add_unary(new_val, Node{ kind: .field_init, value: field.name, typ: set_type })
		provided[field.name] = true
		added = true
	}
	t.restore_var_types(saved_var_types)
	t.fn_value_locals = saved_fn_value_locals.clone()
	t.mut_param_values = saved_mut_param_values.clone()
	t.fixed_array_param_values = saved_fixed_array_param_values.clone()
	t.interface_var_concrete_types = saved_interface_var_concrete_types.clone()
	t.addr_lvalue_pointer_locals = saved_addr_lvalue_pointer_locals.clone()
	t.orm_initialized_fields = saved_orm_initialized_fields.clone()
	t.sql_query_data_aliases = saved_sql_query_data_aliases.clone()
	t.cur_module = old_module
	t.cur_file = old_file
	if !added {
		t.pending_stmts << prelude
		// The node passes through untouched, but downstream consumers (e.g.
		// the sum-wrap decision for `return SNull{}`) need its type text.
		if node.typ == 0 && node.source_value_id() != 0 {
			t.annotate(id, node.source_value_id())
		}
		return id
	}
	start := t.a.children.len
	t.a.children << field_ids
	final_id := t.a.add_node(Node{
		kind:           .struct_init
		op:             node.op
		children_start: start
		children_count: flat.child_count(field_ids.len)
		pos:            node.pos
		value:          node.value
		source_value:   node.source_value
		typ:            (if node.typ != 0 {
			node.typ
		} else {
			node.source_value_id()
		})
	})
	t.pending_stmts << prelude
	return final_id
}

// lookup_struct_info resolves lookup struct info information for transform.
fn (t &Transformer) lookup_struct_info(name_id u32) ?StructInfo {
	name_syntax := source_type_syntax(name_id)
	// `main.Foo` is the explicit lock spelling for a program-module type (used so a
	// bare concrete generic argument is not rebased into a callee module with a
	// same-named type). Resolve it against the exact bare table key so it keeps its
	// own identity instead of being requalified into the active module.
	main_shape := source_type_shape(name_syntax.main_base())
	if flat.source_type_query(name_id).has(.main_prefix) && !main_shape.has(.dotted)
		&& !main_shape.has(.bracketed) {
		bare := name_syntax.main_base()
		// The bare table is first-wins across modules, so it can hold an imported
		// homonym: the explicit `main.` lock may only accept program-module entries.
		if info := t.structs[bare] {
			if info.module.len == 0 || info.module == 'main' { return info }
		}
	}
	// A bare spelling belongs to the file that wrote it: `import iam { Token }`
	// must select `iam.Token` even when another imported module declares a
	// same-named type, otherwise field defaults and aliases of the homonym leak
	// into the literal.
	// `Token{}` and the generic application `Token[int]{}` both have to resolve
	// their base through the writing file's imports; the candidate may also be a
	// type alias (`import iam { Alias }`, `type Alias = Real`).
	mut scoped_name := name_id
	if t.cur_file.len > 0 {
		lookup_id := if name_syntax.generic_app_valid() {
			name_syntax.generic_app_base()
		} else {
			name_id
		}
		if !is_dotted_type(lookup_id) {
			if resolved_id := t.selective_import_type_name_for_file(t.cur_file, lookup_id) {
				if name_syntax.generic_app_valid() {
					// Keep the arguments; the generic branch below specializes the
					// resolved base with them.
					scoped_name = flat.source_type_composition_two(.concat, resolved_id,
						name_syntax.generic_app_legacy_suffix())
				} else {
					if info := t.lookup_struct_info_direct(resolved_id) { return info }
					if alias_target_id := t.alias_target_type_preserving_main_lock(resolved_id) {
						if info := t.lookup_struct_info_direct(alias_target_id) {
							return info
						}
					}
				}
			}
		}
	}
	if alias_target_id := t.alias_target_type_preserving_main_lock(name_id) {
		if alias_target_id != name_id {
			if info := t.lookup_struct_info(alias_target_id) { return info }
		}
	}
	syntax := source_type_syntax(scoped_name)
	args := syntax.generic_app_args()
	if syntax.generic_app_valid() {
		if base_info := t.lookup_struct_info_direct(syntax.generic_app_base()) {
			params := t.generic_struct_param_names_for_base_id(syntax.generic_app_base())
			if params.len == args.len && params.len > 0 {
				mut fields := []FieldInfo{cap: base_info.fields.len}
				for field in base_info.fields {
					fields << FieldInfo{
						name:         field.name
						typ:          substitute_generic_type_text_with_params(field.typ, args,
							params)
						raw_typ:      substitute_generic_type_text_with_params(field.raw_typ, args,
							params)
						default_expr: field.default_expr
						is_embedded:  field.is_embedded
					}
				}
				return StructInfo{
					name:      name_id
					module:    base_info.module
					is_params: base_info.is_params
					is_c_anon: base_info.is_c_anon
					fields:    fields
				}
			}
		}
	}
	if info := t.lookup_struct_info_preferred(name_id) { return info }
	// Resolve a qualified import alias (`m.Config` -> `some.mod.Config`) before the
	// short-name fallback below, so a same-named local type cannot shadow the imported
	// one. `resolve_imported_type_name` only matches dotted alias names, so bare names
	// fall through to the direct lookup unchanged.
	if imported_id := t.resolve_imported_type_name(name_id) {
		if info := t.lookup_struct_info_direct(imported_id) { return info }
	}
	// Resolve a module-local alias before the bare short-name fallback. A local
	// `Context = C.sgl_context` must not inherit defaults from an imported
	// `gg.Context` that happens to own the global short-name entry.
	normalized_comparison_type_id_2 := t.normalize_type_alias(name_id)
	if normalized_comparison_type_id_2 != name_id {
		if info := t.lookup_struct_info_direct(normalized_comparison_type_id_2) { return info }
	}
	// A monomorphized generic instantiated from another module references the concrete
	// type by its bare name (`BoolConfig` from main, while transforming the declaring
	// module); the module-qualified lookup above misses those, so fall back to the
	// direct lookup, which tries the bare name too.
	if info := t.lookup_struct_info_direct(name_id) { return info }
	// Mark-used runs before transform and can prune a struct declaration whose value is
	// only observed through an interface box. The checker field table deliberately
	// survives that pruning, so use it as the authoritative fallback for structural
	// operations such as semantic equality.
	return t.lookup_checker_struct_info(name_id)
}

fn (t &Transformer) bare_struct_name_is_local_to_current_module(name_id u32) bool {
	return t.bare_struct_name_is_local_to_module(name_id, t.cur_module)
}

// bare_struct_name_is_local_to_module reports whether the bare spelling `name_id`
// names a struct declared in `module_name`.
fn (t &Transformer) bare_struct_name_is_local_to_module(name_id u32, module_name string) bool {
	if name_id == 0 || is_dotted_type(name_id) { return false }
	if qualifies_names(module_name) {
		qname := flat.source_type_composition_two(.qualified,
			source_type_id(module_name), name_id)
		return qname in t.structs || (!isnil(t.tc) && qname in t.tc.structs)
	}
	if info := t.structs[name_id] {
		return info.module.len == 0 || info.module in ['main', 'builtin']
	}
	if isnil(t.tc) || name_id !in t.tc.structs { return false }
	struct_module := t.tc.struct_modules[name_id] or { '' }
	return struct_module.len == 0 || struct_module in ['main', 'builtin']
}

// bare_sum_type_name_is_local_to_current_module is the sum type counterpart of
// bare_struct_name_is_local_to_current_module. The transformer also indexes imported
// sum types by their short name, so only the checker's table tells them apart.
fn (t &Transformer) bare_sum_type_name_is_local_to_current_module(name_id u32) bool {
	if name_id == 0 || is_dotted_type(name_id) || isnil(t.tc) { return false }
	if qualifies_names(t.cur_module) {
		return flat.source_type_composition_two(.qualified,
			source_type_id(t.cur_module), name_id) in t.tc.sum_types.ids
	}
	// The checker keys main and builtin declarations by their bare name only.
	return t.tc.sum_types.contains(name_id)
}

fn (t &Transformer) checker_struct_lookup_name(name_id u32) u32 {
	if isnil(t.tc) || name_id == 0 { return 0 }
	if name_id in t.tc.structs { return name_id }
	if is_dotted_type(name_id) {
		syntax := source_type_syntax(name_id)
		short_name := syntax.unqualified()
		module_name := source_type_name(syntax.qualifier())
		short_module := t.tc.struct_modules[short_name] or { '' }
		if short_name in t.tc.structs && short_module == module_name { return syntax.unqualified() }
		return 0
	}
	if qualifies_names(t.cur_module) {
		qualified_id := type_in_module(t.cur_module, name_id)
		if qualified_id in t.tc.structs { return qualified_id }
	}
	// A bare imported struct short name (e.g. `Vec2` from `import math.vec { Vec2 }`,
	// keyed `vec.Vec2`). The bare name survives only as a generic-params shadow, so
	// resolve it to the unique qualified struct whose short name matches. Without this
	// an operator/eq on the imported generic instance leaves a raw C struct binary op.
	return t.unique_qualified_struct_for_short(name_id) or { u32(0) }
}

// unique_qualified_struct_for_short resolves a bare struct short name to the unique
// module-qualified struct key that shares it (`Vec2` -> `vec.Vec2`), or none when
// absent or ambiguous. Scans the small generic-struct table.
fn (t &Transformer) unique_qualified_struct_for_short(name_id u32) ?u32 {
	if isnil(t.tc) || name_id == 0 || is_dotted_type(name_id) { return none }
	if t.struct_short_name_index_ready {
		qualified_id := t.struct_short_name_index.type_id(name_id) or { return none }
		if qualified_id != source_type_id(struct_short_name_ambiguous)
			&& !has_shape(qualified_id, .bracketed) {
			return qualified_id
		}
		return none
	}
	mut found := u32(0)
	for sname_source_id, _ in t.tc.structs {
		// Match a module-qualified struct whose short name equals `name`, excluding
		// generic instances (`vec.Vec2[int]`) — only the plain declaration counts.
		shape := source_type_shape(sname_source_id)
		if !shape.has(.dotted) || shape.has(.bracketed)
			|| unqualified_type(sname_source_id) != name_id {
			continue
		}
		if found != 0 && found != sname_source_id { return none }
		found = sname_source_id
	}
	if found != 0 { return found }
	return none
}

fn (t &Transformer) lookup_checker_struct_info(name_id u32) ?StructInfo {
	lookup_id := t.checker_struct_lookup_name(name_id)
	if lookup_id == 0 { return none }
	checker_fields := t.tc.structs[lookup_id] or { return none }
	mut fields := []FieldInfo{cap: checker_fields.len}
	for field in checker_fields {
		field_type := field.typ.source_type_id()
		fields << FieldInfo{
			name:        field.name
			typ:         field_type
			raw_typ:     field_type
			is_embedded: field.is_embed
		}
	}
	return StructInfo{
		name:   unqualified_type(lookup_id)
		module: t.tc.struct_modules[lookup_id] or { '' }
		fields: fields
	}
}

// struct_info_matches_qualifier reports whether `info` can be the struct that the
// qualified `name` (`mod.Type`, or an import alias of `mod`) refers to.
fn (t &Transformer) struct_info_matches_qualifier(info StructInfo, name_id u32) bool {
	qualifier := source_type_syntax(name_id).qualifier()
	if info.module.len == 0 || info.module == 'main' {
		return qualifier == source_type_id('main')
	}
	module_id := source_type_id(info.module)
	if qualifier == module_id || qualifier == unqualified_type(module_id) {
		return true
	}
	if imported_id := t.resolve_imported_type_name(name_id) {
		return source_type_syntax(imported_id).qualifier() == module_id
	}
	return false
}

fn (t &Transformer) resolve_imported_type_name(name_id u32) ?u32 {
	if isnil(t.tc) || !is_dotted_type(name_id)
		|| flat.source_type_query(name_id).has(.c_prefix) {
		return none
	}
	syntax := source_type_syntax(name_id)
	if syntax.first_dot_prefix() == 0 { return none }
	alias := source_type_name(syntax.first_dot_prefix())
	if mod := t.file_import_module(t.cur_file, alias) {
		if mod != alias {
			return flat.source_type_composition_two(.qualified, source_type_id(mod),
				syntax.first_dot_suffix())
		}
	}
	if mod := t.tc.imports[alias] {
		if mod != alias {
			return flat.source_type_composition_two(.qualified, source_type_id(mod),
				syntax.first_dot_suffix())
		}
	}
	return none
}

fn (t &Transformer) lookup_struct_info_preferred(name_id u32) ?StructInfo {
	if is_dotted_type(name_id) {
		if info := t.structs[name_id] { return info }
	} else if qualifies_names(t.cur_module) {
		qname := flat.source_type_composition_two(.qualified,
			source_type_id(t.cur_module), name_id)
		if info := t.structs[qname] { return info }
	} else if info := t.structs[name_id] {
		return info
	}
	return none
}

fn (t &Transformer) lookup_struct_info_direct(name_id u32) ?StructInfo {
	name := name_id
	if is_dotted_type(name_id) {
		if info := t.structs[name] { return info }
	} else if qualifies_names(t.cur_module) {
		qname := flat.source_type_composition_two(.qualified,
			source_type_id(t.cur_module), name_id)
		if info := t.structs[qname] { return info }
	}
	if info := t.structs[name] { return info }
	if is_dotted_type(name_id) {
		if info := t.structs[unqualified_type(name_id)] {
			// The bare table is first-wins across modules: its entry may be another
			// module's homonym, which must not answer for this qualified name.
			if t.struct_info_matches_qualifier(info, name_id) { return info }
		}
	} else if t.struct_short_name_index_ready {
		if qualified_type := t.struct_short_name_index.type_id(name) {
			if qualified_type != source_type_id(struct_short_name_ambiguous) {
				return t.structs[qualified_type]
			}
		}
	} else {
		mut matches := []StructInfo{}
		for qualified_id, info in t.structs {
			if is_dotted_type(qualified_id)
				&& unqualified_type(qualified_id) == name_id {
				matches << info
			}
		}
		if matches.len == 1 { return matches[0] }
	}
	return none
}

// struct_field_type supports struct field type handling for Transformer.
fn (t &Transformer) struct_field_type(info StructInfo, field_name string) ?u32 {
	field := info.field(field_name) or { return none }
	return field.typ
}

// embedded_field_for_promoted_field
// supports helper handling in transform.
fn (t &Transformer) embedded_field_for_promoted_field(info StructInfo, field_name string) ?FieldInfo {
	for field in info.fields {
		if !t.is_embedded_field(field) { continue }
		embedded_info := t.lookup_struct_info(field.typ) or { continue }
		if _ := t.struct_field_type(embedded_info, field_name) { return field }
	}
	return none
}

fn (t &Transformer) embedded_field_for_direct_selector(info StructInfo, field_name string) ?FieldInfo {
	field_name_id := source_type_id(field_name)
	for field in info.fields {
		if !t.is_embedded_field(field) { continue }
		if embedded_selector_matches(field_name_id, source_type_id(field.name))
			|| embedded_selector_matches(field_name_id, field.typ)
			|| embedded_selector_matches(field_name_id, field.raw_typ) {
			return field
		}
	}
	return none
}

fn embedded_selector_matches(field_name u32, embedded_name u32) bool {
	clean := pointer_base(transform_trimmed_type_id(embedded_name))
	if clean == 0 { return false }
	syntax := source_type_syntax(clean)
	if clean == field_name || syntax.unqualified() == field_name { return true }
	return syntax.generic_app_valid() && (syntax.generic_app_base() == field_name
		|| unqualified_type(syntax.generic_app_base()) == field_name)
}

// is_embedded_field reports whether is embedded field applies in transform.
fn (t &Transformer) is_embedded_field(field FieldInfo) bool {
	return field.is_embedded
}

fn field_decl_is_embedded(field Node) bool {
	meta := field.generic_params()
	// An embed with a default value (`Inner = Inner{...}`) is parsed as a field without a
	// type and without the embed marker; the checker treats it as an embed as well
	// (source_field_decl_is_embed).
	return (meta.len > 0 && meta[0].contains('e')) || field.typ == 0 || field.value.len == 0
}

// transform_assoc_expr transforms transform assoc expr data for transform.
fn (mut t Transformer) check_specialized_struct_field(field_id NodeId, value_id NodeId, lowered_id NodeId, field_name string, actual u32, expected u32) {
	if actual == 0 || expected == 0 || actual == expected || actual == flat.source_type_unknown
		|| t.generic_arg_is_unresolved(actual) || t.generic_arg_is_unresolved(expected)
		|| t.tc.expr_subtree_has_node_error(value_id) || t.tc.expr_subtree_has_node_error(lowered_id) {
		return
	}
	actual_type := t.tc.parse_type(actual)
	expected_type := t.tc.parse_type(expected)
	if actual_type !is types.Unknown && expected_type !is types.Unknown
		&& !t.tc.expr_compatible(value_id, actual_type, expected_type) {
		t.tc.record_transform_error(field_id, t.a.node(value_id).pos, 'cannot assign to field `${field_name}`: expected `${flat.source_type_name(expected)}`, not `${flat.source_type_name(actual)}`')
	}
}

fn (mut t Transformer) transform_assoc_expr(id NodeId, node Node) NodeId {
	if node.kind != .assoc || node.children_count == 0 { return id }
	base_id := t.first_child(node)
	base_node := t.node_value(base_id)
	mut base_type := u32(0)
	if base_node.kind == .ident {
		base_type = t.var_type(base_node.value)
		if base_type == 0 {
			base_type = t.raw_var_type(base_node.value)
		}
	}
	if base_type == 0 {
		base_type = t.node_type(base_id)
	}
	mut assoc_type := node.source_value_id()
	if checked_type := t.checker_expr_type_name(id) {
		if assoc_type == 0 || unqualified_type(checked_type) == unqualified_type(assoc_type) {
			assoc_type = checked_type
		}
	}
	if assoc_type == 0 {
		assoc_type = base_type
	}
	if is_pointer_type(assoc_type) {
		assoc_type = t.trim_pointer_type(assoc_type)
	}
	if _ := t.lookup_struct_info(assoc_type) {
		// use the explicit assoc type
	} else {
		mut clean_base_type := base_type
		if is_pointer_type(clean_base_type) {
			clean_base_type = t.trim_pointer_type(clean_base_type)
		}
		if _ := t.lookup_struct_info(clean_base_type) {
			assoc_type = clean_base_type
		}
	}
	mut field_types := map[string]u32{}
	mut assoc_module := ''
	if info := t.lookup_struct_info(assoc_type) {
		assoc_module = info.module
		for field in info.fields {
			field_types[field.name] = t.lookup_struct_field_type(assoc_type, field.name) or { field.typ }
		}
	}

	// The checker asks for a copy of the base when it must stay where it is (-autofree
	// copying a variable that its owner still uses and frees).
	// `n = T{...n, k: 1}` for a `mut n` keeps the fields that it does not set.
	clone_base := (!is_pointer_type(base_type) || int(id) != t.self_update_assoc_node_id)
		&& t.borrowed_projection_clone_required(base_id, t.trim_pointer_type(base_type))
	cleanup_base := clone_base || (!isnil(t.tc) && t.tc.autofree_mode && !t.cur_fn_manualfree
		&& (t.tc.ownership_assoc_base_moves_value(base_id) || t.assoc_base_is_new_value(base_id)))
	// The assignment target itself is the base: its fields can be updated in
	// place instead of copying the whole struct into a temporary.
	inplace_target := if int(id) == t.inplace_assoc_node_id && t.inplace_assoc_target.len > 0
		&& t.expr_key(base_id) == t.inplace_assoc_target {
		t.inplace_assoc_target
	} else {
		''
	}
	inplace := inplace_target.len > 0
	mut drop_fields := map[string]bool{}
	if clone_base {
		// Every replaced field of the copy is owned by the copy alone.
		for i in 1 .. node.children_count {
			field := t.a.child_node(node, i)
			field_type := field_types[field.value] or { u32(0) }
			if is_field_init(field) && field_type != 0
				&& t.compiler_default_clone_type_needs_work(field_type) {
				drop_fields[field.value] = true
			}
		}
	} else if cleanup_base {
		// Decide which old fields survive in a replacement before lowering mutates the source AST.
		base_key := t.expr_key(base_id)
		for i in 1 .. node.children_count {
			field := t.a.child_node(node, i)
			field_type := field_types[field.value] or { u32(0) }
			if !is_field_init(field) || field_type == 0
				|| !t.tc.ownership_type_requires_destruction(t.tc.parse_type(field_type)) {
				continue
			}
			replaces_string := t.tc.parse_type(field_type) is types.String
			mut retained := false
			for j in 1 .. node.children_count {
				replacement := t.a.child_node(node, j)
				if is_field_init(replacement) && !(replaces_string
					&& t.assoc_replacement_is_new_string(t.first_child(replacement)))
					&& t.assoc_replacement_retains_field(t.first_child(replacement),
						'${base_key}.${field.value}') {
					retained = true
					break
				}
			}
			if !retained {
				drop_fields[field.value] = true
			}
		}
	}
	tmp_name := if inplace { inplace_target } else { t.new_temp('assoc') }
	outer_pending := t.take_pending()

	mut prelude := []NodeId{}
	mut replacements := []NodeId{}
	transformed_base := t.transform_expr(base_id)
	transformed_base_type := t.node_type(transformed_base)
	validate_fields := node.flags & flat.node_flag_specialized_struct_init != 0 && !isnil(t.tc)
	if validate_fields {
		t.tc.check_specialized_struct_init(id, node, node.source_value_id(), transformed_base_type)
	}
	if !isnil(t.tc) && transformed_base_type != 0 {
		concrete_base := t.tc.parse_type(t.normalize_type_alias(transformed_base_type))
		if types.unwrap_all_pointers(concrete_base) is types.Struct {
			// A smartcast can turn an interface or sum source into a concrete pointer.
			// Copy that value instead of keeping the original wrapper's declared type.
			base_type = transformed_base_type
		}
	}
	transformed_base_type_shape := source_type_shape(transformed_base_type)
	base_is_loaded_pointer_value := base_node.kind == .ident
		&& t.pointer_value_rvalues[base_node.value]
	base := if is_pointer_type(base_type) && transformed_base_type_shape.has(.pointer)
		&& !base_is_loaded_pointer_value {
		value := t.make_prefix(.mul, transformed_base)
		value_type := t.trim_pointer_type(base_type)
		t.annotate(value, value_type)
		if clone_base && !inplace {
			t.clone_borrowed_projection(base_id, value, value_type)
		} else {
			value
		}
	} else if clone_base {
		t.clone_borrowed_projection(base_id, transformed_base, base_type)
	} else {
		transformed_base
	}
	t.drain_pending(mut prelude)
	if inplace {
		// The target already holds the base value; only the overrides are written.
	} else if init_base := t.assoc_mapped_base_init(base, base_type, assoc_type, mut prelude) {
		// A cross-type spread can leave target fields uninitialized until their overrides.
		// Only a same-type moved base owns every field that can be replaced below.
		drop_fields.clear()
		// Every target field is copied or supplied explicitly. Do not evaluate
		// defaults that the following assignments would overwrite.
		prelude << t.make_staging_value_decl(tmp_name, assoc_type)
		init := t.node_value(init_base)
		for i in 0 .. init.children_count {
			field := t.a.child_node(init, i)
			prelude << t.make_assign(t.make_selector(t.make_ident(tmp_name), field.value, field.typ),
				t.first_child(field))
		}
	} else {
		prelude << t.make_decl_assign_typed(tmp_name, base, assoc_type)
	}

	for i in 1 .. node.children_count {
		field_id := t.child(node, i)
		field := t.node_value(field_id)
		if !is_field_init(field) { continue }
		value_id := t.first_child(field)
		value_node := t.node_value(value_id)
		field_type_id := field_types[field.value] or { u32(0) }
		field_type_shape := source_type_shape(field_type_id)
		if value_node.kind == .array_literal && t.is_fixed_array_type(field_type_id) {
			t.annotate(value_id, field_type_id)
		}
		value_type := t.node_type(value_id)

		enum_field_type := t.enum_type_name_for_expected(field_type_id, assoc_module)
		sum_field_type := t.struct_field_sum_type(field_type_id, assoc_module)

		fixed_to_dynamic := field_type_shape.has(.array_type) && t.is_fixed_array_type(value_type)
		mut value := if value_node.kind == .enum_val && enum_field_type != 0 {
			t.transform_enum_shorthand(value_id, value_node, enum_field_type)
		} else if fixed_to_dynamic {
			t.fixed_array_value_to_field_array(value_id, value_type, field_type_id)
		} else if sum_field_type != 0 {
			t.wrap_sum_value(value_id, sum_field_type)
		} else if field_type_id != 0 {
			t.transform_expr_for_type(value_id, field_type_id)
		} else {
			t.transform_expr(value_id)
		}
		if validate_fields {
			actual := t.specialized_expr_type_name(value)
			t.check_specialized_struct_field(field_id, value_id, value, field.value, actual,
				field_type_id)
		}
		if field_type_id != 0 && !fixed_to_dynamic {
			value = t.clone_borrowed_storage_projection(value_id, value, field_type_id)
		}
		t.drain_pending(mut prelude)
		lvalue := t.make_selector(t.make_ident(tmp_name), field.value, field_type_id)
		if cleanup_base {
			// A later field can still read an old field, or exit through an or-block.
			// Finish every replacement before destroying or overwriting any old value.
			value_name := t.new_temp('assoc_field')
			prelude << t.make_decl_assign_typed(value_name, value, field_type_id)
			if drop_fields[field.value] {
				replacements << t.make_call_stmt('drop_owned', [lvalue])
			}
			replacements << t.make_assign_without_ownership_drop(lvalue, t.make_ident(value_name))
		} else if inplace {
			// Hoist every replacement before writing any field, so a later value
			// still reads the target and its fields as they were before the update.
			value_name := t.new_temp('assoc_field')
			prelude << t.make_decl_assign_typed(value_name, value, field_type_id)
			replacements << t.make_assign(lvalue, t.make_ident(value_name))
		} else {
			prelude << t.make_assign(lvalue, value)
		}
	}
	prelude << replacements
	if !isnil(t.tc) && t.tc.autofree_mode && !t.cur_fn_manualfree {
		guard := t.tc.ownership_assoc_guard(base_id)
		if guard > 0 {
			prelude << t.make_named_assign('__assoc_guard_${guard}', t.make_int_literal(int(base_id) + 1))
		}
	}
	if inplace {
		t.inplace_assoc_used = true
	}

	t.pending_stmts = outer_pending
	t.pending_stmts << prelude
	return t.make_ident_typed(tmp_name, assoc_type)
}

// assoc_base_is_new_value is true for a base that is the result of a call, as in `...f()` and
// `...f()!`, if the caller owns the result. Only the update has it, so it frees the fields that it
// replaces.
fn (mut t Transformer) assoc_base_is_new_value(id NodeId) bool {
	if !t.valid_node_id(id) { return false }
	node := t.node_value(id)
	if (node.kind == .paren && node.children_count == 1)
		|| (node.kind == .or_expr && node.value in ['!', '?'] && node.children_count > 0) {
		return t.assoc_base_is_new_value(t.first_child(node))
	}
	return node.kind == .call
		&& t.tc.ownership_temporary_call_is_fresh(id, t.autofree_generic_return_spec(id, false))
		&& t.tc.ownership_call_result_source_args(id).len == 0
}

// assoc_replacement_is_new_string is true for a value that reads strings, but keeps none of them:
// a concatenation, or a call whose result has no part of an argument.
fn (mut t Transformer) assoc_replacement_is_new_string(id NodeId) bool {
	if !t.valid_node_id(id) || !t.tc.autofree_mode || t.cur_fn_manualfree { return false }
	node := t.node_value(id)
	if (node.kind == .paren && node.children_count == 1)
		|| (node.kind == .or_expr && node.value in ['!', '?'] && node.children_count > 0) {
		return t.assoc_replacement_is_new_string(t.first_child(node))
	}
	if node.kind == .infix && node.op == .plus {
		return t.tc.parse_type(t.node_type(id)) is types.String
	}
	return node.kind == .call
		&& t.tc.ownership_temporary_call_is_fresh(id, t.autofree_generic_return_spec(id, false))
		&& t.tc.ownership_call_result_source_args(id).len == 0
}

// assoc_replacement_retains_field keeps storage that a replacement can reuse, including
// transfers nested in conditionals and aggregate literals. A proven independent copy ends
// the search, so reading an old field to compute a fresh value does not retain the old owner.
fn (t &Transformer) assoc_replacement_retains_field(id NodeId, field_key string) bool {
	if !t.valid_node_id(id) { return false }
	if t.borrowed_projection_clone_required(id, t.node_type(id))
		|| t.autofree_call_returns_fresh_owned(id) {
		return false
	}
	node := t.node_value(id)
	if node.kind in [.string_literal, .string_interp] { return false }
	// String concatenation copies its operands into a fresh buffer, so reading
	// an old field there does not retain its storage.
	if node.kind == .infix && node.op == .plus && t.node_type(id) == flat.source_type_string {
		return false
	}
	key := t.expr_key(id)
	if key.len > 0 {
		return key == field_key || key.starts_with(field_key + '.')
			|| key.starts_with(field_key + '[') || field_key.starts_with(key + '.')
			|| field_key.starts_with(key + '[')
	}
	for i in 0 .. node.children_count {
		if t.assoc_replacement_retains_field(t.child(node, i), field_key) { return true }
	}
	return false
}

fn (mut t Transformer) assoc_mapped_base_init(base NodeId, base_type_id u32, assoc_type_id u32, mut prelude []NodeId) ?NodeId {
	source_type := t.trim_pointer_type(base_type_id)
	if source_type == 0 || assoc_type_id == u32(0)
		|| t.normalize_type_alias(source_type) == t.normalize_type_alias(assoc_type_id) {
		return none
	}
	target_info := t.lookup_struct_info(assoc_type_id) or { return none }
	source_info := t.lookup_struct_info(source_type) or { return none }
	if target_info.name == source_info.name { return none }
	mut source_fields := map[string]FieldInfo{}
	for field in source_info.fields {
		source_fields[field.name] = field
	}
	source_name := t.new_temp('assoc_src')
	prelude << t.make_decl_assign_typed(source_name, base, source_type)
	mut field_ids := []NodeId{}
	for field in target_info.fields {
		source_field := source_fields[field.name] or { continue }
		target_type := t.lookup_struct_field_type(assoc_type_id, field.name) or { field.typ }

		source_field_type := t.lookup_struct_field_type(source_type, source_field.name) or {
			source_field.typ
		}

		if t.normalize_type_alias(target_type) != t.normalize_type_alias(source_field_type) {
			continue
		}
		value := t.make_selector(t.make_ident(source_name), source_field.name, source_field_type)
		field_ids << t.make_named_field_init(field.name, value, target_type)
	}
	return t.add_with_children(field_ids, Node{ kind: .struct_init, source_value: assoc_type_id, typ: assoc_type_id })
}

// transform_amp_assoc_expr_for_type supports transform_amp_assoc_expr_for_type handling.
fn (mut t Transformer) transform_amp_assoc_expr_for_type(_id NodeId, node Node, target_type_id u32) ?NodeId {
	if node.kind != .prefix || node.op != .amp || node.children_count != 1 { return none }
	child_id := t.first_child(node)
	child := t.node_value(child_id)
	if child.kind != .assoc { return none }
	value := t.transform_assoc_expr(child_id, child)
	mut value_type := t.node_type(value)
	if value_type == 0 {
		value_type = t.node_type(child_id)
	}
	if is_pointer_type(value_type) {
		value_type = t.trim_pointer_type(value_type)
	}
	if value_type == 0 { return none }
	dup := t.make_memdup_call_for_type(t.make_prefix(.amp, value), value_type)
	mut ptr_type := target_type_id
	if ptr_type == 0 {
		ptr_type = node.typ
	}
	if !is_pointer_type(ptr_type) {
		ptr_type = pointer_to(value_type)
	}
	cast := t.cast_to(ptr_type, dup)
	t.annotate(cast, ptr_type)
	return cast
}

// struct_field_sum_type supports struct field sum type handling for Transformer.
fn (t &Transformer) struct_field_sum_type(field_type_id u32, owner_module string) u32 {
	if source_type_syntax(field_type_id).contains_union() {
		if sum_name_id := t.sum_type_for_union_text(field_type_id, owner_module) {
			return sum_name_id
		}
	}
	shape := source_type_shape(field_type_id)
	if shape.has(.array_type) || shape.has(.map_type)
		|| t.is_fixed_array_type(field_type_id) {
		return 0
	}
	if t.is_sum_type_name(field_type_id) { return field_type_id }
	if field_type_id == u32(0) || shape.has(.dotted) || owner_module == '' { return 0 }
	qname := type_in_module(owner_module, field_type_id)
	if t.sum_types.contains(qname) { return qname }
	return 0
}

fn (t &Transformer) sum_type_for_union_text(field_type_id u32, owner_module string) ?u32 {
	raw_variants := source_type_syntax(field_type_id).union_parts()
	if raw_variants.len < 2 { return none }
	mut variants := []u32{cap: raw_variants.len}
	for raw in raw_variants {
		variants << t.normalize_sum_variant_type(raw, owner_module, [])
	}
	for sum_name_id, sum_variants in t.sum_types.ids {
		if owner_module != '' && is_dotted_type(sum_name_id)
			&& source_type_syntax(sum_name_id).qualifier() != source_type_id(owner_module) {
			continue
		}
		if sum_variants.len != variants.len { continue }
		mut matched := true
		for variant in variants {
			mut found := false
			for sum_variant in sum_variants {
				if t.union_variant_text_matches(sum_variant, variant) {
					found = true
					break
				}
			}
			if !found {
				matched = false
				break
			}
		}
		if matched { return sum_name_id }
	}
	return none
}

fn (t &Transformer) union_variant_text_matches(a u32, b u32) bool {
	if t.variant_names_match(a, b) { return true }
	if t.is_fixed_array_type(a) && t.is_fixed_array_type(b) {
		return t.resolved_fixed_array_canonical_type(a) == t.resolved_fixed_array_canonical_type(b)
	}
	return false
}

// fixed_array_value_to_array converts fixed array value to array data for transform.
fn (mut t Transformer) fixed_array_value_to_array(value_id NodeId, fixed_type_id u32, array_type_id u32) NodeId {
	return t.fixed_array_data_to_array(t.transform_expr(value_id), fixed_type_id, array_type_id)
}

// fixed_array_value_to_owned_array converts a fixed-array value whose dynamic destination
// takes ownership. A borrowed projection keeps its fixed source alive, so clone its elements
// directly into the dynamic array instead of cloning and dropping a shallow converted array.
fn (mut t Transformer) fixed_array_value_to_owned_array(value_id NodeId, fixed_type_id u32, array_type_id u32) NodeId {
	if isnil(t.tc) || !t.tc.ownership_expr_is_borrowed_projection(value_id) {
		return t.fixed_array_value_to_array(value_id, fixed_type_id, array_type_id)
	}
	elem_type := fixed_array_elem_type(fixed_type_id)
	len_expr := t.make_fixed_array_len_expr(fixed_type_id)
	source := t.stable_transformed_expr_for_reuse(t.transform_expr(value_id), fixed_type_id,
		'borrowed_fixed_array_source')
	out_name := t.new_temp('borrowed_fixed_array')
	idx_name := t.new_temp('borrowed_fixed_array_idx')
	t.pending_stmts << t.make_decl_assign_typed(out_name, t.make_array_new_call(elem_type,
		t.make_int_literal(0), len_expr), array_type_id)
	init := t.make_decl_assign_typed(idx_name, t.make_int_literal(0), flat.source_type_int)
	cond := t.make_infix(.lt, t.make_ident(idx_name), len_expr)
	post := t.make_increment(idx_name)
	source_elem := t.make_index(source, t.make_ident(idx_name), elem_type)
	pending_start := t.pending_stmts.len
	cloned_elem := t.make_compiler_default_clone_value(source_elem, elem_type, true)
	mut body := t.take_pending_since(pending_start)
	value_name := t.new_temp('borrowed_fixed_array_value')
	body << t.make_decl_assign_typed(value_name, cloned_elem, elem_type)
	body << t.make_call_stmt('array_push', [
		t.make_prefix(.amp, t.make_ident(out_name)),
		t.make_prefix(.amp, t.make_ident(value_name)),
	])
	t.pending_stmts << t.make_for_stmt(init, cond, post, body, Node{
		flags: flat.node_flag_skip_ownership_drops
	})
	return t.make_ident_typed(out_name, array_type_id)
}

// fixed_array_value_to_field_array converts the fixed array value of a field initializer
// to the field's dynamic array type. Elements stored differently, such as the `Item` values
// of a `[2]Item` used for a `[]Named` field, are converted one by one, as for an argument;
// the other fixed arrays are copied as they are.
fn (mut t Transformer) fixed_array_value_to_field_array(value_id NodeId, fixed_type_id u32, array_type_id u32) NodeId {
	if converted := t.transform_array_value_for_dynamic_target(value_id, array_type_id) {
		return converted
	}
	return t.fixed_array_value_to_owned_array(value_id, fixed_type_id, array_type_id)
}

fn (mut t Transformer) fixed_array_value_to_array_no_alloc(value_id NodeId, fixed_type_id u32, array_type_id u32) NodeId {
	return t.fixed_array_data_to_array_no_alloc(t.transform_expr(value_id), fixed_type_id, array_type_id)
}

fn (mut t Transformer) fixed_array_data_to_array_no_alloc(data_id NodeId, fixed_type_id u32, array_type_id u32) NodeId {
	elem_type := fixed_array_elem_type(fixed_type_id)
	len_expr := t.make_fixed_array_len_expr(fixed_type_id)
	t.mark_fn_used('new_array_from_c_array_no_alloc')
	return t.make_array_storage_call('new_array_from_c_array_no_alloc', [
		len_expr,
		len_expr,
		t.make_sizeof_type(elem_type),
		data_id,
	], array_type_id)
}

fn (mut t Transformer) fixed_array_data_to_array(data_id NodeId, fixed_type_id u32, array_type_id u32) NodeId {
	elem_type := fixed_array_elem_type(fixed_type_id)
	len_expr := t.make_fixed_array_len_expr(fixed_type_id)
	return t.make_array_storage_call('new_array_from_c_array', [
		len_expr,
		len_expr,
		t.make_sizeof_type(elem_type),
		data_id,
	], array_type_id)
}

// transform_array_init_expr transforms .array_init nodes (e.g. `[]int{len: n}`).
// Recursively transforms any child expressions (len, cap, init values).
fn (mut t Transformer) transform_array_init_expr(id NodeId, node Node) NodeId {
	if flat.packed_element(node.value_text()) != '' { return id }
	if fixed := t.transform_fixed_array_init_expr(node) { return fixed }
	lowered := t.lower_array_init_to_runtime(id, node)
	if lowered != id { return lowered }
	if node.children_count == 0 { return id }
	mut new_children := []NodeId{cap: node.children_count}
	for i in 0 .. node.children_count {
		child_id := t.child(node, i)
		new_children << t.transform_expr(child_id)
	}
	if t.rewrite_children_in_place(id, new_children) { return id }
	start := t.a.children.len
	t.a.children << new_children
	return t.rebuild_expr(node, .array_init, node.typ, start, node.children_count)
}

// transform_map_init_expr transforms .map_init nodes.
// Recursively transforms all child key/value expressions.
fn (mut t Transformer) transform_map_init_expr(id NodeId, node Node) NodeId {
	raw_type := (if node.source_value_id() != 0 {
		t.written_type_name(id, node.source_value_id())
	} else if node.typ != 0 {
		node.typ
	} else {
		t.node_type(id)
	})
	map_type_id := t.normalize_type_alias(raw_type)
	if t.is_optional_type_name(map_type_id) && node.children_count == 0 {
		if source_type_shape(t.optional_base_type(map_type_id)).has(.map_type) {
			return t.make_optional_none(t.qualify_optional_type(map_type_id))
		}
	}
	if is_map_type(map_type_id) {
		mut map_node := node
		map_node.set_source_value_id(map_type_id)
		map_node.typ = map_type_id
		return t.lower_map_init_to_runtime(id, map_node)
	}
	if node.children_count == 0 { return id }
	mut new_children := []NodeId{cap: node.children_count}
	for i in 0 .. node.children_count {
		child_id := t.child(node, i)
		new_children << t.transform_expr(child_id)
	}
	if t.rewrite_children_in_place(id, new_children) { return id }
	start := t.a.children.len
	t.a.children << new_children
	return t.rebuild_expr(node, .map_init, node.typ, start, node.children_count)
}

fn (t &Transformer) resolve_imported_symbol_name(name string) ?string {
	if isnil(t.tc) || !name.contains('.') || name.starts_with('C.') { return none }
	dot := name.index_u8(`.`)
	if dot <= 0 { return none }
	alias := name[..dot]
	if mod := t.file_import_module(t.cur_file, alias) {
		if mod != alias { return mod + name[dot..] }
	}
	if mod := t.tc.imports[alias] {
		if mod != alias { return mod + name[dot..] }
	}
	return none
}
