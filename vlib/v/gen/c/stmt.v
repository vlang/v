module c

import os
import strings
import v.flat
import v.gen.c.naming { sum_field_name }
import v.types { unalias_type }
import v.util

const cgen_message_error_source_type = flat.source_type_id('MessageError')
const cgen_builtin_message_error_source_type = flat.source_type_id('builtin.MessageError')

const direct_optional_forward_return_value = '__direct_optional_forward'
const optional_success_return_value = '__optional_success_return'
const transformed_return_value_prefix = '__transformed_return:'
const transformed_direct_optional_forward_value_prefix = '__transformed_direct_optional_forward:'
const ownership_propagation_sync_expr_value = '__v_ownership_propagation_sync'
const propagation_return_value = '__v_propagation_return'
const pending_loop_label_marker = '__v_pending_loop_label:'
const skip_scope_drops_block_value = '__v_skip_scope_drops'
const comptime_for_iteration_block_value = '__v_comptime_for_iteration'
const prefix_scope_drops_block_value = '__v_prefix_scope_drops'
const shared_scope_drops_block_value = '__v_shared_scope_drops'
const no_scope_drops_block_value = '__v_no_scope_drops'
// An `or` body annotated by the transformer with the scope-drop slots the checker
// recorded for it, and an empty block that only consumes that many slots.
const or_scope_slots_block_prefix = '__v_or_scope_slots:'
const consume_scope_drops_block_prefix = '__v_consume_scope_drops:'

struct CInlineAsmIO {
	constraint string
	expr       string
	alias      string
}

struct CInlineAsmBlock {
	arch          string
	is_goto       bool
	is_volatile   bool
	is_raw        bool
	is_intel      bool
	templates     []string
	output        []CInlineAsmIO
	input         []CInlineAsmIO
	clobbered     []string
	labels        []string
	section_count int
}

// gen_map_value_expr emits a map value while preserving the payload boundary of
// shared struct fields. Shared fields are pointers to lock wrappers in C; map
// runtime helpers need the wrapper's `.val`, while lock lowering still needs
// the wrapper itself.
fn (mut g FlatGen) gen_map_value_expr(id flat.NodeId) {
	if int(id) >= 0 && int(id) < g.a.nodes.len {
		node := g.a.nodes[int(id)]
		if node.kind == .paren && node.children_count > 0 {
			g.write('(')
			g.gen_map_value_expr(g.a.child(&node, 0))
			g.write(')')
			return
		}
		if node.kind == .selector && node.children_count > 0 {
			base_id := g.a.child(&node, 0)
			base_type := g.usable_expr_type(base_id)
			if g.gen_shared_field_value_selector(base_id, base_type, node.value, node.op) {
				return
			}
		}
	}
	g.gen_expr(id)
}

fn gen_map_index_lvalue(mut g FlatGen, node flat.Node, base_id flat.NodeId, map_type types.Map, base_is_pointer bool) {
	c_key := g.map_key_temp_c_type(map_type.key_type)
	c_val := g.tc.c_type(map_type.value_type)
	if unalias_type(map_type.value_type) is types.Map {
		map_tmp := g.tmp_name()
		key_tmp := g.tmp_name()
		value_tmp := g.tmp_name()
		g.write('(*({ map* ${map_tmp} = ')
		if !base_is_pointer {
			g.write('&')
		}
		g.gen_map_value_expr(base_id)
		g.write('; void* ${key_tmp} = &(${c_key}[]){')
		g.gen_expr(g.a.child(&node, 1))
		g.write('}; void* ${value_tmp} = map__get_check(${map_tmp}, ${key_tmp}); if (!${value_tmp}) { ${value_tmp} = map__get_or_set(${map_tmp}, ${key_tmp}, ')
		g.gen_default_value_addr_for_type(map_type.value_type)
		g.write('); } (${c_val}*)${value_tmp}; }))')
		return
	}
	g.write('(*(${c_val}*)map__get_or_set(')
	if !base_is_pointer {
		g.write('&')
	}
	g.gen_map_value_expr(base_id)
	g.write(', &(${c_key}[]){')
	g.gen_expr(g.a.child(&node, 1))
	g.write('}, ')
	g.gen_default_value_addr_for_type(map_type.value_type)
	g.write('))')
}

fn (g &FlatGen) is_map_entry_lvalue(id flat.NodeId) bool {
	if int(id) < 0 || int(id) >= g.a.nodes.len {
		return false
	}
	node := g.a.nodes[int(id)]
	if node.kind in [.paren, .selector] && node.children_count > 0 {
		return g.is_map_entry_lvalue(g.a.child(&node, 0))
	}
	if _ := g.lowered_map_get_lvalue_cast(id) {
		return true
	}
	if node.kind != .index || node.children_count == 0 {
		return false
	}
	base_id := g.a.child(&node, 0)
	base_type := map_str_clean_type(g.usable_expr_type(base_id))
	return base_type is types.Map
}

// gen_lowered_map_get_postfix_lvalue restores the writable map slot after an index read was
// lowered before its enclosing postfix expression. `map__get_or_set` also preserves `m[k]++`
// semantics for a missing key, instead of incrementing the temporary zero value.
fn (mut g FlatGen) gen_lowered_map_get_postfix_lvalue(id flat.NodeId) bool {
	cast := g.lowered_map_get_lvalue_cast(id) or { return false }
	call := g.a.child_node(&cast, 0)
	ct := g.cast_c_type(g.tc.parse_type(cast.source_value_id()))
	g.write('(*(${ct})map__get_or_set(')
	for i in 1 .. call.children_count {
		if i > 1 {
			g.write(', ')
		}
		g.gen_expr(g.a.child(call, i))
	}
	g.write('))')
	return true
}

fn (g &FlatGen) lowered_map_get_lvalue_cast(id flat.NodeId) ?flat.Node {
	if int(id) < 0 || int(id) >= g.a.nodes.len {
		return none
	}
	deref := g.a.nodes[int(id)]
	if deref.kind != .prefix || deref.op != .mul || deref.children_count != 1 {
		return none
	}
	cast_id := g.a.child(&deref, 0)
	cast := g.a.nodes[int(cast_id)]
	if cast.kind != .cast_expr || cast.children_count != 1 || cast.source_value_id() == 0 {
		return none
	}
	call_id := g.a.child(&cast, 0)
	call := g.a.nodes[int(call_id)]
	if call.kind != .call || call.children_count != 4 {
		return none
	}
	callee := g.a.child_node(&call, 0)
	if callee.kind != .ident || callee.value != 'map__get' {
		return none
	}
	return cast
}

// gen_expr_lvalue emits expr lvalue output for c.
fn gen_expr_lvalue(mut g FlatGen, id flat.NodeId) {
	if g.gen_lowered_map_get_postfix_lvalue(id) {
		return
	}
	node := g.a.nodes[int(id)]
	if node.kind == .ident && g.current_param_is_mut_pointer(node.value) {
		g.gen_mut_pointer_slot_expr(id)
		return
	}
	if node.kind == .paren && node.children_count > 0 {
		g.write('(')
		gen_expr_lvalue(mut g, g.a.child(&node, 0))
		g.write(')')
		return
	}
	if node.kind == .selector && node.children_count > 0 {
		base_id := g.a.child(&node, 0)
		if g.gen_erased_sum_pointer_selector(node, base_id, g.usable_expr_type(base_id), true) {
			return
		}
		if g.is_map_entry_lvalue(base_id) {
			gen_expr_lvalue(mut g, base_id)
			base_type := g.usable_expr_type(base_id)
			mut field_owner := *base_type
			mut is_ptr := base_type is types.Pointer
				|| unalias_type(base_type) is types.Pointer
			if embedded_path := g.embedded_field_path_for_promoted_selector(base_type, node.value) {
				for embedded in embedded_path {
					op := if is_ptr { '->' } else { '.' }
					g.write('${op}${g.cname(embedded.name)}')
					field_owner = embedded.typ
					is_ptr = embedded.typ is types.Pointer
						|| unalias_type(embedded.typ) is types.Pointer
				}
			}
			op := if is_ptr { '->' } else { '.' }
			g.write('${op}${g.field_c_name(field_owner, node.value)}')
			// A `shared` field stores a lock wrapper; its value is the wrapper's `val`,
			// as for a field of any other struct value (`m[k].values.mutate()`).
			owner := cgen_unalias_type(types.unwrap_pointer(field_owner))
			if owner is types.Struct {
				if _ := g.shared_field_info(owner.source_type_id(), node.value) {
					g.write('->val')
				}
			}
			return
		}
	}
	if node.kind == .index {
		base_id := g.a.child(&node, 0)
		base_type := g.usable_expr_type(base_id)
		clean_base_type := map_str_clean_type(base_type)
		if clean_base_type is types.Map {
			gen_map_index_lvalue(mut g, node, base_id, clean_base_type, base_type is types.Pointer)
			return
		}
		base := g.a.nodes[int(base_id)]
		if base.kind == .prefix && base.op == .mul && base.children_count > 0 {
			child_id := g.a.child(&base, 0)
			child := g.a.nodes[int(child_id)]
			if child.kind == .ident && g.current_param_is_mut(child.value) {
				// A source `mut p &T` parameter has pointer-slot ABI (`T**`),
				// while a plain `mut value T` parameter has `T*` ABI.
				// The transformed lvalue base is `*p` in both cases.
				if g.current_param_is_mut_pointer(child.value) {
					g.write('(*')
					g.gen_mut_pointer_slot_expr(child_id)
					g.write(')')
				} else {
					g.gen_expr(child_id)
				}
				g.write('[')
				g.gen_expr(g.a.child(&node, 1))
				g.write(']')
				return
			}
		}
		if base_type is types.Pointer {
			_, fixed_is_ptr, _ := fixed_array_index_info(base_type)
			if fixed_is_ptr {
				g.write('(*')
				g.gen_expr(base_id)
				g.write(')[')
				g.gen_expr(g.a.child(&node, 1))
				g.write(']')
				return
			}
		}
		if base_type is types.Pointer && base_type.base_type !is types.Array {
			g.write('(')
			g.gen_expr(base_id)
			g.write(')[')
			g.gen_expr(g.a.child(&node, 1))
			g.write(']')
			return
		}
	}
	g.gen_expr(id)
}

fn (g &FlatGen) shared_array_payload_lvalue(id flat.NodeId) ?string {
	if int(id) < 0 || int(id) >= g.a.nodes.len {
		return none
	}
	node := g.a.nodes[int(id)]
	if node.kind == .paren && node.children_count > 0 {
		return g.shared_array_payload_lvalue(g.a.child(&node, 0))
	}
	if node.kind == .ident && g.local_storage_is_shared(node.value) {
		return '${g.shared_storage_ident_c_name(node.value)}->val'
	}
	return none
}

fn (mut g FlatGen) gen_array_push_target(lhs_id flat.NodeId, lhs_is_ptr bool) {
	if target := g.shared_array_payload_lvalue(lhs_id) {
		g.write('&${target}')
		return
	}
	if !lhs_is_ptr {
		g.write('&')
	}
	gen_expr_lvalue(mut g, lhs_id)
}

fn (mut g FlatGen) gen_split_array_append_expr_stmt(node flat.Node) bool {
	if node.kind != .infix || node.op != .pipe || node.children_count < 2 {
		return false
	}
	append_id := g.a.child(&node, 0)
	append := g.a.nodes[int(append_id)]
	if append.kind != .infix || append.op != .left_shift || append.children_count < 2 {
		return false
	}
	lhs_id := g.a.child(&append, 0)
	lhs_arr_type := types.unwrap_pointer(g.tc.resolve_type(lhs_id))
	lhs_arr := array_like_type(lhs_arr_type) or { return false }
	lhs_is_ptr := g.tc.resolve_type(lhs_id) is types.Pointer
	c_elem := g.tc.c_type(lhs_arr.elem_type)
	g.write('array_push(')
	g.gen_array_push_target(lhs_id, lhs_is_ptr)
	g.write(', &(${c_elem}[]){(')
	g.gen_expr(g.a.child(&append, 1))
	g.write(' ${g.op_str(node.op)} ')
	g.gen_expr(g.a.child(&node, 1))
	g.writeln(')});')
	return true
}

fn (g &FlatGen) array_push_rhs_is_sum_variant_value(rhs_id flat.NodeId, elem_type &types.Type) bool {
	sum_name_id := if elem_type is types.SumType {
		elem_type.source_type_id()
	} else if elem_type is types.Alias && elem_type.base_type is types.SumType {
		elem_type.source_type_id()
	} else {
		return false
	}
	candidate_id := g.array_push_rhs_variant_candidate(rhs_id)
	if candidate_id == 0 {
		return false
	}
	if _ := g.tc.sum_variant_type_for_pattern(sum_name_id, candidate_id) {
		return true
	}
	return false
}

fn (mut g FlatGen) gen_array_push_one_stmt(lhs_id flat.NodeId, rhs_id flat.NodeId, elem_type types.Type) {
	lhs_is_ptr := g.tc.resolve_type(lhs_id) is types.Pointer
	amp := if lhs_is_ptr { '' } else { '&' }
	c_elem := g.tc.c_type(elem_type)
	g.write('array_push(${amp}')
	gen_expr_lvalue(mut g, lhs_id)
	g.write(', &(${c_elem}[]){')
	g.gen_expr_with_expected_type(rhs_id, elem_type)
	g.writeln('});')
}

fn (g &FlatGen) array_push_rhs_variant_candidate(rhs_id flat.NodeId) u32 {
	if int(rhs_id) < 0 || int(rhs_id) >= g.a.nodes.len {
		return flat.source_type_id('')
	}
	node := g.a.nodes[int(rhs_id)]
	if node.kind in [.paren, .expr_stmt] && node.children_count > 0 {
		return g.array_push_rhs_variant_candidate(g.a.child(&node, 0))
	}
	if node.kind in [.cast_expr, .struct_init, .as_expr, .assoc] && node.source_value_id() != 0 {
		return node.source_value_id()
	}
	if node.kind == .call && node.children_count > 0 {
		return g.array_push_type_arg_id(g.a.child(&node, 0))
	}
	if node.kind == .ident {
		typ := g.tc.resolve_type(rhs_id)
		if typ is types.Alias {
			return typ.source_type_id()
		}
	}
	return flat.source_type_id('')
}

fn (g &FlatGen) array_push_type_arg_id(id flat.NodeId) u32 {
	if int(id) < 0 || int(id) >= g.a.nodes.len {
		return 0
	}
	node := g.a.nodes[int(id)]
	match node.kind {
		.ident {
			if flat.source_type_shape(node.typ).has(.map_type) {
				return node.typ
			}
			return node.source_value_id()
		}
		.selector {
			if node.children_count == 0 {
				return node.source_value_id()
			}
			base := g.array_push_type_arg_id(g.a.child(&node, 0))
			if base == 0 {
				return node.source_value_id()
			}
			return flat.source_type_composition_two(.qualified, base, node.source_value_id())
		}
		.index {
			if node.children_count < 2 || node.value == 'range' {
				return 0
			}
			base := g.array_push_type_arg_id(g.a.child(&node, 0))
			if base == 0 {
				return 0
			}
			mut parts := [base]
			for i in 1 .. node.children_count {
				arg := g.array_push_type_arg_id(g.a.child(&node, i))
				if arg == 0 {
					return 0
				}
				parts << arg
			}
			return flat.source_type_composition(.generic, parts)
		}
		.prefix {
			if node.children_count == 0 {
				return 0
			}
			child := g.array_push_type_arg_id(g.a.child(&node, 0))
			if child == 0 {
				return 0
			}
			if node.op == .amp {
				return flat.source_type_composition_one(.pointer, child)
			}
			return child
		}
		else {
			return 0
		}
	}
}

fn (mut g FlatGen) gen_lock_mutex_addr(lock_id flat.NodeId) {
	if storage := g.shared_interface_storage_expr(lock_id) {
		g.write('(uintptr_t)(${storage}->mtx_ptr ? ${storage}->mtx_ptr : &${storage}->mtx)')
		return
	}
	lock_node := g.a.nodes[int(lock_id)]
	if lock_node.kind == .ident && g.local_storage_is_shared(lock_node.value) {
		g.write('(uintptr_t)&')
		g.write(g.shared_storage_ident_c_name(lock_node.value))
		g.write('->mtx')
		return
	}
	g.write('(uintptr_t)&')
	if !g.gen_shared_storage_expr(lock_id) {
		g.gen_expr(lock_id)
	}
	g.write('->mtx')
}

fn (mut g FlatGen) gen_sort_lock_mutexes(mutexes_var string, lock_count int) {
	if lock_count < 2 {
		return
	}
	if lock_count == 2 {
		g.writeln('if (${mutexes_var}[0] > ${mutexes_var}[1]) {')
		g.indent++
		g.writeln('uintptr_t ${mutexes_var}_tmp = ${mutexes_var}[0];')
		g.writeln('${mutexes_var}[0] = ${mutexes_var}[1];')
		g.writeln('${mutexes_var}[1] = ${mutexes_var}_tmp;')
		g.indent--
		g.writeln('}')
		return
	}
	g.writeln('for (int ${mutexes_var}_i = 1; ${mutexes_var}_i < ${lock_count}; ${mutexes_var}_i++) {')
	g.indent++
	g.writeln('uintptr_t ${mutexes_var}_key = ${mutexes_var}[${mutexes_var}_i];')
	g.writeln('int ${mutexes_var}_j = ${mutexes_var}_i - 1;')
	g.writeln('while (${mutexes_var}_j >= 0 && ${mutexes_var}[${mutexes_var}_j] > ${mutexes_var}_key) {')
	g.indent++
	g.writeln('${mutexes_var}[${mutexes_var}_j + 1] = ${mutexes_var}[${mutexes_var}_j];')
	g.writeln('${mutexes_var}_j--;')
	g.indent--
	g.writeln('}')
	g.writeln('${mutexes_var}[${mutexes_var}_j + 1] = ${mutexes_var}_key;')
	g.indent--
	g.writeln('}')
}

fn (mut g FlatGen) gen_lock_enter(scope_id int, node flat.Node) ?ActiveLock {
	lock_count := int(node.children_count) - 1
	if lock_count <= 0 {
		return none
	}
	if node.value.starts_with('lock_modes:') {
		modes := node.value[11..]
		mutexes_var := g.tmp_name()
		modes_var := g.tmp_name()
		g.writeln('uintptr_t ${mutexes_var}[${lock_count}];')
		g.writeln('unsigned char ${modes_var}[${lock_count}];')
		for i in 0 .. lock_count {
			lock_id := g.a.child(&node, i)
			mode := if i < modes.len && modes[i] == `r` { 1 } else { 0 }
			g.write('${mutexes_var}[${i}] = ')
			g.gen_lock_mutex_addr(lock_id)
			g.writeln(';')
			g.writeln('${modes_var}[${i}] = ${mode};')
		}
		g.writeln('for (int ${mutexes_var}_i = 1; ${mutexes_var}_i < ${lock_count}; ${mutexes_var}_i++) {')
		g.indent++
		g.writeln('uintptr_t ${mutexes_var}_key = ${mutexes_var}[${mutexes_var}_i];')
		g.writeln('unsigned char ${modes_var}_key = ${modes_var}[${mutexes_var}_i];')
		g.writeln('int ${mutexes_var}_j = ${mutexes_var}_i - 1;')
		g.writeln('while (${mutexes_var}_j >= 0 && ${mutexes_var}[${mutexes_var}_j] > ${mutexes_var}_key) {')
		g.indent++
		g.writeln('${mutexes_var}[${mutexes_var}_j + 1] = ${mutexes_var}[${mutexes_var}_j];')
		g.writeln('${modes_var}[${mutexes_var}_j + 1] = ${modes_var}[${mutexes_var}_j];')
		g.writeln('${mutexes_var}_j--;')
		g.indent--
		g.writeln('}')
		g.writeln('${mutexes_var}[${mutexes_var}_j + 1] = ${mutexes_var}_key;')
		g.writeln('${modes_var}[${mutexes_var}_j + 1] = ${modes_var}_key;')
		g.indent--
		g.writeln('}')
		g.writeln('for (int ${mutexes_var}_i = ${lock_count - 2}; ${mutexes_var}_i >= 0; ${mutexes_var}_i--) {')
		g.indent++
		g.writeln('if (${mutexes_var}[${mutexes_var}_i] == ${mutexes_var}[${mutexes_var}_i + 1] && ${modes_var}[${mutexes_var}_i + 1] == 0) ${modes_var}[${mutexes_var}_i] = 0;')
		g.indent--
		g.writeln('}')
		g.writeln('for (int ${mutexes_var}_i = 0; ${mutexes_var}_i < ${lock_count}; ${mutexes_var}_i++) {')
		g.indent++
		g.writeln('if (${mutexes_var}_i > 0 && ${mutexes_var}[${mutexes_var}_i] == ${mutexes_var}[${mutexes_var}_i - 1]) continue;')
		g.writeln('if (${modes_var}[${mutexes_var}_i]) sync__RwMutex__rlock((sync__RwMutex*)${mutexes_var}[${mutexes_var}_i]); else sync__RwMutex__lock((sync__RwMutex*)${mutexes_var}[${mutexes_var}_i]);')
		g.indent--
		g.writeln('}')
		return ActiveLock{
			mutexes_var: mutexes_var
			modes_var:   modes_var
			lock_count:  lock_count
			unlock_fn:   ''
			scope_id:    scope_id
			loop_depth:  g.loop_depth
			defer_depth: g.defers.len
		}
	}
	lock_fn := if node.value == 'rlock' { 'sync__RwMutex__rlock' } else { 'sync__RwMutex__lock' }
	unlock_fn := if node.value == 'rlock' {
		'sync__RwMutex__runlock'
	} else {
		'sync__RwMutex__unlock'
	}
	mutexes_var := g.tmp_name()
	g.writeln('uintptr_t ${mutexes_var}[${lock_count}];')
	for i in 0 .. lock_count {
		lock_id := g.a.child(&node, i)
		g.write('${mutexes_var}[${i}] = ')
		g.gen_lock_mutex_addr(lock_id)
		g.writeln(';')
	}
	g.gen_sort_lock_mutexes(mutexes_var, lock_count)
	g.writeln('for (int ${mutexes_var}_i = 0; ${mutexes_var}_i < ${lock_count}; ${mutexes_var}_i++) {')
	g.indent++
	g.writeln('if (${mutexes_var}_i > 0 && ${mutexes_var}[${mutexes_var}_i] == ${mutexes_var}[${mutexes_var}_i - 1]) continue;')
	g.writeln('${lock_fn}((sync__RwMutex*)${mutexes_var}[${mutexes_var}_i]);')
	g.indent--
	g.writeln('}')
	return ActiveLock{
		mutexes_var: mutexes_var
		lock_count:  lock_count
		unlock_fn:   unlock_fn
		scope_id:    scope_id
		loop_depth:  g.loop_depth
		defer_depth: g.defers.len
	}
}

fn (mut g FlatGen) gen_lock_leave(active ActiveLock) {
	if active.lock_count <= 0 {
		return
	}
	if active.modes_var.len > 0 {
		g.writeln('for (int ${active.mutexes_var}_i = ${active.lock_count - 1}; ${active.mutexes_var}_i >= 0; ${active.mutexes_var}_i--) {')
		g.indent++
		g.writeln('if (${active.mutexes_var}_i > 0 && ${active.mutexes_var}[${active.mutexes_var}_i] == ${active.mutexes_var}[${active.mutexes_var}_i - 1]) continue;')
		g.writeln('if (${active.modes_var}[${active.mutexes_var}_i]) sync__RwMutex__runlock((sync__RwMutex*)${active.mutexes_var}[${active.mutexes_var}_i]); else sync__RwMutex__unlock((sync__RwMutex*)${active.mutexes_var}[${active.mutexes_var}_i]);')
		g.indent--
		g.writeln('}')
		return
	}
	if active.lock_count == 1 {
		g.writeln('${active.unlock_fn}((sync__RwMutex*)${active.mutexes_var}[0]);')
		return
	}
	g.writeln('for (int ${active.mutexes_var}_i = ${active.lock_count - 1}; ${active.mutexes_var}_i >= 0; ${active.mutexes_var}_i--) {')
	g.indent++
	g.writeln('if (${active.mutexes_var}_i > 0 && ${active.mutexes_var}[${active.mutexes_var}_i] == ${active.mutexes_var}[${active.mutexes_var}_i - 1]) continue;')
	g.writeln('${active.unlock_fn}((sync__RwMutex*)${active.mutexes_var}[${active.mutexes_var}_i]);')
	g.indent--
	g.writeln('}')
}

fn (mut g FlatGen) gen_lock_scope_cleanup(active ActiveLock, defer_end int) int {
	mut defer_start := active.defer_depth
	if defer_start < 0 {
		defer_start = 0
	}
	if defer_start > defer_end {
		defer_start = defer_end
	}
	g.gen_defers_range(defer_start, defer_end)
	g.gen_lock_leave(active)
	return defer_start
}

fn (mut g FlatGen) gen_active_lock_leaves() {
	mut i := g.active_locks.len - 1
	for i >= 0 {
		g.gen_lock_leave(g.active_locks[i])
		i--
	}
}

fn (g &FlatGen) branch_target_loop_depth(label string) int {
	if label.len == 0 {
		return g.loop_depth
	}
	return g.loop_label_depths[label] or { g.loop_depth }
}

fn (mut g FlatGen) gen_loop_control_copybacks(label string) {
	target_depth := g.branch_target_loop_depth(label)
	for i := g.loop_control_copybacks.len - 1; i >= 0; i-- {
		copyback := g.loop_control_copybacks[i]
		if copyback.loop_depth >= target_depth {
			g.writeln(copyback.stmt)
		}
	}
}

// gen_loop_early_exit_cleanups releases the temporaries of the loops that a
// labelled break or continue leaves. It runs after the defers and drops of the
// exit, which can still read a loop value that refers to a temporary. A continue
// keeps the target loop alive for its next iteration, and an unlabelled break
// reaches the statement after the loop, so both keep the target loop's own
// temporaries. A labelled break jumps past that statement, so it releases them too.
fn (mut g FlatGen) gen_loop_early_exit_cleanups(label string, is_break bool) {
	target_depth := g.branch_target_loop_depth(label)
	for i := g.loop_early_exit_cleanups.len - 1; i >= 0; i-- {
		cleanup := g.loop_early_exit_cleanups[i]
		if cleanup.loop_depth > target_depth
			|| (is_break && label.len > 0 && cleanup.loop_depth == target_depth) {
			g.writeln(cleanup.stmt)
		}
	}
}

// gen_all_loop_early_exit_cleanups releases every loop temporary still live in
// the function, for a return or an error propagation.
fn (mut g FlatGen) gen_all_loop_early_exit_cleanups() {
	for i := g.loop_early_exit_cleanups.len - 1; i >= 0; i-- {
		g.writeln(g.loop_early_exit_cleanups[i].stmt)
	}
}

fn (mut g FlatGen) gen_return_loop_control_copybacks() {
	for i := g.loop_control_copybacks.len - 1; i >= 0; i-- {
		g.writeln(g.loop_control_copybacks[i].stmt)
	}
}

fn (mut g FlatGen) gen_return_expr_loop_control_copybacks() {
	if g.loop_control_copybacks.len == 0 {
		return
	}
	// Fixed-array map iteration values are local copies. Flush them before
	// evaluating return expressions that can read the backing map; return cleanup
	// emits them again after expression evaluation for mutations inside the return.
	g.gen_return_loop_control_copybacks()
}

fn (mut g FlatGen) gen_branch_lock_cleanup(label string) int {
	target_depth := g.branch_target_loop_depth(label)
	mut defer_end := g.defers.len
	mut i := g.active_locks.len - 1
	for i >= 0 {
		active := g.active_locks[i]
		if active.loop_depth >= target_depth {
			defer_end = g.gen_lock_scope_cleanup(active, defer_end)
		}
		i--
	}
	return defer_end
}

fn (g &FlatGen) branch_target_loop_defer_start(label string) int {
	if label.len > 0 {
		return g.loop_label_defer_starts[label] or { g.defers.len }
	}
	if g.loop_defer_starts.len > 0 {
		return g.loop_defer_starts.last()
	}
	return g.defers.len
}

fn (mut g FlatGen) gen_loop_control_defers(label string, defer_end int) {
	g.gen_defers_range(g.branch_target_loop_defer_start(label), defer_end)
}

fn (mut g FlatGen) take_loop_control_ownership_drops() []types.OwnershipDropEntry {
	if g.ownership_slots_paused {
		return []types.OwnershipDropEntry{}
	}
	fn_name := ownership_cleanup_fn_name(g.tc.cur_module, g.cur_fn_name)
	entries := if g.comptime_for_iteration_depth > 0 {
		[]types.OwnershipDropEntry{}
	} else {
		g.tc.ownership_drop_entries_at_loop_control(fn_name, g.cur_fn_source_file, g.ownership_loop_control_index)
	}
	g.ownership_loop_control_index++
	return entries
}

fn (mut g FlatGen) gen_loop_control_cleanup(label string, defer_end int) {
	mut entries := g.take_loop_control_ownership_drops()
	if !g.tc.autofree_mode {
		g.gen_loop_control_defers(label, defer_end)
		g.gen_ownership_drops(entries)
		return
	}
	target_defer_start := g.branch_target_loop_defer_start(label)
	mut current_defer_end := defer_end
	mut current_scope := g.tc.cur_scope
	mut scope_idx := g.scope_defer_starts.len - 1
	for scope_idx >= 0 && current_scope != unsafe { nil } {
		scope_defer_start := g.scope_defer_starts[scope_idx]
		range_start := if scope_defer_start > target_defer_start {
			scope_defer_start
		} else {
			target_defer_start
		}
		g.gen_defers_range(range_start, current_defer_end)
		current_defer_end = range_start
		mut remaining := []types.OwnershipDropEntry{cap: entries.len}
		for entry in entries {
			owner := g.tc.cur_scope.lookup_owner_id(flat.source_type_id(entry.name)) or {
				remaining << entry
				continue
			}
			if owner.belongs_to_scope(current_scope) {
				g.gen_ownership_drops([entry])
			} else {
				remaining << entry
			}
		}
		entries = remaining.clone()
		if current_defer_end <= target_defer_start && entries.len == 0 {
			break
		}
		current_scope = current_scope.parent
		scope_idx--
	}
	g.gen_defers_range(target_defer_start, current_defer_end)
	g.gen_ownership_drops(entries)
}

// The fused cost walk records calls and function defers in traversal order.
// Unplanned functions and labels inside lock scopes use the recursive walk.
struct FnPreludePlan {
mut:
	ready bool
	start int
	end   int
}

fn (g &FlatGen) fn_prelude_scan(node flat.Node, plan FnPreludePlan) FnPreludeScan {
	if !plan.ready {
		return g.collect_fn_prelude_scan(node)
	}
	mut scan := FnPreludeScan{}
	for i in plan.start .. plan.end {
		id := g.fn_prelude_nodes[i]
		candidate := g.a.nodes[int(id)]
		if candidate.kind == .defer_stmt {
			scan.defer_ids << id
		} else {
			g.collect_prelude_call(candidate, mut scan)
		}
	}
	return scan
}

struct FnPreludeScan {
mut:
	defer_ids              []flat.NodeId
	lock_scopes            []int
	goto_label_lock_scopes map[string][]int
	c_fn_calls             map[string]bool
}

fn new_fn_prelude_scan() FnPreludeScan {
	return FnPreludeScan{
		defer_ids:              []flat.NodeId{}
		lock_scopes:            []int{}
		goto_label_lock_scopes: map[string][]int{}
		c_fn_calls:             map[string]bool{}
	}
}

fn (g &FlatGen) collect_fn_prelude_scan(node flat.Node) FnPreludeScan {
	mut scan := new_fn_prelude_scan()
	start := node.children_start
	end := start + int(node.children_count)
	if start >= 0 && end <= g.a.children.len {
		for i in start .. end {
			// The child range is checked above; avoid per-child bounds checks in this hot walk.
			g.collect_prelude_scan_from(unsafe { g.a.children[i] }, mut scan, true)
		}
	}
	return scan
}

fn (g &FlatGen) collect_top_level_prelude_scan(stmts []TopLevelStmt) FnPreludeScan {
	mut scan := new_fn_prelude_scan()
	for stmt in stmts {
		g.collect_prelude_scan_from(stmt.id, mut scan, true)
	}
	return scan
}

@[inline]
fn (g &FlatGen) collect_prelude_scan_from(id flat.NodeId, mut scan FnPreludeScan, collect_defers bool) {
	if int(id) < 0 || int(id) >= g.a.nodes.len {
		return
	}
	// This traversal only records prelude facts and never grows the AST.
	node := unsafe { &g.a.nodes[int(id)] }
	if node.children_count == 0 && node.kind !in [.defer_stmt, .lock_expr, .label_stmt] {
		return
	}
	g.collect_prelude_scan_node(id, node, mut scan, collect_defers)
}

fn (g &FlatGen) collect_prelude_call(node &flat.Node, mut scan FnPreludeScan) {
	callee := g.a.child_node(node, 0)
	if callee.kind == .ident && callee.value.starts_with('C.') {
		scan.c_fn_calls[g.cname(callee.value)] = true
	} else if callee.kind == .selector && callee.children_count > 0 {
		base := g.a.child_node(callee, 0)
		if (base.kind == .ident && base.value == 'C')
			|| (base.kind == .empty && ('C.${callee.value}' in g.tc.fn_ret_types
				|| 'C.${callee.value}' in g.tc.fn_param_types)) {
			scan.c_fn_calls[g.cname('C.${callee.value}')] = true
		}
	}
}

@[direct_array_access]
fn (g &FlatGen) collect_prelude_scan_node(id flat.NodeId, node &flat.Node, mut scan FnPreludeScan, collect_defers bool) {
	mut child_collect_defers := collect_defers
	if collect_defers
		&& (node.kind == .fn_decl || node.kind == .c_fn_decl || node.kind == .fn_literal) {
		child_collect_defers = false
	}
	if collect_defers && node.kind == .defer_stmt && node.value == 'function' {
		scan.defer_ids << id
		child_collect_defers = false
	}
	mut pushed_lock := false
	if node.kind == .lock_expr {
		scan.lock_scopes << int(id)
		pushed_lock = true
	}
	if node.kind == .label_stmt && node.value.len > 0 {
		scan.goto_label_lock_scopes[node.value] = scan.lock_scopes.clone()
	}
	if collect_defers && node.kind == .call && node.children_count > 0 {
		g.collect_prelude_call(node, mut scan)
	}
	start := node.children_start
	end := start + int(node.children_count)
	// The walk never grows the AST, so its arrays can be read through local headers
	// instead of being reloaded through `g.a` after every scan update.
	children := g.a.children
	if start >= 0 && end <= children.len {
		nodes := g.a.nodes
		for i in start .. end {
			// The child range is checked above; avoid per-child bounds checks in this hot walk.
			child_id := int(children[i])
			if child_id < 0 || child_id >= nodes.len {
				continue
			}
			child := unsafe { &nodes[child_id] }
			if child.children_count == 0
				&& child.kind !in [.defer_stmt, .lock_expr, .label_stmt] {
				continue
			}
			g.collect_prelude_scan_node(flat.NodeId(child_id), child, mut scan, child_collect_defers)
		}
	}
	if pushed_lock {
		scan.lock_scopes.delete_last()
	}
}

fn (g &FlatGen) active_lock_scope_ids() []int {
	mut scopes := []int{cap: g.active_locks.len}
	for active in g.active_locks {
		scopes << active.scope_id
	}
	return scopes
}

fn (g &FlatGen) goto_target_lock_scopes(label string) []int {
	if label.len == 0 {
		return g.active_lock_scope_ids()
	}
	return g.goto_label_lock_scopes[label] or { []int{} }
}

fn (g &FlatGen) asm_goto_targets_stay_in_lock_scope(labels []string) bool {
	active_scopes := g.active_lock_scope_ids()
	for label in labels {
		target_scopes := g.goto_target_lock_scopes(label)
		if target_scopes.len != active_scopes.len {
			return false
		}
		for i, target_scope in target_scopes {
			if active_scopes[i] != target_scope {
				return false
			}
		}
	}
	return true
}

fn (mut g FlatGen) gen_goto_lock_leaves(label string) bool {
	target_scopes := g.goto_target_lock_scopes(label)
	active_scopes := g.active_lock_scope_ids()
	for i, target_scope in target_scopes {
		if i >= active_scopes.len || active_scopes[i] != target_scope {
			g.writeln('#error goto into a different lock scope is not supported')
			return false
		}
	}
	mut i := g.active_locks.len - 1
	mut defer_end := g.defers.len
	for i >= 0 {
		if i >= target_scopes.len {
			defer_end = g.gen_lock_scope_cleanup(g.active_locks[i], defer_end)
		}
		i--
	}
	return true
}

fn (mut g FlatGen) gen_return_cleanup() {
	was_contract_return := g.in_contract_return_cleanup
	g.in_contract_return_cleanup = true
	defer {
		g.in_contract_return_cleanup = was_contract_return
	}
	g.gen_return_loop_control_copybacks()
	g.gen_fn_exit_lock_leaves_and_defers(false)
	g.gen_profile_fn_exit()
	g.gen_current_return_ownership_drops()
	// Defers and drops can still read a loop value that refers to a loop temporary.
	g.gen_all_loop_early_exit_cleanups()
}

// gen_fn_exit_lock_leaves_and_defers emits what leaving the function from inside its
// `lock`/`rlock` blocks needs: each active lock is released after the defers declared
// inside it, then the remaining defers run.
fn (mut g FlatGen) gen_fn_exit_lock_leaves_and_defers(assert_failure bool) {
	mut defer_end := g.defers.len
	mut i := g.active_locks.len - 1
	for i >= 0 {
		defer_end = g.gen_lock_scope_cleanup(g.active_locks[i], defer_end)
		i--
	}
	g.gen_all_defers_range(0, defer_end, assert_failure)
}

fn (mut g FlatGen) gen_return_cleanup_with_result(tmp string) {
	old_tmp := g.defer_return_tmp_var
	g.defer_return_tmp_var = tmp
	g.gen_return_cleanup()
	g.defer_return_tmp_var = old_tmp
}

fn (mut g FlatGen) gen_current_return_ownership_drops() {
	g.gen_ownership_drops(g.cur_return_drops)
}

// take_return_ownership_drops_for_node answers from the node-keyed list, but still takes
// the positional one to keep its counter in step. A lowering that adds or removes a
// return shifts every later positional index; the node id does not move.
fn (mut g FlatGen) take_return_ownership_drops_for_node(id flat.NodeId) []types.OwnershipDropEntry {
	fn_name := ownership_cleanup_fn_name(g.tc.cur_module, g.cur_fn_name)
	positional := g.take_return_ownership_drops()
	if g.tc.ownership_has_return_node(fn_name, g.cur_fn_source_file, id) {
		return g.take_return_node_ownership_drops(int(id).str())
	}
	return positional
}

fn (mut g FlatGen) take_return_ownership_drops() []types.OwnershipDropEntry {
	fn_name := ownership_cleanup_fn_name(g.tc.cur_module, g.cur_fn_name)
	entries := if g.comptime_for_iteration_depth > 0 {
		[]types.OwnershipDropEntry{}
	} else {
		g.tc.ownership_drop_entries_at_return(fn_name, g.cur_fn_source_file, g.ownership_return_index)
	}
	g.ownership_return_index++
	return entries
}

// transformed_return_source returns the source node of a return that the transformer made: its
// id, and for a copy of a match branch body the patterns that it was copied for (`12;1`).
fn transformed_return_source(value string) ?string {
	prefix := if value.starts_with(transformed_return_value_prefix) {
		transformed_return_value_prefix
	} else if value.starts_with(transformed_direct_optional_forward_value_prefix) {
		transformed_direct_optional_forward_value_prefix
	} else {
		return none
	}
	text := value[prefix.len..]
	if text.len == 0 {
		return none
	}
	return text
}

fn transformed_return_source_id(value string) ?flat.NodeId {
	source := transformed_return_source(value)?
	return flat.NodeId(source.all_before(';').int())
}

fn return_node_is_direct_optional_forward(value string) bool {
	return value == direct_optional_forward_return_value
		|| value.starts_with(transformed_direct_optional_forward_value_prefix)
}

fn (mut g FlatGen) take_return_node_ownership_drops(source string) []types.OwnershipDropEntry {
	fn_name := ownership_cleanup_fn_name(g.tc.cur_module, g.cur_fn_name)
	return g.tc.ownership_drop_entries_at_return_node(fn_name, g.cur_fn_source_file, source)
}

fn (mut g FlatGen) take_transformed_return_ownership_drops(source string) []types.OwnershipDropEntry {
	if source !in g.ownership_seen_return_sources {
		g.ownership_seen_return_sources[source] = true
		g.ownership_return_index++
	}
	return g.take_return_node_ownership_drops(source)
}

// OwnershipRecordIndexes are the indexes of the next ownership records of a function.
struct OwnershipRecordIndexes {
	ret          int
	propagation  int
	loop_control int
	iteration    int
	scope        int
}

fn (g &FlatGen) ownership_record_indexes() OwnershipRecordIndexes {
	return OwnershipRecordIndexes{
		ret:          g.ownership_return_index
		propagation:  g.ownership_propagation_index
		loop_control: g.ownership_loop_control_index
		iteration:    g.ownership_loop_iteration_index
		scope:        g.ownership_scope_index
	}
}

fn (mut g FlatGen) set_ownership_record_indexes(indexes OwnershipRecordIndexes) {
	g.ownership_return_index = indexes.ret
	g.ownership_propagation_index = indexes.propagation
	g.ownership_loop_control_index = indexes.loop_control
	g.ownership_loop_iteration_index = indexes.iteration
	g.ownership_scope_index = indexes.scope
}

// begin_comptime_for_iteration starts an iteration of an unrolled `$for`. The checker
// records no drops for the `!`, `return`, loops and scopes of a `$for` body (it checks
// the body at most once, but cgen emits it once per member; see
// TypeChecker.comptime_for_body_depth). The iteration uses no records, and the code
// after it continues at the same record.
// It returns the record indexes to restore, or none for another block.
fn (mut g FlatGen) begin_comptime_for_iteration(value string) ?OwnershipRecordIndexes {
	if value != comptime_for_iteration_block_value {
		return none
	}
	g.comptime_for_iteration_depth++
	return g.ownership_record_indexes()
}

fn (mut g FlatGen) end_comptime_for_iteration(start ?OwnershipRecordIndexes) {
	if indexes := start {
		g.comptime_for_iteration_depth--
		g.set_ownership_record_indexes(indexes)
	}
}

fn (mut g FlatGen) gen_propagation_return_cleanup() {
	entries := g.take_propagation_ownership_drops()
	old_drops := g.cur_return_drops.clone()
	g.cur_return_drops = entries
	g.gen_return_cleanup()
	g.cur_return_drops = old_drops
}

fn (mut g FlatGen) take_propagation_ownership_drops() []types.OwnershipDropEntry {
	fn_name := ownership_cleanup_fn_name(g.tc.cur_module, g.cur_fn_name)
	entries := if g.comptime_for_iteration_depth > 0 {
		[]types.OwnershipDropEntry{}
	} else {
		g.tc.ownership_drop_entries_at_propagation(fn_name, g.cur_fn_source_file, g.ownership_propagation_index)
	}
	g.ownership_propagation_index++
	return entries
}

fn (mut g FlatGen) take_return_stmt_ownership_drops(node flat.Node, id flat.NodeId) []types.OwnershipDropEntry {
	mut entries := []types.OwnershipDropEntry{}
	if source := transformed_return_source(node.value) {
		entries = g.take_transformed_return_ownership_drops(source)
	} else if node.value == propagation_return_value {
		entries = g.take_propagation_ownership_drops()
	} else if node.typ == 0 {
		entries = g.take_return_ownership_drops_for_node(id)
	} else if !flat.source_type_shape(node.typ).has(.result_type) && !flat.source_type_shape(node.typ).has(.option_type) {
		entries = []types.OwnershipDropEntry{}
	} else if return_node_is_direct_optional_forward(node.value)
		|| node.value == optional_success_return_value
		|| g.return_stmt_is_explicit_optional_failure(node) {
		entries = g.take_return_ownership_drops_for_node(id)
	} else {
		entries = g.take_propagation_ownership_drops()
	}
	if g.pending_return_scope_drops.len == 0 {
		return entries
	}
	// A tail return also carries the drops of the branch scopes it leaves. The checker's
	// snapshot for a source `return` already lists every live owner, including those
	// scope locals, so only add the scope drops it does not name, or they are freed twice.
	mut combined := []types.OwnershipDropEntry{}
	for pending in g.pending_return_scope_drops {
		if entries.any(it.name == pending.name) {
			continue
		}
		// Lowering can shift positional scope entries past a sibling branch.
		// Only supplement the return snapshot with locals still in scope.
		if _ := g.local_storage_owner(pending.name) {
			combined << pending
		}
	}
	for entry in entries {
		combined << entry
	}
	g.pending_return_scope_drops = []types.OwnershipDropEntry{}
	return combined
}

fn (g &FlatGen) call_is_optional_failure_constructor(node flat.Node) bool {
	if node.kind != .call || node.children_count == 0 {
		return false
	}
	fn_n := g.a.child_node(&node, 0)
	return fn_n.value == 'error' || fn_n.value == 'error_with_code'
}

fn (g &FlatGen) return_stmt_is_explicit_optional_failure(node flat.Node) bool {
	if node.children_count != 1 {
		return false
	}
	ret_id := g.a.child(&node, 0)
	if int(ret_id) < 0 || int(ret_id) >= g.a.nodes.len {
		return false
	}
	ret_node := g.a.nodes[int(ret_id)]
	if ret_node.kind == .none_expr {
		return true
	}
	if ret_node.kind != .call || ret_node.children_count == 0 {
		return false
	}
	fn_n := g.a.child_node(&ret_node, 0)
	return fn_n.value == 'error' || fn_n.value == 'error_with_code'
}

fn (mut g FlatGen) gen_scope_ownership_drops() {
	g.gen_ownership_drops(g.take_scope_ownership_drops())
}

fn (mut g FlatGen) gen_scope_ownership_drop_count(count int) {
	for _ in 0 .. count {
		g.gen_scope_ownership_drops()
	}
}

fn (g &FlatGen) block_consumes_scope_ownership_drops(block flat.Node) bool {
	return block.value != skip_scope_drops_block_value
}

// or_body_scope_slot_count returns the scope-drop slots recorded for an `or` body
// that codegen elides; an unannotated body has only its own slot.
fn or_body_scope_slot_count(body flat.Node) int {
	if body.value.starts_with(or_scope_slots_block_prefix) {
		return body.value[or_scope_slots_block_prefix.len..].int()
	}
	return 1
}

fn (g &FlatGen) block_scope_drop_prefix_count(block flat.Node) int {
	return if block.value == prefix_scope_drops_block_value { 1 } else { 0 }
}

fn (mut g FlatGen) take_scope_ownership_drops() []types.OwnershipDropEntry {
	if g.ownership_slots_paused {
		return []types.OwnershipDropEntry{}
	}
	fn_name := ownership_cleanup_fn_name(g.tc.cur_module, g.cur_fn_name)
	entries := if g.comptime_for_iteration_depth > 0 {
		[]types.OwnershipDropEntry{}
	} else {
		g.tc.ownership_drop_entries_at_scope_exit(fn_name, g.cur_fn_source_file, g.ownership_scope_index)
	}
	g.ownership_scope_index++
	return entries
}

fn (mut g FlatGen) gen_loop_iteration_ownership_drops() {
	if g.ownership_slots_paused {
		return
	}
	fn_name := ownership_cleanup_fn_name(g.tc.cur_module, g.cur_fn_name)
	entries := if g.comptime_for_iteration_depth > 0 {
		[]types.OwnershipDropEntry{}
	} else {
		g.tc.ownership_drop_entries_at_loop_iteration(fn_name, g.cur_fn_source_file, g.ownership_loop_iteration_index)
	}
	g.ownership_loop_iteration_index++
	g.gen_ownership_drops(entries)
}

fn (mut g FlatGen) gen_ownership_drops(entries []types.OwnershipDropEntry) {
	if g.cur_fn_manualfree {
		return
	}
	for entry in entries {
		if g.or_err_owners.len > 0 && entry.name == 'err' {
			scope := g.scope_outside_or_errs()
			if voidptr(scope) != voidptr(g.tc.cur_scope) {
				exit_scope := g.tc.cur_scope
				g.tc.cur_scope = scope
				g.gen_ownership_drops([entry])
				g.tc.cur_scope = exit_scope
				continue
			}
		}
		cname := g.local_cname(entry.name)
		typ := g.tc.parse_type(entry.type_name)
		mut expr := cname
		mut free_pointer_storage := false
		mut optional_wrapper := entry.optional_wrapper
		if local_ct := g.local_storage_c_type(entry.name) {
			expected_ct := g.tc.c_type(typ)
			// An option local that was given a plain value (`s = 'x'`) can be recorded
			// with the value's type; its payload is dropped through the option.
			if !optional_wrapper && local_ct.starts_with('__Vo_')
				&& types.unalias_type(typ) !is types.OptionType {
				optional_wrapper = true
			}
			local_depth := cgen_c_type_pointer_depth(local_ct)
			expected_depth := cgen_c_type_pointer_depth(expected_ct)
			if local_depth > expected_depth {
				if g.local_storage_is_shared(entry.name) {
					// Drop the payload, leaving the wrapper address for the storage release.
					expr = '${cname}->val'
				} else {
					for _ in 0 .. local_depth - expected_depth {
						expr = '*(${expr})'
					}
				}
				free_pointer_storage = true
			}
		} else if g.local_storage_needs_implicit_deref(entry.name) {
			// Indirect value parameters use the caller's slot. Drop the value
			// through that slot without releasing the caller's backing storage.
			expr = '*(${expr})'
		}
		mut escaped_paths := []string{}
		mut address_escaped := false
		for escaped in entry.escaped_paths {
			// `&` marks a stored address, which also keeps a heap-promoted local's box alive.
			path := if escaped.starts_with('&') { escaped[1..] } else { escaped }
			address_escaped = address_escaped || path.len < escaped.len
			if g.ownership_escape_reaches_storage(typ, path, 0) {
				escaped_paths << path
			}
		}
		if entry.assoc_guard > 0 {
			g.writeln('if (__assoc_guard_${entry.assoc_guard} == ${entry.assoc_value}) {')
			g.indent++
		} else if entry.map_fallback > 0 {
			g.writeln('if (__map_fallback_${entry.map_fallback}) {')
			g.indent++
		}
		if optional_wrapper {
			if entry.moved_paths.len == 0 && escaped_paths.len == 0 {
				g.writeln('if ((${expr}).ok) {')
				g.indent++
				g.gen_ownership_drop_value(typ, '(${expr}).value', 0)
				g.indent--
				g.writeln('}')
			}
		} else if entry.moved_paths.len > 0 || escaped_paths.len > 0 {
			g.gen_ownership_partial_drop_value(typ, expr, entry.moved_paths, escaped_paths)
		} else {
			g.gen_ownership_drop_value(typ, expr, 0)
		}
		if entry.map_fallback > 0 || entry.assoc_guard > 0 {
			g.indent--
			g.writeln('}')
		}
		if free_pointer_storage && !address_escaped {
			free_fn := if g.pointer_free_needs_aligned_free(g.tc.parse_type(flat.source_type_composition_one(.pointer, entry.type_name))) {
				'v_aligned_free'
			} else {
				'v_free'
			}
			g.writeln('${free_fn}(${cname});')
		}
	}
}

// gen_ownership_partial_drop_value destroys the parts of `expr` that are still owned.
// `moved_paths` holds the moved projections relative to `expr` (such as `.name`), and
// `escaped_paths` the projections whose storage may have left it (see
// ownership_escape_reaches_storage). Struct fields are released one by one; a value
// whose moved or escaped parts cannot be separated, such as an array with a field moved
// out of an element, is left untouched instead of being released twice.
fn (mut g FlatGen) gen_ownership_partial_drop_value(typ types.Type, expr string, moved_paths []string, escaped_paths []string) {
	if moved_paths.len == 0 && escaped_paths.len == 0 {
		g.gen_ownership_drop_value(typ, expr, 0)
		return
	}
	if '' in moved_paths || '' in escaped_paths || '!' in escaped_paths {
		return
	}
	clean := unalias_type(typ)
	if clean is types.Array || clean is types.ArrayFixed {
		// Lowering clears the slot of a moved element, so the container can still be
		// destroyed. A projection moved out of an element is not cleared.
		if escaped_paths.len == 0 && moved_paths.all(ownership_moved_path_is_element(it)) {
			mut moved_indices := []int{}
			mut has_dynamic_index := false
			for path in moved_paths {
				if path == '[*]' {
					has_dynamic_index = true
					break
				}
				if idx := ownership_moved_path_index(path) {
					moved_indices << idx
				}
			}
			// A custom Drop destructor is not skipped when lowering clears a moved
			// element slot, so destroy only the elements that were not moved out.
			if !has_dynamic_index && moved_indices.len == moved_paths.len && clean is types.Array
				&& g.ownership_struct_destructor_method(clean.elem_type.source_type_id()).len > 0 {
				idx := g.tmp_count
				g.tmp_count++
				g.writeln('if (((${expr}).flags & ArrayFlags__is_slice) == 0) {')
				g.indent++
				g.writeln('for (int _drop_i${idx} = 0; _drop_i${idx} < (${expr}).len; _drop_i${idx}++) {')
				g.indent++
				if moved_indices.len > 0 {
					conds := moved_indices.map('_drop_i${idx} == ${it}').join(' || ')
					g.writeln('if (${conds}) { continue; }')
				}
				elem_ct := g.value_c_type(clean.elem_type)
				g.gen_ownership_drop_value(clean.elem_type,
					'*((${elem_ct}*)array_get(${expr}, _drop_i${idx}))', 0)
				g.indent--
				g.writeln('}')
				g.writeln('array__free(&(${expr}));')
				g.indent--
				g.writeln('}')
			} else if !has_dynamic_index && moved_indices.len == moved_paths.len
				&& clean is types.ArrayFixed
				&& g.ownership_struct_destructor_method(clean.elem_type.source_type_id()).len > 0 {
				// Fixed arrays store their elements inline. Skip only the known moved
				// slots, since a live element can itself have an all-zero value.
				idx := g.tmp_count
				g.tmp_count++
				g.writeln('for (int _drop_i${idx} = 0; _drop_i${idx} < ${clean.len}; _drop_i${idx}++) {')
				g.indent++
				conds := moved_indices.map('_drop_i${idx} == ${it}').join(' || ')
				g.writeln('if (${conds}) { continue; }')
				g.gen_ownership_drop_value(clean.elem_type, '(${expr})[_drop_i${idx}]', 1)
				g.indent--
				g.writeln('}')
			} else {
				g.gen_ownership_drop_value(typ, expr, 0)
			}
		}
		return
	}
	if clean !is types.Struct {
		return
	}
	type_id := clean.source_type_id()
	if g.ownership_struct_destructor_method(type_id).len > 0 {
		// An explicit destructor owns the release of every field.
		g.gen_ownership_drop_value(typ, expr, 0)
		return
	}
	if g.struct_decl_pack_for_name(type_id).len > 0 {
		return
	}
	fields := g.tc.struct_fields_for_type(type_id)
	for path in [...moved_paths, ...escaped_paths] {
		if path.len < 2 || path[0] != `.` {
			return
		}
		mut end := 1
		for end < path.len && path[end] != `.` && path[end] != `[` {
			end++
		}
		field_name := path[1..end]
		if !fields.any(it.name == field_name) {
			// A promoted or otherwise unmatched projection may alias any field.
			return
		}
	}
	for field in fields {
		if g.tc.struct_field_is_shared(type_id, field.name)
			|| !g.ownership_type_requires_destruction(field.typ, 1) {
			continue
		}
		prefix := '.${field.name}'
		field_paths := ownership_field_subpaths(moved_paths, prefix)
		mut field_escapes := []string{}
		for path in ownership_field_subpaths(escaped_paths, prefix) {
			if g.ownership_escape_reaches_storage(field.typ, path, 0) {
				field_escapes << path
			}
		}
		g.gen_ownership_partial_drop_value(field.typ, '(${expr}).${g.cname(field.name)}',
			field_paths, field_escapes)
	}
}

// ownership_field_subpaths returns the parts of `paths` below the field `prefix`
// (such as `.name`), relative to that field.
fn ownership_field_subpaths(paths []string, prefix string) []string {
	mut out := []string{}
	for path in paths {
		if path.len >= prefix.len && path.starts_with(prefix)
			&& (path.len == prefix.len || path[prefix.len] in [`.`, `[`, `!`]) {
			out << path[prefix.len..]
		}
	}
	return out
}

// ownership_escape_reaches_storage reports whether a projection that a function uses as
// a value (`path`, relative to a value of type `typ`) can share storage that dropping
// that value releases. Scalar reads such as `.len` do not. A trailing `!` marks the
// receiver of a method call; builtin `string` methods borrow their receiver.
fn (g &FlatGen) ownership_escape_reaches_storage(typ types.Type, path string, depth int) bool {
	if depth > 64 {
		return true
	}
	if path.len == 0 {
		return g.ownership_type_requires_destruction(typ, 0)
	}
	if path == '!' {
		return typ !is types.String && g.ownership_type_requires_destruction(typ, 0)
	}
	mut end := 1
	if path[0] == `[` {
		for end < path.len && path[end] != `]` {
			end++
		}
		end++
	} else {
		for end < path.len && path[end] !in [`.`, `[`, `!`] {
			end++
		}
	}
	if end > path.len {
		return true
	}
	seg := path[..end]
	rest := path[end..]
	clean := unalias_type(typ)
	match clean {
		types.Struct {
			if seg[0] != `.` {
				return true
			}
			field_name := seg[1..]
			for field in g.tc.struct_fields_for_type(clean.source_type_id()) {
				if field.name == field_name {
					if g.tc.struct_field_is_shared(clean.source_type_id(), field.name) {
						return false
					}
					return g.ownership_escape_reaches_storage(field.typ, rest, depth + 1)
				}
			}
			return true
		}
		types.String {
			// Byte reads and the length copy no storage.
			return !(rest.len == 0 && (seg in ['.len', '.is_lit'] || seg == '[i]'))
		}
		types.Array {
			if rest.len == 0 && seg in ['.len', '.cap'] {
				return false
			}
			if seg == '[i]' {
				return g.ownership_escape_reaches_storage(clean.elem_type, rest, depth + 1)
			}
			return true
		}
		types.ArrayFixed {
			if rest.len == 0 && seg == '.len' {
				return false
			}
			if seg == '[i]' {
				return g.ownership_escape_reaches_storage(clean.elem_type, rest, depth + 1)
			}
			return true
		}
		types.Map {
			return !(rest.len == 0 && seg == '.len')
		}
		else {
			return g.ownership_type_requires_destruction(typ, 0)
		}
	}
}

// ownership_moved_path_is_element reports whether a moved projection is one whole
// element, such as `[0]` or `[*]`, rather than a part of an element.
fn ownership_moved_path_is_element(path string) bool {
	return path.len >= 3 && path[0] == `[` && path.index_u8(`]`) == path.len - 1
}

fn ownership_moved_path_index(path string) ?int {
	if !ownership_moved_path_is_element(path) {
		return none
	}
	inner := path[1..path.len - 1]
	if !inner.is_int() {
		return none
	}
	return inner.int()
}

// ownership_drop_expansion_key keeps aggregate kinds separate from source spelling IDs.
fn ownership_drop_expansion_key(typ &types.Type) u64 {
	kind := match typ {
		types.Interface { u64(1) }
		types.Struct { u64(2) }
		types.SumType { u64(3) }
		else { return 0 }
	}
	return (u64(typ.source_type_id()) << 2) | kind
}

// Keep the former interface:/struct:/sum: key order when selecting helper representatives.
fn compare_ownership_drop_expansion_keys(a &u64, b &u64) int {
	a_kind := *a & 3
	b_kind := *b & 3
	if a_kind < b_kind { return -1 }
	if a_kind > b_kind { return 1 }
	a_name := flat.source_type_name(u32(*a >> 2))
	b_name := flat.source_type_name(u32(*b >> 2))
	return compare_strings(a_name, b_name)
}

fn compare_ownership_source_type_ids(a &u32, b &u32) int {
	return compare_strings(flat.source_type_name(*a), flat.source_type_name(*b))
}

fn (g &FlatGen) ownership_destructor_method_name() string {
	return g.tc.destructor_method_name()
}

// Strict scope cleanup only invokes explicitly declared Drop implementations.
// Detached spawn results retain their separate conventional drop() policy.
fn (g &FlatGen) ownership_struct_destructor_method(type_name_id u32) string {
	// Synthetic `thread T` payloads are not structs with a `free()`/`drop()` method.
	if flat.source_type_shape(type_name_id).has(.thread_type)
		|| flat.source_type_query(type_name_id).has(.thread_suffix) {
		return ''
	}
	implements_drop := g.tc.named_type_implements_marker(type_name_id, flat.source_type_id('Drop'))
	if !g.tc.autofree_mode && !g.detached_spawn_drop && !implements_drop {
		return ''
	}
	method := g.ownership_destructor_method_name()
	if resolved := g.resolve_qualified_generic_method_name(type_name_id, method) {
		return resolved
	}
	mut resolved := g.resolve_method_name(type_name_id, method)
	if resolved == '' && method != 'drop' && (implements_drop || g.detached_spawn_drop) {
		// Autofree prefers `free()`, but a type that documents its destructor
		// with the Drop marker's `drop()` must still be destroyed.
		if generic := g.resolve_qualified_generic_method_name(type_name_id, 'drop') {
			return generic
		}
		resolved = g.resolve_method_name(type_name_id, 'drop')
	}
	// A V struct named C must not acquire the native C.free declaration as
	// its destructor. Real V methods retain their semantic declaration marker.
	if resolved.starts_with('C.') && resolved !in g.tc.v_fn_semantic_names {
		return ''
	}
	return resolved
}

// ownership_free_call releases boxed storage with the allocator used to create it.
// memdup uses the prealloc arena even for boxes inside detached spawn results.
fn (g &FlatGen) ownership_free_call(ptr string) string {
	if g.uses_gc(.boehm) && !g.uses_gc(.prealloc) && !g.uses_gc(.vgc) {
		return 'v_gc_free(${ptr});'
	}
	return 'v_free(${ptr});'
}

// ownership_sum_pointer_free_call matches the V allocation of owned pointer variants.
fn (g &FlatGen) ownership_sum_pointer_free_call(typ &types.Type, ptr string) string {
	if g.target.os == 'windows' || g.pointer_free_needs_aligned_free(typ) {
		return 'v_aligned_free(${ptr});'
	}
	return g.ownership_free_call(ptr)
}

fn (g &FlatGen) ownership_recursive_drop_helper_name(type_name_id u32) string {
	prefix := if g.detached_spawn_drop {
		'__v_detached_ownership_drop_'
	} else {
		'__v_ownership_drop_'
	}
	return '${prefix}${g.cname(flat.source_type_name(type_name_id))}'
}

// ownership_recursive_drop_helper_types collapses the logical ownership type
// keys that share one emitted C struct. In particular, lifetime arguments are
// erased from C generic names, so two lifetime instantiations can require the
// same helper symbol. Prefer the spelling for which the checker has the most
// complete field information when choosing the helper body.
fn (g &FlatGen) ownership_recursive_drop_helper_types() map[string]u32 {
	mut representatives := map[string]u32{}
	mut keys := g.recursive_drop_helpers.keys()
	keys.sort_with_compare(compare_ownership_drop_expansion_keys)
	for key in keys {
		type_name := g.recursive_drop_helpers[key]
		helper_name := g.ownership_recursive_drop_helper_name(type_name)
		if current := representatives[helper_name] {
			current_fields := g.tc.struct_fields_for_type(current).len
			candidate_fields := g.tc.struct_fields_for_type(type_name).len
			if candidate_fields > current_fields {
				representatives[helper_name] = type_name
			}
			continue
		}
		representatives[helper_name] = type_name
	}
	return representatives
}

// ownership_live_drop_value_type_names drops the destructors only dead functions needed.
// The checker records cleanup sites for every function it saw, markused-removed ones too.
fn (g &FlatGen) ownership_live_drop_value_type_names() []u32 {
	filter := g.has_used_fn_filter()
	mut names := map[u32]bool{}
	for fn_name, type_names in g.tc.ownership_drop_value_type_names_by_fn() {
		// A closure is emitted with its enclosing function, which is the name markused knows.
		owner := fn_name.all_before('__fn_literal_').all_before('__lambda_')
		if filter && owner.len > 0 && !g.used_fn_contains_in_module(owner, '') {
			continue
		}
		for type_name in type_names {
			names[type_name] = true
		}
	}
	mut result := names.keys()
	result.sort_with_compare(compare_ownership_source_type_ids)
	return result
}

fn (mut g FlatGen) precompute_ownership_recursive_drop_helpers() {
	g.recursive_drop_helpers.clear()
	$if !ownership ? {
		return
	}
	mut drop_struct_names := map[u32]bool{}
	for type_name in g.ownership_live_drop_value_type_names() {
		mut seen := map[u32]bool{}
		g.ownership_collect_drop_struct_names(g.tc.parse_canonical_type_cached(type_name), 0, mut drop_struct_names, mut seen)
	}
	// Storage acquisition also introduces synthetic drops after checking, including
	// in ownership-only mode where the checker records no automatic cleanup sites.
	// A dense flag per node: the walk visits every node of every function body.
	mut visited := []bool{len: g.a.nodes.len}
	// The names one dropped type contributes never change, so each type is
	// expanded once however many synthetic drops it has.
	mut expanded_types := map[u32]bool{}
	for id in g.fn_decl_nodes_by_name.values() {
		g.ownership_collect_synthetic_drop_types(id, mut drop_struct_names, mut visited, mut
			expanded_types)
	}
	mut struct_names := drop_struct_names.keys()
	struct_names.sort_with_compare(compare_ownership_source_type_ids)
	for name_id in struct_names {
		name := flat.source_type_name(name_id)
		parsed := g.tc.parse_canonical_type_cached(name_id)
		// An unmonomorphized generic template (e.g. `Printer[W]`) must not get a
		// drop helper: only its concrete instantiations (`Printer[cli.Buffer]`)
		// have emitted C types. `is_generic_struct` only matches the base decl
		// name, so also reject names whose generic args still hold a placeholder.
		if flat.source_type_query(name_id).has(.c_prefix) || name_id in g.tc.unions || g.is_generic_struct(name)
			|| g.type_contains_generic_placeholder(parsed)
			|| g.type_name_contains_generic_placeholder(name_id) || g.skip_builtin_struct(name)
			|| g.ownership_struct_destructor_method(name_id).len > 0 {
			continue
		}
		target_key := ownership_drop_expansion_key(parsed)
		// Use helpers for every reachable aggregate, not only directly recursive
		// ones. Interface-heavy type graphs (notably v.ast under `-autofree`) can
		// otherwise expand the same nested aggregate along exponentially many
		// paths before the recursion-depth guard is reached.
		g.recursive_drop_helpers[target_key] = name_id
	}
}

// ownership_collect_synthetic_drop_types walks the subtree of `root` in
// preorder, as a recursive walk would, with an explicit stack: the walk visits
// every node of every function body.
@[direct_array_access]
fn (g &FlatGen) ownership_collect_synthetic_drop_types(root flat.NodeId, mut names map[u32]bool, mut visited []bool, mut expanded_types map[u32]bool) {
	if isnil(g.a) {
		return
	}
	mut stack := [root]
	for stack.len > 0 {
		id := stack[stack.len - 1]
		unsafe { stack.len-- }
		idx := int(id)
		if idx < 0 || idx >= g.a.nodes.len || idx >= visited.len || visited[idx] {
			continue
		}
		visited[idx] = true
		node := unsafe { &g.a.nodes[idx] }
		if node.kind == .call && node.children_count == 2 && !node.pos.is_valid() {
			callee := g.a.child_node(node, 0)
			if callee.kind == .ident && ownership_synthetic_drop_name(callee.value) {
				arg := g.a.child_node(node, 1)
				if arg.typ != 0 && !expanded_types[arg.typ] {
					expanded_types[arg.typ] = true
					mut seen := map[u32]bool{}
					g.ownership_collect_drop_struct_names(g.tc.parse_canonical_type_cached(arg.typ), 0, mut names, mut seen)
				}
			}
		}
		// Children in reverse, so the first child is visited next; a child slot
		// past the children array is the empty node, which is not visited.
		start := int(node.children_start)
		for i := int(node.children_count) - 1; i >= 0; i-- {
			child_index := start + i
			if u64(child_index) < u64(g.a.children.len) {
				stack << g.a.children[child_index]
			}
		}
	}
}

fn (g &FlatGen) ownership_collect_drop_struct_names(typ types.Type, depth int, mut names map[u32]bool, mut seen map[u32]bool) {
	if depth > 64 {
		return
	}
	state_key := typ.source_type_id()
	if seen[state_key] {
		return
	}
	seen[state_key] = true
	defer {
		seen.delete(state_key)
	}
	match typ {
		types.Alias {
			g.ownership_collect_drop_struct_names(typ.base_type, depth + 1, mut names, mut seen)
		}
		types.OptionType {
			g.ownership_collect_drop_struct_names(typ.base_type, depth + 1, mut names, mut seen)
		}
		types.ResultType {
			g.ownership_collect_drop_struct_names(typ.base_type, depth + 1, mut names, mut seen)
		}
		types.MultiReturn {
			for part in typ.types {
				g.ownership_collect_drop_struct_names(part, depth + 1, mut names, mut seen)
			}
		}
		types.Array {
			g.ownership_collect_drop_struct_names(typ.elem_type, depth + 1, mut names, mut seen)
		}
		types.ArrayFixed {
			g.ownership_collect_drop_struct_names(typ.elem_type, depth + 1, mut names, mut seen)
		}
		types.Map {
			g.ownership_collect_drop_struct_names(typ.key_type, depth + 1, mut names, mut seen)
			g.ownership_collect_drop_struct_names(typ.value_type, depth + 1, mut names, mut seen)
		}
		types.Struct {
			if g.ownership_struct_destructor_method(typ.source_type_id()).len > 0 {
				return
			}
			names[typ.source_type_id()] = true
			for field in g.tc.struct_fields_for_type(typ.source_type_id()) {
				if g.tc.struct_field_is_shared(typ.source_type_id(), field.name) {
					continue
				}
				g.ownership_collect_drop_struct_names(field.typ, depth + 1, mut names, mut seen)
			}
		}
		types.Interface {
			mut iface_name_id := typ.source_type_id()
			if iface_name_id !in g.iface_impls {
				qualified_id := g.tc.qualify_type_name(iface_name_id)
				if qualified_id in g.iface_impls {
					iface_name_id = qualified_id
				}
			}
			for concrete_id in g.iface_impls[iface_name_id] or { []u32{} } {
				g.ownership_collect_drop_struct_names(g.tc.parse_type(concrete_id), depth + 1, mut names, mut seen)
			}
		}
		types.SumType {
			sum_name_id := g.resolve_sum_name(typ.source_type_id())
			names[sum_name_id] = true
			for variant_source_id in g.tc.sum_types.type_ids(sum_name_id) or { []u32{} } {
				resolved_variant := g.resolve_variant(sum_name_id, variant_source_id)
				variant_type := unalias_type(g.tc.parse_canonical_type_cached(resolved_variant))
				if variant_type is types.Pointer {
					g.ownership_collect_drop_struct_names(variant_type.base_type, depth + 1, mut names, mut seen)
				} else {
					g.ownership_collect_drop_struct_names(variant_type, depth + 1, mut names, mut seen)
				}
			}
		}
		else {}
	}
}

fn (g &FlatGen) ownership_drop_type_reaches_recursive_struct(typ &types.Type, target_key u64, crossed_dynamic_boundary bool, depth int, mut seen map[u64]bool) bool {
	if depth > 64 {
		return false
	}
	expansion_key := ownership_drop_expansion_key(typ)
	if crossed_dynamic_boundary && expansion_key == target_key {
		return true
	}
	dynamic_key := if crossed_dynamic_boundary { u64(1) } else { u64(0) }
	state_key := (u64(typ.source_type_id()) << 1) | dynamic_key
	if seen[state_key] {
		return false
	}
	seen[state_key] = true
	defer {
		seen.delete(state_key)
	}
	match typ {
		types.Alias {
			return g.ownership_drop_type_reaches_recursive_struct(typ.base_type, target_key, crossed_dynamic_boundary, depth + 1, mut seen)
		}
		types.OptionType {
			return g.ownership_drop_type_reaches_recursive_struct(typ.base_type, target_key, crossed_dynamic_boundary, depth + 1, mut seen)
		}
		types.ResultType {
			return g.ownership_drop_type_reaches_recursive_struct(typ.base_type, target_key, crossed_dynamic_boundary, depth + 1, mut seen)
		}
		types.Array {
			return g.ownership_drop_type_reaches_recursive_struct(typ.elem_type, target_key, true, depth + 1, mut seen)
		}
		types.ArrayFixed {
			return g.ownership_drop_type_reaches_recursive_struct(typ.elem_type, target_key, crossed_dynamic_boundary, depth + 1, mut seen)
		}
		types.Map {
			return g.ownership_drop_type_reaches_recursive_struct(typ.key_type, target_key, true, depth + 1, mut seen)
				|| g.ownership_drop_type_reaches_recursive_struct(typ.value_type, target_key, true, depth + 1, mut seen)
		}
		types.Struct {
			if g.ownership_struct_destructor_method(typ.source_type_id()).len > 0 {
				return false
			}
			for field in g.tc.struct_fields_for_type(typ.source_type_id()) {
				if g.tc.struct_field_is_shared(typ.source_type_id(), field.name) {
					continue
				}
				if g.ownership_drop_type_reaches_recursive_struct(field.typ, target_key, crossed_dynamic_boundary, depth + 1, mut seen) {
					return true
				}
			}
		}
		types.Interface {
			mut iface_name_id := typ.source_type_id()
			if iface_name_id !in g.iface_impls {
				qualified_id := g.tc.qualify_type_name(iface_name_id)
				if qualified_id in g.iface_impls {
					iface_name_id = qualified_id
				}
			}
			for concrete_id in g.iface_impls[iface_name_id] or { []u32{} } {
				if g.ownership_drop_type_reaches_recursive_struct(g.tc.parse_type(concrete_id), target_key, true, depth + 1, mut seen) {
					return true
				}
			}
		}
		types.SumType {
			sum_name_id := g.resolve_sum_name(typ.source_type_id())
			for variant_source_id_2 in g.tc.sum_types.type_ids(sum_name_id) or { []u32{} } {
				resolved_variant := g.resolve_variant(sum_name_id, variant_source_id_2)
				variant_type := unalias_type(g.tc.parse_type(resolved_variant))
				if variant_type is types.Pointer {
					if g.ownership_drop_type_reaches_recursive_struct(variant_type.base_type, target_key, true, depth + 1, mut seen) {
						return true
					}
				} else if g.ownership_drop_type_reaches_recursive_struct(variant_type, target_key, true, depth + 1, mut seen) {
					return true
				}
			}
		}
		else {}
	}
	return false
}

fn (g &FlatGen) ownership_recursive_drop_helper_c_type(type_name_id u32) string {
	type_name := flat.source_type_name(type_name_id)
	typ := unalias_type(g.tc.parse_canonical_type_cached(type_name_id))
	if typ is types.SumType {
		return g.cname(type_name)
	}
	return g.struct_cname(type_name)
}

fn (mut g FlatGen) gen_ownership_recursive_drop_helper_forward_decls() {
	if g.recursive_drop_helpers.len == 0 {
		return
	}
	// Recursive drop helpers are emitted before const definitions and their
	// generated Result/Option cleanup guards reference the process-wide IError
	// sentinels. Declare those globals before the helper bodies.
	// These are the first declarations of the helpers and sentinels, which an
	// object file defines with internal linkage. Clang requires the attribute
	// on the first declaration, so give these the linkage of their definitions.
	g.emit_object_file_internal_linkage(true)
	linkage_attr := g.object_file_variable_linkage()
	g.writeln('${linkage_attr}extern IError builtin__none__;')
	g.writeln('${linkage_attr}extern IError builtin__error_sentinel;')
	representatives := g.ownership_recursive_drop_helper_types()
	mut helper_names := representatives.keys()
	helper_names.sort()
	for helper_name in helper_names {
		type_name := representatives[helper_name]
		g.writeln('static void ${helper_name}(${g.ownership_recursive_drop_helper_c_type(type_name)}* _value);')
	}
	g.emit_object_file_internal_linkage(false)
	g.writeln('')
}

fn (mut g FlatGen) gen_ownership_recursive_drop_helpers() {
	if g.recursive_drop_helpers.len == 0 {
		return
	}
	old_module := g.tc.cur_module
	old_file := g.tc.cur_file
	representatives := g.ownership_recursive_drop_helper_types()
	mut helper_names := representatives.keys()
	helper_names.sort()
	for helper_name in helper_names {
		type_name_id := representatives[helper_name]
		// Sums have no struct module entry. Derive their declaration context rather
		// than inheriting the module left by parallel declaration generation.
		g.tc.cur_module = g.tc.struct_modules[type_name_id] or {
			module_from_source_type_name(flat.source_type_syntax(type_name_id).generic_base())
		}
		g.tc.cur_file = g.tc.struct_files[type_name_id] or { old_file }
		g.writeln('static void ${helper_name}(${g.ownership_recursive_drop_helper_c_type(type_name_id)}* _value) {')
		g.indent++
		mut expanding := map[u64]bool{}
		g.gen_ownership_drop_value_inner(g.tc.parse_canonical_type_cached(type_name_id), '*_value', 0, mut expanding)
		g.indent--
		g.writeln('}')
		g.writeln('')
	}
	g.tc.cur_module = old_module
	g.tc.cur_file = old_file
}

fn (mut g FlatGen) gen_ownership_drop_helper_call(type_name_id u32, expr string) {
	helper_name := g.ownership_recursive_drop_helper_name(type_name_id)
	if unalias_type(g.tc.parse_canonical_type_cached(type_name_id)) is types.SumType {
		// A synthetic drop may name a packed member directly. Preserve its storage
		// address once without imposing alignment, and propagate helper mutations.
		idx := g.tmp_count
		g.tmp_count++
		tmp := '_drop_sum${idx}'
		storage := '_drop_sum_storage${idx}'
		g.writeln('void* ${storage} = (void*)&(${expr});')
		g.writeln('${g.ownership_recursive_drop_helper_c_type(type_name_id)} ${tmp};')
		g.writeln('memcpy(&${tmp}, ${storage}, sizeof(${tmp}));')
		g.writeln('${helper_name}(&${tmp});')
		g.writeln('memcpy(${storage}, &${tmp}, sizeof(${tmp}));')
		return
	}
	g.writeln('${helper_name}(&(${expr}));')
}

fn (mut g FlatGen) gen_ownership_drop_value(typ types.Type, expr string, depth int) {
	// Sum cleanup switches are shared across storage-acquisition branches.
	if typ is types.SumType {
		if type_name := g.recursive_drop_helpers[ownership_drop_expansion_key(typ)] {
			g.gen_ownership_drop_helper_call(type_name, expr)
			return
		}
	}
	mut expanding := map[u64]bool{}
	g.gen_ownership_drop_value_inner(typ, expr, depth, mut expanding)
}

fn (mut g FlatGen) ownership_drop_value_to_string(typ types.Type, expr string) string {
	return g.ownership_drop_value_string(typ, expr, false)
}

fn ownership_map_key_freed_by_runtime(typ &types.Type) bool {
	clean := unalias_type(typ)
	if clean is types.String {
		return true
	}
	if clean is types.ArrayFixed {
		return ownership_map_key_freed_by_runtime(clean.elem_type)
	}
	return false
}

fn (mut g FlatGen) ownership_drop_value_string(typ types.Type, expr string, inline_root bool) string {
	orig := g.sb
	orig_line_start := g.line_start
	orig_indent := g.indent
	g.sb = strings.new_builder(128)
	g.line_start = true
	g.indent = 1
	if inline_root {
		// A helper body must expand its root instead of calling itself.
		mut expanding := map[u64]bool{}
		g.gen_ownership_drop_value_inner(typ, expr, 0, mut expanding)
	} else {
		g.gen_ownership_drop_value(typ, expr, 0)
	}
	result := g.sb.str()
	g.sb = orig
	g.line_start = orig_line_start
	g.indent = orig_indent
	return result
}

fn (mut g FlatGen) gen_ownership_drop_value_inner(typ types.Type, expr string, depth int, mut expanding map[u64]bool) {
	if depth > 64 || expr.len == 0 {
		return
	}
	expansion_key := ownership_drop_expansion_key(typ)
	if depth > 0 && (typ is types.Struct || typ is types.SumType) {
		if type_name_source_id := g.recursive_drop_helpers[expansion_key] {
			g.gen_ownership_drop_helper_call(type_name_source_id, expr)
			return
		}
	}
	if expansion_key != 0 {
		if expanding[expansion_key] {
			if typ is types.Struct || typ is types.SumType {
				if type_name_source_id := g.recursive_drop_helpers[expansion_key] {
					g.gen_ownership_drop_helper_call(type_name_source_id, expr)
				}
			}
			return
		}
		expanding[expansion_key] = true
	}
	defer {
		if expansion_key != 0 {
			expanding.delete(expansion_key)
		}
	}
	match typ {
		types.Alias {
			g.gen_ownership_drop_value_inner(typ.base_type, expr, depth + 1, mut expanding)
		}
		types.MultiReturn {
			for i, part in typ.types {
				if g.ownership_type_requires_destruction(part, depth + 1) {
					g.gen_ownership_drop_value_inner(part, '(${expr}).arg${i}', depth + 1, mut expanding)
				}
			}
		}
		types.OptionType {
			g.writeln('if ((${expr}).ok) {')
			g.indent++
			if g.ownership_type_requires_destruction(typ.base_type, depth + 1) {
				g.gen_ownership_drop_value_inner(typ.base_type, '(${expr}).value', depth + 1, mut expanding)
			}
			g.indent--
			g.writeln('}')
		}
		types.ResultType {
			g.writeln('if ((${expr}).ok) {')
			g.indent++
			if g.ownership_type_requires_destruction(typ.base_type, depth + 1) {
				g.gen_ownership_drop_value_inner(typ.base_type, '(${expr}).value', depth + 1, mut expanding)
			}
			g.indent--
			g.writeln('} else {')
			g.indent++
			g.gen_ownership_drop_result_error('(${expr}).err', depth + 1, mut expanding)
			g.indent--
			g.writeln('}')
		}
		types.String {
			g.writeln('string__free(&(${expr}));')
		}
		types.FnType {
			if g.detached_spawn_drop {
				g.writeln('${g.closure_runtime_fn_c_name('closure_try_destroy')}((void*)(${expr}));')
			}
		}
		types.Array {
			g.writeln('if (((${expr}).flags & ArrayFlags__is_slice) == 0) {')
			g.indent++
			if g.ownership_type_requires_destruction(typ.elem_type, depth + 1) {
				idx := g.tmp_count
				g.tmp_count++
				elem_ct := g.value_c_type(typ.elem_type)
				g.writeln('for (int _drop_i${idx} = 0; _drop_i${idx} < (${expr}).len; _drop_i${idx}++) {')
				g.indent++
				g.gen_ownership_drop_value_inner(typ.elem_type, '*((${elem_ct}*)array_get(${expr}, _drop_i${idx}))', depth + 1, mut expanding)
				g.indent--
				g.writeln('}')
			}
			g.writeln('array__free(&(${expr}));')
			g.indent--
			g.writeln('}')
		}
		types.ArrayFixed {
			if g.ownership_type_requires_destruction(typ.elem_type, depth + 1) {
				idx := g.tmp_count
				g.tmp_count++
				g.writeln('for (int _drop_i${idx} = 0; _drop_i${idx} < ${typ.len}; _drop_i${idx}++) {')
				g.indent++
				g.gen_ownership_drop_value_inner(typ.elem_type, '(${expr})[_drop_i${idx}]', depth + 1, mut expanding)
				g.indent--
				g.writeln('}')
			}
		}
		types.Map {
			key_values := '(${expr}).data->key_values'
			// map__free releases string keys through its callback, including nested fixed arrays.
			key_needs_drop := g.ownership_type_requires_destruction(typ.key_type, depth + 1)
				&& !ownership_map_key_freed_by_runtime(typ.key_type)
			value_needs_drop := g.ownership_type_requires_destruction(typ.value_type, depth + 1)
			if key_needs_drop || value_needs_drop {
				idx := g.tmp_count
				g.tmp_count++
				// A zero-initialized map (a struct field or a fixed-array element before
				// its first use) has no data to walk.
				g.writeln('if ((${expr}).data != V_NULL) {')
				g.indent++
				g.writeln('for (int _drop_i${idx} = 0; _drop_i${idx} < ${key_values}.len; _drop_i${idx}++) {')
				g.indent++
				g.writeln('if (${key_values}.all_deleted && ${key_values}.all_deleted[_drop_i${idx}]) continue;')
				if key_needs_drop {
					key_ct := g.map_key_temp_c_type(typ.key_type)
					key_slot := '${key_values}.keys + _drop_i${idx} * ${key_values}.key_bytes'
					g.gen_ownership_drop_value_inner(typ.key_type, '*(${key_ct}*)(${key_slot})', depth + 1, mut expanding)
				}
				if value_needs_drop {
					value_ct := g.value_c_type(typ.value_type)
					value_slot := '${key_values}.values + _drop_i${idx} * ${key_values}.value_bytes'
					g.gen_ownership_drop_value_inner(typ.value_type, '*(${value_ct}*)(${value_slot})', depth + 1, mut expanding)
				}
				g.indent--
				g.writeln('}')
				g.indent--
				g.writeln('}')
			}
			g.writeln('map__free(&(${expr}));')
		}
		types.Struct {
			thread_name := flat.source_type_syntax(typ.source_type_id()).trimmed()
			if g.detached_spawn_drop && (thread_name == flat.source_type_id('thread')
				|| flat.source_type_query(thread_name).has(.thread_suffix) || flat.source_type_shape(thread_name).has(.thread_type)) {
				g.writeln(g.detached_spawn_result_cleanup(typ, expr, depth))
				return
			}
			method := g.ownership_struct_destructor_method(typ.source_type_id())
			if method.len > 0 {
				drop_cname := if g.tc.autofree_mode {
					decl_module := g.tc.struct_module_for_type(typ.source_type_id())
					method_parts := method.split('.')
					method_module := if method_parts.len > 2 {
						// A fully qualified method already names its module.
						method_parts[..method_parts.len - 2].join('.')
					} else if decl_module.len > 0 {
						decl_module
					} else if flat.source_type_shape(typ.source_type_id()).has(.dotted) {
						flat.source_type_name(flat.source_type_syntax(typ.source_type_id()).qualifier())
					} else {
						// A short method key is only registered for main-module types.
						// Never borrow the module of the generic container being expanded.
						'main'
					}
					local_method := method.trim_string_left('${method_module}.')
					g.qualified_fn_name_in_module_c(method_module, local_method)
				} else {
					g.cname(method)
				}
				drop_arg := if g.tc.autofree_mode && naming.is_plain_identifier(expr) {
					'&${expr}'
				} else {
					'&(${expr})'
				}
				g.writeln('${drop_cname}(${drop_arg});')
				return
			}
			// Any member of a union may be the one set, so only its own `free()` can drop it.
			if typ.source_type_id() in g.tc.unions {
				return
			}
			packed := g.struct_decl_pack_for_name(typ.source_type_id()).len > 0
			for field in g.tc.struct_fields_for_type(typ.source_type_id()) {
				if g.tc.struct_field_is_shared(typ.source_type_id(), field.name) {
					continue
				}
				if g.ownership_type_requires_destruction(field.typ, depth + 1) {
					field_expr := '(${expr}).${g.cname(field.name)}'
					if packed {
						// Typed cleanup helpers require the field's natural alignment.
						idx := g.tmp_count
						g.tmp_count++
						tmp := '_drop_packed${idx}'
						g.writeln('${g.value_c_type(field.typ)} ${tmp};')
						g.writeln('memcpy(&${tmp}, &(${field_expr}), sizeof(${tmp}));')
						g.gen_ownership_drop_value_inner(field.typ, tmp, depth + 1, mut expanding)
						g.writeln('memcpy(&(${field_expr}), &${tmp}, sizeof(${tmp}));')
					} else {
						g.gen_ownership_drop_value_inner(field.typ, field_expr, depth + 1, mut expanding)
					}
				}
			}
		}
		types.Interface {
			if g.is_ierror_type_name(typ.source_type_id()) {
				g.gen_ownership_drop_result_error(expr, depth + 1, mut expanding)
				return
			}
			mut iface_name_id := typ.source_type_id()
			if iface_name_id !in g.iface_impls {
				qualified_id := g.tc.qualify_type_name(iface_name_id)
				if qualified_id in g.iface_impls {
					iface_name_id = qualified_id
				}
			}
			object := '((${expr})._object)'
			g.writeln('if ((${expr})._object_is_boxed && ${object} != NULL) {')
			g.indent++
			g.writeln('switch ((${expr})._typ) {')
			for concrete_id in g.iface_impls[iface_name_id] or { []u32{} } {
				id := g.iface_type_id(iface_name_id, concrete_id)
				concrete_type := g.tc.parse_type(concrete_id)
				if id == 0 || !g.ownership_type_requires_destruction(concrete_type, depth + 1) {
					continue
				}
				concrete_ct := g.value_c_type(concrete_type)
				g.writeln('case ${id}: {')
				g.indent++
				g.gen_ownership_drop_value_inner(concrete_type, '*((${concrete_ct}*)${object})', depth + 1, mut expanding)
				g.writeln('break;')
				g.indent--
				g.writeln('}')
			}
			g.writeln('default: break;')
			g.writeln('}')
			g.writeln(g.ownership_free_call(object))
			g.writeln('(${expr})._object = NULL;')
			g.writeln('(${expr})._object_is_boxed = false;')
			g.indent--
			g.writeln('}')
		}
		types.SumType {
			sum_name_id := g.resolve_sum_name(typ.source_type_id())
			variants := g.tc.sum_types.type_ids(sum_name_id) or { []u32{} }
			g.writeln('switch ((${expr}).typ) {')
			for variant in variants {
				resolved_variant := g.resolve_variant(sum_name_id, variant)
				variant_type := g.tc.parse_canonical_type_cached(resolved_variant)
				idx := g.sum_type_index(sum_name_id, resolved_variant)
				g.writeln('case ${idx}: {')
				g.indent++
				clean_variant_type := unalias_type(variant_type)
				if clean_variant_type is types.Pointer {
					field := sum_field_name(flat.source_type_name(resolved_variant))
					payload := g.sum_pointer_payload_expr(variant_type, '((${expr}).${field})')
					g.writeln('if ((${expr})._pointer_variant_is_owned && ${payload} != NULL) {')
					g.indent++
					g.gen_ownership_drop_value_inner(clean_variant_type.base_type, '*${payload}', depth + 1, mut expanding)
					g.writeln(g.ownership_sum_pointer_free_call(clean_variant_type, payload))
					g.indent--
					g.writeln('}')
					g.writeln('break;')
					g.indent--
					g.writeln('}')
					continue
				}
				field := sum_field_name(flat.source_type_name(resolved_variant))
				payload := '((${expr}).${field})'
				g.gen_ownership_drop_value_inner(variant_type, payload, depth + 1, mut expanding)
				g.writeln('break;')
				g.indent--
				g.writeln('}')
			}
			g.writeln('default: break;')
			g.writeln('}')
		}
		else {}
	}
}

// gen_ownership_drop_result_error destroys the owned IError stored by a failed result.
// Owned concrete objects are released. Borrowed pointer-backed
// interfaces and the process-wide none and error-sentinel objects remain untouched.
fn (mut g FlatGen) gen_ownership_drop_result_error(expr string, depth int, mut expanding map[u64]bool) {
	object := '((${expr})._object)'
	// Drop helpers are emitted before global definitions. Local extern
	// declarations keep the two process-wide sentinel comparisons valid there.
	g.writeln('extern IError builtin__none__;')
	g.writeln('extern IError builtin__error_sentinel;')
	g.writeln('if ((${expr})._object_is_boxed && ${object} != NULL && ${object} != builtin__none__._object && ${object} != builtin__error_sentinel._object) {')
	g.indent++
	g.writeln('switch ((${expr})._typ) {')
	mut iface_name_id := cgen_ierror_type_name_id
	if iface_name_id !in g.iface_impls && cgen_builtin_ierror_type_name_id in g.iface_impls {
		iface_name_id = cgen_builtin_ierror_type_name_id
	}
	for concrete_id in g.iface_impls[iface_name_id] or { []u32{} } {
		id := g.iface_type_id(iface_name_id, concrete_id)
		concrete_type := g.tc.parse_type(concrete_id)
		if id == 0 || !g.ownership_type_requires_destruction(concrete_type, depth + 1) {
			continue
		}
		concrete_ct := g.value_c_type(concrete_type)
		g.writeln('case ${id}: {')
		g.indent++
		if concrete_id in [cgen_message_error_source_type, cgen_builtin_message_error_source_type] {
			// MessageError is introduced by generated result/error lowering and can be
			// absent from markused's source-level call graph in tiny programs.
			g.writeln('string__free(&(((${concrete_ct}*)${object})->msg));')
		} else {
			g.gen_ownership_drop_value_inner(concrete_type, '*((${concrete_ct}*)${object})', depth + 1, mut expanding)
		}
		g.writeln('break;')
		g.indent--
		g.writeln('}')
	}
	g.writeln('default: break;')
	g.writeln('}')
	g.writeln(g.ownership_free_call(object))
	g.writeln('(${expr})._object = NULL;')
	g.writeln('(${expr})._object_is_boxed = false;')
	g.indent--
	g.writeln('}')
}

// gen_ownership_clone_ierror clones a failed result's IError without erasing its dynamic
// payload type. Result errors own pointer-backed implementations, so even an unboxed source
// receives independent storage in the clone.
fn (mut g FlatGen) gen_ownership_clone_ierror(id flat.NodeId) {
	tmp := g.tmp_count
	g.tmp_count++
	source := '_clone_ierror_source${tmp}'
	result := '_clone_ierror_result${tmp}'
	object := '${source}._object'
	g.write('({ IError ${source} = ')
	g.gen_expr(id)
	g.writeln(';')
	g.writeln('IError ${result} = ${source};')
	g.writeln('if (${object} != NULL && ${object} != builtin__none__._object && ${object} != builtin__error_sentinel._object) {')
	g.indent++
	g.writeln('switch (${source}._typ) {')
	mut iface_name_id := cgen_ierror_type_name_id
	if iface_name_id !in g.iface_impls && cgen_builtin_ierror_type_name_id in g.iface_impls {
		iface_name_id = cgen_builtin_ierror_type_name_id
	}
	for concrete_id in g.iface_impls[iface_name_id] or { []u32{} } {
		type_id := g.iface_type_id(iface_name_id, concrete_id)
		if type_id == 0 {
			continue
		}
		concrete_type := g.tc.parse_type(concrete_id)
		concrete_ct := g.value_c_type(concrete_type)
		g.writeln('case ${type_id}: {')
		g.indent++
		if concrete_id in [cgen_message_error_source_type, cgen_builtin_message_error_source_type] {
			value := '_clone_ierror_value${tmp}'
			g.writeln('${concrete_ct} ${value} = *((${concrete_ct}*)${object});')
			g.writeln('${value}.msg = string__clone(${value}.msg);')
			g.writeln('${result}._object = memdup(&${value}, sizeof(${concrete_ct}));')
			g.writeln('${result}._object_is_boxed = true;')
		} else {
			clone_method := g.resolve_method_name(concrete_id, 'clone')
			pointer_type := types.Type(types.Pointer{ base_type: concrete_type })
			has_compatible_clone := g.tc.ownership_type_has_clone_method(concrete_type)
				|| g.tc.ownership_type_has_clone_method(pointer_type)
			if clone_method.len > 0 && has_compatible_clone {
				params := g.tc.fn_param_types[clone_method] or { []types.Type{} }
				receiver := if params.len > 0 && params[0] is types.Pointer {
					'((${concrete_ct}*)${object})'
				} else {
					'*((${concrete_ct}*)${object})'
				}
				return_type := types.unalias_type(g.tc.fn_ret_types[clone_method] or { *concrete_type })
				if return_type is types.Pointer {
					g.write('${result}._object = ')
					g.gen_ownership_ierror_clone_method_call(clone_method, receiver, params)
					g.writeln(';')
					// A compatible pointer-returning clone creates independent owned storage.
					g.writeln('${result}._object_is_boxed = true;')
				} else {
					value := '_clone_ierror_value${tmp}'
					g.write('${concrete_ct} ${value} = ')
					g.gen_ownership_ierror_clone_method_call(clone_method, receiver, params)
					g.writeln(';')
					g.writeln('${result}._object = memdup(&${value}, sizeof(${concrete_ct}));')
					g.writeln('${result}._object_is_boxed = true;')
				}
			} else if fields := g.tc.ownership_ierror_clone_fields(concrete_type) {
				value := '_clone_ierror_value${tmp}'
				g.writeln('${concrete_ct} ${value} = *((${concrete_ct}*)${object});')
				g.gen_ownership_struct_fields_clone(concrete_type, value, fields, 0)
				g.writeln('${result}._object = memdup(&${value}, sizeof(${concrete_ct}));')
				g.writeln('${result}._object_is_boxed = true;')
			} else if g.ownership_type_requires_destruction(concrete_type, 0) {
				message := 'cannot retain borrowed Result error: `${flat.source_type_name(concrete_id)}` requires ownership destruction but has no compatible `clone()` method'
				g.writeln('v_panic(${g.interface_str_lit(message)});')
			} else {
				g.writeln('${result}._object = memdup(${object}, sizeof(${concrete_ct}));')
				g.writeln('${result}._object_is_boxed = true;')
			}
		}
		g.writeln('break;')
		g.indent--
		g.writeln('}')
	}
	g.writeln('default: break;')
	g.writeln('}')
	g.indent--
	g.writeln('}')
	g.write('${result}; })')
}

// gen_ownership_field_clone replaces the storage that `expr`, a shallow copy, shares with its
// source by copies of its own, for a field type that ownership_ierror_clone_fields accepts.
fn (mut g FlatGen) gen_ownership_field_clone(typ types.Type, expr string, depth int) {
	if depth > 64 || !g.ownership_type_requires_destruction(typ, depth) {
		return
	}
	match typ {
		types.Alias {
			g.gen_ownership_field_clone(typ.base_type, expr, depth + 1)
		}
		types.String {
			g.writeln('${expr} = string__clone(${expr});')
		}
		types.OptionType {
			g.writeln('if ((${expr}).ok) {')
			g.indent++
			g.gen_ownership_field_clone(typ.base_type, '(${expr}).value', depth + 1)
			g.indent--
			g.writeln('}')
		}
		types.Array {
			g.writeln('${expr} = array__clone_to_depth(&(${expr}), 0);')
			if g.ownership_type_requires_destruction(typ.elem_type, depth + 1) {
				idx := g.tmp_count
				g.tmp_count++
				elem_ct := g.value_c_type(typ.elem_type)
				g.writeln('for (int _clone_i${idx} = 0; _clone_i${idx} < (${expr}).len; _clone_i${idx}++) {')
				g.indent++
				g.gen_ownership_field_clone(typ.elem_type, '(*((${elem_ct}*)array_get(${expr}, _clone_i${idx})))',
					depth + 1)
				g.indent--
				g.writeln('}')
			}
		}
		types.ArrayFixed {
			idx := g.tmp_count
			g.tmp_count++
			g.writeln('for (int _clone_i${idx} = 0; _clone_i${idx} < ${typ.len}; _clone_i${idx}++) {')
			g.indent++
			g.gen_ownership_field_clone(typ.elem_type, '(${expr})[_clone_i${idx}]', depth + 1)
			g.indent--
			g.writeln('}')
		}
		types.Struct {
			owner_id := typ.source_type_id()
			mut names := []string{}
			for field in g.tc.struct_fields_for_type(owner_id) {
				// A shared field keeps its handle, as the drop leaves it alone.
				if g.ownership_type_requires_destruction(field.typ, depth + 1)
					&& !g.tc.struct_field_is_shared(owner_id, field.name) {
					names << field.name
				}
			}
			owner := types.Type(typ)
			g.gen_ownership_struct_fields_clone(&owner, expr, names, depth)
		}
		else {}
	}
}

// gen_ownership_struct_fields_clone clones the fields `names` of the struct value `expr`.
fn (mut g FlatGen) gen_ownership_struct_fields_clone(owner &types.Type, expr string, names []string, depth int) {
	owner_id := owner.source_type_id()
	packed := g.struct_decl_pack_for_name(owner_id).len > 0
	for field in g.tc.struct_fields_for_type(owner_id) {
		if field.name !in names {
			continue
		}
		field_expr := '(${expr}).${g.field_c_name(owner, field.name)}'
		if packed {
			idx := g.tmp_count
			g.tmp_count++
			tmp := '_clone_packed${idx}'
			g.writeln('${g.value_c_type(field.typ)} ${tmp};')
			g.writeln('memcpy(&${tmp}, &(${field_expr}), sizeof(${tmp}));')
			g.gen_ownership_field_clone(field.typ, tmp, depth + 1)
			g.writeln('memcpy(&(${field_expr}), &${tmp}, sizeof(${tmp}));')
		} else {
			g.gen_ownership_field_clone(field.typ, field_expr, depth + 1)
		}
	}
}

fn (mut g FlatGen) gen_ownership_ierror_clone_method_call(method string, receiver string, params []types.Type) {
	g.write('${g.interface_method_call_cname(method)}(${receiver}')
	is_variadic := (g.tc.fn_variadic[method] or { false }) || g.fn_decl_is_variadic(method,
		method)
	for i in 1 .. params.len {
		param := params[i]
		if is_variadic && i == params.len - 1 && variadic_array_is_native(param) {
			continue
		}
		g.write(', ')
		if is_variadic && i == params.len - 1 && param is types.Array {
			c_elem := g.tc.c_type(param.elem_type)
			source := g.cpp_copy_source('(${c_elem}[]){0}')
			g.write('new_array_from_c_array(0, 0, sizeof(${c_elem}), ${source})')
		} else {
			clean_param := types.unalias_type(param)
			if clean_param is types.Pointer {
				g.gen_default_value_addr_for_type(clean_param.base_type)
			} else {
				g.gen_default_value_for_type(param)
			}
		}
	}
	g.write(')')
}

fn (g &FlatGen) ownership_type_requires_destruction(typ &types.Type, depth int) bool {
	if depth > 64 {
		return false
	}
	match typ {
		types.String, types.Array, types.Map, types.Interface, types.OptionType, types.ResultType,
		types.SumType {
			return true
		}
		types.Alias {
			return g.ownership_type_requires_destruction(typ.base_type, depth + 1)
		}
		types.MultiReturn {
			return typ.types.any(g.ownership_type_requires_destruction(it, depth + 1))
		}
		types.ArrayFixed {
			return g.ownership_type_requires_destruction(typ.elem_type, depth + 1)
		}
		types.FnType {
			return g.detached_spawn_drop
		}
		types.Struct {
			thread_name := flat.source_type_syntax(typ.source_type_id()).trimmed()
			if g.detached_spawn_drop && (thread_name == flat.source_type_id('thread')
				|| flat.source_type_query(thread_name).has(.thread_suffix) || flat.source_type_shape(thread_name).has(.thread_type)) {
				return true
			}
			if g.ownership_struct_destructor_method(typ.source_type_id()).len > 0 {
				return true
			}
			// Any member of a union may be the one set, so only its own `free()` can drop it.
			if typ.source_type_id() in g.tc.unions {
				return false
			}
			for field in g.tc.struct_fields_for_type(typ.source_type_id()) {
				if g.ownership_type_requires_destruction(field.typ, depth + 1) {
					return true
				}
			}
		}
		else {}
	}

	return false
}

fn (g &FlatGen) ownership_type_needs_drop(typ &types.Type, depth int) bool {
	if depth > 64 {
		return false
	}
	match typ {
		types.Alias {
			return g.ownership_type_needs_drop(typ.base_type, depth + 1)
		}
		types.OptionType {
			return g.ownership_type_needs_drop(typ.base_type, depth + 1)
		}
		types.ResultType {
			return g.ownership_type_needs_drop(typ.base_type, depth + 1)
		}
		types.Array {
			return g.ownership_type_needs_drop(typ.elem_type, depth + 1)
		}
		types.ArrayFixed {
			return g.ownership_type_needs_drop(typ.elem_type, depth + 1)
		}
		types.Map {
			return g.ownership_type_needs_drop(typ.key_type, depth + 1)
				|| g.ownership_type_needs_drop(typ.value_type, depth + 1)
		}
		types.SumType {
			for variant_source_id_3 in g.tc.sum_types.type_ids(g.resolve_sum_name(typ.source_type_id())) or { []u32{} } {
				variant_source_id_4 := variant_source_id_3

				if g.ownership_type_needs_drop(g.tc.parse_type(variant_source_id_4), depth + 1) {
					return true
				}
			}
		}
		types.Struct {
			if g.ownership_struct_destructor_method(typ.source_type_id()).len > 0 {
				return true
			}
			// Any member of a union may be the one set, so only its own `free()` can drop it.
			if typ.source_type_id() in g.tc.unions {
				return false
			}
			for field in g.tc.struct_fields_for_type(typ.source_type_id()) {
				if g.ownership_type_needs_drop(field.typ, depth + 1) {
					return true
				}
			}
		}
		else {}
	}

	return false
}

fn (mut g FlatGen) gen_lock_stmt(id flat.NodeId, node flat.Node) {
	active := g.gen_lock_enter(int(id), node) or {
		g.gen_lock_body_stmt(node)
		return
	}
	g.active_locks << active
	g.gen_lock_body_stmt(node)
	g.active_locks.delete_last()
	g.gen_lock_leave(active)
}

fn (mut g FlatGen) gen_lock_body_stmt(node flat.Node) {
	if node.children_count > 0 {
		body_id := g.a.child(&node, node.children_count - 1)
		if int(body_id) >= 0 {
			body := g.a.nodes[int(body_id)]
			if body.kind == .block {
				g.gen_node(body_id)
			} else if body.kind == .expr_stmt {
				g.gen_node(body_id)
			} else {
				g.gen_expr(body_id)
				g.writeln(';')
			}
		}
	}
}

fn (g &FlatGen) lock_expr_result_type(node flat.Node) types.Type {
	if node.typ != 0 {
		typ := g.parse_node_type(&node)
		if typ !is types.Unknown && typ !is types.Void {
			return typ
		}
	}
	if node.children_count == 0 {
		return types.Type(types.void_)
	}
	body_id := g.a.child(&node, node.children_count - 1)
	if int(body_id) < 0 {
		return types.Type(types.void_)
	}
	body := g.a.nodes[int(body_id)]
	if body.kind == .block && body.children_count > 0 {
		last_id := g.a.child(&body, body.children_count - 1)
		last := g.a.nodes[int(last_id)]
		if last.kind == .expr_stmt && last.children_count > 0 {
			return *g.usable_expr_type(g.a.child(&last, 0))
		}
		return *g.usable_expr_type(last_id)
	}
	if body.kind == .expr_stmt && body.children_count > 0 {
		return *g.usable_expr_type(g.a.child(&body, 0))
	}
	return *g.usable_expr_type(body_id)
}

fn (mut g FlatGen) gen_lock_expr_result_assign(tmp string, result_type types.Type, id flat.NodeId) {
	if int(id) < 0 || int(id) >= g.a.nodes.len {
		return
	}
	node := g.a.nodes[int(id)]
	if result_type is types.MultiReturn {
		if g.gen_lock_expr_multi_return_assign(tmp, result_type, id, node) {
			return
		}
	}
	if node.kind == .expr_stmt && node.children_count > 0 {
		g.gen_lock_expr_result_value_assign(tmp, result_type, g.a.child(&node, 0))
		return
	}
	if node.kind == .block {
		if node.children_count == 0 {
			return
		}
		last_idx := int(node.children_count) - 1
		for i in 0 .. last_idx {
			g.gen_node(g.a.child(&node, i))
		}
		g.gen_lock_expr_result_assign(tmp, result_type, g.a.child(&node, last_idx))
		return
	}
	if g.is_expr_kind(node.kind) {
		g.gen_lock_expr_result_value_assign(tmp, result_type, id)
		return
	}
	g.gen_node(id)
}

fn (mut g FlatGen) gen_lock_expr_result_value_assign(tmp string, result_type types.Type, value_id flat.NodeId) {
	if fixed := array_fixed_type(result_type) {
		// C arrays are not assignable; the result is a wrapper struct (see gen_lock_expr).
		g.gen_fixed_array_copy_from_node('${tmp}.ret_arr', value_id, fixed)
		return
	}
	g.write('${tmp} = ')
	g.gen_expr_with_expected_type(value_id, result_type)
	g.writeln(';')
}

fn (mut g FlatGen) gen_lock_expr_multi_return_assign(tmp string, result_type types.MultiReturn, _id flat.NodeId, node flat.Node) bool {
	if node.kind == .block {
		if _ := g.multi_return_tail_parts(&node, result_type.types.len) {
			g.write('${tmp} = ')
			_ = g.gen_multi_return_block_expr(&node, result_type)
			g.writeln(';')
			return true
		}
		if _ := g.multi_return_value_exprs_in_block(&node, result_type.types.len) {
			g.write('${tmp} = ({')
			_ = g.gen_multi_return_block_field_assigns(tmp, result_type, &node)
			g.write('${tmp};})')
			g.writeln(';')
			return true
		}
		return false
	}
	if node.kind != .expr_stmt || node.children_count != result_type.types.len {
		return false
	}
	for i in 0 .. node.children_count {
		value_id := g.a.child(&node, i)
		field := '${tmp}.arg${i}'
		if fixed := array_fixed_type(result_type.types[i]) {
			g.gen_fixed_array_copy_from_node(field, value_id, fixed)
			continue
		}
		g.write('${field} = ')
		g.gen_expr_with_expected_type(value_id, result_type.types[i])
		g.writeln(';')
	}
	return true
}

fn (mut g FlatGen) gen_multi_return_block_field_assigns(tmp string, result_type types.MultiReturn, block &flat.Node) bool {
	value_ids := g.multi_return_value_exprs_in_block(block, result_type.types.len) or {
		return false
	}
	mut value_idx := 0
	for i in 0 .. block.children_count {
		child_id := g.a.child(block, i)
		child := g.a.nodes[int(child_id)]
		if child.kind == .expr_stmt && child.children_count > 0 {
			mut consumed := false
			for j in 0 .. child.children_count {
				expr_id := g.a.child(&child, j)
				if value_idx < value_ids.len && expr_id == value_ids[value_idx] {
					field := '${tmp}.arg${value_idx}'
					if fixed := array_fixed_type(result_type.types[value_idx]) {
						g.gen_fixed_array_copy_from_node(field, expr_id, fixed)
					} else {
						g.write('${field} = ')
						g.gen_expr_with_expected_type(expr_id, result_type.types[value_idx])
						g.writeln(';')
					}
					value_idx++
					consumed = true
				}
			}
			if consumed {
				continue
			}
		}
		g.gen_node(child_id)
	}
	return value_idx == result_type.types.len
}

fn (g &FlatGen) multi_return_value_exprs_in_block(block &flat.Node, count int) ?[]flat.NodeId {
	if count <= 0 {
		return none
	}
	mut values := []flat.NodeId{cap: count}
	for i in 0 .. block.children_count {
		child_id := g.a.child(block, i)
		child := g.a.nodes[int(child_id)]
		if child.kind != .expr_stmt || child.children_count == 0 {
			continue
		}
		for j in 0 .. child.children_count {
			expr_id := g.a.child(&child, j)
			typ := g.usable_expr_type(expr_id)
			if typ is types.Void || typ is types.Unknown {
				continue
			}
			values << expr_id
		}
	}
	if values.len != count {
		return none
	}
	return values
}

fn (mut g FlatGen) gen_lock_expr(id flat.NodeId, node flat.Node) {
	result_type := if g.expected_expr_type is types.MultiReturn {
		types.Type(g.expected_expr_type)
	} else {
		g.tc.expr_type(id) or { g.lock_expr_result_type(node) }
	}
	if result_type is types.Void || result_type is types.Unknown {
		g.write('({')
		active := g.gen_lock_enter(int(id), node) or {
			g.gen_lock_body_stmt(node)
			g.write('0;})')
			return
		}
		g.active_locks << active
		g.gen_lock_body_stmt(node)
		g.active_locks.delete_last()
		g.gen_lock_leave(active)
		g.write('0;})')
		return
	}
	// A fixed array is returned in a one-field struct, as an `if` expression does: a C
	// array can neither be assigned nor be the value of a statement expression (it would
	// decay to the address of the block-scoped temporary).
	fixed := array_fixed_type(result_type)
	ct := if fixed_type := fixed {
		'struct { ${g.fixed_array_c_type(fixed_type)} ret_arr; }'
	} else {
		g.value_c_type(result_type)
	}
	tmp := g.tmp_name()
	result_expr := if fixed != none { '${tmp};}).ret_arr' } else { '${tmp};})' }
	g.write('({ ${ct} ${tmp};')
	active := g.gen_lock_enter(int(id), node) or {
		if node.children_count > 0 {
			body_id := g.a.child(&node, node.children_count - 1)
			if int(body_id) >= 0 {
				g.gen_lock_expr_result_assign(tmp, result_type, body_id)
			}
		}
		g.write(result_expr)
		return
	}
	g.active_locks << active
	if node.children_count > 0 {
		body_id := g.a.child(&node, node.children_count - 1)
		if int(body_id) >= 0 {
			body := g.a.nodes[int(body_id)]
			if body.kind == .block {
				defer_start := g.defers.len
				last_idx := int(body.children_count) - 1
				for i in 0 .. last_idx {
					g.gen_node(g.a.child(&body, i))
				}
				if last_idx >= 0 {
					last_id := g.a.child(&body, last_idx)
					g.gen_lock_expr_result_assign(tmp, result_type, last_id)
				}
				g.gen_defers_from(defer_start)
				g.trim_defers(defer_start)
				if g.block_consumes_scope_ownership_drops(body) {
					// The value can share the storage of a local of the block, so the locals
					// are not freed here. The record is still used, or the next scopes would
					// free the wrong locals.
					_ = g.take_scope_ownership_drops()
				}
			} else {
				g.gen_lock_expr_result_assign(tmp, result_type, body_id)
			}
		}
	}
	g.active_locks.delete_last()
	g.gen_lock_leave(active)
	g.write(result_expr)
}

struct FlatSelectCase {
	branch_id  flat.NodeId
	channel_id flat.NodeId
	value_id   flat.NodeId = flat.empty_node
	lhs_id     flat.NodeId = flat.empty_node
	body_start int
	is_push    bool
	is_decl    bool
}

fn (g &FlatGen) select_channel_elem_type(channel_id flat.NodeId, value_id flat.NodeId) types.Type {
	channel_type := concrete_receiver_type(g.usable_expr_type(channel_id))
	if channel_type is types.Channel {
		return *channel_type.elem_type
	}
	if int(value_id) >= 0 {
		return *g.usable_expr_type(value_id)
	}
	return types.Unknown{}
}

fn (mut g FlatGen) gen_select(id flat.NodeId, node flat.Node, is_expr bool) {
	mut cases := []FlatSelectCase{}
	mut exception_branch := flat.empty_node
	mut timeout_id := flat.empty_node
	for i in 0 .. node.children_count {
		branch_id := g.a.child(&node, i)
		if int(branch_id) < 0 || int(branch_id) >= g.a.nodes.len {
			continue
		}
		branch := g.a.nodes[int(branch_id)]
		if branch.kind != .select_branch || branch.children_count == 0 {
			if branch.value == 'else' {
				exception_branch = branch_id
			}
			continue
		}
		if branch.value == 'else' {
			exception_branch = branch_id
			continue
		}
		first_id := g.a.child(&branch, 0)
		first := g.a.nodes[int(first_id)]
		if first.kind == .infix && first.op == .arrow && first.children_count >= 2 {
			cases << FlatSelectCase{
				branch_id:  branch_id
				channel_id: g.a.child(&first, 0)
				value_id:   g.a.child(&first, 1)
				body_start: 1
				is_push:    true
			}
			continue
		}
		if branch.value in ['recv', 'recv_assign'] && branch.children_count >= 2 {
			second_id := g.a.child(&branch, 1)
			second := g.a.nodes[int(second_id)]
			if second.kind == .prefix && second.op == .arrow && second.children_count > 0 {
				cases << FlatSelectCase{
					branch_id:  branch_id
					channel_id: g.a.child(&second, 0)
					value_id:   second_id
					lhs_id:     first_id
					body_start: 2
					is_decl:    branch.value == 'recv'
				}
				continue
			}
		}
		if first.kind == .prefix && first.op == .arrow && first.children_count > 0 {
			cases << FlatSelectCase{
				branch_id:  branch_id
				channel_id: g.a.child(&first, 0)
				value_id:   first_id
				body_start: 1
			}
			continue
		}
		exception_branch = branch_id
		timeout_id = first_id
	}

	if is_expr {
		g.write('({')
		g.writeln('')
	}
	mut temps := []string{cap: cases.len}
	mut elem_types := []types.Type{cap: cases.len}
	for select_case in cases {
		elem_type := g.select_channel_elem_type(select_case.channel_id, select_case.value_id)
		elem_types << elem_type
		ct := g.value_c_type(elem_type)
		tmp := g.tmp_name()
		temps << tmp
		if select_case.is_push {
			if fixed := array_fixed_type(elem_type) {
				g.writeln('${ct} ${tmp};')
				g.gen_fixed_array_copy_from_node(tmp, select_case.value_id, fixed)
			} else {
				g.write('${ct} ${tmp} = ')
				g.gen_expr_with_expected_type(select_case.value_id, elem_type)
				g.writeln(';')
			}
		} else if array_fixed_type(elem_type) != none {
			g.writeln('${ct} ${tmp} = {0};')
		} else {
			g.writeln('${ct} ${tmp} = (${ct}){0};')
		}
	}
	select_result := g.tmp_name()
	if cases.len == 0 && int(timeout_id) >= 0 {
		g.write('time__sleep(')
		g.gen_expr(timeout_id)
		g.writeln(');')
		g.writeln('int ${select_result} = -1;')
	} else if cases.len == 0 && int(exception_branch) < 0 {
		// Empty `select {}` with no timeout/else blocks forever.
		g.writeln('for (;;) { time__sleep(1000000000LL); }')
		g.writeln('int ${select_result} = -1;')
	} else if cases.len == 0 {
		// Empty select with only an else branch: take the else path.
		g.writeln('int ${select_result} = -1;')
	} else {
		channels := g.tmp_name()
		directions := g.tmp_name()
		objects := g.tmp_name()
		g.write('Array ${channels} = new_array_from_c_array(${cases.len}, ${cases.len}, sizeof(sync__Channel*), ${g.cpp_copy_source_prefix()}(sync__Channel*[]){')
		for i, select_case in cases {
			if i > 0 {
				g.write(', ')
			}
			g.write('(sync__Channel*)(')
			g.gen_channel_try_receiver(select_case.channel_id)
			g.write(')')
		}
		g.writeln('}${g.cpp_copy_source_suffix()});')
		g.write('Array ${directions} = new_array_from_c_array(${cases.len}, ${cases.len}, sizeof(int), ${g.cpp_copy_source_prefix()}(int[]){')
		for i, select_case in cases {
			if i > 0 {
				g.write(', ')
			}
			g.write(if select_case.is_push { '1' } else { '0' })
		}
		g.writeln('}${g.cpp_copy_source_suffix()});')
		g.write('Array ${objects} = new_array_from_c_array(${cases.len}, ${cases.len}, sizeof(void*), ${g.cpp_copy_source_prefix()}(void*[]){')
		for i, tmp in temps {
			if i > 0 {
				g.write(', ')
			}
			g.write('(void*)&${tmp}')
		}
		g.writeln('}${g.cpp_copy_source_suffix()});')
		select_fn := if is_expr { 'sync__channel_select' } else { 'sync__channel_select_lang' }
		g.write('int ${select_result} = ${select_fn}(&${channels}, ${directions}, &${objects}, ')
		if int(timeout_id) >= 0 {
			g.gen_expr(timeout_id)
		} else if int(exception_branch) >= 0 {
			g.write('-1')
		} else {
			g.write('((i64)9223372036854775807LL)')
		}
		g.writeln(');')
		g.writeln('array__free(&${objects});')
		g.writeln('array__free(&${directions});')
		g.writeln('array__free(&${channels});')
	}

	for i, select_case in cases {
		if i == 0 {
			g.writeln('if (${select_result} == ${i}) {')
		} else {
			g.writeln('else if (${select_result} == ${i}) {')
		}
		g.indent++
		g.push_scope()
		defer_start := g.defers.len
		g.enter_conditional_branch(true)
		if !select_case.is_push && int(select_case.lhs_id) >= 0 {
			lhs := g.a.nodes[int(select_case.lhs_id)]
			if lhs.kind != .ident || lhs.value != '_' {
				// The select statement's own line directive is many C lines above.
				g.write_line_directive(lhs)
				if select_case.is_decl {
					ct := g.value_c_type(elem_types[i])
					if lhs.kind == .ident && array_fixed_type(elem_types[i]) != none {
						lhs_name := g.local_decl_cname(lhs.value)
						g.writeln('${ct} ${lhs_name};')
						g.writeln('memmove(${lhs_name}, ${temps[i]}, sizeof(${ct}));')
					} else {
						g.write('${ct} ')
						if lhs.kind == .ident {
							g.write(g.local_decl_cname(lhs.value))
						} else {
							gen_expr_lvalue(mut g, select_case.lhs_id)
						}
						g.writeln(' = ${temps[i]};')
					}
					if lhs.kind == .ident {
						owner := g.tc.cur_scope.insert_with_owner_id(lhs.name_id(), lhs.value, elem_types[i])
						g.track_local_pointer_storage_decl(lhs, owner, elem_types[i], ct)
					}
				} else {
					lhs_type := g.usable_expr_type(select_case.lhs_id)
					expected := g.assign_rhs_expected_type(select_case.lhs_id, lhs_type)
					if array_fixed_type(expected) != none
						&& g.fixed_array_decay_shape_equal(elem_types[i], expected, false) {
						g.write('memmove(')
						gen_expr_lvalue(mut g, select_case.lhs_id)
						g.writeln(', ${temps[i]}, sizeof(${g.value_c_type(expected)}));')
					} else {
						gen_expr_lvalue(mut g, select_case.lhs_id)
						g.write(' = ')
						g.gen_select_receive_value(temps[i], elem_types[i], expected)
						g.writeln(';')
					}
				}
			}
		}
		branch := g.a.nodes[int(select_case.branch_id)]
		for j in select_case.body_start .. branch.children_count {
			g.gen_node(g.a.child(&branch, j))
		}
		g.gen_defers_from(defer_start)
		g.gen_scope_ownership_drops()
		g.trim_defers(defer_start)
		g.leave_conditional_branch()
		g.pop_scope()
		g.indent--
		g.writeln('}')
	}
	if int(exception_branch) >= 0 {
		exception_test := if int(timeout_id) < 0 && !is_expr {
			'${select_result} == -1 || ${select_result} == -2'
		} else {
			'${select_result} == -1'
		}
		if cases.len == 0 {
			g.writeln('if (${exception_test}) {')
		} else {
			g.writeln('else if (${exception_test}) {')
		}
		g.indent++
		g.push_scope()
		defer_start := g.defers.len
		g.enter_conditional_branch(true)
		branch := g.a.nodes[int(exception_branch)]
		body_start := if branch.value == 'else' { 0 } else { 1 }
		for j in body_start .. branch.children_count {
			g.gen_node(g.a.child(&branch, j))
		}
		g.gen_defers_from(defer_start)
		g.gen_scope_ownership_drops()
		g.trim_defers(defer_start)
		g.leave_conditional_branch()
		g.pop_scope()
		g.indent--
		g.writeln('}')
	}
	if is_expr {
		g.writeln('${select_result} != -2; })')
	}
	_ = id
}

fn (mut g FlatGen) gen_select_receive_value(expr string, actual types.Type, expected types.Type) {
	expected_base := unalias_type(expected)
	actual_base := unalias_type(actual)
	if expected_base is types.OptionType || expected_base is types.ResultType {
		if actual_base is types.OptionType || actual_base is types.ResultType {
			expected_payload := if expected_base is types.OptionType {
				expected_base.base_type
			} else {
				(expected_base as types.ResultType).base_type
			}
			actual_payload := if actual_base is types.OptionType {
				actual_base.base_type
			} else {
				(actual_base as types.ResultType).base_type
			}
			expected_ct := g.optional_type_name(expected_base)
			actual_ct := g.optional_type_name(actual_base)
			if expected_ct == actual_ct {
				g.write(expr)
				return
			}
			g.write('((${expr}).ok ? (${expected_ct}){.ok = true')
			if expected_payload !is types.Void {
				g.write(', .value = ')
				g.gen_select_receive_value('(${expr}).value', actual_payload, expected_payload)
			}
			g.write('} : (${expected_ct}){.ok = false${g.optional_error_field(expected_ct, '(${expr})')}})')
			return
		}
		base_type := if expected_base is types.OptionType {
			expected_base.base_type
		} else {
			(expected_base as types.ResultType).base_type
		}
		ct := g.optional_type_name(expected_base)
		if base_type is types.Void {
			g.write('(${ct}){.ok = true}')
			return
		}
		g.write('(${ct}){.ok = true, .value = ')
		g.gen_select_receive_value(expr, actual, base_type)
		g.write('}')
		return
	}
	if expected !is types.Pointer && actual is types.Pointer
		&& g.type_names_match(actual.base_type, expected) {
		g.write('*${expr}')
		return
	}
	if g.gen_select_receive_array_value(expr, actual_base, expected_base) {
		return
	}
	if g.gen_select_receive_map_value(expr, actual_base, expected_base) {
		return
	}
	if g.gen_select_receive_interface_value(expr, actual_base, expected_base) {
		return
	}
	if g.gen_select_receive_sum_value(expr, actual_base, expected_base) {
		return
	}
	g.write(expr)
}

fn (mut g FlatGen) gen_select_receive_array_value(expr string, actual types.Type, expected types.Type) bool {
	if expected !is types.Array {
		return false
	}
	expected_array := expected as types.Array
	expected_elem := unalias_type(expected_array.elem_type)
	mut actual_elem := types.Type(types.void_)
	mut source := ''
	mut source_len := ''
	mut source_value := ''
	mut free_source := false
	if actual is types.Array {
		actual_elem = unalias_type(actual.elem_type)
		if actual_elem.source_type_id() == expected_elem.source_type_id() {
			return false
		}
		source = g.tmp_name()
		source_len = '${source}.len'
		actual_elem_ct := g.value_c_type(actual_elem)
		source_value = '*(${actual_elem_ct}*)array_get(${source}, '
		free_source = true
	} else if actual is types.ArrayFixed {
		actual_elem = unalias_type(actual.elem_type)
		source_len = g.fixed_array_len_value(actual)
		source_value = '${expr}['
	} else {
		return false
	}
	out := g.tmp_name()
	idx := g.tmp_name()
	expected_elem_ct := g.value_c_type(expected_elem)
	if free_source {
		g.write('({ Array ${source} = ${expr}; ')
	} else {
		g.write('({ ')
	}
	g.write('Array ${out} = __new_array(${source_len}, ${source_len}, sizeof(${expected_elem_ct})); ')
	g.write('for (int ${idx} = 0; ${idx} < ${source_len}; ${idx}++) { ((${expected_elem_ct}*)${out}.data)[${idx}] = ')
	if free_source {
		g.gen_select_receive_value('${source_value}${idx})', actual_elem, expected_elem)
	} else {
		g.gen_select_receive_value('${source_value}${idx}]', actual_elem, expected_elem)
	}
	g.write('; } ')
	if free_source {
		g.write('array__free(&${source}); ')
	}
	g.write('${out}; })')
	return true
}

fn (mut g FlatGen) gen_select_receive_map_value(expr string, actual types.Type, expected types.Type) bool {
	if actual !is types.Map || expected !is types.Map {
		return false
	}
	actual_map := actual as types.Map
	expected_map := expected as types.Map
	actual_key := unalias_type(actual_map.key_type)
	expected_key := unalias_type(expected_map.key_type)
	actual_value := unalias_type(actual_map.value_type)
	expected_value := unalias_type(expected_map.value_type)
	if actual_key.source_type_id() == expected_key.source_type_id() && actual_value.source_type_id() == expected_value.source_type_id() {
		return false
	}
	source := g.tmp_name()
	out := g.tmp_name()
	keys := g.tmp_name()
	idx := g.tmp_name()
	source_key := g.tmp_name()
	key := g.tmp_name()
	source_value := g.tmp_name()
	value := g.tmp_name()
	actual_key_ct := g.map_key_temp_c_type(actual_key)
	expected_key_ct := g.map_key_temp_c_type(expected_key)
	actual_value_ct := g.value_c_type(actual_value)
	expected_value_ct := g.value_c_type(expected_value)
	g.write('({ map ${source} = ${expr}; map ${out} = ')
	g.write_new_map(expected_key, expected_value)
	g.write('; Array ${keys} = map__keys(&${source}); ')
	g.write('for (int ${idx} = 0; ${idx} < ${keys}.len; ${idx}++) { ')
	g.write('${actual_key_ct} ${source_key} = *(${actual_key_ct}*)array_get(${keys}, ${idx}); ')
	g.write('${actual_value_ct} ${source_value} = *(${actual_value_ct}*)map__get_check(&${source}, &${source_key}); ')
	g.write('${expected_key_ct} ${key} = ')
	g.gen_select_receive_value(source_key, actual_key, expected_key)
	g.write('; ${expected_value_ct} ${value} = ')
	g.gen_select_receive_value(source_value, actual_value, expected_value)
	g.write('; map__set(&${out}, &${key}, &${value}); ${source}.data->free_fn(&${source_key}); } ')
	g.write('array__free(&${keys}); map__free(&${source}); ${out}; })')
	return true
}

fn (mut g FlatGen) gen_select_receive_interface_value(expr string, actual types.Type, expected types.Type) bool {
	iface_type := if expected is types.Alias { *expected.base_type } else { expected }
	if iface_type !is types.Interface {
		return false
	}
	iface := iface_type as types.Interface
	actual_clean := if actual is types.Pointer { *actual.base_type } else { actual }
	actual_base := actual_clean
	if actual_base is types.Interface {
		return false
	}
	if actual_base.source_type_id() == 0 {
		return false
	}
	type_id := g.iface_type_id_for_concrete(iface.source_type_id(), actual_clean)
	ct := g.tc.c_type(types.Type(iface))
	concrete_ct := g.tc.c_type(actual_base)
	fields := g.interface_cached_fields(iface.source_type_id())
	if fields.len > 0 {
		tmp := g.tmp_count
		g.tmp_count++
		if actual is types.Pointer {
			g.write('({ ${concrete_ct}* _iface${tmp} = ${expr}; (${ct}){._typ = ${type_id}, ._object = _iface${tmp}, ._object_is_boxed = false')
			for field in fields {
				field_ct := g.tc.c_type(field.typ)
				field_name := g.cname(field.name)
				g.write(', .${field_name} = _iface${tmp} ? _iface${tmp}->${field_name} : (${field_ct}){0}')
			}
		} else {
			g.write('({ ${concrete_ct} _iface${tmp} = ${expr}; (${ct}){._typ = ${type_id}, ._object = memdup(&_iface${tmp}, sizeof(${concrete_ct})), ._object_is_boxed = true')
			for field in fields {
				g.write(', .${g.cname(field.name)} = _iface${tmp}.${g.cname(field.name)}')
			}
		}
		g.write('}; })')
		return true
	}
	g.write('(${ct}){._typ = ${type_id}, ._object = ')
	if actual is types.Pointer {
		g.write('${expr}, ._object_is_boxed = false')
	} else {
		g.write('memdup(&${expr}, sizeof(${concrete_ct})), ._object_is_boxed = true')
	}
	g.write('}')
	return true
}

fn (mut g FlatGen) gen_select_receive_sum_value(expr string, actual types.Type, expected types.Type) bool {
	sum_type0 := if expected is types.Alias { *expected.base_type } else { expected }
	if sum_type0 !is types.SumType {
		return false
	}
	raw_actual := actual
	actual_base := if raw_actual is types.Alias { *raw_actual.base_type } else { raw_actual }
	if actual_base is types.SumType {
		return false
	}
	sum_type := sum_type0 as types.SumType
	sum_name_id := g.resolve_sum_name(sum_type.source_type_id())
	variants := g.tc.sum_types.type_ids(sum_name_id) or { return false }
	mut actual_type := raw_actual
	mut variant_id := g.resolve_variant(sum_name_id, actual_type.source_type_id())
	if variant_id !in variants {
		actual_type = actual_base
		variant_id = g.resolve_variant(sum_name_id, actual_type.source_type_id())
	}
	if variant_id !in variants {
		return false
	}
	variant_type := g.tc.parse_type(variant_id)
	ct := g.tc.c_type(sum_type0)
	idx := g.sum_type_index(sum_name_id, variant_id)
	field := sum_field_name(flat.source_type_name(variant_id))
	g.write(g.sum_initializer_prefix(sum_name_id, ct, idx, field, false))
	if actual_type is types.Pointer && g.type_names_match(actual_type.base_type, variant_type) {
		g.write('*')
	}
	g.write(expr)
	g.write(g.sum_initializer_suffix(false))
	return true
}

// gen_node emits node output for c.
@[direct_array_access]
fn (mut g FlatGen) gen_node(id flat.NodeId) {
	if int(id) < 0 || int(id) >= g.a.nodes.len {
		return
	}
	node := g.a.nodes[int(id)]
	if node.kind !in [.label_stmt, .for_stmt, .for_in_stmt] {
		g.pending_loop_label = ''
	}
	g.in_return = false
	g.write_coverage_point(node)
	g.write_line_directive(node)
	match node.kind {
		.fn_decl, .c_fn_decl, .struct_decl, .type_decl, .enum_decl, .interface_decl {
			return
		}
		.expr_stmt {
			child_id := g.a.child(&node, 0)
			if int(child_id) < 0 || int(child_id) >= g.a.nodes.len {
				return
			}
			child := g.a.nodes[int(child_id)]
			if child.kind == .select_stmt {
				g.gen_select(child_id, child, false)
				return
			}
			if child.kind == .or_expr {
				g.gen_or_expr_stmt(child)
				return
			} else if g.gen_split_array_append_expr_stmt(child) {
				return
			} else if child.kind == .call && g.gen_guarded_anon_self_call_stmt(child) {
				return
			} else if child.kind == .infix && child.op == .left_shift {
				lhs_id := g.a.child(&child, 0)
				if child.value == 'push_many' {
					rhs_id := g.a.child(&child, 1)
					lhs_arr_type := types.unwrap_pointer(g.usable_expr_type(lhs_id))
					if lhs_arr := array_like_type(lhs_arr_type) {
						if g.array_push_rhs_is_sum_variant_value(rhs_id, lhs_arr.elem_type) {
							g.gen_array_push_one_stmt(lhs_id, rhs_id, lhs_arr.elem_type)
							return
						}
					}
					g.gen_array_push_many_stmt(lhs_id, rhs_id)
				} else if child.value == 'push' {
					push_rhs_id := g.a.child(&child, 1)
					mut c_elem := if child.typ != 0 {
						g.tc.c_type(g.tc.parse_resolution_type(child.typ))
					} else {
						'string'
					}
					lhs_arr_type := types.unwrap_pointer(g.usable_expr_type(lhs_id))
					if lhs_arr := array_like_type(lhs_arr_type) {
						push_rhs_clean := types.unwrap_pointer(g.usable_expr_type(push_rhs_id))
						if rhs_arr := array_like_type(push_rhs_clean) {
							if g.tc.c_type(lhs_arr.elem_type) !in ['array', 'Array'] && !g.array_push_rhs_is_sum_variant_value(push_rhs_id, lhs_arr.elem_type)
								&& g.tc.c_type(lhs_arr.elem_type) == g.tc.c_type(rhs_arr.elem_type) {
								g.gen_array_push_many_stmt(lhs_id, push_rhs_id)
								return
							}
						} else if rhs_fixed := array_fixed_type(push_rhs_clean) {
							if g.tc.c_type(lhs_arr.elem_type) !in ['array', 'Array'] && !g.array_push_rhs_is_sum_variant_value(push_rhs_id, lhs_arr.elem_type)
								&& g.tc.c_type(lhs_arr.elem_type) == g.tc.c_type(rhs_fixed.elem_type) {
								g.gen_array_push_many_stmt(lhs_id, push_rhs_id)
								return
							}
						}
						c_elem = g.tc.c_type(lhs_arr.elem_type)
					}
					lhs_is_ptr := g.tc.resolve_type(lhs_id) is types.Pointer
					g.write('array_push(')
					g.gen_array_push_target(lhs_id, lhs_is_ptr)
					g.write(', &(${c_elem}[]){')
					if lhs_arr := array_like_type(lhs_arr_type) {
						g.gen_expr_with_expected_type(push_rhs_id, lhs_arr.elem_type)
					} else {
						g.gen_expr(push_rhs_id)
					}
					g.writeln('});')
				} else {
					lhs_type := g.usable_expr_type(lhs_id)
					clean := types.unwrap_pointer(lhs_type)
					if lhs_arr := array_like_type(clean) {
						rhs_id := g.a.child(&child, 1)
						rhs_type := g.usable_expr_type(rhs_id)
						rhs_clean := types.unwrap_pointer(rhs_type)
						if rhs_arr := array_like_type(rhs_clean) {
							if g.tc.c_type(lhs_arr.elem_type) !in ['array', 'Array'] && !g.array_push_rhs_is_sum_variant_value(rhs_id, lhs_arr.elem_type)
								&& g.tc.c_type(lhs_arr.elem_type) == g.tc.c_type(rhs_arr.elem_type) {
								g.gen_array_push_many_stmt(lhs_id, rhs_id)
							} else {
								c_elem := g.tc.c_type(lhs_arr.elem_type)
								lhs_is_ptr := g.tc.resolve_type(lhs_id) is types.Pointer
								g.write('array_push(')
								g.gen_array_push_target(lhs_id, lhs_is_ptr)
								g.write(', &(${c_elem}[]){')
								g.gen_expr_with_expected_type(rhs_id, lhs_arr.elem_type)
								g.writeln('});')
							}
						} else if rhs_fixed := array_fixed_type(rhs_clean) {
							if g.tc.c_type(lhs_arr.elem_type) !in ['array', 'Array'] && !g.array_push_rhs_is_sum_variant_value(rhs_id, lhs_arr.elem_type)
								&& g.tc.c_type(lhs_arr.elem_type) == g.tc.c_type(rhs_fixed.elem_type) {
								g.gen_array_push_many_stmt(lhs_id, rhs_id)
							} else {
								c_elem := g.tc.c_type(lhs_arr.elem_type)
								lhs_is_ptr := g.tc.resolve_type(lhs_id) is types.Pointer
								g.write('array_push(')
								g.gen_array_push_target(lhs_id, lhs_is_ptr)
								g.write(', &(${c_elem}[]){')
								g.gen_expr_with_expected_type(rhs_id, lhs_arr.elem_type)
								g.writeln('});')
							}
						} else {
							c_elem := g.tc.c_type(lhs_arr.elem_type)
							lhs_is_ptr := g.tc.resolve_type(lhs_id) is types.Pointer
							g.write('array_push(')
							g.gen_array_push_target(lhs_id, lhs_is_ptr)
							g.write(', &(${c_elem}[]){')
							g.gen_expr(rhs_id)
							g.writeln('});')
						}
					} else {
						g.gen_expr(child_id)
						g.writeln(';')
					}
				}
			} else {
				if g.gen_scalar_array_push_call_stmt(child_id, child) {
					return
				}
				g.track_ierror_array_push_call_alias(child)
				if g.gen_autofree_print_fresh_arg(child_id, child) {
					return
				}
				if g.gen_autofree_discarded_owned_call(child_id, child) {
					return
				}
				if g.vrace && child.kind == .postfix && child.op in [.inc, .dec]
					&& child.children_count > 0 {
					g.gen_vrace_write(g.a.child(&child, 0))
				}
				g.gen_expr(child_id)
				g.writeln(';')
			}
		}
		.decl_assign {
			renamed_err := g.begin_err_decl(id, &node)
			g.gen_decl_assign(node)
			if renamed_err.len > 0 {
				// The declaration may have replaced the binding.
				g.bind_renamed_err(renamed_err, node.flags & flat.node_flag_implicit_result_error_decl != 0)
			}
		}
		.assign, .selector_assign {
			g.gen_assign(node)
		}
		.index_assign {
			g.gen_index_assign(node)
		}
		.return_stmt {
			g.in_return = true
			old_return_node_id := g.cur_return_node_id
			old_return_drops := g.cur_return_drops.clone()
			g.cur_return_node_id = int(id)
			g.cur_return_drops = g.take_return_stmt_ownership_drops(node, id)
			defer {
				g.cur_return_node_id = old_return_node_id
				g.cur_return_drops = old_return_drops
			}
			if node.value == propagation_return_value && node.children_count == 1 && g.is_current_option_test_fn() {
				value := g.a.child_node(&node, 0)
				if value.kind == .none_expr && value.children_count == 1 {
					g.writeln('if (__v_test_option_propagation_active) {')
					g.indent++
					err_name := g.tmp_name()
					g.write('IError ${err_name} = ')
					g.gen_expr(g.a.child(value, 0))
					g.writeln(';')
					g.gen_test_report_propagation_error(value, 'IError__msg(&${err_name})')
					g.writeln('__v_test_option_propagation_reported = 1;')
					g.indent--
					g.writeln('}')
				}
			}
			if g.gen_sum_local_transfer_return(node, id) {
				return
			}
			if g.cur_fn_ret is types.Enum {
				g.expected_enum = g.cur_fn_ret.source_type_id()
			}
			has_return_cleanup := g.has_pending_defers() || g.active_locks.len > 0
				|| g.profile_fn_active || g.cur_return_drops.len > 0
				|| g.loop_control_copybacks.len > 0 || g.loop_early_exit_cleanups.len > 0
			if node.children_count == 0 && g.cur_fn_ret is types.Void && g.can_jump_to_return_defers() {
				g.jump_to_return_defers()
				return
			}
			if node.children_count > 0 && has_return_cleanup {
				g.gen_return_with_defers(node)
				g.expected_enum = 0
				return
			}
			g.gen_return_cleanup()
			if node.children_count > 0 {
				ret_id := g.a.child(&node, 0)
				if int(ret_id) < 0 || int(ret_id) >= g.a.nodes.len {
					g.gen_default_return_stmt()
					g.expected_enum = 0
					return
				}
				if g.is_noreturn_call(ret_id) {
					g.gen_noreturn_return(ret_id)
					g.expected_enum = 0
					return
				}
				ret_node := g.a.nodes[int(ret_id)]
				if g.expr_is_error_call(ret_id)
					&& unalias_type(g.cur_fn_ret) !is types.OptionType {
					if g.cur_fn_ret_is_optional {
						ct := g.optional_type_name(g.cur_fn_ret)
						g.write('return ')
						g.gen_optional_error_from_call(ct, ret_node)
						g.writeln(';')
					} else {
						g.write('return ')
						g.gen_expr(ret_id)
						g.writeln(';')
					}
					return
				}
				if g.cur_fn_ret_is_optional {
					ct := g.optional_type_name(g.cur_fn_ret)
					base := g.cur_fn_ret_base
					if return_node_is_direct_optional_forward(node.value)
						&& g.expr_really_returns_optional(ret_id) {
						g.write('return ')
						if converted := g.optional_forward_return_abi_expr(ret_id, ct) {
							g.write(converted)
						} else {
							g.gen_expr(ret_id)
						}
						g.writeln(';')
						return
					}
					if err_id := g.optional_error_payload_err_expr(ret_id) {
						g.write('return (${ct}){.ok = false, .err = ')
						if err := g.result_error_from_expr_string(err_id) {
							g.write(err)
						} else {
							g.gen_expr_with_expected_type(err_id, g.tc.parse_type(flat.source_type_id('IError')))
						}
						g.writeln('};')
						return
					}
					// A wrapper on the first tuple member belongs to that member.
					if node.children_count == 1 {
						if optional_id := g.optional_literal_wrapped_expr(ret_id, g.cur_fn_ret) {
							g.write('return ')
							g.gen_expr_with_expected_type(optional_id, g.cur_fn_ret)
							g.writeln(';')
							return
						}
					}
					if base is types.MultiReturn && node.children_count > 1 {
						base_ct := g.value_c_type(base)
						if g.return_children_all_none(node) {
							g.writeln('return (${ct}){.ok = false};')
							return
						}
						if g.multi_return_types_have_fixed_array(base.types) {
							g.write('return ({ ${ct} __opt = {.ok = true}; ')
							tmp := g.gen_multi_return_temp(base_ct, base.types, node)
							g.writeln('__opt.value = ${tmp}; __opt; });')
							return
						}
						g.write('return (${ct}){.ok = true, .value = (${base_ct}){')
						for i in 0 .. node.children_count {
							if i > 0 {
								g.write(', ')
							}
							child_id := g.a.child(&node, i)
							if i < base.types.len
								&& g.gen_heap_local_address_expr(child_id, base.types[i]) {
							} else if i < base.types.len
								&& g.gen_bare_value_pointer_return_expr(child_id, base.types[i]) {
							} else if i < base.types.len
								&& g.gen_pointer_value_return_expr(child_id, base.types[i]) {
							} else if i < base.types.len {
								g.gen_expr_with_expected_type(child_id, base.types[i])
							} else {
								g.gen_expr(child_id)
							}
						}
						g.writeln('}};')
						return
					}
					if base is types.MultiReturn {
						expr_type := g.usable_expr_type(ret_id)
						if ret_node.kind in [.block, .if_expr] || expr_type is types.MultiReturn {
							g.write('return (${ct}){.ok = true, .value = ')
							g.gen_expr_with_expected_type(ret_id, base)
							g.writeln('};')
							return
						}
					}
					if ret_node.kind == .none_expr {
						g.writeln('return (${ct}){.ok = false};')
						return
					}
					if base is types.Void {
						raw_expr_type := g.tc.resolve_type(ret_id)
						expr_type := g.usable_expr_type(ret_id)
						call_ret_type := g.local_fn_call_return_type(ret_id, ret_node)
						decl_ret_type := g.declared_call_return_type(ret_id)
						if g.expr_really_returns_optional(ret_id)
							&& (g.optional_result_matches_base(raw_expr_type, base)
								|| g.optional_result_matches_base(expr_type, base)
								|| g.optional_result_matches_base(call_ret_type, base)
								|| g.optional_result_matches_base(decl_ret_type, base)) {
							g.write('return ')
							g.gen_expr(ret_id)
							g.writeln(';')
							return
						}
						if g.cur_fn_ret is types.ResultType {
							if err := g.result_error_from_expr_string(ret_id) {
								g.writeln('return (${ct}){.ok = false, .err = ${err}};')
								return
							}
						}
						g.writeln('return (${ct}){.ok = false};')
					} else if fixed := array_fixed_type(base) {
						if g.cur_fn_ret is types.ResultType {
							if result_err := g.result_error_from_expr_string(ret_id) {
								g.writeln('return (${ct}){.ok = false, .err = ${result_err}};')
								return
							}
						}
						// The optional's `.value` is a fixed-array member, which can't be set
						// in the compound literal; build via a temp + memcpy.
						g.write('return ({ ${ct} __opt = {.ok = true}; memcpy(__opt.value, ')
						g.gen_fixed_array_copy_source(ret_id, types.Type(fixed))
						g.writeln(', sizeof(__opt.value)); __opt; });')
					} else {
						raw_expr_type := g.tc.resolve_type(ret_id)
						expr_type := g.usable_expr_type(ret_id)
						call_ret_type := g.local_fn_call_return_type(ret_id, ret_node)
						decl_ret_type := g.declared_call_return_type(ret_id)
						if g.expr_really_returns_optional(ret_id)
							&& (g.optional_result_matches_base(raw_expr_type, base)
								|| g.optional_result_matches_base(expr_type, base)
								|| g.optional_result_matches_base(call_ret_type, base)
								|| g.optional_result_matches_base(decl_ret_type, base)) {
							g.write('return ')
							g.gen_expr(ret_id)
							g.writeln(';')
						} else {
							base_ct := g.value_c_type(base)
							expr_value_type := g.return_payload_type(ret_id, expr_type, raw_expr_type, base_ct)
							expr_ct := g.return_payload_compare_c_type(expr_value_type)
							struct_init_ct := if ret_node.kind == .struct_init {
								g.struct_init_c_type_name(ret_node.source_value_id())
							} else {
								''
							}
							is_alias_value := expr_value_type is types.Alias
								|| g.tc.type_aliases.contains(expr_value_type.source_type_id())
								|| g.tc.qualify_type_name(expr_value_type.source_type_id()) in g.tc.type_aliases.ids
							pointer_value_expr := g.pointer_value_return_expr_string(ret_id, base) or {
								''
							}
							pointer_payload_match :=
								g.pointer_payload_return_expr_matches(expr_value_type, base)
							if expr_ct != base_ct && struct_init_ct != base_ct
								&& pointer_value_expr.len == 0 && !pointer_payload_match
								&& !g.bare_value_pointer_return_expr_matches(ret_id, base)
								&& !is_alias_value && ret_node.kind !in [.cast_expr, .as_expr] && !g.type_names_match(expr_value_type, base)
								&& !g.expr_is_nil_pointer_payload(ret_id, base)
								&& !g.type_can_wrap_as_sum(expr_value_type, base)
								&& !g.type_can_wrap_as_ierror_payload(expr_value_type, base)
								&& !g.types_numeric_compatible(expr_value_type, base)
								&& !g.array_abi_types_match(expr_value_type, base)
								&& !g.map_abi_types_match(expr_value_type, base)
								&& !g.or_value_temp_matches_array_return(ret_node, base)
								&& !g.call_constructs_type(ret_id, base)
								&& !g.clone_call_matches_base(ret_node, base)
								&& base !is types.Interface && expr_value_type !is types.Primitive
								&& expr_value_type !is types.Unknown {
								if g.cur_fn_ret is types.ResultType {
									if result_err := g.result_error_from_expr_string(ret_id) {
										g.writeln('return (${ct}){.ok = false, .err = ${result_err}};')
										return
									}
								}
								g.writeln('return (${ct}){.ok = false};')
							} else {
								g.write('return (${ct}){.ok = true, .value = ')
								payload_ct := g.optional_payload_c_type_for_optional_ct(ct, g.value_c_type(base))
								if c_type_is_pointer_storage(payload_ct) {
									if !g.gen_heap_local_address_expr(ret_id, base)
										&& !g.gen_bare_value_pointer_return_expr(ret_id, base) {
										if fn_type_is_pointer(base) {
											g.gen_expr_with_expected_type(ret_id, base)
										} else {
											g.gen_expr(ret_id)
										}
									}
								} else if pointer_value_expr.len > 0 {
									g.write(pointer_value_expr)
								} else {
									if !g.gen_heap_local_address_expr(ret_id, base)
										&& !g.gen_bare_value_pointer_return_expr(ret_id, base) {
										g.gen_expr_with_expected_type(ret_id, base)
									}
								}
								g.writeln('};')
							}
						}
					}
				} else if g.cur_fn_ret is types.MultiReturn {
					if node.children_count > 1 {
						ct := g.value_c_type(g.cur_fn_ret)
						ret_types := g.cur_fn_ret.types
						if g.multi_return_types_have_fixed_array(ret_types) {
							g.gen_multi_return_temp_return(ct, ret_types, node)
						} else {
							g.write('return (${ct}){')
							for i in 0 .. node.children_count {
								if i > 0 {
									g.write(', ')
								}
								child_id := g.a.child(&node, i)
								if i < ret_types.len
									&& g.gen_heap_local_address_expr(child_id, ret_types[i]) {
								} else if i < ret_types.len
									&& g.gen_bare_value_pointer_return_expr(child_id, ret_types[i]) {
								} else if i < ret_types.len
									&& g.gen_pointer_value_return_expr(child_id, ret_types[i]) {
								} else if i < ret_types.len {
									g.gen_expr_with_expected_type(child_id, ret_types[i])
								} else {
									g.gen_expr(child_id)
								}
							}
							g.writeln('};')
						}
					} else {
						g.write('return ')
						g.gen_expr_with_expected_type(ret_id, g.cur_fn_ret)
						g.writeln(';')
					}
				} else if ret_node.kind == .assoc {
					g.gen_return_assoc(ret_node)
				} else if ret_fixed := array_fixed_type(g.cur_fn_ret) {
					g.write('return ')
					g.gen_fixed_array_return_wrap(ret_fixed, ret_id)
					g.writeln(';')
				} else {
					g.write('return ')
					// Most interface returns are already boxed by the transform pass into
					// a `(Iface){._typ = N, ._object = ...}` literal, in which case
					// gen_interface_value_expr is a no-op (the value is already an
					// interface) and we emit it directly. IError is intentionally left
					// unboxed by the transform, so box the concrete error here. Never emit
					// a zeroed `(Iface){0}` — that drops `_typ`/`_object` and makes every
					// dispatch through the returned interface panic as "not implemented".
					if g.cur_fn_ret is types.Interface {
						if !g.gen_interface_value_expr(ret_id, g.cur_fn_ret)
							&& !g.gen_current_mut_param_value_read(ret_id, g.cur_fn_ret) {
							g.gen_expr(ret_id)
						}
					} else if g.gen_pointer_value_return_expr(ret_id, g.cur_fn_ret) {
					} else if !g.gen_heap_local_address_expr(ret_id, g.cur_fn_ret)
						&& !g.gen_bare_value_pointer_return_expr(ret_id, g.cur_fn_ret)
						&& !g.gen_sum_constructor_call_with_expected_type(ret_id, ret_node, g.cur_fn_ret) {
						g.gen_expr_with_expected_type(ret_id, g.cur_fn_ret)
					}
					g.writeln(';')
				}
			} else {
				g.gen_default_return_stmt()
			}
			g.expected_enum = 0
		}
		.defer_stmt {
			g.note_defer_err(g.a.child(&node, 0))
			if node.value == 'function' {
				if g.cur_fn_panic_owner {
					g.gen_fn_defer_panic_frame(id)
				}
				if count_name := g.fn_defer_counts[int(id)] {
					g.writeln('${count_name}++;')
				}
				g.fn_defers << id
			} else {
				body_id := g.a.child(&node, 0)
				if g.cur_fn_panic_owner && node.value != flat.fn_contract_runtime_marker {
					g.gen_block_defer_panic_frame(body_id)
				}
				if g.test_files.len > 0 && node.value == '' {
					g.assert_defer_stmts[int(body_id)] = id
				}
				g.defers << body_id
			}
		}
		.debugger_stmt {
			g.gen_debugger_stmt(node)
		}
		.for_stmt {
			g.gen_for(node)
		}
		.for_in_stmt {
			g.gen_for_in(node)
		}
		.lock_expr {
			g.gen_lock_stmt(id, node)
		}
		.select_stmt {
			g.gen_select(id, node, false)
		}
		.break_stmt {
			g.gen_loop_control_copybacks(node.value)
			defer_end := g.gen_branch_lock_cleanup(node.value)
			if node.skip_ownership_drops() {
				// A generated break has no checker cleanup snapshot.
				g.gen_loop_control_defers(node.value, defer_end)
			} else {
				g.gen_loop_control_cleanup(node.value, defer_end)
			}
			g.gen_loop_early_exit_cleanups(node.value, true)
			if node.value.len > 0 {
				g.writeln('goto ${g.loop_control_c_label(node.value, false)};')
			} else {
				g.writeln('break;')
			}
		}
		.continue_stmt {
			g.gen_loop_control_copybacks(node.value)
			defer_end := g.gen_branch_lock_cleanup(node.value)
			g.gen_loop_control_cleanup(node.value, defer_end)
			g.gen_loop_early_exit_cleanups(node.value, false)
			if node.value.len > 0 {
				g.writeln('${g.labelled_continue_skip_drops_var(node.value)} = true;')
				g.writeln('goto ${g.loop_control_c_label(node.value, true)};')
			} else {
				g.writeln('continue;')
			}
		}
		.block {
			if node.children_count == 0 && node.value.starts_with(consume_scope_drops_block_prefix) {
				// The transformer dropped an `or` body; skip the slots the checker
				// recorded for its scopes.
				g.take_scope_ownership_drop_count(node.value[consume_scope_drops_block_prefix.len..].int())
				return
			}
			if node.value == shared_scope_drops_block_value {
				// Another copy of this body follows and uses the same records.
				records := g.ownership_record_indexes()
				for i in 0 .. node.children_count {
					g.gen_node(g.a.child(&node, i))
				}
				g.set_ownership_record_indexes(records)
				return
			}
			if g.cur_fn_is_naked && g.block_is_only_asm(&node) {
				// Clang accepts nothing but asm statements in a naked function, so
				// not even the braces of a selected `$if` arm may surround them.
				for i in 0 .. node.children_count {
					g.gen_node(g.a.child(&node, i))
				}
				return
			}
			slots_paused := g.ownership_slots_paused
			if node.value == no_scope_drops_block_value {
				g.ownership_slots_paused = true
			}
			defer {
				g.ownership_slots_paused = slots_paused
			}
			iteration_start := g.begin_comptime_for_iteration(node.value)
			g.writeln('{')
			g.push_scope()
			is_unsafe := node.value == 'unsafe'
			if is_unsafe {
				g.unsafe_depth++
			}
			defer_start := g.defers.len
			g.indent++
			for i in 0 .. node.children_count {
				g.gen_node(g.a.child(&node, i))
			}
			g.gen_defers_from(defer_start)
			if g.block_consumes_scope_ownership_drops(node) {
				g.gen_scope_ownership_drops()
			}
			g.trim_defers(defer_start)
			if is_unsafe {
				g.unsafe_depth--
			}
			g.indent--
			g.pop_scope()
			g.writeln('}')
			g.end_comptime_for_iteration(iteration_start)
		}
		.if_expr {
			g.gen_if(node)
		}
		.assert_stmt {
			if g.is_prod && !g.keeps_prod_assert(node) {
				return
			}
			if g.show_test_stats && g.test_files.len > 0 {
				g.writeln('__v_test_assertions++;')
			}
			mut captures := g.gen_assert_operand_captures(node)
			mut condition := ''
			if captures.len > 0 {
				condition = g.expr_to_string(g.a.child(&node, 0)).trim_left(' \t')
				if captures.len == 2 && !condition.contains(captures[0].name)
					&& condition.contains(captures[1].name) {
					// Evaluating the right operand ahead of the condition is only safe
					// after the left one was captured; keep their order instead, and
					// report no values.
					for capture in captures {
						g.assert_expr_overrides.delete(capture.id)
					}
					captures = []AssertOperandCapture{}
					condition = g.expr_to_string(g.a.child(&node, 0)).trim_left(' \t')
				}
			}
			if condition.len == 0 {
				g.write('if (!(')
				g.gen_expr(g.a.child(&node, 0))
				g.writeln(')) {')
			} else {
				for capture in captures {
					if condition.contains(capture.name) {
						g.writeln(capture.decl)
					} else {
						// The condition did not read the capture, so the operand can not
						// be reported without evaluating it again.
						g.assert_expr_overrides.delete(capture.id)
					}
				}
				g.writeln('if (!(${condition})) {')
			}
			g.indent++
			if g.test_files.len > 0 {
				g.gen_test_assert_failure(node)
			} else {
				g.gen_assert_failure(node)
			}
			if g.test_files.len > 0 {
				if g.cur_fn_assert_continues {
					g.writeln('__test_failures++;')
				} else {
					// A failed assert ends the current test. Release this function's locks
					// like a `return` does, or a later test that locks them blocks forever.
					was_contract_return := g.in_contract_return_cleanup
					g.in_contract_return_cleanup = false
					// The checker does not check the defers for this exit, so this copy of
					// them uses no drop records.
					paused := g.ownership_slots_paused
					g.ownership_slots_paused = true
					g.gen_fn_exit_lock_leaves_and_defers(true)
					g.ownership_slots_paused = paused
					g.gen_scope_ownership_drops()
					g.in_contract_return_cleanup = was_contract_return
					g.writeln('extern void __v_test_fail_transfer(void);')
					g.writeln('__v_test_fail_transfer();')
				}
			} else if !g.cur_fn_assert_continues {
				g.writeln('exit(1);')
			}
			g.indent--
			g.writeln('}')
			for capture in captures {
				g.assert_expr_overrides.delete(capture.id)
			}
		}
		.goto_stmt {
			if g.gen_goto_lock_leaves(node.value) {
				g.writeln('goto ${g.user_goto_c_label(node.value)};')
			}
		}
		.label_stmt {
			if node.value.starts_with(pending_loop_label_marker) {
				mut label := node.value
				for label.starts_with(pending_loop_label_marker) {
					label = label[pending_loop_label_marker.len..]
				}
				g.pending_loop_label = label
				return
			}
			if g.tc.autofree_mode && node.value.ends_with('_break') {
				loop_label := node.value.all_before_last('_break')
				if g.emitted_loop_break_labels[loop_label] {
					g.emitted_loop_break_labels.delete(loop_label)
					return
				}
				g.writeln('${g.loop_control_c_label(loop_label, false)}: {}')
				return
			}
			old_indent := g.indent
			g.indent = 0
			g.writeln('${g.user_goto_c_label(node.value)}: ;')
			g.indent = old_indent
			g.pending_loop_label = node.value
		}
		.asm_stmt {
			g.gen_c_inline_asm_stmt(node)
		}
		.comptime_if {
			// Only portable output (`-os cross`) keeps a target-dependent `$if` this
			// far; every other build has already selected a branch before codegen.
			if !g.output_cross_c {
				g.gen_unsupported_node(node)
				return
			}
			g.writeln('#if ${g.cross_c_condition(node.value)}')
			if node.children_count > 0 {
				g.gen_comptime_branch_stmts(g.a.child(&node, 0))
			}
			if node.children_count > 1 {
				g.writeln('#else')
				g.gen_comptime_branch_stmts(g.a.child(&node, 1))
			}
			g.writeln('#endif')
		}
		.empty {}
		else {
			// NOTE: match_stmt is intentionally absent — the transformer lowers every
			// match into an if/else-if chain (see transform.lower_match_stmts), so the
			// backend never sees one. Match lowering lives in the transformer, not here.
			g.gen_unsupported_node(node)
		}
	}
}

// keeps_prod_assert reports whether a `-prod` build has the assert statement `node`: it is one
// of a test file.
fn (g &FlatGen) keeps_prod_assert(node &flat.Node) bool {
	if g.test_files.len == 0 {
		return false
	}
	file := g.a.source_files[node.pos.id] or { return false }
	return !g.tc.removes_asserts_of(file.name)
}

const assert_infix_values_marker = '__v_assert_infix_values:'

struct AssertSourceDetail {
	file       string
	line       int
	expression string
	lhs_label  string
	rhs_label  string
}

struct AssertOperandCapture {
	id   int
	name string
	decl string
}

// assert_value_ids returns the comparison operands that the transformer attaches
// to an assert (see `transform_assert_stmt`), so a failure can report their values.
fn (g &FlatGen) assert_value_ids(node flat.Node) ?(flat.NodeId, flat.NodeId) {
	if !node.value.starts_with(assert_infix_values_marker) || node.children_count < 3 {
		return none
	}
	return g.a.child(&node, node.children_count - 2), g.a.child(&node, node.children_count - 1)
}

// assert_message_id returns the message expression of `assert cond, message`.
fn (g &FlatGen) assert_message_id(node flat.Node) ?flat.NodeId {
	value_count := if node.value.starts_with(assert_infix_values_marker) { 2 } else { 0 }
	if node.children_count - value_count < 2 {
		return none
	}
	return g.a.child(&node, 1)
}

// assert_reported_value_ids returns the operands of a failed assert that can be read
// again: operands captured before the condition, and operands that did not need that.
fn (g &FlatGen) assert_reported_value_ids(node flat.Node) ?(flat.NodeId, flat.NodeId) {
	lhs_id, rhs_id := g.assert_value_ids(node)?
	calls_operator := g.assert_comparison_calls_operator_method(node, lhs_id, rhs_id)
	if !g.assert_value_is_readable(lhs_id, calls_operator)
		|| !g.assert_value_is_readable(rhs_id, calls_operator) {
		return none
	}
	if calls_operator && (g.assert_operand_shares_storage(lhs_id)
		|| g.assert_operand_shares_storage(rhs_id)) {
		// The temp of such an operand shares storage with it, which the operator method
		// can change in place, so it could report a value other than the compared one.
		return none
	}
	return lhs_id, rhs_id
}

// assert_operand_shares_storage reports whether a C copy of an assert operand still
// shares storage with the operand, like the elements of an array field.
fn (g &FlatGen) assert_operand_shares_storage(id flat.NodeId) bool {
	mut seen := map[u32]bool{}
	return g.assert_type_shares_storage(g.usable_expr_type(id), mut seen)
}

fn (g &FlatGen) assert_type_shares_storage(typ &types.Type, mut seen map[u32]bool) bool {
	clean := types.Type(*unalias_type(typ))
	match clean {
		types.Array, types.Map, types.Pointer, types.Channel, types.SumType, types.Interface {
			return true
		}
		types.ArrayFixed {
			return g.assert_type_shares_storage(clean.elem_type, mut seen)
		}
		types.OptionType {
			return g.assert_type_shares_storage(clean.base_type, mut seen)
		}
		types.ResultType {
			return g.assert_type_shares_storage(clean.base_type, mut seen)
		}
		types.Struct {
			if clean.source_type_id() in seen {
				return false
			}
			seen[clean.source_type_id()] = true
			for field in g.tc.struct_fields_for_type(clean.source_type_id()) {
				if g.assert_type_shares_storage(field.typ, mut seen) {
					return true
				}
			}
		}
		else {}
	}
	return false
}

fn (g &FlatGen) assert_value_is_readable(id flat.NodeId, calls_operator bool) bool {
	return int(id) in g.assert_expr_overrides
		|| !g.assert_operand_needs_capture(id, calls_operator)
}

// assert_operand_needs_capture reports whether an assert operand must be copied before
// the comparison, to report the value that was compared: when it has side effects, or
// when the comparison calls an operator method, which could change what it reads, like
// in `assert current == Item{}`, with an `Item.==` method that changes `current`.
fn (g &FlatGen) assert_operand_needs_capture(id flat.NodeId, calls_operator bool) bool {
	if !g.assert_operand_is_pure(id) {
		return true
	}
	return calls_operator && !g.assert_operand_is_constant(id)
}

// assert_comparison_calls_operator_method reports whether the comparison of an assert
// calls a user defined `==` or `<` method, for its operands, or for their fields or elements.
fn (g &FlatGen) assert_comparison_calls_operator_method(node flat.Node, lhs_id flat.NodeId, rhs_id flat.NodeId) bool {
	// The marker is followed by `op:lhs_offset:lhs_end:rhs_offset:rhs_end`.
	op_name := node.value.all_after(assert_infix_values_marker).all_before(':')
	if op_name !in ['eq', 'ne', 'lt', 'gt', 'le', 'ge'] {
		return false
	}
	op := if op_name in ['eq', 'ne'] { flat.Op.eq } else { flat.Op.lt }
	return g.tc.comparison_calls_operator_method(g.usable_expr_type(lhs_id), op)
		|| g.tc.comparison_calls_operator_method(g.usable_expr_type(rhs_id), op)
}

// assert_operand_is_pure reports whether reading an assert operand again, after
// the condition failed, gives the same value without any side effect.
fn (g &FlatGen) assert_operand_is_pure(id flat.NodeId) bool {
	if int(id) < 0 || int(id) >= g.a.nodes.len {
		return false
	}
	node := g.a.nodes[int(id)]
	return match node.kind {
		.ident, .int_literal, .float_literal, .bool_literal, .char_literal, .string_literal,
		.nil_literal, .none_expr, .enum_val, .sizeof_expr, .typeof_expr {
			true
		}
		.selector, .paren, .cast_expr {
			node.children_count > 0 && g.assert_operand_is_pure(g.a.child(&node, 0))
		}
		.array_literal {
			g.assert_operand_children_are_pure(node)
		}
		.struct_init {
			g.assert_struct_init_is_pure(id, node)
		}
		.prefix {
			node.op in [.plus, .minus, .not, .bit_not, .mul, .amp] && node.children_count > 0
				&& g.assert_operand_is_pure(g.a.child(&node, 0))
		}
		.index {
			node.children_count >= 2 && g.assert_operand_is_pure(g.a.child(&node, 0))
				&& g.assert_operand_is_pure(g.a.child(&node, 1))
				&& !g.assert_index_is_overloaded(node)
		}
		else {
			false
		}
	}
}

// assert_struct_init_is_pure reports whether a struct literal can be evaluated again.
// Besides its field values, the literal also evaluates the defaults of the fields it
// does not set, including those of nested and embedded structs, which cgen fills in.
fn (g &FlatGen) assert_struct_init_is_pure(id flat.NodeId, node flat.Node) bool {
	clean := unalias_type(g.usable_expr_type(id))
	if clean !is types.Struct {
		return false
	}
	type_name_id := (clean as types.Struct).source_type_id()
	fields := g.struct_fields_for_type(type_name_id) or { return false }
	mut set_fields := map[string]bool{}
	for i in 0 .. node.children_count {
		field := g.a.child_node(&node, i)
		if field.children_count == 0 || !g.assert_operand_is_pure(g.a.child(field, 0)) {
			return false
		}
		if field.value.len > 0 {
			set_fields[field.value] = true
		} else if i < fields.len {
			set_fields[fields[i].name] = true
		}
	}
	mut seen := map[u32]bool{}
	return g.assert_struct_defaults_are_pure(type_name_id, set_fields, mut seen)
}

// assert_struct_defaults_are_pure reports whether the fields of a struct that are not
// in `set_fields` get their default values without side effects.
fn (g &FlatGen) assert_struct_defaults_are_pure(type_name_id u32, set_fields map[string]bool, mut seen map[u32]bool) bool {
	if seen[type_name_id] {
		return true
	}
	seen[type_name_id] = true
	fields := g.struct_fields_for_type(type_name_id) or { return false }
	for field in fields {
		if field.name in set_fields {
			continue
		}
		if field.has_default {
			default_id := g.assert_struct_field_default(type_name_id, field.name) or { return false }
			if !g.assert_operand_is_pure(default_id) {
				return false
			}
			continue
		}
		mut clean := unalias_type(field.typ)
		for clean is types.ArrayFixed {
			clean = unalias_type(clean.elem_type)
		}
		if clean is types.Struct {
			if !g.assert_struct_defaults_are_pure(clean.source_type_id(), map[string]bool{}, mut seen) {
				return false
			}
		}
	}
	return true
}

// assert_struct_field_default returns the default value expression of a struct field.
fn (g &FlatGen) assert_struct_field_default(type_name_id u32, field_name string) ?flat.NodeId {
	info := g.find_struct_decl(type_name_id)?
	for i in 0 .. info.node.children_count {
		field := g.a.child_node(&info.node, i)
		if field.kind == .field_decl && field.value == field_name && field.children_count > 0 {
			return g.a.child(field, 0)
		}
	}
	return none
}

// assert_index_is_overloaded reports whether an index expression calls the `[]`
// method of its base.
fn (g &FlatGen) assert_index_is_overloaded(node flat.Node) bool {
	base_type := g.usable_expr_type(g.a.child(&node, 0))
	if _ := g.tc.index_overload_call_info(base_type, false) {
		return true
	}
	return false
}

fn (g &FlatGen) assert_operand_children_are_pure(node flat.Node) bool {
	for i in 0 .. node.children_count {
		if !g.assert_operand_is_pure(g.a.child(&node, i)) {
			return false
		}
	}
	return true
}

// gen_assert_operand_captures prepares temps for the assert operands that need them
// (see `assert_operand_needs_capture`), and makes the condition read those temps, so
// that a failed assert can report the compared values without evaluating the operands
// again. The temps are evaluated ahead of the condition, so capturing the right operand
// also needs a snapshot of the left one, even when reading it has no side effects: in
// `assert c.n == bump(mut c)`, `c.n` must be read before `bump` runs.
fn (mut g FlatGen) gen_assert_operand_captures(node flat.Node) []AssertOperandCapture {
	lhs_id, rhs_id := g.assert_value_ids(node) or { return [] }
	calls_operator := g.assert_comparison_calls_operator_method(node, lhs_id, rhs_id)
	mut captures := []AssertOperandCapture{cap: 2}
	lhs_needs_capture := g.assert_operand_needs_capture(lhs_id, calls_operator)
	if lhs_needs_capture {
		g.add_assert_operand_capture(mut captures, lhs_id)
	}
	if !g.assert_operand_needs_capture(rhs_id, calls_operator) {
		return captures
	}
	if captures.len == 0 && !g.assert_operand_is_constant(lhs_id) {
		// Without a snapshot of the left operand, the right one stays in the condition.
		if lhs_needs_capture || !g.add_assert_operand_capture(mut captures, lhs_id) {
			return captures
		}
	}
	g.add_assert_operand_capture(mut captures, rhs_id)
	return captures
}

// add_assert_operand_capture adds a temp for an assert operand, when its value can be
// copied into one.
fn (mut g FlatGen) add_assert_operand_capture(mut captures []AssertOperandCapture, id flat.NodeId) bool {
	c_type, is_number := g.assert_capture_c_type(id) or { return false }
	name := '${g.tmp_name()}_assert_value'
	expr := g.expr_to_string(id).trim_left(' \t')
	value := if is_number { '(${c_type})(${expr})' } else { expr }
	captures << AssertOperandCapture{
		id:   int(id)
		name: name
		decl: '${c_type} ${name} = ${value};'
	}
	g.assert_expr_overrides[int(id)] = name
	return true
}

// assert_operand_is_constant reports whether an assert operand has the same value
// wherever it is evaluated, so that the other operand may be evaluated before it.
fn (g &FlatGen) assert_operand_is_constant(id flat.NodeId) bool {
	if int(id) < 0 || int(id) >= g.a.nodes.len {
		return false
	}
	node := g.a.nodes[int(id)]
	return match node.kind {
		.int_literal, .float_literal, .bool_literal, .char_literal, .string_literal,
		.nil_literal, .none_expr, .enum_val, .sizeof_expr, .typeof_expr {
			true
		}
		.paren, .cast_expr {
			node.children_count > 0 && g.assert_operand_is_constant(g.a.child(&node, 0))
		}
		.prefix {
			node.op in [.plus, .minus, .not, .bit_not] && node.children_count > 0
				&& g.assert_operand_is_constant(g.a.child(&node, 0))
		}
		else {
			false
		}
	}
}

// assert_capture_c_type returns the C type of a temp for an assert operand, when its
// value can be copied with a plain C assignment.
fn (mut g FlatGen) assert_capture_c_type(id flat.NodeId) ?(string, bool) {
	typ := g.usable_expr_type(id)
	clean := g.value_unalias_type(typ)
	// Wide integers can be C structs; copy their values without a scalar cast.
	is_number := (clean.is_integer() || clean.is_float()) && int128_signedness(clean) == none && !types.is_custom_integer(clean)
	match clean {
		types.Primitive, types.String, types.Char, types.Rune, types.ISize, types.USize,
		types.Enum, types.Struct, types.Array, types.Map, types.SumType, types.Interface,
		types.OptionType, types.ResultType {
		}
		types.Pointer {
			if fn_type_from(clean.base_type) != none {
				return none
			}
		}
		else {
			return none
		}
	}
	c_type := g.value_c_type(typ)
	if c_type.len == 0 || c_type == 'void' {
		return none
	}
	return c_type, is_number
}

// assert_source_detail reads the source of a failed assert once, for its location,
// its expression and the source text of the compared operands.
fn (g &FlatGen) assert_source_detail(node flat.Node) ?AssertSourceDetail {
	pos := node.pos
	if !pos.is_valid() {
		return none
	}
	file := g.a.source_files[pos.id] or { return none }
	source := os.read_file(file.name) or { return none }
	start := int_max(0, int_min(source.len, pos.offset))
	mut expression := assert_source_text(source, pos.offset, pos.end)
	if expression.len == 0 {
		return none
	}
	if expression.starts_with('assert ') {
		expression = expression['assert '.len..]
	}
	expression = format_assert_source_expression(expression)
	mut lhs_label := ''
	mut rhs_label := ''
	// The marker is followed by `op:lhs_offset:lhs_end:rhs_offset:rhs_end`.
	spans := node.value.all_after(assert_infix_values_marker).split(':')
	if node.value.starts_with(assert_infix_values_marker) && spans.len == 5 {
		lhs_label = assert_operand_label(source, spans[1].int(), spans[2].int(), pos.offset,
			pos.end)
		rhs_label = assert_operand_label(source, spans[3].int(), spans[4].int(), pos.offset,
			pos.end)
		// The source span of a few expressions is not exact; print just the value then.
		if !expression.starts_with(lhs_label) {
			lhs_label = ''
		}
	}
	position := file.logical_position_at(start)
	return AssertSourceDetail{
		file:       position.filename
		line:       position.line
		expression: expression
		lhs_label:  lhs_label
		rhs_label:  rhs_label
	}
}

fn assert_source_text(source string, offset int, end_offset int) string {
	start := int_max(0, int_min(source.len, offset))
	end := int_max(start, int_min(source.len, end_offset))
	return source[start..end].trim_space()
}

// assert_operand_label returns the source text of an assert operand, or '' when its
// span is not a complete expression inside of the assert.
fn assert_operand_label(source string, offset int, end int, assert_offset int, assert_end int) string {
	if offset >= end || offset < assert_offset || end > assert_end {
		return ''
	}
	label := format_assert_source_expression(assert_source_text(source, offset, end))
	mut depth := 0
	mut quote := u8(0)
	mut escaped := false
	for ch in label {
		if quote != 0 {
			if escaped {
				escaped = false
			} else if ch == `\\` {
				escaped = true
			} else if ch == quote {
				quote = 0
			}
			continue
		}
		match ch {
			`'`, `"`, 96 { quote = ch }
			`(`, `[`, `{` { depth++ }
			`)`, `]`, `}` { depth-- }
			else {}
		}
		if depth < 0 {
			return ''
		}
	}
	return if depth == 0 && quote == 0 { label } else { '' }
}

fn format_assert_source_expression(source string) string {
	mut result := strings.new_builder(source.len + 8)
	mut quote := u8(0)
	mut escaped := false
	mut i := 0
	for i < source.len {
		ch := source[i]
		if quote != 0 {
			result.write_u8(ch)
			if escaped {
				escaped = false
			} else if ch == `\\` {
				escaped = true
			} else if ch == quote {
				quote = 0
			}
			i++
			continue
		}
		if ch in [`'`, `"`] || ch == 96 {
			quote = ch
			result.write_u8(ch)
			i++
			continue
		}
		if ch == `.` && i + 1 < source.len && source[i + 1] == `.` {
			for result.len > 0 && result.last() in [` `, `\t`] {
				result.go_back(1)
			}
			result.write_string(' .. ')
			i += 2
			for i < source.len && source[i] in [` `, `\t`] {
				i++
			}
			continue
		}
		result.write_u8(ch)
		i++
	}
	return result.str()
}

fn (mut g FlatGen) gen_assert_value_string(id flat.NodeId) {
	node := g.a.node(id)
	match node.kind {
		.enum_val {
			g.write(g.interface_str_lit(node.value.all_after_last('.')))
			return
		}
		.none_expr {
			g.write(g.interface_str_lit('none'))
			return
		}
		.nil_literal {
			g.write(g.interface_str_lit('nil'))
			return
		}
		else {}
	}
	typ := g.usable_expr_type(id)
	expr := g.assert_expr_overrides[int(id)] or { g.expr_to_string_with_expected_type(id, typ) }
	if !g.assert_value_type_is_compact(typ) {
		g.write(g.interface_str_lit('<value>'))
		return
	}
	mut stack := []InterfaceStringifyVisit{}
	if typ is types.OptionType {
		base := typ.base_type
		if base is types.Interface && !g.is_ierror_type_name(base.source_type_id()) {
			// Assertions can inspect an option that never held any interface value.
			// Emit printers only for concrete values the program actually boxed.
			inner := g.interface_dynamic_str_expr(base, '(${expr}).value', true, mut stack) or {
				g.interface_str_lit('<option value>')
			}
			g.write(g.interface_wrap_option_str(expr, inner))
			return
		}
	}
	if typ is types.Interface && !g.is_ierror_type_name(typ.source_type_id()) {
		// Every type implements an empty interface. Printing only those the program boxed
		// keeps an assertion from carrying the printers of all its types.
		value := g.interface_dynamic_str_expr(typ, expr, true, mut stack) or {
			g.interface_str_lit('<value>')
		}
		g.write(value)
		return
	}
	value := g.interface_implicit_str_expr(typ, expr, false, mut stack) or {
		g.interface_str_lit('<value>')
	}
	g.write(value)
}

fn (g &FlatGen) assert_value_type_is_compact(typ &types.Type) bool {
	mut budget := AssertValueTypeBudget{
		remaining: 64
	}
	return g.consume_assert_value_type_budget(typ, mut budget)
}

struct AssertValueTypeBudget {
mut:
	remaining int
	stack     []u64
	nested    bool
}

fn (g &FlatGen) consume_assert_value_type_budget(typ &types.Type, mut budget AssertValueTypeBudget) bool {
	budget.remaining--
	if budget.remaining < 0 {
		return false
	}
	nested := budget.nested
	budget.nested = true
	clean := g.interface_unaliased_type(typ)
	if fn_type_from(clean) != none {
		return false
	}
	match clean {
		types.OptionType, types.ResultType {
			// An option inside of another value is printed through the generic option
			// type, which only works for a scalar payload.
			if nested && !assert_value_type_is_scalar(g.interface_unaliased_type(clean.base_type)) {
				return false
			}
			return g.consume_assert_value_type_budget(clean.base_type, mut budget)
		}
		types.Pointer {
			return g.consume_assert_value_type_budget(clean.base_type, mut budget)
		}
		types.Array {
			return g.consume_assert_value_type_budget(clean.elem_type, mut budget)
		}
		types.ArrayFixed {
			return g.consume_assert_value_type_budget(clean.elem_type, mut budget)
		}
		types.Map {
			return g.consume_assert_value_type_budget(clean.key_type, mut budget)
				&& g.consume_assert_value_type_budget(clean.value_type, mut budget)
		}
		types.Struct {
			// The V declaration of a C struct need not match its C layout, like for
			// anonymous struct members, so it can not be printed field by field.
			if flat.source_type_query(clean.source_type_id()).has(.c_prefix) {
				return false
			}
			key := u64(clean.name_id) << 1
			if key in budget.stack {
				return true
			}
			fields := g.struct_fields_for_type(clean.source_type_id()) or { return true }
			budget.remaining -= fields.len
			if budget.remaining < 0 {
				return false
			}
			budget.stack << key
			defer {
				budget.stack.delete_last()
			}
			for field in fields {
				if !g.consume_assert_value_type_budget(field.typ, mut budget) {
					return false
				}
			}
		}
		types.SumType {
			name_id := g.resolve_sum_name(clean.source_type_id())
			key := u64(name_id) << 1 | 1
			if key in budget.stack {
				return true
			}
			variants := g.tc.sum_types.type_ids(name_id) or { return true }
			budget.remaining -= variants.len
			if budget.remaining < 0 {
				return false
			}
			budget.stack << key
			defer {
				budget.stack.delete_last()
			}
			for variant in variants {
				variant_type := g.tc.parse_type(g.resolve_variant(name_id, variant))
				if !g.consume_assert_value_type_budget(variant_type, mut budget) {
					return false
				}
			}
		}
		else {}
	}
	return true
}

fn assert_value_type_is_scalar(typ &types.Type) bool {
	return typ is types.Primitive || typ is types.String || typ is types.Char || typ is types.Rune
		|| typ is types.ISize || typ is types.USize || typ is types.Enum
}

// gen_test_assert_failure reports a failed assert in a test build, in the format of
// the V test runner.
fn (mut g FlatGen) gen_test_assert_failure(node flat.Node) {
	detail := g.assert_source_detail(node) or {
		g.writeln('v_eprint_lit("Assertion failed\\n");')
		return
	}
	expression := detail.expression
	g.writeln('v_eprint_lit("${c_escape('${detail.file}:${detail.line}: fn ${g.cur_fn_name}')}\\n");')
	lhs_id, rhs_id := g.assert_reported_value_ids(node) or {
		g.writeln('v_eprint_lit("    assert ${c_escape(expression)}\\n");')
		g.gen_test_assert_message(node)
		return
	}
	lhs := g.tmp_name()
	rhs := g.tmp_name()
	g.write('string ${lhs} = ')
	g.gen_assert_value_string(lhs_id)
	g.writeln(';')
	g.write('string ${rhs} = ')
	g.gen_assert_value_string(rhs_id)
	g.writeln(';')
	g.writeln('v_eprint_lit("   > assert ${c_escape(expression)}\\n");')
	g.writeln('v_eprintf("     Left value (len: %lld): `%.*s`\\n", (long long)${lhs}.len, (int)${lhs}.len, (char*)${lhs}.str);')
	g.writeln('v_eprintf("    Right value (len: %lld): `%.*s`\\n", (long long)${rhs}.len, (int)${rhs}.len, (char*)${rhs}.str);')
	g.gen_test_assert_message(node)
	g.writeln('v_eprint_lit("\\n");')
}

fn (mut g FlatGen) gen_test_assert_message(node flat.Node) {
	message_id := g.assert_message_id(node) or { return }
	message := g.tmp_name()
	g.write('string ${message} = ')
	g.gen_expr(message_id)
	g.writeln(';')
	g.writeln('v_eprintf("        Message: %.*s\\n", (int)${message}.len, (char*)${message}.str);')
}

// gen_assert_failure reports a failed assert outside of test builds, in the format of
// `builtin.__print_assert_failure`:
// ```
// code.v:6: FAIL: fn main.main: assert foo() == 'www'
//    left value: foo() = zzz
//   right value: 'www' = www
// V panic: Assertion failed...
// ```
fn (mut g FlatGen) gen_assert_failure(node flat.Node) {
	if detail := g.assert_source_detail(node) {
		header := '${detail.file}:${detail.line}: FAIL: fn ${g.assert_fn_name()}: assert ${detail.expression}'
		g.writeln('v_eprint_lit("${c_escape(header)}\\n");')
		if lhs_id, rhs_id := g.assert_reported_value_ids(node) {
			g.gen_assert_failure_value('   left value', lhs_id, detail.lhs_label)
			g.gen_assert_failure_value('  right value', rhs_id, detail.rhs_label)
		}
	}
	if message_id := g.assert_message_id(node) {
		message := g.tmp_name()
		g.write('string ${message} = ')
		g.gen_expr(message_id)
		g.writeln(';')
		g.writeln('v_eprintf("      message: %.*s\\n", (int)${message}.len, (char*)${message}.str);')
	}
	if !g.cur_fn_assert_continues {
		g.writeln('v_eprint_lit("V panic: Assertion failed...\\n");')
	}
}

// assert_fn_name returns the module qualified name of the current function, like `main.main`.
fn (g &FlatGen) assert_fn_name() string {
	module_name := if g.tc.cur_module.len > 0 { g.tc.cur_module } else { 'main' }
	if has_module_prefix(g.cur_fn_name, module_name) {
		return g.cur_fn_name
	}
	return '${module_name}.${g.cur_fn_name}'
}

// gen_assert_failure_value prints one operand of a failed comparison as
// `label = value`, or just `label` when that already is the value, like for literals.
fn (mut g FlatGen) gen_assert_failure_value(prefix string, id flat.NodeId, label string) {
	node := g.a.node(id)
	if label.len > 0 && (g.is_numeric_literal_expr(id)
		|| node.kind in [.bool_literal, .nil_literal, .none_expr]) {
		g.writeln('v_eprint_lit("${c_escape(prefix)}: ${c_escape(label)}\\n");')
		return
	}
	value := g.tmp_name()
	g.write('string ${value} = ')
	g.gen_assert_value_string(id)
	g.writeln(';')
	if label.len == 0 {
		g.writeln('v_eprintf("%s: %.*s\\n", "${c_escape(prefix)}", (int)${value}.len, (char*)${value}.str);')
		return
	}
	escaped_label := c_escape(label)
	g.writeln('if (${value}.len == ${label.len} && memcmp(${value}.str, "${escaped_label}", ${label.len}) == 0) {')
	g.writeln('\tv_eprint_lit("${c_escape(prefix)}: ${escaped_label}\\n");')
	g.writeln('} else {')
	g.writeln('\tv_eprintf("%s: %s = %.*s\\n", "${c_escape(prefix)}", "${escaped_label}", (int)${value}.len, (char*)${value}.str);')
	g.writeln('}')
}

fn (mut g FlatGen) gen_unsupported_node(node flat.Node) {
	source_name := if source_file := g.a.source_files[node.pos.id] {
		source_file.name
	} else {
		''
	}
	eprintln('gen_node: unsupported node kind: ${node.kind}; fn=${g.cur_fn_name}; source=${source_name}:${node.pos.offset}; value=${node.value}; typ=${node.typ_text()}; op=${node.op}; children=${node.children_count}')
}

// block_is_only_asm reports whether `node` holds only asm statements, directly or
// in nested blocks and `$if` arms, so its C needs no scope of its own.
fn (g &FlatGen) block_is_only_asm(node &flat.Node) bool {
	for i in 0 .. node.children_count {
		child := g.a.child_node(node, i)
		match child.kind {
			.asm_stmt, .empty {}
			.block, .comptime_if {
				if !g.block_is_only_asm(child) {
					return false
				}
			}
			else {
				return false
			}
		}
	}
	return node.children_count > 0
}

// gen_comptime_branch_stmts emits one retained `$if` branch. The branch keeps its
// own block scope: a `$if` body is a scope in V, and its locals must be dropped
// inside the preprocessor guard, where their declarations exist.
fn (mut g FlatGen) gen_comptime_branch_stmts(id flat.NodeId) {
	if int(id) < 0 || int(id) >= g.a.nodes.len {
		return
	}
	g.gen_node(id)
}

fn (mut g FlatGen) gen_c_inline_asm_stmt(node flat.Node) {
	if node.value == 'memory' {
		// Compatibility for flat trees produced before asm source preservation.
		g.writeln('__asm__ __volatile__("" ::: "memory");')
		return
	}
	block := parse_c_inline_asm_block(node.value) or { return }
	if block.templates.len == 0 && block.output.len == 0 && block.input.len == 0
		&& block.clobbered.len == 0 && !block.is_volatile {
		return
	}
	if block.is_goto && !g.asm_goto_targets_stay_in_lock_scope(block.labels) {
		g.writeln('#error asm goto into or out of a lock scope is not supported')
		return
	}
	mut aliases := map[string]bool{}
	for io in block.output {
		if io.alias.len > 0 {
			aliases[io.alias] = true
		}
	}
	for io in block.input {
		if io.alias.len > 0 {
			aliases[io.alias] = true
		}
	}
	wide_x86_aliases := g.c_inline_asm_wide_x86_aliases(block, node)
	is_extended := block.section_count > 1 || block.is_goto
	g.write('__asm__')
	if block.is_goto {
		g.write(' goto')
	}
	if block.is_volatile {
		g.write(' volatile')
	}
	g.writeln(' (')
	g.indent++
	if block.templates.len == 0 {
		g.writeln('""')
	}
	if block.is_intel {
		g.writeln('".intel_syntax noprefix\\n\\t"')
	}
	for template in block.templates {
		if block.is_raw {
			raw_template := if block.is_goto {
				g.lower_c_inline_asm_goto_raw_labels(template, block.labels)
			} else {
				template
			}
			g.writeln('"${raw_template}"')
			continue
		}
		mut lowered := if block.is_intel {
			lower_c_inline_asm_intel_template(template, aliases, is_extended)
		} else {
			lower_c_inline_asm_template_with_wide_aliases(template, block.arch, aliases,
				wide_x86_aliases, is_extended)
		}
		if block.is_goto {
			lowered = g.lower_c_inline_asm_goto_branch_label(template, lowered, block.arch, aliases, block.labels)
		}
		g.writeln('"${c_escape(lowered + '\n\t')}"')
	}
	if block.is_intel {
		g.writeln('".att_syntax prefix\\n\\t"')
	}
	if block.section_count > 1 {
		g.write(': ')
		g.gen_c_inline_asm_ios(block.output, node, 0)
	}
	if block.section_count > 2 {
		g.write(': ')
		g.gen_c_inline_asm_ios(block.input, node, block.output.len)
	}
	if block.section_count > 3 {
		g.write(': ')
		for i, clobber in block.clobbered {
			g.write('"${c_escape(clobber)}"')
			if i + 1 < block.clobbered.len {
				g.writeln(',')
			} else {
				g.writeln('')
			}
		}
	}
	if block.section_count > 4 {
		g.write(': ')
		for i, label in block.labels {
			g.write(g.user_goto_c_label(label))
			if i + 1 < block.labels.len {
				g.writeln(',')
			} else {
				g.writeln('')
			}
		}
	}
	g.indent--
	g.writeln(');')
}

fn (g &FlatGen) c_inline_asm_wide_x86_aliases(block CInlineAsmBlock, node flat.Node) map[string]bool {
	if !is_c_inline_asm_x86_arch(block.arch) {
		return map[string]bool{}
	}
	mut aliases := map[string]bool{}
	mut child_index := 0
	for io in block.output {
		if io.alias.len > 0 && child_index < int(node.children_count)
			&& g.c_inline_asm_operand_is_wider_than_32(g.a.child(&node, child_index)) {
			aliases[io.alias] = true
		}
		child_index++
	}
	for io in block.input {
		if io.alias.len > 0 && child_index < int(node.children_count)
			&& g.c_inline_asm_operand_is_wider_than_32(g.a.child(&node, child_index)) {
			aliases[io.alias] = true
		}
		child_index++
	}
	return aliases
}

fn (g &FlatGen) c_inline_asm_operand_is_wider_than_32(id flat.NodeId) bool {
	typ := unalias_type(g.usable_expr_type(id))
	return match typ {
		types.Primitive {
			if typ.size == 0 { g.target.pointer_bits > 32 } else { typ.size > 32 }
		}
		types.ISize, types.USize, types.Pointer { g.target.pointer_bits > 32 }
		else { false }
	}
}

fn (mut g FlatGen) gen_c_inline_asm_ios(ios []CInlineAsmIO, node flat.Node, child_offset int) {
	for i, io in ios {
		if io.alias.len > 0 {
			g.write('[${io.alias}] ')
		}
		g.write('"${c_escape(io.constraint)}" (')
		child_index := child_offset + i
		if child_index < int(node.children_count) {
			g.gen_expr(g.a.child(&node, child_index))
		} else {
			// Compatibility with flat trees serialized before asm I/O expressions
			// became children of the statement node.
			g.write(g.c_inline_asm_expr(io.expr))
		}
		g.write(')')
		if i + 1 < ios.len {
			g.writeln(',')
		} else {
			g.writeln('')
		}
	}
}

fn (g &FlatGen) c_inline_asm_expr(source string) string {
	expr := source.trim_space()
	if expr.len == 0 {
		return '0'
	}
	mut root_end := 0
	if !c_inline_asm_ident_start(expr[0]) {
		return expr
	}
	for root_end < expr.len && c_inline_asm_ident_char(expr[root_end]) {
		root_end++
	}
	root := expr[..root_end]
	mut croot := ''
	mut typ := types.Type(types.void_)
	if local_type := g.local_ident_type(root) {
		croot = g.local_decl_cname(root)
		typ = local_type
	} else {
		if global_name := g.global_name_for_ident(root) {
			croot = g.global_c_name(global_name)
		} else {
			croot = g.cname(root)
		}
		if global_type := g.global_type_for_ident(root) {
			typ = global_type
		}
	}
	storage_is_indirect := g.local_storage_is_pointer(root) && typ !is types.Pointer
	if storage_is_indirect {
		croot = '(*${croot})'
	}
	if root_end == expr.len {
		return croot
	}
	rest := expr[root_end..]
	return croot + lower_c_inline_asm_selector_fields(rest, typ is types.Pointer)
}

fn lower_c_inline_asm_selector_fields(source string, root_is_pointer bool) string {
	mut out := strings.new_builder(source.len + 4)
	mut i := 0
	for i < source.len {
		if source[i] != `.` || i + 1 >= source.len {
			out.write_u8(source[i])
			i++
			continue
		}
		field_start := i + 1
		mut field_end := field_start
		if source[field_end] == `@` {
			field_end++
		}
		if field_end >= source.len || !c_inline_asm_ident_start(source[field_end]) {
			out.write_u8(source[i])
			i++
			continue
		}
		field_end++
		for field_end < source.len && c_inline_asm_ident_char(source[field_end]) {
			field_end++
		}
		if root_is_pointer && i == 0 {
			out.write_string('->')
		} else {
			out.write_u8(`.`)
		}
		out.write_string(c_field_name(source[field_start..field_end]))
		i = field_end
	}
	return out.str()
}

fn parse_c_inline_asm_block(source string) ?CInlineAsmBlock {
	open := source.index_u8(`{`)
	close := source.last_index('}') or { return none }
	if open < 0 || close <= open {
		return none
	}
	header := strip_c_inline_asm_comments(source[..open]).fields()
	mut arch := ''
	mut is_goto := false
	mut is_volatile := false
	mut is_raw := false
	mut is_intel := false
	for word in header {
		if word == 'asm' {
			continue
		}
		if word == 'volatile' {
			is_volatile = true
			continue
		}
		if word == 'goto' {
			is_goto = true
			continue
		}
		if arch.len > 0 && word == 'raw' {
			is_raw = true
			continue
		}
		if arch.len > 0 && word == 'intel' {
			is_intel = true
			continue
		}
		if arch.len == 0 {
			arch = word
		}
	}
	body := strip_c_inline_asm_comments(source[open + 1..close])
	sections := split_c_inline_asm_sections(body)
	mut templates := []string{}
	if sections.len > 0 {
		if is_raw {
			// A raw block passes each double-quoted template through to the C compiler
			// verbatim, so the template text is taken straight from the V source.
			templates = parse_c_inline_asm_raw_templates(sections[0])
		} else {
			for line in sections[0].split_into_lines() {
				trimmed := line.trim_space()
				if trimmed.len > 0 {
					templates << trimmed
				}
			}
		}
	}
	mut clobbered := []string{}
	if sections.len > 3 {
		for name in sections[3].replace(',', ' ').fields() {
			clobbered << name
		}
	}
	mut labels := []string{}
	if sections.len > 4 {
		for label in sections[4].replace(',', ' ').fields() {
			labels << label
		}
	}
	return CInlineAsmBlock{
		arch:          arch
		is_goto:       is_goto
		is_volatile:   is_volatile
		is_raw:        is_raw
		is_intel:      is_intel
		templates:     templates
		output:        if sections.len > 1 { parse_c_inline_asm_ios(sections[1], true) } else { [] }
		input:         if sections.len > 2 {
			parse_c_inline_asm_ios(sections[2], false)
		} else {
			[]
		}
		clobbered:     clobbered
		labels:        labels
		section_count: sections.len
	}
}

fn (mut g FlatGen) lower_c_inline_asm_goto_branch_label(source string, lowered string, arch string, aliases map[string]bool, labels []string) string {
	line := source.trim_space()
	instruction_start := c_inline_asm_instruction_start(line)
	instruction_line := line[instruction_start..]
	mut split := 0
	for split < instruction_line.len && !instruction_line[split].is_space() {
		split++
	}
	instruction := instruction_line[..split]
	operands := split_c_inline_asm_operands(instruction_line[split..].trim_space())
	label_index := c_inline_asm_goto_branch_label_operand_index(instruction, arch, operands.len)
	if label_index < 0 {
		return lowered
	}
	label := operands[label_index].trim_space()
	if label !in labels || aliases[label] || label in util.asm_register_names(arch) {
		return lowered
	}
	lowered_instruction_start := c_inline_asm_instruction_start(lowered)
	lowered_instruction := lowered[lowered_instruction_start..]
	lowered_split := lowered_instruction.index_u8(` `)
	if lowered_split < 0 {
		return lowered
	}
	mut lowered_operands := split_c_inline_asm_operands(lowered_instruction[lowered_split + 1..])
	if lowered_operands.len != operands.len {
		return lowered
	}
	lowered_operands[label_index] = '%l[${g.user_goto_c_label(label)}]'
	return lowered[..lowered_instruction_start + lowered_split + 1] + lowered_operands.join(', ')
}

fn (mut g FlatGen) lower_c_inline_asm_goto_raw_labels(template string, labels []string) string {
	mut lowered := template
	for label in labels {
		lowered = lowered.replace('%l[${label}]', '%l[${g.user_goto_c_label(label)}]')
	}
	return lowered
}

// c_inline_asm_goto_branch_label_operand_index matches mnemonics case-insensitively,
// since GNU as accepts `JNE`/`B.EQ` just like their lowercase forms.
fn c_inline_asm_goto_branch_label_operand_index(instruction string, arch string, operand_count int) int {
	if operand_count == 0 {
		return -1
	}
	name := instruction.to_lower_ascii()
	if is_c_inline_asm_x86_arch(arch) {
		return if name.starts_with('call') || name.starts_with('j')
			|| name in ['loop', 'loope', 'loopne', 'loopz', 'loopnz'] {
			0
		} else {
			-1
		}
	}
	if arch in ['arm64', 'aarch64'] && (name == 'b' || name == 'bl'
		|| name.starts_with('b.') || name.starts_with('cb') || name.starts_with('tb')) {
		return operand_count - 1
	}
	if arch in ['rv64', 'riscv64', 'rv32', 'riscv32'] {
		// Far jumps put the target before their optional scratch register.
		if name in ['tail', 'jump'] {
			return 0
		}
		if name in ['beq', 'bne', 'blt', 'bge', 'bltu', 'bgeu', 'bgt', 'ble', 'bgtu', 'bleu', 'beqz',
			'bnez', 'blez', 'bgez', 'bltz', 'bgtz', 'j', 'jal', 'call', 'c.j', 'c.beqz', 'c.bnez'] {
			return operand_count - 1
		}
	}
	return -1
}

// parse_c_inline_asm_raw_templates returns the verbatim text of every double-quoted
// template in a `raw` assembly block, keeping the escape sequences the C compiler expects.
fn parse_c_inline_asm_raw_templates(source string) []string {
	mut templates := []string{}
	mut i := 0
	for i < source.len {
		if source[i] != `"` {
			i++
			continue
		}
		start := i + 1
		i++
		for i < source.len && source[i] != `"` {
			if source[i] == `\\` && i + 1 < source.len {
				i += 2
				continue
			}
			i++
		}
		if i >= source.len {
			break
		}
		templates << source[start..i]
		i++
	}
	return templates
}

fn strip_c_inline_asm_comments(source string) string {
	mut out := strings.new_builder(source.len)
	mut i := 0
	mut quote := u8(0)
	for i < source.len {
		c := source[i]
		if quote != 0 {
			out.write_u8(c)
			if c == `\\` && i + 1 < source.len {
				i++
				out.write_u8(source[i])
			} else if c == quote {
				quote = 0
			}
			i++
			continue
		}
		if c in [`'`, `"`] {
			quote = c
			out.write_u8(c)
			i++
			continue
		}
		if c == `/` && i + 1 < source.len && source[i + 1] == `/` {
			for i < source.len && source[i] != `\n` {
				i++
			}
			continue
		}
		if c == `/` && i + 1 < source.len && source[i + 1] == `*` {
			out.write_u8(` `)
			i += 2
			mut depth := 1
			for i < source.len && depth > 0 {
				if source[i] == `\n` {
					out.write_u8(`\n`)
					i++
					continue
				}
				if source[i] == `/` && i + 1 < source.len && source[i + 1] == `*`
					&& (i + 2 >= source.len || source[i + 2] != `/`) {
					depth++
					i += 2
					continue
				}
				if source[i] == `*` && i + 1 < source.len && source[i + 1] == `/` {
					depth--
					i += 2
					continue
				}
				i++
			}
			continue
		}
		out.write_u8(c)
		i++
	}
	return out.str()
}

fn split_c_inline_asm_sections(source string) []string {
	mut sections := []string{}
	mut start := 0
	mut i := 0
	mut quote := u8(0)
	for i < source.len {
		c := source[i]
		if quote != 0 {
			if c == `\\` && i + 1 < source.len {
				i += 2
				continue
			}
			if c == quote {
				quote = 0
			}
			i++
			continue
		}
		if c in [`'`, `"`] {
			quote = c
			i++
			continue
		}
		if c == `;` {
			sections << source[start..i]
			start = i + 1
		}
		i++
	}
	sections << source[start..]
	return sections
}

fn parse_c_inline_asm_ios(source string, is_output bool) []CInlineAsmIO {
	mut ios := []CInlineAsmIO{}
	mut i := 0
	for i < source.len {
		for i < source.len && source[i].is_space() {
			i++
		}
		if i >= source.len {
			break
		}
		// GNU's named operand form: `[alias] "constraint" (expression)`.
		mut named_alias := ''
		if source[i] == `[` {
			close := source.index_after(']', i + 1) or { break }
			named_alias = source[i + 1..close].trim_space()
			i = close + 1
			for i < source.len && source[i].is_space() {
				i++
			}
			if i >= source.len {
				break
			}
		}
		mut constraint := if is_output { '+r' } else { 'r' }
		if source[i] != `(` {
			constraint_start := i
			for i < source.len && !source[i].is_space() && source[i] != `(` {
				i++
			}
			constraint = strip_c_inline_asm_quotes(source[constraint_start..i])
			for i < source.len && source[i].is_space() {
				i++
			}
		}
		if i >= source.len || source[i] != `(` {
			break
		}
		i++
		expr_start := i
		mut depth := 1
		mut quote := u8(0)
		for i < source.len && depth > 0 {
			c := source[i]
			if quote != 0 {
				if c == `\\` && i + 1 < source.len {
					i += 2
					continue
				}
				if c == quote {
					quote = 0
				}
			} else if c in [`'`, `"`] {
				quote = c
			} else if c == `(` {
				depth++
			} else if c == `)` {
				depth--
				if depth == 0 {
					break
				}
			}
			i++
		}
		if i >= source.len {
			break
		}
		expr := source[expr_start..i].trim_space()
		i++
		for i < source.len && source[i].is_space() {
			i++
		}
		mut alias := if named_alias.len > 0 {
			named_alias
		} else if is_c_inline_asm_ident(expr) {
			expr
		} else {
			''
		}
		if named_alias.len == 0 && i + 2 <= source.len && source[i..i + 2] == 'as'
			&& (i + 2 == source.len || source[i + 2].is_space()) {
			i += 2
			for i < source.len && source[i].is_space() {
				i++
			}
			alias_start := i
			for i < source.len && c_inline_asm_ident_char(source[i]) {
				i++
			}
			alias = source[alias_start..i]
		}
		ios << CInlineAsmIO{
			constraint: constraint
			expr:       expr
			alias:      alias
		}
	}
	return ios
}

fn lower_c_inline_asm_template(source string, arch string, aliases map[string]bool, is_extended bool) string {
	return lower_c_inline_asm_template_with_wide_aliases(source, arch, aliases, map[string]bool{},
		is_extended)
}

fn lower_c_inline_asm_template_with_wide_aliases(source string, arch string, aliases map[string]bool, wide_aliases map[string]bool, is_extended bool) string {
	line := source.trim_space()
	if line.len == 0 || line.ends_with(':') {
		return line
	}
	instruction_start := c_inline_asm_instruction_start(line)
	instruction_line := line[instruction_start..]
	mut split := 0
	for split < instruction_line.len && !instruction_line[split].is_space() {
		split++
	}
	mut instruction := instruction_line[..split]
	mut operands_source := instruction_line[split..].trim_space()
	if is_c_inline_asm_x86_arch(arch) && instruction == 'lock' && operands_source.len > 0 {
		mut next := 0
		for next < operands_source.len && !operands_source[next].is_space() {
			next++
		}
		instruction += ' ' + operands_source[..next]
		operands_source = operands_source[next..].trim_space()
	}
	if operands_source.len == 0 {
		return line[..instruction_start] + instruction
	}
	mut operands := split_c_inline_asm_operands(operands_source)
	is_directive := instruction.starts_with('.')
	// V's structured x86 assembly is destination-first; AT&T wants the reverse order,
	// which for three-operand forms such as `imul dst, src, imm` is a full reversal.
	if is_c_inline_asm_x86_arch(arch) && !is_directive && operands.len > 1 {
		operands.reverse_in_place()
	}
	mut lowered := []string{cap: operands.len}
	for i, operand in operands {
		// LoongArch permits a separate displacement after the base register.
		if arch == 'loongarch64' && i + 1 < operands.len && operand.starts_with('[')
			&& operand.ends_with(']') {
			lowered << lower_c_inline_asm_atoms(operand[1..operand.len - 1].trim_space(), arch, aliases, is_extended)
			continue
		}
		mut lowered_operand := lower_c_inline_asm_operand(operand, arch, aliases, is_extended, is_directive)
		if is_c_inline_asm_x86_port_io_instruction(instruction) {
			for alias, is_wide in wide_aliases {
				if is_wide {
					lowered_operand = lowered_operand.replace('%[${alias}]', '%k[${alias}]')
				}
			}
		}
		if is_c_inline_asm_indirect_x86_branch_operand(instruction, operand, arch, aliases) {
			lowered_operand = '*' + lowered_operand
		}
		lowered << lowered_operand
	}
	return line[..instruction_start] + instruction + ' ' + lowered.join(', ')
}

fn is_c_inline_asm_x86_port_io_instruction(instruction string) bool {
	return instruction in ['in', 'inb', 'inw', 'inl', 'out', 'outb', 'outw', 'outl']
}

// lower_c_inline_asm_intel_template keeps V's destination-first structured syntax as
// written, since the block is wrapped in `.intel_syntax noprefix`. Only the operand
// aliases become GNU placeholders. Extension moves to a named destination
// also need an explicit source width on older GNU assemblers.
fn lower_c_inline_asm_intel_template(source string, aliases map[string]bool, is_extended bool) string {
	line := source.trim_space()
	if line.len == 0 || line.ends_with(':') {
		return line
	}
	instruction_start := c_inline_asm_instruction_start(line)
	instruction_line := line[instruction_start..]
	mut split := 0
	for split < instruction_line.len && !instruction_line[split].is_space() {
		split++
	}
	mut instruction := instruction_line[..split]
	mut operands_source := instruction_line[split..].trim_space()
	if instruction == 'lock' && operands_source.len > 0 {
		mut next := 0
		for next < operands_source.len && !operands_source[next].is_space() {
			next++
		}
		instruction += ' ' + operands_source[..next]
		operands_source = operands_source[next..].trim_space()
	}
	if operands_source.len == 0 {
		return line[..instruction_start] + instruction
	}
	operands := split_c_inline_asm_operands(operands_source)
	mut lowered := []string{cap: operands.len}
	for operand in operands {
		lowered << lower_c_inline_asm_intel_operand(operand, aliases, is_extended)
	}
	// GNU as 2.34 can reject the suffix alone as ambiguous, or conflict with
	// an explicit size. A checked named destination supplies its register width.
	if operands.len == 2 && operands[1].starts_with('[') && operands[0] in aliases {
		name := instruction.to_lower_ascii()
		width := match name {
			'movzbw', 'movzbl', 'movzbq', 'movsbw', 'movsbl', 'movsbq' { 'byte ptr ' }
			'movzwl', 'movzwq', 'movswl', 'movswq' { 'word ptr ' }
			'movslq' { 'dword ptr ' }
			else { '' }
		}
		if width != '' {
			instruction = if name == 'movslq' {
				'movsxd'
			} else if name.starts_with('movz') {
				'movzx'
			} else {
				'movsx'
			}
			lowered[1] = width + lowered[1]
		}
	}
	return line[..instruction_start] + instruction + ' ' + lowered.join(', ')
}

// c_inline_asm_instruction_start skips an optional local label before an instruction.
fn c_inline_asm_instruction_start(line string) int {
	mut i := 0
	if i < line.len && line[i] == `.` {
		i++
	}
	if i >= line.len || (!c_inline_asm_ident_start(line[i]) && !line[i].is_digit()) {
		return 0
	}
	i++
	for i < line.len && c_inline_asm_ident_char(line[i]) {
		i++
	}
	if i >= line.len || line[i] != `:` {
		return 0
	}
	i++
	for i < line.len && line[i].is_space() {
		i++
	}
	return i
}

fn lower_c_inline_asm_intel_operand(source string, aliases map[string]bool, is_extended bool) string {
	operand := source.trim_space()
	if operand.len >= 2 && operand[0] == `\`` && operand[operand.len - 1] == `\`` {
		return "'${operand[1..operand.len - 1]}'"
	}
	if label := c_inline_asm_local_label_reference(operand) {
		return label
	}
	if label := c_inline_asm_quoted_label(operand) {
		return label
	}
	return lower_c_inline_asm_intel_atoms(operand, aliases, is_extended)
}

fn lower_c_inline_asm_intel_atoms(source string, aliases map[string]bool, is_extended bool) string {
	mut out := strings.new_builder(source.len + 8)
	mut i := 0
	mut quote := u8(0)
	for i < source.len {
		c := source[i]
		if quote != 0 {
			out.write_u8(c)
			if c == `\\` && i + 1 < source.len {
				i++
				out.write_u8(source[i])
			} else if c == quote {
				quote = 0
			}
			i++
			continue
		}
		if c in [`'`, `"`] {
			quote = c
			out.write_u8(c)
			i++
			continue
		}
		if is_extended && c in [`{`, `|`, `}`] {
			out.write_u8(`%`)
			out.write_u8(c)
			i++
			continue
		}
		if c_inline_asm_ident_start(c) {
			start := i
			i++
			for i < source.len && c_inline_asm_ident_char(source[i]) {
				i++
			}
			word := source[start..i]
			if aliases[word] {
				// `%V` asks GCC and Clang to substitute an x86 register without the
				// `%` prefix that AT&T syntax requires.
				out.write_string('%V[${word}]')
			} else {
				out.write_string(word)
			}
			continue
		}
		out.write_u8(c)
		i++
	}
	return out.str()
}

fn is_c_inline_asm_indirect_x86_branch_operand(instruction string, operand string, arch string, aliases map[string]bool) bool {
	if !is_c_inline_asm_x86_arch(arch)
		|| (!instruction.starts_with('call') && !instruction.starts_with('j')) {
		return false
	}
	target := operand.trim_space()
	return aliases[target] || is_c_inline_asm_x86_register(target)
}

fn split_c_inline_asm_operands(source string) []string {
	mut operands := []string{}
	mut start := 0
	mut depth := 0
	mut quote := u8(0)
	mut i := 0
	for i < source.len {
		c := source[i]
		if quote != 0 {
			if c == `\\` && i + 1 < source.len {
				i += 2
				continue
			}
			if c == quote {
				quote = 0
			}
		} else if c in [`'`, `"`, `\``] {
			quote = c
		} else if c in [`[`, `(`] {
			depth++
		} else if c in [`]`, `)`] {
			depth--
		} else if c == `,` && depth == 0 {
			operands << source[start..i].trim_space()
			start = i + 1
		}
		i++
	}
	operands << source[start..].trim_space()
	return operands
}

fn lower_c_inline_asm_operand(source string, arch string, aliases map[string]bool, is_extended bool, is_directive bool) string {
	operand := source.trim_space()
	if operand.len >= 2 && operand[0] == `\`` && operand[operand.len - 1] == `\`` {
		literal := "'${operand[1..operand.len - 1]}'"
		return if !is_directive && is_c_inline_asm_x86_arch(arch) {
			'\$${literal}'
		} else {
			literal
		}
	}
	// RISC-V's floating-point registers overlap V's forward-label spelling (`f1`).
	if arch in ['rv64', 'riscv64', 'rv32', 'riscv32'] && operand.len > 1 && operand[0] == `f`
		&& operand[1..].bytes().all(it.is_digit()) && operand[1..].int() < 32 {
		return lower_c_inline_asm_atoms(operand, arch, aliases, is_extended)
	}
	if label := c_inline_asm_local_label_reference(operand) {
		return label
	}
	if label := c_inline_asm_quoted_label(operand) {
		return label
	}
	if is_c_inline_asm_x86_arch(arch) {
		if segment_address := lower_c_inline_asm_x86_segment_address(operand, arch, aliases, is_extended) {
			return segment_address
		}
	}
	if operand.len >= 2 && operand[0] == `[` && operand[operand.len - 1] == `]` {
		return lower_c_inline_asm_address(operand[1..operand.len - 1], arch, aliases, is_extended)
	}
	if is_c_inline_asm_number(operand) {
		return if is_directive {
			operand
		} else if arch in ['arm64', 'aarch64', 'arm32', 'arm', 'aarch32'] {
			'#${operand}'
		} else if is_c_inline_asm_x86_arch(arch) {
			'\$${operand}'
		} else {
			operand
		}
	}
	return lower_c_inline_asm_atoms(operand, arch, aliases, is_extended)
}

fn lower_c_inline_asm_x86_segment_address(source string, arch string, aliases map[string]bool, is_extended bool) ?string {
	colon := source.index_u8(`:`)
	if colon <= 0 {
		return none
	}
	segment := source[..colon].trim_space()
	if segment !in ['cs', 'ds', 'es', 'fs', 'gs', 'ss'] {
		return none
	}
	address := source[colon + 1..].trim_space()
	if address.len < 2 || address[0] != `[` || address[address.len - 1] != `]` {
		return none
	}
	prefix := if is_extended { '%%' } else { '%' }
	return '${prefix}${segment}:${lower_c_inline_asm_address(address[1..address.len - 1], arch, aliases, is_extended)}'
}

fn c_inline_asm_quoted_label(source string) ?string {
	if source.len < 3 || source[0] !in [`'`, `"`] || source[source.len - 1] != source[0] {
		return none
	}
	label := source[1..source.len - 1]
	if label.len >= 2 && label[0] == `%` && label[1..].bytes().all(it.is_digit()) {
		return label
	}
	if is_c_inline_asm_ident(label) {
		return label
	}
	if label.len >= 2 && label[label.len - 1] in [`f`, `b`]
		&& label[..label.len - 1].bytes().all(it.is_digit()) {
		return label
	}
	return none
}

// V spells a directional numeric assembly label with the direction first
// (`b1`/`f2`), while GNU assembly puts it after the number (`1b`/`2f`).
fn c_inline_asm_local_label_reference(source string) ?string {
	if source.len < 2 || source[0] !in [`b`, `f`] || !source[1..].bytes().all(it.is_digit()) {
		return none
	}
	return source[1..] + source[..1]
}

fn lower_c_inline_asm_address(source string, arch string, aliases map[string]bool, is_extended bool) string {
	if arch in ['arm64', 'aarch64', 'arm32', 'arm', 'aarch32', 'sparc64'] {
		return '[${lower_c_inline_asm_atoms(source.trim_space(), arch, aliases, is_extended)}]'
	}
	if arch in ['loongarch64', 'ppc64', 'ppc64le', 's390x'] {
		parts := source.split_nth('+', 2)
		base := lower_c_inline_asm_atoms(parts[0].trim_space(), arch, aliases, is_extended)
		offset := if parts.len == 1 {
			'0'
		} else {
			lower_c_inline_asm_atoms(parts[1].trim_space(), arch, aliases, is_extended)
		}
		return if arch == 'loongarch64' { '${base}, ${offset}' } else { '${offset}(${base})' }
	}
	if !is_c_inline_asm_x86_arch(arch)
		&& arch !in ['rv64', 'riscv64', 'rv32', 'riscv32'] {
		return '[${lower_c_inline_asm_atoms(source, arch, aliases, is_extended)}]'
	}
	parts := source.split('+')
	if parts.len == 1 {
		base := lower_c_inline_asm_atoms(parts[0].trim_space(), arch, aliases, is_extended)
		return '(${base})'
	}
	mut base := ''
	mut index := ''
	mut scale := ''
	mut displacement := ''
	for raw_part in parts {
		part := raw_part.trim_space()
		if part.contains('*') {
			pair := part.split('*')
			if pair.len == 2 {
				index = lower_c_inline_asm_atoms(pair[0].trim_space(), arch, aliases, is_extended)
				scale = pair[1].trim_space()
			}
		} else if is_c_inline_asm_number(part) {
			displacement = part
		} else if base.len == 0 {
			base = lower_c_inline_asm_atoms(part, arch, aliases, is_extended)
		} else if index.len == 0 && (is_c_inline_asm_x86_register(part) || aliases[part]) {
			index = lower_c_inline_asm_atoms(part, arch, aliases, is_extended)
			scale = '1'
		} else {
			displacement = lower_c_inline_asm_atoms(part, arch, aliases, is_extended)
		}
	}
	if index.len > 0 {
		return '${displacement}(${base}, ${index}, ${scale})'
	}
	return '${displacement}(${base})'
}

fn lower_c_inline_asm_atoms(source string, arch string, aliases map[string]bool, is_extended bool) string {
	mut out := strings.new_builder(source.len + 8)
	mut i := 0
	mut quote := u8(0)
	for i < source.len {
		c := source[i]
		if quote != 0 {
			out.write_u8(c)
			if c == `\\` && i + 1 < source.len {
				i++
				out.write_u8(source[i])
			} else if c == quote {
				quote = 0
			}
			i++
			continue
		}
		if c in [`'`, `"`] {
			quote = c
			out.write_u8(c)
			i++
			continue
		}
		if c_inline_asm_ident_start(c) {
			start := i
			i++
			for i < source.len && c_inline_asm_ident_char(source[i]) {
				i++
			}
			word := source[start..i]
			if aliases[word] {
				out.write_string('%[${word}]')
			} else if is_c_inline_asm_x86_arch(arch) && is_c_inline_asm_x86_register(word) {
				out.write_string(if is_extended { '%%${word}' } else { '%${word}' })
			} else {
				out.write_string(word)
			}
			continue
		}
		out.write_u8(c)
		i++
	}
	return out.str()
}

fn is_c_inline_asm_x86_arch(arch string) bool {
	return arch in ['amd64', 'x64', 'x86_64', 'i386', 'i486', 'i586', 'i686', 'x86', 'x86_32',
		'ia-32', 'ia32']
}

fn is_c_inline_asm_x86_register(name string) bool {
	if name in ['al', 'ah', 'ax', 'eax', 'rax', 'bl', 'bh', 'bx', 'ebx', 'rbx', 'cl', 'ch', 'cx',
		'ecx', 'rcx', 'dl', 'dh', 'dx', 'edx', 'rdx', 'sil', 'si', 'esi', 'rsi', 'dil', 'di', 'edi',
		'rdi', 'spl', 'sp', 'esp', 'rsp', 'bpl', 'bp', 'ebp', 'rbp', 'rip', 'eiz', 'riz', 'eflags',
		'flags', 'cs', 'ss', 'ds', 'es', 'fs', 'gs', 'st'] {
		return true
	}
	// AVX-512 opmask registers: k0 through k7.
	if name.len == 2 && name[0] == `k` && name[1] >= `0` && name[1] <= `7` {
		return true
	}
	if name.len == 4 && name.starts_with('bnd') && name[3] >= `0` && name[3] <= `3` {
		return true
	}
	for prefix, bounds in {
		'r':   [8, 32]
		'xmm': [0, 32]
		'ymm': [0, 32]
		'zmm': [0, 32]
		'mm':  [0, 8]
		'st':  [0, 8]
		'tmm': [0, 8]
		'cr':  [0, 16]
		'dr':  [0, 16]
	} {
		if name.starts_with(prefix) && name.len > prefix.len {
			mut end := name.len
			if prefix == 'r' && name[end - 1] in [`b`, `w`, `d`] {
				end--
			}
			if end > prefix.len && name[prefix.len..end].bytes().all(it.is_digit()) {
				number := name[prefix.len..end].int()
				return number >= bounds[0] && number < bounds[1]
			}
		}
	}
	return false
}

fn strip_c_inline_asm_quotes(source string) string {
	if source.len >= 2 && source[0] in [`'`, `"`] && source[source.len - 1] == source[0] {
		return source[1..source.len - 1]
	}
	return source
}

fn is_c_inline_asm_ident(source string) bool {
	if source.len == 0 || !c_inline_asm_ident_start(source[0]) {
		return false
	}
	return source[1..].bytes().all(c_inline_asm_ident_char(it))
}

fn is_c_inline_asm_number(source string) bool {
	if source.len == 0 {
		return false
	}
	mut start := 0
	if source[0] in [`+`, `-`] {
		start = 1
	}
	if start >= source.len {
		return false
	}
	if source[start..].starts_with('0x') {
		return source[start + 2..].bytes().all(it.is_hex_digit())
	}
	return source[start..].bytes().all(it.is_digit())
}

fn c_inline_asm_ident_start(c u8) bool {
	return c == `_` || c.is_letter()
}

fn c_inline_asm_ident_char(c u8) bool {
	return c_inline_asm_ident_start(c) || c.is_digit()
}

fn (g &FlatGen) is_numeric_literal_expr(id flat.NodeId) bool {
	node := g.a.node(id)
	if node.kind in [.int_literal, .float_literal, .char_literal] {
		return true
	}
	if node.kind == .paren && node.children_count == 1 {
		return g.is_numeric_literal_expr(g.a.child(node, 0))
	}
	if node.kind == .prefix && node.op in [.plus, .minus, .bit_not] && node.children_count == 1 {
		return g.is_numeric_literal_expr(g.a.child(node, 0))
	}
	if node.kind == .infix
		&& node.op in [.plus, .minus, .mul, .div, .mod, .amp, .pipe, .xor, .left_shift, .right_shift,
			.right_shift_unsigned]
		&& node.children_count == 2 {
		return g.is_numeric_literal_expr(g.a.child(node, 0))
			&& g.is_numeric_literal_expr(g.a.child(node, 1))
	}
	return false
}

struct DebuggerScopeVar {
	name string
	typ  types.Type
}

struct DebuggerSmartcastVar {
	expr_id      flat.NodeId
	value_type   u32
	display_type string
}

const debugger_smartcast_marker = '__v_debugger_smartcasts'

fn (g &FlatGen) debugger_scope_vars() []DebuggerScopeVar {
	mut result := []DebuggerScopeVar{}
	mut seen := map[string]bool{}
	mut scope := g.tc.cur_scope
	for scope != unsafe { nil } && voidptr(scope) != voidptr(g.tc.file_scope) {
		for i := scope.names.len - 1; i >= 0; i-- {
			name := scope.names[i]
			if name.len == 0 || name == '_' || name.starts_with('__') || seen[name] {
				continue
			}
			seen[name] = true
			result << DebuggerScopeVar{
				name: name
				typ:  scope.types[i]
			}
		}
		scope = scope.parent
	}
	return result
}

fn (g &FlatGen) debugger_var_expr(name string) string {
	if g.local_storage_is_shared(name) {
		return '${g.local_cname(name)}->val'
	}
	if name in g.cur_param_names && g.local_name_needs_global_suffix(name) {
		return g.local_decl_cname(name)
	}
	if g.local_shadows_global(name) || local_name_shadows_c_runtime(name)
		|| g.local_name_shadows_c_typedef(name) {
		return g.local_cname(name)
	}
	return g.cname(name)
}

fn debugger_type_name(typ &types.Type) string {
	name_id := typ.source_type_id()
	syntax := flat.source_type_syntax(name_id)
	return flat.source_type_name(if syntax.builtin_prefix() {
		syntax.unqualified()
	} else {
		name_id
	})
}

fn debugger_string_literal(value string) string {
	return '(string){(u8*)"${c_escape(value)}", ${value.len}, 1}'
}

fn (g &FlatGen) debugger_smartcast_vars(node flat.Node) map[string]DebuggerSmartcastVar {
	params := node.generic_params()
	value_types := node.debugger_value_type_ids()
	if params.len == 0 || params[0] != debugger_smartcast_marker
		|| params.len != 1 + int(node.children_count) * 2
		|| value_types.len != int(node.children_count) {
		return map[string]DebuggerSmartcastVar{}
	}
	mut result := map[string]DebuggerSmartcastVar{}
	for i in 0 .. node.children_count {
		param_idx := 1 + int(i) * 2
		result[params[param_idx]] = DebuggerSmartcastVar{
			expr_id:      g.a.child(&node, int(i))
			value_type:   value_types[int(i)]
			display_type: params[param_idx + 1]
		}
	}
	return result
}

// Use the loaded runtime identity, which can retain the canonical module name
// instead of its declared short name when imports need to remain distinct.
fn (g &FlatGen) debugger_runtime_module_name() string {
	if 'v.debug.g_debugger' in g.global_types {
		return 'v.debug'
	}
	return 'debug'
}

fn (mut g FlatGen) gen_debugger_stmt(node flat.Node) {
	position := g.a.source_position(node.pos) or { return }
	vars := g.debugger_scope_vars()
	smartcast_vars := g.debugger_smartcast_vars(node)
	scope_name := '__v_debug_scope_${g.tmp_count}'
	g.tmp_count++
	runtime_module := g.debugger_runtime_module_name()
	info_type := g.cname('${runtime_module}.DebugContextInfo')
	var_type := g.cname('${runtime_module}.DebugContextVar')
	debugger_type := g.cname('${runtime_module}.Debugger')
	interact_fn := g.fn_c_name_in_module(runtime_module, 'Debugger.interact')
	debugger_global := g.global_c_name('${runtime_module}.g_debugger')
	file_literal := debugger_string_literal(position.filename)
	module_literal := debugger_string_literal(if g.tc.cur_module.len > 0 {
		g.tc.cur_module
	} else {
		'main'
	})
	fn_literal := debugger_string_literal(g.cur_fn_name.all_after_last('.'))
	is_method := g.cur_fn_name.contains('.')
	receiver_name := if is_method { g.cur_fn_name.all_before_last('.') } else { '' }
	receiver_literal := debugger_string_literal(receiver_name)
	g.writeln('{')
	g.indent++
	g.writeln('map ${scope_name} = new_map(sizeof(string), sizeof(${var_type}), map_hash_string, map_eq_string, map_clone_string, map_free_string);')
	for v in vars {
		key_name := '${scope_name}_key_${g.tmp_count}'
		value_name := '${scope_name}_value_${g.tmp_count}'
		g.tmp_count++
		key_literal := debugger_string_literal(v.name)
		mut value_type := v.typ
		mut display_type := debugger_type_name(v.typ)
		mut expr := g.debugger_var_expr(v.name)
		if semantic_type := g.local_indirect_value_type(v.name) {
			value_type = semantic_type
			display_type = debugger_type_name(semantic_type)
			expr = '*(${expr})'
		} else if g.local_storage_needs_implicit_deref(v.name) {
			expr = '*(${expr})'
		} else if g.current_param_is_mut(v.name) {
			expr = '*(${expr})'
			if v.typ is types.Pointer && !(g.cur_explicit_mut_pointer_params[v.name] or {
				false
			}) {
				value_type = v.typ.base_type
			}
		}
		if smartcast := smartcast_vars[v.name] {
			value_type = g.tc.parse_canonical_type(smartcast.value_type)
			display_type = smartcast.display_type
			expr = g.expr_to_string(smartcast.expr_id).trim_space()
		}
		type_literal := debugger_string_literal(display_type)
		mut stack := []InterfaceStringifyVisit{}
		value_expr := g.interface_implicit_str_expr(value_type, expr, false, mut stack) or {
			g.interface_str_lit('<value>')
		}
		g.writeln('string ${key_name} = ${key_literal};')
		g.writeln('${var_type} ${value_name} = (${var_type}){.typ = ${type_literal}, .value = ${value_expr}};')
		g.writeln('map__set(&${scope_name}, &${key_name}, &${value_name});')
	}
	g.writeln('${interact_fn}((${debugger_type}*)&${debugger_global}, (${info_type}){.is_anon = ${g.cur_fn_name.starts_with('__anon_fn_')}, .is_generic = ${g.cur_fn_name.contains('[')}, .is_method = ${is_method}, .receiver_typ_name = ${receiver_literal}, .line = ${position.line}, .file = ${file_literal}, .mod = ${module_literal}, .fn_name = ${fn_literal}, .scope = ${scope_name}});')
	g.indent--
	g.writeln('}')
}

// has_pending_defers reports whether has pending defers applies in c.
fn (g &FlatGen) has_pending_defers() bool {
	return g.defers.len > 0 || g.fn_defers.len > 0
}

fn (mut g FlatGen) gen_pointer_value_return_expr(ret_id flat.NodeId, expected types.Type) bool {
	return g.write_pointer_value_return_expr(ret_id, expected)
}

fn (mut g FlatGen) gen_bare_value_pointer_return_expr(ret_id flat.NodeId, expected types.Type) bool {
	if expr := g.bare_value_pointer_return_expr(ret_id, expected) {
		g.write(expr)
		return true
	}
	return false
}

fn (g &FlatGen) bare_value_pointer_return_expr_matches(ret_id flat.NodeId, expected &types.Type) bool {
	expected0 := unalias_type(expected)
	expected_ptr := match expected0 {
		types.Pointer { expected0 }
		else {
			return false
		}
	}
	source_id := g.pointer_value_return_source_id(ret_id)
	if !g.expr_is_addressable(source_id) {
		return false
	}
	base := unalias_type(expected_ptr.base_type)
	actual := unalias_type(g.usable_expr_type(source_id))
	return actual !is types.Pointer && (g.type_names_match(actual, base)
		|| g.tc.c_type(actual) == g.tc.c_type(base))
}

fn (mut g FlatGen) bare_value_pointer_return_expr(ret_id flat.NodeId, expected types.Type) ?string {
	if !g.bare_value_pointer_return_expr_matches(ret_id, expected) {
		return none
	}
	expected0 := unalias_type(expected)
	expected_ptr := match expected0 {
		types.Pointer { expected0 }
		else {
			return none
		}
	}
	source_id := g.pointer_value_return_source_id(ret_id)
	base := unalias_type(expected_ptr.base_type)
	expr := g.expr_to_string(source_id).trim_space()
	// Smartcasted pointer-backed interface values have a value type in the checker,
	// but their C expression is already the address of the concrete payload.
	if expr.starts_with('&') {
		return expr
	}
	base_ct := g.tc.c_type(base)
	if base_ct.len == 0 || base_ct == 'void' {
		return none
	}
	return g.heap_local_memdup_expr(expr, base, base_ct, false)
}

fn (mut g FlatGen) pointer_value_return_expr_string(ret_id flat.NodeId, expected types.Type) ?string {
	orig := g.sb
	orig_line_start := g.line_start
	g.sb = strings.new_builder(64)
	g.line_start = false
	if !g.write_pointer_value_return_expr(ret_id, expected) {
		g.sb = orig
		g.line_start = orig_line_start
		return none
	}
	result := g.sb.str()
	g.sb = orig
	g.line_start = orig_line_start
	return result
}

fn (mut g FlatGen) write_pointer_value_return_expr(ret_id flat.NodeId, expected types.Type) bool {
	source_id := g.pointer_value_return_source_id(ret_id)
	if g.source_mut_pointer_param_deref_type(source_id) != none {
		return false
	}
	actual := unalias_type(g.usable_expr_type(source_id))
	expected0 := unalias_type(expected)
	// Let the expected-type path wrap optional references before comparing short type names.
	if expected0 is types.Pointer || expected0 is types.OptionType || expected0 is types.ResultType {
		return false
	}
	if actual is types.Pointer {
		// Heap storage can point to an alias of the returned value type.
		if g.type_names_match(unalias_type(actual.base_type), expected0) {
			g.write('*(')
			g.gen_expr(source_id)
			g.write(')')
			return true
		}
	}
	if pointer_value_type_names_match(actual.source_type_id(), expected0.source_type_id()) {
		g.write('*(')
		g.gen_expr(source_id)
		g.write(')')
		return true
	}
	return false
}

fn (g &FlatGen) pointer_value_return_source_id(id flat.NodeId) flat.NodeId {
	if int(id) < 0 || int(id) >= g.a.nodes.len {
		return id
	}
	node := g.a.nodes[int(id)]
	match node.kind {
		.expr_stmt, .paren {
			if node.children_count > 0 {
				return g.pointer_value_return_source_id(g.a.child(&node, 0))
			}
		}
		.block {
			if node.children_count == 1 {
				return g.pointer_value_return_source_id(g.a.child(&node, 0))
			}
		}
		else {}
	}

	return id
}

fn pointer_value_type_names_match(actual_id u32, expected_id u32) bool {
	if !flat.source_type_shape(actual_id).has(.pointer) { return false }
	clean_actual_id := flat.source_type_syntax(actual_id).raw_base()
	return clean_actual_id == expected_id
		|| flat.source_type_syntax(clean_actual_id).unqualified() == flat.source_type_syntax(expected_id).unqualified()
}

fn (g &FlatGen) pointer_payload_return_expr_matches(actual &types.Type, expected &types.Type) bool {
	if actual !is types.Pointer || expected !is types.Pointer {
		return false
	}
	actual_ptr := actual as types.Pointer
	expected_ptr := expected as types.Pointer
	if g.type_names_match(actual_ptr.base_type, expected_ptr.base_type) {
		return true
	}
	if g.tc.c_type(actual) == g.tc.c_type(expected) {
		return true
	}
	return g.tc.c_type(actual_ptr.base_type) == g.tc.c_type(expected_ptr.base_type)
}

fn (g &FlatGen) return_children_all_none(node flat.Node) bool {
	if node.children_count == 0 {
		return false
	}
	for i in 0 .. node.children_count {
		child_id := g.a.child(&node, i)
		if int(child_id) < 0 || int(child_id) >= g.a.nodes.len {
			return false
		}
		child := g.a.nodes[int(child_id)]
		if child.kind != .none_expr {
			return false
		}
	}
	return true
}

// Exits with additional cleanup must keep their local order and bindings.
fn (g &FlatGen) can_jump_to_return_defers() bool {
	return g.shared_defer_depth > 0 && g.shared_defer_depth == g.defers.len
		&& g.defer_cleanup_stack.len == 0 && g.active_locks.len == 0
		&& g.cur_return_drops.len == 0 && g.loop_control_copybacks.len == 0
		&& g.loop_early_exit_cleanups.len == 0
}

fn (mut g FlatGen) jump_to_return_defers() {
	g.shared_defer_used = true
	g.writeln('goto __v_defer_return;')
}

// gen_return_with_defers emits return with defers output for c.
fn (mut g FlatGen) gen_return_with_defers(node flat.Node) {
	ret_id := g.a.child(&node, 0)
	if int(ret_id) < 0 || int(ret_id) >= g.a.nodes.len {
		g.gen_return_cleanup()
		g.gen_default_return_stmt()
		return
	}
	if g.is_noreturn_call(ret_id) {
		g.gen_noreturn_return(ret_id)
		return
	}
	ret_node := g.a.nodes[int(ret_id)]
	if ret_node.kind == .assoc {
		tmp := g.tmp_name()
		g.gen_return_expr_loop_control_copybacks()
		g.gen_assoc_return_tmp(ret_node, tmp)
		g.gen_return_cleanup_with_result(tmp)
		g.writeln('return ${tmp};')
		return
	}
	if ret_fixed := array_fixed_type(g.cur_fn_ret) {
		wrapper := fixed_array_ret_wrapper_name(g.fixed_array_c_type(ret_fixed))
		tmp := g.tmp_name()
		g.gen_return_expr_loop_control_copybacks()
		g.write('${wrapper} ${tmp} = ')
		g.gen_fixed_array_return_wrap(ret_fixed, ret_id)
		g.writeln(';')
		g.gen_return_cleanup_with_result(tmp)
		g.writeln('return ${tmp};')
		return
	}
	ct := g.return_c_type()
	if g.cur_fn_ret is types.MultiReturn && node.children_count > 1 {
		ret_types := g.cur_fn_ret.types
		if g.multi_return_types_have_fixed_array(ret_types) {
			g.gen_return_expr_loop_control_copybacks()
			tmp := g.gen_multi_return_temp(ct, ret_types, node)
			g.gen_return_cleanup_with_result(tmp)
			g.writeln('return ${tmp};')
			return
		}
	}
	expr := g.return_expr_string(node, ret_id, ret_node, ct)
	if g.shared_defer_tmp != '' && g.can_jump_to_return_defers() {
		g.writeln('${g.shared_defer_tmp} = ${expr};')
		g.jump_to_return_defers()
		return
	}
	tmp := g.tmp_name()
	g.gen_return_expr_loop_control_copybacks()
	g.writeln('${ct} ${tmp} = ${expr};')
	g.gen_return_cleanup_with_result(tmp)
	g.writeln('return ${tmp};')
}

// gen_fixed_array_return_wrap emits a fixed-array return value wrapped in its
// return-wrapper struct: `({ Wrapper __fa_ret; memcpy(__fa_ret.ret_arr, <expr>,
// sizeof(...)); __fa_ret; })`. C cannot return raw arrays, so the array is copied
// into the wrapper's `ret_arr` field and the struct is returned by value.
fn (mut g FlatGen) gen_fixed_array_return_wrap(ret_type types.Type, ret_id flat.NodeId) {
	fixed := array_fixed_type(ret_type) or { return }
	wrapper := fixed_array_ret_wrapper_name(g.fixed_array_c_type(fixed))
	g.write('({ ${wrapper} __fa_ret; memcpy(__fa_ret.ret_arr, ')
	g.gen_fixed_array_copy_source(ret_id, ret_type)
	g.write(', sizeof(__fa_ret.ret_arr)); __fa_ret; })')
}

fn (mut g FlatGen) gen_noreturn_return(ret_id flat.NodeId) {
	g.gen_expr(ret_id)
	g.writeln(';')
	g.gen_noreturn_default_return_stmt()
}

fn (mut g FlatGen) gen_noreturn_default_return_stmt() {
	if g.cur_fn_ret_is_optional || g.cur_fn_name == 'main' || g.cur_fn_ret is types.Void {
		g.gen_default_return_stmt()
		return
	}
	value_ct := g.optional_type_name(g.cur_fn_ret)
	abi_ct := g.fn_return_type_name(g.cur_fn_ret)
	if abi_ct == value_ct {
		g.gen_default_return_stmt()
		return
	}
	if value_ct.starts_with('fn_ptr:') {
		g.writeln('return (${abi_ct})0;')
		return
	}
	g.writeln('return (${abi_ct}){0};')
}

// For a specialized field, the checker's field table can retain another
// instantiation. If the checked expression and the emitted field both match
// the result payload, prefer that type over the field table lookup.
fn (mut g FlatGen) return_payload_type(id flat.NodeId, expr_type &types.Type, checked_type types.Type, base_ct string) types.Type {
	if g.a.nodes[int(id)].kind == .selector
		&& g.return_payload_compare_c_type(checked_type) == base_ct
		&& g.return_payload_compare_c_type(*expr_type) != base_ct {
		if declared := g.selector_declared_type(id) {
			if g.return_payload_compare_c_type(declared) == base_ct {
				return checked_type
			}
		}
	}
	if expr_type is types.OptionType {
		return *expr_type.base_type
	}
	if expr_type is types.ResultType {
		return *expr_type.base_type
	}
	return *expr_type
}

// return_payload_compare_c_type spells a return expression's type the way
// `value_c_type` spells the optional's payload, so the two are comparable.
// `c_type` leaves a function type as its raw `fn_ptr:<signature>` key, which
// never equals the registered `_fn_ptr_*` typedef name that the payload side
// resolves to. Comparing the unresolved key made every `?Fn` return look like a
// payload mismatch, and the mismatch path silently degrades the return to
// `{.ok = false}` — dropping the value instead of returning it.
fn (mut g FlatGen) return_payload_compare_c_type(t types.Type) string {
	ct := g.tc.c_type(t)
	if ct.starts_with('fn_ptr:') {
		return g.resolve_fn_ptr_type(ct)
	}
	return ct
}

fn (mut g FlatGen) gen_default_return_stmt() {
	if g.cur_fn_ret_is_optional {
		ct := g.optional_type_name(g.cur_fn_ret)
		g.writeln('return (${ct}){.ok = true};')
	} else if g.cur_fn_name == 'main' && g.test_files.len == 0 && !g.suppress_main {
		g.writeln('return 0;')
	} else if g.cur_fn_ret is types.Void {
		g.writeln('return;')
	} else {
		g.write('return ')
		g.gen_default_value_for_type(g.cur_fn_ret)
		g.writeln(';')
	}
}

// return_c_type supports return c type handling for FlatGen.
fn (mut g FlatGen) return_c_type() string {
	if g.cur_fn_ret_is_optional {
		return g.optional_type_name(g.cur_fn_ret)
	}
	if g.cur_fn_ret is types.MultiReturn {
		return g.value_c_type(g.cur_fn_ret)
	}
	return g.fn_return_type_name(g.cur_fn_ret)
}

// local_ident_type returns the type of an identifier that is local to the
// currently emitted function body.
fn (g &FlatGen) local_ident_type(name string) ?types.Type {
	if typ := g.current_param_type(name) {
		return *typ
	}
	// The nearest binding below the file scope is the one a full lookup finds
	// once such a local exists; search that part of the chain only once.
	name_id := flat.source_type_existing_id(name)?
	if typ := g.tc.cur_scope.lookup_before_id(name_id, g.tc.file_scope) {
		if typ !is types.Void {
			return typ
		}
	}
	return none
}

fn (g &FlatGen) local_address_source_name(id flat.NodeId, expected_base &types.Type) ?string {
	if int(id) < 0 || int(id) >= g.a.nodes.len {
		return none
	}
	node := g.a.nodes[int(id)]
	if node.kind == .paren || node.kind == .expr_stmt {
		if node.children_count > 0 {
			return g.local_address_source_name(g.a.child(&node, 0), expected_base)
		}
		return none
	}
	if node.kind != .prefix || node.op != .amp || node.children_count == 0 {
		return none
	}
	child_id := g.a.child(&node, 0)
	child := g.a.nodes[int(child_id)]
	if child.kind != .ident || child.value.len == 0 {
		return none
	}
	if g.local_storage_is_static(child.value) {
		return none
	}
	local_type := g.local_ident_type(child.value) or { return none }
	if g.type_names_match(local_type, expected_base)
		|| g.tc.c_type(local_type) == g.tc.c_type(expected_base) {
		return child.value
	}
	return none
}

struct PointerAliasStackSource {
	name         string
	is_mut_param bool
}

fn (g &FlatGen) pointer_alias_stack_source(id flat.NodeId, expected_base types.Type) ?PointerAliasStackSource {
	if int(id) < 0 || int(id) >= g.a.nodes.len {
		return none
	}
	node := g.a.nodes[int(id)]
	if node.kind == .paren || node.kind == .expr_stmt {
		if node.children_count > 0 {
			return g.pointer_alias_stack_source(g.a.child(&node, 0), expected_base)
		}
		return none
	}
	if source := g.local_address_source_name(id, expected_base) {
		return PointerAliasStackSource{
			name:         source
			is_mut_param: g.current_param_is_mut(source)
		}
	}
	if node.kind == .ident && node.value.len > 0 {
		source := g.local_pointer_alias_source(node.value) or { return none }
		rhs_type := g.local_ident_type(node.value) or { return none }
		rhs_ptr := match rhs_type {
			types.Pointer {
				rhs_type
			}
			else {
				return none
			}
		}

		if g.type_names_match(rhs_ptr.base_type, expected_base)
			|| g.tc.c_type(rhs_ptr.base_type) == g.tc.c_type(expected_base) {
			return PointerAliasStackSource{
				name:         source
				is_mut_param: g.local_pointer_alias_source_is_mut_param(node.value)
			}
		}
	}
	return none
}

fn (mut g FlatGen) track_local_pointer_alias_source(lhs flat.Node, owner types.ScopeBindingOwner, rhs_id flat.NodeId, typ types.Type) {
	if lhs.kind != .ident || lhs.value.len == 0 || lhs.value == '_' {
		return
	}
	ptr := match typ {
		types.Pointer {
			typ
		}
		else {
			g.declare_local_pointer_alias_source(owner, '')
			return
		}
	}

	source := g.pointer_alias_stack_source(rhs_id, ptr.base_type) or {
		g.declare_local_pointer_alias_source(owner, '')
		return
	}
	g.declare_local_pointer_alias_source_kind(owner, source.name, source.is_mut_param)
}

fn (g &FlatGen) local_pointer_alias_assignment_can_clear(owner types.ScopeBindingOwner) bool {
	if g.tc == unsafe { nil } || g.tc.cur_scope == unsafe { nil } {
		return true
	}
	key := owner.storage_key()
	if key.len == 0 {
		return true
	}
	if g.conditional_branch_depth == 0 {
		return true
	}
	if g.conditional_branch_scopes.len == 0
		|| g.conditional_branch_depths.last() != g.conditional_branch_depth {
		return false
	}
	branch_scope := g.conditional_branch_scopes.last()
	if owner.belongs_to_scope_chain_until(g.tc.cur_scope, branch_scope) {
		return true
	}
	return false
}

fn (mut g FlatGen) clear_local_pointer_alias_source_for_assignment(owner types.ScopeBindingOwner) {
	if g.local_pointer_alias_assignment_can_clear(owner) {
		g.declare_local_pointer_alias_source(owner, '')
	}
}

fn (mut g FlatGen) merge_local_pointer_alias_source_for_assignment(owner types.ScopeBindingOwner, source PointerAliasStackSource) {
	if g.local_pointer_alias_assignment_can_clear(owner) {
		g.declare_local_pointer_alias_source_kind(owner, source.name, source.is_mut_param)
		return
	}
	if source.is_mut_param {
		return
	}
	key := owner.storage_key()
	existing := g.local_pointer_alias_by_owner[key] or { return }
	g.declare_local_pointer_alias_source_kind(owner, existing, false)
}

fn (g &FlatGen) heap_local_memdup_expr(source_expr string, base_type &types.Type, base_ct string, source_is_pointer bool) string {
	src := if source_is_pointer { source_expr } else { '&${source_expr}' }
	clean_base := default_init_unalias_type(base_type)
	mut name_ids := []u32{}
	for name_id in [clean_base.source_type_id(), base_type.source_type_id()] {
		if name_id != 0 && name_id !in name_ids {
			name_ids << name_id
		}
	}
	for name_id in name_ids {
		if align := g.struct_decl_alignment_for_name(name_id) {
			align_ct := g.struct_decl_alignment_c_type(clean_base.source_type_id(), base_ct)
			align_arg := struct_decl_alignment_memdup_arg(align, align_ct)
			return '(${base_ct}*)v_aligned_memdup(${src}, sizeof(${base_ct}), ${align_arg})'
		}
	}
	if base_ct.len > 0 {
		base_ct_id := flat.source_type_id(base_ct)
		if base_ct_id !in name_ids {
			if align := g.struct_decl_alignment_for_name(base_ct_id) {
				align_ct := g.struct_decl_alignment_c_type(clean_base.source_type_id(), base_ct)
				align_arg := struct_decl_alignment_memdup_arg(align, align_ct)
				return '(${base_ct}*)v_aligned_memdup(${src}, sizeof(${base_ct}), ${align_arg})'
			}
		}
	}
	mut seen := map[u32]bool{}
	if g.tc.requires_aligned_allocation(clean_base) || g.global_fixed_array_type_has_aligned_struct(clean_base, mut seen) {
		return '(${base_ct}*)v_aligned_memdup(${src}, sizeof(${base_ct}), V_ALIGNOF(${base_ct}))'
	}
	return '(${base_ct}*)${g.heap_copy_fn(clean_base)}(${src}, sizeof(${base_ct}))'
}

// heap_local_address_expr returns a heap-copy expression for `&local` when the
// surrounding return type is a pointer. V permits local address escapes; C needs
// the local value copied out of the stack frame before returning.
fn (mut g FlatGen) heap_local_address_expr(ret_id flat.NodeId, expected types.Type) ?string {
	if int(ret_id) < 0 || int(ret_id) >= g.a.nodes.len {
		return none
	}
	mut node := g.a.nodes[int(ret_id)]
	mut addr_id := ret_id
	mut expected_type := expected
	if node.kind == .cast_expr && node.children_count == 1 {
		cast_type := g.tc.parse_type(node.source_value_id())
		if cast_type is types.Pointer {
			expected_type = cast_type
			addr_id = g.a.child(&node, 0)
			node = g.a.nodes[int(addr_id)]
		}
	}
	if node.kind != .prefix || node.op != .amp || node.children_count == 0 {
		return none
	}
	if expected_type !is types.Pointer {
		return none
	}
	ptr := expected_type as types.Pointer
	child_id := g.a.child(&node, 0)
	child := g.a.nodes[int(child_id)]
	mut root_name := ''
	mut local_type := types.Type(types.void_)
	if child.kind == .ident {
		if child.value.len == 0 {
			return none
		}
		root_name = child.value
		local_type = g.local_ident_type(child.value) or { return none }
	} else if child.kind == .selector {
		root_name = g.selector_root_local_name(child_id) or { return none }
		local_type = g.usable_expr_type(child_id)
		if local_type is types.Unknown || local_type is types.Void {
			local_type = g.tc.resolve_type(child_id)
		}
	} else {
		return none
	}
	if g.local_storage_is_static(root_name) {
		return none
	}
	base_type := *ptr.base_type
	local_ct := g.tc.c_type(local_type)
	base_ct := g.tc.c_type(base_type)
	if base_ct.len == 0 || base_ct == 'void' {
		return none
	}
	if local_ct != base_ct && !g.type_names_match(local_type, base_type) {
		return none
	}
	local_expr := g.expr_to_string(child_id)
	if g.current_param_is_mut(root_name) {
		if child.kind == .selector {
			return '&${local_expr}'
		}
		return local_expr
	}
	root_type := g.local_ident_type(root_name) or { return none }
	if child.kind == .selector && root_type is types.Pointer {
		if _ := g.local_pointer_alias_source(root_name) {
			if g.local_pointer_alias_source_is_mut_param(root_name) {
				return '&${local_expr}'
			}
			return g.heap_local_memdup_expr(local_expr, local_type, base_ct, false)
		} else {
			return '&${local_expr}'
		}
	}
	if child.kind == .selector && g.selector_address_crosses_pointer(child_id) {
		return '&${local_expr}'
	}
	return g.heap_local_memdup_expr(local_expr, local_type, base_ct, false)
}

fn (g &FlatGen) selector_address_crosses_pointer(id flat.NodeId) bool {
	if int(id) < 0 || int(id) >= g.a.nodes.len {
		return false
	}
	mut node := g.a.nodes[int(id)]
	for node.kind == .selector && node.children_count > 0 {
		base_id := g.a.child(&node, 0)
		if int(base_id) < 0 || int(base_id) >= g.a.nodes.len {
			return false
		}
		base := g.a.nodes[int(base_id)]
		mut base_type := *g.usable_expr_type(base_id)
		if base_type is types.Unknown || base_type is types.Void {
			base_type = g.parse_node_type(&base)
		}
		if unalias_type(base_type) is types.Pointer {
			return true
		}
		node = base
	}
	return false
}

fn (g &FlatGen) selector_root_local_name(id flat.NodeId) ?string {
	if int(id) < 0 || int(id) >= g.a.nodes.len {
		return none
	}
	mut node := g.a.nodes[int(id)]
	for node.kind == .selector && node.children_count > 0 {
		child_id := g.a.child(&node, 0)
		if int(child_id) < 0 || int(child_id) >= g.a.nodes.len {
			return none
		}
		node = g.a.nodes[int(child_id)]
	}
	if node.kind != .ident || node.value.len == 0 {
		return none
	}
	if _ := g.local_ident_type(node.value) {
		return node.value
	}
	return none
}

fn (mut g FlatGen) gen_heap_local_address_expr(ret_id flat.NodeId, expected types.Type) bool {
	if expr := g.heap_local_address_expr(ret_id, expected) {
		g.write(expr)
		return true
	}
	return false
}

// optional_forward_return_abi_wrap_expr converts a directly forwarded option/result
// after a specialized generic callee and its caller resolve to different C wrapper names.
fn (mut g FlatGen) optional_forward_return_abi_wrap_expr(source_ct string, expected_ct string, base types.Type, expr string) string {
	tmp := g.tmp_name()
	failure := '(${expected_ct}){.ok = false${g.optional_error_field(expected_ct, tmp)}}'
	prefix := '({ ${source_ct} ${tmp} = ${expr}; '
	if _ := array_fixed_type(base) {
		out := g.tmp_name()
		return prefix + '${expected_ct} ${out} = {.ok = ${tmp}.ok}; ' +
			'if (${tmp}.ok) { ' +
			'memcpy(${out}.value, ${tmp}.value, sizeof(${out}.value)); } ' +
			'else { ${out} = ${failure}; } ${out}; })'
	}
	value := if base is types.Void { '' } else { ', .value = ${tmp}.value' }
	return prefix + '${tmp}.ok ? (${expected_ct}){.ok = true${value}} : ${failure}; })'
}

// optional_forward_return_abi_expr resolves the source and destination ABI wrappers
// for a directly forwarded option/result expression.
fn (mut g FlatGen) optional_forward_return_abi_expr(ret_id flat.NodeId, expected_ct string) ?string {
	mut source_type := *g.usable_expr_type(ret_id)
	declared := g.declared_call_return_type(ret_id)
	if type_is_optional_result(declared) {
		source_type = declared
	}
	if !type_is_optional_result(source_type) {
		return none
	}
	source_ct := g.optional_type_name_for_expr(ret_id, source_type)
	if source_ct == expected_ct {
		return none
	}
	clean_type := optional_result_unalias_type(source_type)
	base := if clean_type is types.OptionType {
		*clean_type.base_type
	} else if clean_type is types.ResultType {
		*clean_type.base_type
	} else {
		return none
	}
	expr := g.expr_to_string(ret_id)
	return g.optional_forward_return_abi_wrap_expr(source_ct, expected_ct, base, expr)
}

fn optional_error_payload_return_expr(value_expr string, base_ct string, opt_ct string) ?string {
	_ = base_ct
	marker := '){.ok = false, .err = '
	marker_idx := value_expr.index(marker) or { -1 }
	if marker_idx <= 0 || !value_expr.starts_with('(') || !value_expr.ends_with('}') {
		return none
	}
	err_expr := value_expr[marker_idx + marker.len..value_expr.len - 1]
	if err_expr.len == 0 {
		return none
	}
	return '(${opt_ct}){.ok = false, .err = ${err_expr}}'
}

// return_expr_string supports return expr string handling for FlatGen.
fn (mut g FlatGen) return_expr_string(node flat.Node, ret_id flat.NodeId, ret_node flat.Node, ct string) string {
	if g.expr_is_error_call(ret_id)
		&& unalias_type(g.cur_fn_ret) !is types.OptionType {
		if g.cur_fn_ret_is_optional {
			return g.optional_error_from_call_string(ct, ret_node)
		}
		return g.expr_to_string(ret_id)
	}
	if g.cur_fn_ret_is_optional {
		base := g.cur_fn_ret_base
		if return_node_is_direct_optional_forward(node.value)
			&& g.expr_really_returns_optional(ret_id) {
			if converted := g.optional_forward_return_abi_expr(ret_id, ct) {
				return converted
			}
			return g.expr_to_string(ret_id)
		}
		if err_id := g.optional_error_payload_err_expr(ret_id) {
			err := g.result_error_from_expr_string(err_id) or {
				g.expr_to_string_with_expected_type(err_id, g.tc.parse_type(flat.source_type_id('IError')))
			}
			return '(${ct}){.ok = false, .err = ${err}}'
		}
		if node.children_count == 1 {
			if optional_id := g.optional_literal_wrapped_expr(ret_id, g.cur_fn_ret) {
				return g.expr_to_string_with_expected_type(optional_id, g.cur_fn_ret)
			}
		}
		if base is types.MultiReturn && node.children_count > 1 {
			base_ct := g.value_c_type(base)
			if g.return_children_all_none(node) {
				return '(${ct}){.ok = false}'
			}
			mut parts := []string{cap: int(node.children_count)}
			for i in 0 .. node.children_count {
				child_id := g.a.child(&node, i)
				if i < base.types.len {
					if expr := g.heap_local_address_expr(child_id, base.types[i]) {
						parts << expr
					} else if expr := g.bare_value_pointer_return_expr(child_id, base.types[i]) {
						parts << expr
					} else if expr := g.pointer_value_return_expr_string(child_id, base.types[i]) {
						parts << expr
					} else {
						parts << g.expr_to_string_with_expected_type(child_id, base.types[i])
					}
				} else {
					parts << g.expr_to_string(child_id)
				}
			}
			return '(${ct}){.ok = true, .value = (${base_ct}){${parts.join(', ')}}}'
		}
		if base is types.MultiReturn {
			expr_type := g.usable_expr_type(ret_id)
			if ret_node.kind in [.block, .if_expr] || expr_type is types.MultiReturn {
				return '(${ct}){.ok = true, .value = ${g.expr_to_string_with_expected_type(ret_id, base)}}'
			}
		}
		if ret_node.kind == .none_expr {
			return '(${ct}){.ok = false}'
		}
		if base is types.Void {
			raw_expr_type := g.tc.resolve_type(ret_id)
			expr_type := g.usable_expr_type(ret_id)
			call_ret_type := g.local_fn_call_return_type(ret_id, ret_node)
			decl_ret_type := g.declared_call_return_type(ret_id)
			if g.expr_really_returns_optional(ret_id)
				&& (g.optional_result_matches_base(raw_expr_type, base)
					|| g.optional_result_matches_base(expr_type, base)
					|| g.optional_result_matches_base(call_ret_type, base)
					|| g.optional_result_matches_base(decl_ret_type, base)) {
				return g.expr_to_string(ret_id)
			}
			if g.cur_fn_ret is types.ResultType {
				if err := g.result_error_from_expr_string(ret_id) {
					return '(${ct}){.ok = false, .err = ${err}}'
				}
			}
			return '(${ct}){.ok = false}'
		}
		if _ := array_fixed_type(base) {
			// The optional's `.value` is a fixed-array member, which can't be set in a compound
			// literal; build via a temp + memcpy (mirrors the direct return path) so a deferred
			// return saves the array value instead of dropping it to `{.ok = false}`.
			src := g.fixed_array_copy_source_string(ret_id, base)
			return '({ ${ct} __opt = {.ok = true}; memcpy(__opt.value, ${src}, sizeof(__opt.value)); __opt; })'
		}
		raw_expr_type := g.tc.resolve_type(ret_id)
		expr_type := g.usable_expr_type(ret_id)
		call_ret_type := g.local_fn_call_return_type(ret_id, ret_node)
		decl_ret_type := g.declared_call_return_type(ret_id)
		if g.expr_really_returns_optional(ret_id)
			&& (g.optional_result_matches_base(raw_expr_type, base)
				|| g.optional_result_matches_base(expr_type, base)
				|| g.optional_result_matches_base(call_ret_type, base)
				|| g.optional_result_matches_base(decl_ret_type, base)) {
			return g.expr_to_string(ret_id)
		}
		base_ct := g.value_c_type(base)
		expr_value_type := g.return_payload_type(ret_id, expr_type, raw_expr_type, base_ct)
		expr_ct := g.return_payload_compare_c_type(expr_value_type)
		struct_init_ct := if ret_node.kind == .struct_init {
			g.struct_init_c_type_name(ret_node.source_value_id())
		} else {
			''
		}
		pointer_value_expr := g.pointer_value_return_expr_string(ret_id, base) or { '' }
		pointer_payload_match := g.pointer_payload_return_expr_matches(expr_value_type, base)
		if expr_ct != base_ct && struct_init_ct != base_ct && pointer_value_expr.len == 0
			&& !pointer_payload_match && !g.bare_value_pointer_return_expr_matches(ret_id, base)
			&& !g.type_names_match(expr_value_type, base)
			&& !g.expr_is_nil_pointer_payload(ret_id, base)
			&& !g.type_can_wrap_as_sum(expr_value_type, base)
			&& !g.type_can_wrap_as_ierror_payload(expr_value_type, base)
			&& !g.types_numeric_compatible(expr_value_type, base)
			&& !g.array_abi_types_match(expr_value_type, base)
			&& !g.map_abi_types_match(expr_value_type, base)
			&& !g.or_value_temp_matches_array_return(ret_node, base)
			&& !g.call_constructs_type(ret_id, base) && !g.clone_call_matches_base(ret_node, base)
			&& expr_value_type !is types.Primitive && expr_value_type !is types.Unknown {
			if g.cur_fn_ret is types.ResultType {
				if err := g.result_error_from_expr_string(ret_id) {
					return '(${ct}){.ok = false, .err = ${err}}'
				}
			}
			return '(${ct}){.ok = false}'
		}
		payload_ct := g.optional_payload_c_type_for_optional_ct(ct, g.value_c_type(base))
		if c_type_is_pointer_storage(payload_ct) {
			value := g.heap_local_address_expr(ret_id, base) or {
				g.bare_value_pointer_return_expr(ret_id, base) or {
					if fn_type_is_pointer(base) {
						g.expr_to_string_with_expected_type(ret_id, base)
					} else {
						g.expr_to_string(ret_id)
					}
				}
			}
			return '(${ct}){.ok = true, .value = ${value}}'
		}
		if pointer_value_expr.len > 0 {
			if err_return := optional_error_payload_return_expr(pointer_value_expr, base_ct, ct) {
				return err_return
			}
			return '(${ct}){.ok = true, .value = ${pointer_value_expr}}'
		}
		value := g.heap_local_address_expr(ret_id, base) or {
			g.bare_value_pointer_return_expr(ret_id, base) or {
				g.expr_to_string_with_expected_type(ret_id, base)
			}
		}
		if err_return := optional_error_payload_return_expr(value, base_ct, ct) {
			return err_return
		}
		return '(${ct}){.ok = true, .value = ${value}}'
	}
	if g.cur_fn_ret is types.MultiReturn {
		if node.children_count > 1 {
			ret_types := g.cur_fn_ret.types
			mut parts := []string{cap: int(node.children_count)}
			for i in 0 .. node.children_count {
				child_id := g.a.child(&node, i)
				if i < ret_types.len {
					if expr := g.heap_local_address_expr(child_id, ret_types[i]) {
						parts << expr
					} else if expr := g.bare_value_pointer_return_expr(child_id, ret_types[i]) {
						parts << expr
					} else if expr := g.pointer_value_return_expr_string(child_id, ret_types[i]) {
						parts << expr
					} else {
						parts << g.expr_to_string_with_expected_type(child_id, ret_types[i])
					}
				} else {
					parts << g.expr_to_string(child_id)
				}
			}
			return '(${ct}){${parts.join(', ')}}'
		}
		return g.expr_to_string_with_expected_type(ret_id, g.cur_fn_ret)
	}
	if g.cur_fn_ret is types.Interface {
		// Box the concrete value the same way the direct return path does, so a deferred return
		// preserves `_typ`/`_object` instead of zeroing the interface.
		return g.interface_value_to_string(ret_id, g.cur_fn_ret)
	}
	if expr := g.heap_local_address_expr(ret_id, g.cur_fn_ret) {
		return expr
	}
	if expr := g.bare_value_pointer_return_expr(ret_id, g.cur_fn_ret) {
		return expr
	}
	if expr := g.sum_constructor_return_expr_string(ret_id, ret_node, g.cur_fn_ret) {
		return expr
	}
	return g.expr_to_string_with_expected_type(ret_id, g.cur_fn_ret)
}

fn (mut g FlatGen) sum_constructor_return_expr_string(ret_id flat.NodeId, ret_node flat.Node, expected types.Type) ?string {
	sum_type0 := if expected is types.Alias { *expected.base_type } else { expected }
	if sum_type0 !is types.SumType || ret_node.kind != .call || ret_node.children_count < 2 {
		return none
	}
	sum_type := sum_type0 as types.SumType
	callee := g.a.child_node(&ret_node, 0)
	if !g.call_callee_names_sum_base(callee, sum_type.source_type_id()) {
		return none
	}
	return g.expr_to_string_with_expected_type(ret_id, expected)
}

fn (g &FlatGen) type_can_return_as_ierror(typ &types.Type) bool {
	clean := types.unwrap_pointer(typ)
	if clean is types.Alias {
		return g.type_can_return_as_ierror(clean.base_type)
	}
	if clean is types.Interface {
		return g.is_ierror_type_name(clean.source_type_id())
	}
	if clean is types.Struct {
		if g.is_ierror_type_name(clean.source_type_id()) {
			return true
		}
		if g.tc.named_type_implements_interface(clean.source_type_id(), flat.source_type_id('IError')) {
			return true
		}
		return g.struct_type_embeds_error(clean.source_type_id())
	}
	return false
}

fn (g &FlatGen) struct_type_embeds_error(type_name_id u32) bool {
	if flat.source_type_syntax(type_name_id).unqualified() == flat.source_type_id('Error') {
		return true
	}
	for field in g.struct_embedded_fields(type_name_id) {
		embedded_type_name_id := g.embedded_field_type_name(field)
		if embedded_type_name_id == 0 {
			continue
		}
		if g.struct_type_embeds_error(embedded_type_name_id) {
			return true
		}
	}
	return false
}

fn (mut g FlatGen) result_error_from_expr_string(id flat.NodeId) ?string {
	if err := g.ierror_from_expr_string(id) {
		return err
	}
	expr_type := g.usable_expr_type(id)
	expr_value_type := if expr_type is types.OptionType {
		expr_type.base_type
	} else if expr_type is types.ResultType {
		expr_type.base_type
	} else {
		expr_type
	}
	if g.is_ierror_type_name(expr_value_type.source_type_id()) {
		return g.expr_to_string_with_expected_type(id, g.tc.parse_type(flat.source_type_id('IError'))).trim_space()
	}
	if !g.type_can_return_as_ierror(expr_value_type) {
		return none
	}
	iface := g.ierror_interface_name() or { return none }
	return g.interface_value_to_string(id, types.Type(types.Interface{
		name_id: iface
	}))
}

fn (g &FlatGen) local_fn_call_return_type(call_id flat.NodeId, call_node flat.Node) types.Type {
	if call_node.kind != .call || call_node.children_count == 0 {
		return types.Type(types.void_)
	}
	mut node_type := types.Type(types.void_)
	// Monomorphization rewrites a generic call and records its concrete return
	// on the call node. The checker resolution still names the open template,
	// so prefer the rewritten annotation over that stale `!T`/`?T` signature.
	if call_node.typ != 0 {
		node_type = g.parse_node_type(&call_node)
		if node_type is types.OptionType || node_type is types.ResultType {
			return node_type
		}
	}
	if name := g.resolved_call_name(call_id) {
		if name.starts_with('C.') {
			if ret := g.module_c_fn_return_type(name) {
				return ret
			}
		}
		if !name.contains('.') {
			if ret := g.fn_decl_return_type_in_current_module(name) {
				return ret
			}
		}
		if ret := g.tc.fn_ret_types[name] {
			return ret
		}
	}
	fn_node := g.a.child_node(&call_node, 0)
	if fn_node.kind == .selector {
		if ret := g.selector_call_return_type(fn_node) {
			return ret
		}
		return node_type
	}
	if fn_node.kind != .ident {
		return node_type
	}
	if ret := g.module_c_fn_return_type(fn_node.value) {
		return ret
	}
	if ret := g.fn_decl_return_type_for_call_name(fn_node.value) {
		return ret
	}
	if ret := g.tc.fn_ret_types[fn_node.value] {
		return ret
	}
	cfn := g.cname(fn_node.value)
	if cfn != fn_node.value {
		if ret := g.tc.fn_ret_types[cfn] {
			return ret
		}
	}
	if typ := g.tc.cur_scope.lookup_id(fn_node.name_id()) {
		return fn_type_return_type(typ)
	}
	typ := g.tc.resolve_type(g.a.child(&call_node, 0))
	ret_type := fn_type_return_type(typ)
	if ret_type !is types.Void {
		return ret_type
	}
	return node_type
}

// declared_call_return_type returns the *declared* return type of a (possibly
// lowered) call's target function, preserving type aliases. Method calls are
// lowered to ident calls (`Recv__method(recv, ...)`) before codegen, and the
// call node's own `.typ_text()` annotation has aliases resolved away (e.g. `?NodeId`
// becomes `?int`), which makes the optional C type name appear to differ from
// the callee's signature. The declared type read from `fn_ret_types`/the fn decl
// keeps the alias, so propagating `return call()` is recognised as valid.
@[direct_array_access]
fn (g &FlatGen) declared_call_return_type(call_id flat.NodeId) types.Type {
	idx := int(call_id)
	if idx >= 0 {
		mut memo := unsafe { g.body_context_type_memo() }
		if !isnil(memo) && memo.call_ret_gens.len > 0 {
			slot := idx & usable_expr_type_memo_mask
			if memo.call_ret_gens[slot] == memo.generation && memo.call_ret_ids[slot] == idx {
				return *memo.call_ret_values[slot]
			}
			result, canonical := unsafe { g.declared_call_return_type_uncached(call_id) }
			memo.call_ret_ids[slot] = idx
			memo.call_ret_gens[slot] = memo.generation
			memo.call_ret_values[slot] = if isnil(canonical) {
				g.tc.intern_type_reference(result)
			} else {
				canonical
			}
			return result
		}
	}
	result, _ := unsafe { g.declared_call_return_type_uncached(call_id) }
	return result
}

// body_resolve_type is tc.resolve_type memoized for the nodes of the active body,
// like usable_expr_type. Results with an unknown part stay uncached, as in the
// checker's own resolve memo: a later registration can still resolve them.
@[direct_array_access]
fn (g &FlatGen) body_resolve_type(id flat.NodeId) types.Type {
	idx := int(id)
	if idx >= 0 {
		mut memo := unsafe { g.body_context_type_memo() }
		if !isnil(memo) && memo.resolve_gens.len > 0 {
			slot := idx & usable_expr_type_memo_mask
			if memo.resolve_gens[slot] == memo.generation && memo.resolve_ids[slot] == idx {
				return *memo.resolve_values[slot]
			}
			result := g.tc.resolve_type(id)
			if !cgen_type_contains_unknown(result) {
				memo.resolve_ids[slot] = idx
				memo.resolve_gens[slot] = memo.generation
				memo.resolve_values[slot] = g.tc.intern_type_reference(result)
			}
			return result
		}
	}
	return g.tc.resolve_type(id)
}

// body_resolve_type_reference preserves the canonical reference on body memo hits.
// Unknown results remain uncached, just as in body_resolve_type.
@[direct_array_access]
fn (g &FlatGen) body_resolve_type_reference(id flat.NodeId) &types.Type {
	idx := int(id)
	if idx >= 0 {
		mut memo := unsafe { g.body_context_type_memo() }
		if !isnil(memo) && memo.resolve_gens.len > 0 {
			slot := idx & usable_expr_type_memo_mask
			if memo.resolve_gens[slot] == memo.generation && memo.resolve_ids[slot] == idx {
				return memo.resolve_values[slot]
			}
			result := g.tc.resolve_type_reference(id)
			if !cgen_type_contains_unknown(result) {
				memo.resolve_ids[slot] = idx
				memo.resolve_gens[slot] = memo.generation
				memo.resolve_values[slot] = result
			}
			return result
		}
	}
	return g.tc.resolve_type_reference(id)
}

// cgen_type_contains_unknown reports an unknown type anywhere in `typ`.
fn cgen_type_contains_unknown(typ types.Type) bool {
	match typ {
		types.Primitive, types.Struct {
			return false
		}
		types.Unknown {
			return true
		}
		types.Alias {
			return cgen_type_contains_unknown(typ.base_type)
		}
		types.Array {
			return cgen_type_contains_unknown(typ.elem_type)
		}
		types.ArrayFixed {
			return cgen_type_contains_unknown(typ.elem_type)
		}
		types.Map {
			return cgen_type_contains_unknown(typ.key_type)
				|| cgen_type_contains_unknown(typ.value_type)
		}
		types.Pointer {
			return cgen_type_contains_unknown(typ.base_type)
		}
		types.OptionType {
			return cgen_type_contains_unknown(typ.base_type)
		}
		types.ResultType {
			return cgen_type_contains_unknown(typ.base_type)
		}
		types.FnType {
			for param in typ.params {
				if cgen_type_contains_unknown(param.typ) {
					return true
				}
			}
			return cgen_type_contains_unknown(typ.return_type)
		}
		types.MultiReturn {
			for part in typ.types {
				if cgen_type_contains_unknown(part) {
					return true
				}
			}
			return false
		}
		else {
			return false
		}
	}
}

// body_context_type_memo returns the active body memo while the generator is in
// that body's own declaration context, or nil (const initializers and struct
// defaults resolve names in another context).
@[inline; unsafe]
fn (g &FlatGen) body_context_type_memo() &UsableExprTypeMemo {
	memo := g.usable_expr_type_memo
	if isnil(memo) || !memo.active || g.const_init_depth > 0 || g.struct_default_module.len > 0 {
		return unsafe { nil }
	}
	// The memo's module and file usually are the checker's own string objects:
	// compare the bytes only when they are not.
	cur_module := g.tc.cur_module
	if memo.module.len != cur_module.len
		|| (unsafe { memo.module.str != cur_module.str } && memo.module != cur_module) {
		return unsafe { nil }
	}
	cur_file := g.tc.cur_file
	if memo.file.len != cur_file.len
		|| (unsafe { memo.file.str != cur_file.str } && memo.file != cur_file) {
		return unsafe { nil }
	}
	return memo
}

// declared_call_return_type_uncached also returns the canonical interned reference of
// the result when the lookup already holds one (declared fns), else nil.
@[unsafe]
fn (g &FlatGen) declared_call_return_type_uncached(call_id flat.NodeId) (types.Type, &types.Type) {
	if int(call_id) < 0 {
		return types.Type(types.void_), unsafe { nil }
	}
	call_node_ref := g.a.node(call_id)
	call_node := g.a.nodes[int(call_id)]
	if call_node.kind != .call || call_node.children_count == 0 {
		return types.Type(types.void_), unsafe { nil }
	}
	fn_node := g.a.child_node(call_node_ref, 0)
	if fn_node.kind == .selector {
		if ret := g.selector_call_return_type(fn_node) {
			return ret, unsafe { nil }
		}
	} else if fn_node.kind == .ident {
		// A local or parameter fn value takes precedence over same-named declarations.
		if local_type := g.local_ident_type(fn_node.value) {
			if local_fn := fn_type_from(local_type) {
				return *local_fn.return_type, unsafe { nil }
			}
		}
		found, ret, canonical := unsafe { g.ident_callee_declared_return_type(fn_node.value) }
		if found {
			return ret, canonical
		}
	}
	// Indirect call through an fn-pointer value (local var, param, or struct field
	// like `h.f()`): the target isn't a declared function/method, so resolve its type
	// and read the fn type's return. Unwrap alias (`type MakeArr = fn () [2]string`)
	// and pointer layers first. Lets fixed-array-returning callbacks unwrap `.ret_arr`
	// at the call site whether reached through a local, a param, or a struct field.
	mut callee_t := types.unwrap_pointer(g.body_resolve_type(g.a.child(&call_node, 0)))
	for callee_t is types.Alias {
		callee_t = types.unwrap_pointer((callee_t as types.Alias).base_type)
	}
	if callee_t is types.FnType {
		return *callee_t.return_type, unsafe { nil }
	}
	return types.Type(types.void_), unsafe { nil }
}

// ident_callee_declared_return_type is the declaration part of
// declared_call_return_type_uncached for a plain callee name: the module C
// function table, the collected declarations and the checker signatures, in
// that order. The answer depends only on the name and the body's module, so it
// is memoized per body; a body calls the same few names many times.
@[unsafe]
fn (g &FlatGen) ident_callee_declared_return_type(name string) (bool, types.Type, &types.Type) {
	mut memo := unsafe { g.body_context_type_memo() }
	if isnil(memo) || memo.callee_returns.len == 0 {
		return unsafe { g.ident_callee_declared_return_type_uncached(name) }
	}
	slot := c_name_recent_slot(name) & (body_callee_return_slots - 1)
	// The masked slot is in bounds; borrow the entry without copying its type.
	entry := unsafe { &memo.callee_returns[slot] }
	if entry.generation == memo.name_generation && entry.name == name {
		return entry.found, entry.value, entry.canonical
	}
	found, ret, canonical := unsafe { g.ident_callee_declared_return_type_uncached(name) }
	memo.callee_returns[slot] = BodyCalleeReturnQuery{
		name:       name
		generation: memo.name_generation
		found:      found
		value:      ret
		canonical:  canonical
	}
	return found, ret, canonical
}

@[unsafe]
fn (g &FlatGen) ident_callee_declared_return_type_uncached(name string) (bool, types.Type, &types.Type) {
	if ret := g.module_c_fn_return_type(name) {
		return true, ret, unsafe { nil }
	}
	if rt := g.fn_decl_return_type_reference_for_call_name(name) {
		return true, *rt, rt
	}
	if ret := g.tc.fn_ret_types[name] {
		return true, ret, unsafe { nil }
	}
	cfn := g.cname(name)
	if cfn != name {
		if ret := g.tc.fn_ret_types[cfn] {
			return true, ret, unsafe { nil }
		}
	}
	return false, types.Type(types.void_), unsafe { nil }
}

fn (g &FlatGen) selector_call_return_type(fn_node flat.Node) ?types.Type {
	if fn_node.children_count == 0 || fn_node.value.len == 0 {
		return none
	}
	base_id := g.a.child(&fn_node, 0)
	base_node := g.a.nodes[int(base_id)]
	if base_node.kind == .ident && base_node.value == 'C' {
		if ret := g.module_c_fn_return_type('C.${fn_node.value}') {
			return ret
		}
	}
	// A selector whose base names a type or an imported module is not a receiver method but a
	// static method (`Type.make()`) or import-qualified function (`mod.make()`); the base ident
	// has no value type, so resolve it the same way gen_call does and read the declared return
	// type. Without this a fixed-array such call's `_v_ret_*` wrapper is never unwrapped.
	if base_node.kind == .ident && base_node.value.len > 0 {
		base_is_local := g.tc.cur_scope.lookup_id(base_node.name_id()) or { types.Type(types.void_) } !is types.Void
		if !base_is_local {
			if static_fn := g.static_method_fn_name(base_node.source_value_id(), fn_node.value) {
				if ret := g.tc.fn_ret_types[static_fn] {
					return ret
				}
			}
			if mod := g.import_alias_module(base_node.value) {
				if ret := g.tc.fn_ret_types['${mod}.${fn_node.value}'] {
					return ret
				}
			}
		}
	}
	base_type0 := g.usable_expr_type(base_id)
	base_type := if base_type0 is types.Unknown || base_type0 is types.Void {
		g.tc.resolve_type(base_id)
	} else {
		*base_type0
	}
	clean_type := types.unwrap_pointer(base_type)
	if fn_node.value == 'clone' && (clean_type is types.Array || clean_type is types.Map) {
		return clean_type
	}
	receiver_name_id := clean_type.source_type_id()
	receiver_name := flat.source_type_name(receiver_name_id)
	if receiver_name.len == 0 {
		return none
	}
	if ret := g.selector_fn_field_return_type(fn_node) {
		return ret
	}
	if decl_key := g.interface_method_signature_key(receiver_name_id, fn_node.value) {
		if decl_key in g.tc.fn_ret_types {
			// A generic interface (`Source[[3]int]`) returns its type arguments where its
			// declaration returns its parameters, so a fixed-array result is unwrapped.
			_, ret := g.tc.specialized_interface_method_signature(receiver_name_id, decl_key)
			return ret
		}
	}
	method_name := '${receiver_name}.${fn_node.value}'
	if ret := g.tc.fn_ret_types[method_name] {
		return ret
	}
	if flat.source_type_shape(receiver_name_id).has(.dotted) {
		short_name := flat.source_type_name(flat.source_type_syntax(receiver_name_id).unqualified())
		short_method := '${short_name}.${fn_node.value}'
		if ret := g.tc.fn_ret_types[short_method] {
			return ret
		}
	}
	return none
}

fn (g &FlatGen) module_c_fn_return_type(name string) ?types.Type {
	if name.starts_with('C.') {
		module_name := g.tc.visible_c_fn_module(name) or { return none }
		return module_keyed_type(g.tc.c_fn_module_ret_types, module_name, '', name)
	}
	// Most calls do not name a module C function; probe that table first.
	ret := module_keyed_type(g.tc.c_fn_module_ret_types, g.tc.cur_module, 'C.', name) or {
		return none
	}
	// A bare `getenv()` inside `os` calls os.getenv, not the same-named C.getenv.
	if _ := g.fn_decl_return_type_reference_in_current_module(name) {
		return none
	}
	return ret
}

const module_key_view_cap = 256

// module_keyed_type reads `module\x01prefix+name` from a module-keyed table. Map
// reads do not keep their key, so a short key is joined in a stack buffer instead
// of a fresh allocation per lookup.
@[direct_array_access]
fn module_keyed_type(table map[string]types.Type, module_name string, prefix string, name string) ?types.Type {
	key_len := module_name.len + 1 + prefix.len + name.len
	if key_len > module_key_view_cap {
		return table['${module_name}\x01${prefix}${name}'] or { none }
	}
	mut buf := [module_key_view_cap]u8{}
	key := unsafe { joined_key_view(&buf[0], module_name, 1, prefix, 0, name) }
	return table[key] or { none }
}

@[direct_array_access]
fn module_keyed_type_reference(table map[string]&types.Type, module_name string, prefix string, name string) ?&types.Type {
	key_len := module_name.len + 1 + prefix.len + name.len
	if key_len > module_key_view_cap {
		return table['${module_name}\x01${prefix}${name}'] or { none }
	}
	mut buf := [module_key_view_cap]u8{}
	key := unsafe { joined_key_view(&buf[0], module_name, 1, prefix, 0, name) }
	return table[key] or { none }
}

// joined_key_view writes `a`, the `sep` byte, `b`, the `sep2` byte (unless it is
// zero) and `c` to `buf`, and returns a string over those bytes. The caller checks
// that they fit. Map reads do not keep the view, and map inserts clone it.
@[unsafe]
fn joined_key_view(buf &u8, a string, sep u8, b string, sep2 u8, c string) string {
	unsafe {
		mut n := 0
		if a.len > 0 {
			vmemcpy(buf, a.str, a.len)
			n = a.len
		}
		buf[n] = sep
		n++
		if b.len > 0 {
			vmemcpy(buf + n, b.str, b.len)
			n += b.len
		}
		if sep2 != 0 {
			buf[n] = sep2
			n++
		}
		if c.len > 0 {
			vmemcpy(buf + n, c.str, c.len)
			n += c.len
		}
		return tos(buf, n)
	}
}

fn (g &FlatGen) selector_fn_field_return_type(fn_node flat.Node) ?types.Type {
	if fn_node.kind != .selector || fn_node.children_count == 0 || fn_node.value.len == 0 {
		return none
	}
	base_type := types.unwrap_all_pointers(g.usable_expr_type(g.a.child(&fn_node, 0)))
	receiver_name_id := base_type.source_type_id()
	if receiver_name_id == 0 {
		return none
	}
	field_type := g.struct_field_type(receiver_name_id, fn_node.value) or { return none }
	fn_type := fn_type_from(field_type) or { return none }
	return *fn_type.return_type
}

fn (g &FlatGen) fn_decl_return_type_for_call_name(name string) ?types.Type {
	rt := g.fn_decl_return_type_reference_for_call_name(name) or { return none }
	return *rt
}

// fn_decl_return_type_reference_for_call_name returns the canonical interned return
// type registered for the fn declaration that a call name refers to.
fn (g &FlatGen) fn_decl_return_type_reference_for_call_name(name string) ?&types.Type {
	if name.len == 0 {
		return none
	}
	if !name.contains('.') {
		if rt := g.fn_decl_return_type_reference_in_current_module(name) {
			return rt
		}
		if g.tc.cur_module.len > 0 && g.tc.cur_module !in ['main', 'builtin'] {
			qname := '${g.tc.cur_module}.${name}'
			if rt := g.fn_decl_ret_types[qname] {
				return rt
			}
			cqname := g.cname(qname)
			if cqname != qname {
				if rt := g.fn_decl_ret_types[cqname] {
					return rt
				}
			}
		}
	}
	// Indexed in collect_gen_info (register_fn_decl_ret_type); previously this scanned
	// every AST node per call (O(n^2)) and re-mangled each decl name with c_name.
	if rt := g.fn_decl_ret_types[name] {
		return rt
	}
	cname := g.cname(name)
	if cname != name {
		if rt := g.fn_decl_ret_types[cname] {
			return rt
		}
	}
	return none
}

fn (g &FlatGen) fn_decl_return_type_in_current_module(name string) ?types.Type {
	rt := g.fn_decl_return_type_reference_in_current_module(name) or { return none }
	return *rt
}

fn (g &FlatGen) fn_decl_return_type_reference_in_current_module(name string) ?&types.Type {
	if rt := module_keyed_type_reference(g.fn_decl_ret_types, g.tc.cur_module, '', name) {
		return rt
	}
	// Empty and `main` are equivalent source-module spellings.
	if g.tc.cur_module == '' {
		if rt := module_keyed_type_reference(g.fn_decl_ret_types, 'main', '', name) {
			return rt
		}
	}
	if g.tc.cur_module == 'main' {
		if rt := module_keyed_type_reference(g.fn_decl_ret_types, '', '', name) {
			return rt
		}
	}
	return none
}

fn fn_type_return_type(typ types.Type) types.Type {
	if typ is types.FnType {
		return *typ.return_type
	}
	if typ is types.Alias {
		return fn_type_return_type(typ.base_type)
	}
	return types.Type(types.void_)
}

// optional_error_from_call_string converts optional error from call string data for c.
fn (mut g FlatGen) optional_error_from_call_string(ct string, node flat.Node) string {
	orig := g.sb
	orig_line_start := g.line_start
	g.sb = strings.new_builder(64)
	g.line_start = true
	g.gen_optional_error_from_call(ct, node)
	result := g.sb.str()
	g.sb = orig
	g.line_start = orig_line_start
	return result
}

// expr_really_returns_optional supports expr really returns optional handling for FlatGen.
fn (g &FlatGen) expr_really_returns_optional(id flat.NodeId) bool {
	if int(id) < 0 {
		return false
	}
	node := g.a.nodes[int(id)]
	if node.kind == .none_expr {
		return true
	}
	if node.kind in [.paren, .expr_stmt] && node.children_count > 0 {
		return g.expr_really_returns_optional(g.a.child(&node, 0))
	}
	if node.kind == .ident {
		typ := g.local_ident_type(node.value) or { *g.usable_expr_type(id) }
		return type_is_optional_result(typ)
	}
	if node.kind == .call {
		typ := g.usable_expr_type(id)
		if typ !is types.Unknown && typ !is types.Void {
			// The successful payload type annotates a propagated `call()!`.
			// Keep consulting the declared callee return in that case so a
			// compatible Result return is forwarded instead of wrapped twice.
			if type_is_optional_result(typ) {
				return true
			}
		}
		declared := g.declared_call_return_type(id)
		if declared is types.OptionType || declared is types.ResultType {
			return true
		}
		if fname := g.resolved_call_name(id) {
			ret_type := g.tc.fn_ret_types[fname] or { return false }
			return ret_type is types.OptionType || ret_type is types.ResultType
		}
	}
	return type_is_optional_result(g.usable_expr_type(id))
}

// optional_result_matches_base supports optional result matches base handling for FlatGen.
fn (g &FlatGen) optional_result_matches_base(expr_type &types.Type, base &types.Type) bool {
	mut inner := types.Type(types.void_)
	if expr_type is types.OptionType {
		inner = expr_type.base_type
	} else if expr_type is types.ResultType {
		inner = expr_type.base_type
	} else {
		return false
	}
	if g.type_names_match(inner, base) || g.type_names_match(unalias_type(inner), unalias_type(base)) {
		return true
	}
	// Aliases keep their declared name (e.g. `[]NodeId`) while `resolve_type` collapses
	// them to the underlying type (`[]int`), so a structural name comparison spuriously
	// fails. What actually matters for `return <call>;` is whether the C optional type
	// emitted for the call equals the one this function returns — compare those instead.
	return g.option_c_name_for_base(inner) == g.option_c_name_for_base(base)
}

fn (g &FlatGen) clone_call_matches_base(call_node flat.Node, base &types.Type) bool {
	mut node := call_node
	for node.kind in [.expr_stmt, .paren] && node.children_count > 0 {
		node = *g.a.child_node(&node, 0)
	}
	if node.kind != .call || node.children_count == 0 {
		return false
	}
	fn_node := g.a.child_node(&node, 0)
	if fn_node.kind == .ident {
		base_ct := g.tc.c_type(types.unwrap_pointer(base))
		return (fn_node.value == 'array__clone' && base_ct == 'Array')
			|| (fn_node.value == 'map__clone' && base_ct == 'map')
	}
	if fn_node.kind != .selector || fn_node.value != 'clone' || fn_node.children_count == 0 {
		return false
	}
	base_id := g.a.child(fn_node, 0)
	receiver_type0 := g.usable_expr_type(base_id)
	receiver_type := if receiver_type0 is types.Unknown || receiver_type0 is types.Void {
		g.tc.resolve_type(base_id)
	} else {
		*receiver_type0
	}
	clean_receiver := types.unwrap_pointer(receiver_type)
	clean_base := types.unwrap_pointer(base)
	if g.type_names_match(clean_receiver, clean_base) {
		return true
	}
	receiver_ct0 := g.tc.c_type(clean_receiver)
	base_ct0 := g.tc.c_type(clean_base)
	if receiver_ct0.len > 0 && base_ct0.len > 0 && receiver_ct0 == base_ct0 {
		return true
	}
	receiver := if clean_receiver is types.Alias {
		*clean_receiver.base_type
	} else {
		clean_receiver
	}
	expected := if clean_base is types.Alias {
		*clean_base.base_type
	} else {
		clean_base
	}
	if expected is types.Array || expected is types.Map {
		receiver_ct := g.tc.c_type(receiver)
		expected_ct := g.tc.c_type(expected)
		if receiver_ct.len > 0 && receiver_ct == expected_ct {
			return true
		}
	}
	if receiver is types.Array && expected is types.Array {
		return g.type_names_match(receiver.elem_type, expected.elem_type)
	}
	if receiver is types.Map && expected is types.Map {
		return g.type_names_match(receiver.key_type, expected.key_type)
			&& g.type_names_match(receiver.value_type, expected.value_type)
	}
	return false
}

// option_c_name_for_base returns the C optional type name used for a `?base`/`!base`
// value, mirroring optional_type_name without its side effects.
fn (g &FlatGen) option_c_name_for_base(base &types.Type) string {
	if base is types.Void {
		return '__v_option'
	}
	inner_ct := g.enum_pointer_c_type(base) or { g.tc.c_type(base) }
	if inner_ct == 'int' {
		return '__v_option'
	}
	return naming.optional_payload_name(inner_ct, false)
}

fn (g &FlatGen) expr_is_nil_pointer_payload(id flat.NodeId, base &types.Type) bool {
	if !g.type_accepts_nil_pointer(base) {
		return false
	}
	return g.expr_is_nil_value(id)
}

// gen_autofree_print_fresh_arg frees a fresh string passed straight to a
// print-family builtin, as in `println(i)` (lowered to `println(int.str(i))`) or
// `println(a + b)`. The print builtins only read their argument, and the argument
// is a call that always returns new storage (or a literal), so nothing else can
// refer to it after the call.
fn (mut g FlatGen) gen_autofree_print_fresh_arg(id flat.NodeId, node flat.Node) bool {
	if !g.tc.autofree_mode || g.cur_fn_manualfree || node.kind != .call || node.children_count != 2 {
		return false
	}
	fn_id := g.a.child(&node, 0)
	fn_node := g.a.nodes[int(fn_id)]
	if fn_node.kind != .ident || fn_node.value !in ['println', 'print', 'eprintln', 'eprint'] {
		return false
	}
	resolved := g.resolved_call_name(id) or { '' }
	if resolved !in ['', fn_node.value, 'builtin.${fn_node.value}']
		|| g.fn_value_call_param_types(fn_id) != none {
		return false
	}
	arg_id := g.a.child(&node, 1)
	if g.usable_expr_type(arg_id) !is types.String || !g.autofree_expr_is_fresh_string(arg_id) {
		return false
	}
	tmp := '__print_fresh_arg_${g.tmp_count}'
	g.tmp_count++
	g.assert_expr_overrides[int(arg_id)] = tmp
	call := g.expr_to_string(id).trim_left(' \t')
	g.assert_expr_overrides.delete(int(arg_id))
	if !call.contains(tmp) {
		return false
	}
	g.writeln('{')
	g.indent++
	g.write('string ${tmp} = ')
	g.gen_expr(arg_id)
	g.writeln(';')
	g.write(call)
	g.writeln(';')
	g.writeln('string__free(&${tmp});')
	g.indent--
	g.writeln('}')
	return true
}

// autofree_expr_is_fresh_string reports whether the string expression `id` always
// evaluates to newly allocated storage (or a literal, which `string.free` skips),
// so a caller that only reads it can free it right after the call.
fn (g &FlatGen) autofree_expr_is_fresh_string(id flat.NodeId) bool {
	if int(id) < 0 || int(id) >= g.a.nodes.len {
		return false
	}
	node := g.a.nodes[int(id)]
	match node.kind {
		.string_interp {
			return g.tc.ownership_string_interp_allocates(id)
		}
		.paren {
			return node.children_count == 1 && g.autofree_expr_is_fresh_string(g.a.child(&node, 0))
		}
		.call {
			fn_id := g.a.child(&node, 0)
			fn_node := g.a.nodes[int(fn_id)]
			if fn_node.kind != .ident || g.fn_value_call_param_types(fn_id) != none {
				return false
			}
			name := g.call_target_name(fn_id)
			resolved := g.resolved_call_name(id) or { name }
			return name == resolved && g.tc.ownership_lowered_string_is_fresh(name)
		}
		else {
			return false
		}
	}
}

// gen_autofree_discard_decl_drop releases the hidden local of an ignored
// declaration. `_ := call()` stores an owned call result where a bare discarded
// call stores its temporary, so it needs the same explicit drop.
fn (mut g FlatGen) gen_autofree_discard_decl_drop(lhs_id flat.NodeId, rhs_id flat.NodeId, typ types.Type) {
	if !g.tc.autofree_mode || g.cur_fn_manualfree || g.a.nodes[int(rhs_id)].kind != .call {
		return
	}
	if !g.tc.ownership_type_requires_destruction(typ) {
		return
	}
	name := g.resolved_call_name(rhs_id) or { '' }
	if !g.tc.ownership_discarded_call_is_owned(rhs_id, name) {
		return
	}
	g.gen_ownership_drop_value(typ, g.decl_lhs_str(lhs_id), 0)
}

fn (mut g FlatGen) gen_autofree_discarded_owned_call(id flat.NodeId, node flat.Node) bool {
	if !g.tc.autofree_mode || g.cur_fn_manualfree || node.kind != .call {
		return false
	}
	if node.children_count > 0 {
		callee := g.a.child_node(&node, 0)
		if callee.kind == .selector && callee.children_count > 0 {
			receiver := types.unalias_type(types.unwrap_pointer(g.tc.resolve_type(g.a.child(callee, 0))))
			// Flag enum operations lower to scalar expressions, not owned call results.
			// A same-named free function must not turn them into result temporaries.
			if receiver is types.Enum && g.is_flag_enum_method(callee) {
				return false
			}
		}
	}
	typ := g.usable_expr_type(id)
	if typ is types.Void || typ is types.Unknown || !g.tc.ownership_type_requires_destruction(typ) {
		return false
	}
	if g.call_is_optional_failure_constructor(node) && g.cur_fn_ret_is_optional {
		// gen_expr wraps a bare `error(...)` in the function's `__Vo_T`, so a temp
		// declared as the call's own type would be initialised from the wrapper.
		return false
	}
	name := g.resolved_call_name(id) or { '' }
	if !g.tc.ownership_discarded_call_is_owned(id, name) {
		return false
	}
	tmp := '__discarded_owned_${g.tmp_count}'
	g.tmp_count++
	g.write('${g.value_c_type(typ)} ${tmp} = ')
	if g.expr_is_error_call(id) {
		// A bare `error(...)` expression is typed as IError here. The regular call
		// generator wraps it in the current function's result type, which is only
		// correct when the caller expects that result wrapper.
		g.gen_ierror_from_error_call(node)
	} else {
		g.gen_expr(id)
	}
	g.writeln(';')
	g.gen_ownership_drop_value(typ, tmp, 0)
	return true
}

fn (g &FlatGen) type_accepts_nil_pointer(typ &types.Type) bool {
	if typ is types.Pointer {
		return true
	}
	if typ is types.Alias {
		return g.type_accepts_nil_pointer(typ.base_type)
	}
	return false
}

fn (g &FlatGen) expr_is_nil_value(id flat.NodeId) bool {
	if int(id) < 0 || int(id) >= g.a.nodes.len {
		return false
	}
	node := g.a.nodes[int(id)]
	match node.kind {
		.nil_literal {
			return true
		}
		.int_literal {
			return node.value.len == 0 || node.value == '0'
		}
		.expr_stmt {
			if node.children_count == 0 {
				return false
			}
			return g.expr_is_nil_value(g.a.child(&node, 0))
		}
		.block {
			if node.children_count == 0 {
				return false
			}
			return g.expr_is_nil_value(g.a.child(&node, node.children_count - 1))
		}
		.cast_expr, .as_expr {
			if node.children_count == 0 {
				return false
			}
			return g.expr_is_nil_value(g.a.child(&node, 0))
		}
		else {
			return false
		}
	}
}

// usable_expr_type supports usable expr type handling for FlatGen.
@[direct_array_access]
fn (g &FlatGen) generated_variant_access_type(id flat.NodeId) ?types.Type {
	if int(id) < 0 || int(id) >= g.a.nodes.len {
		return none
	}
	// Called for most expression nodes; borrow the node instead of copying it.
	node := unsafe { &g.a.nodes[int(id)] }
	if node.kind == .selector {
		variant_id := node.generated_variant_type_id()
		if variant_id != 0 {
			if flat.source_type_shape(node.typ).has(.pointer) {
				return g.parse_node_type(node)
			}
			return *g.tc.parse_type(variant_id)
		}
	}
	if node.kind in [.prefix, .paren] && node.children_count > 0 {
		if typ := g.generated_variant_access_type(g.a.child(node, 0)) {
			if node.kind == .prefix && node.op == .mul && typ is types.Pointer {
				return *typ.base_type
			}
			return typ
		}
	}
	return none
}

fn (mut g FlatGen) gen_generated_variant_access_selector(node flat.Node, base_id flat.NodeId, base_type types.Type) bool {
	params := node.generic_params()
	mut generated := false
	for param in params {
		if param == '__v_generated_variant_access' {
			generated = true
			break
		}
	}
	if !generated {
		return false
	}
	base := g.a.nodes[int(base_id)]
	needs_paren := base.kind !in [.ident, .selector]
	if needs_paren {
		g.write('(')
	}
	g.gen_expr(base_id)
	if needs_paren {
		g.write(')')
	}
	generated_base_type := g.generated_variant_access_type(base_id) or { base_type }
	// A sum value is emitted as a C struct, so its variant fields must be
	// selected with `.`. The transform can leave an `.arrow` hint on a generated
	// variant access for a pointer sum even when the accessed base is the sum
	// value itself; the resolved types decide the operator in that case.
	base_is_sum_value := unalias_type(base_type) is types.SumType
	generated_is_sum_value := unalias_type(generated_base_type) is types.SumType
	use_arrow := if base_is_sum_value && generated_is_sum_value {
		false
	} else {
		node.op == .arrow || base_type is types.Pointer || generated_base_type is types.Pointer
	}
	g.write(if use_arrow { '->' } else { '.' })
	g.write(g.field_c_name(generated_base_type, node.value))
	return true
}

@[direct_array_access; inline]
fn (g &FlatGen) usable_expr_type(id flat.NodeId) &types.Type {
	idx := int(id)
	if idx >= 0 && !isnil(g.usable_expr_type_memo) {
		mut memo := g.usable_expr_type_memo
		if memo.active {
			slot := idx & usable_expr_type_memo_mask
			if memo.gens[slot] == memo.generation && memo.ids[slot] == idx {
				return memo.values[slot]
			}
		}
	}
	return g.usable_expr_type_memo_miss(id)
}

@[direct_array_access]
fn (g &FlatGen) usable_expr_type_memo_miss(id flat.NodeId) &types.Type {
	idx := int(id)
	if idx >= 0 && !isnil(g.usable_expr_type_memo) {
		mut memo := g.usable_expr_type_memo
		if memo.active {
			slot := idx & usable_expr_type_memo_mask
			result := g.usable_expr_type_reference_uncached(id)
			memo.ids[slot] = idx
			memo.gens[slot] = memo.generation
			memo.values[slot] = result
			return result
		}
	}
	return g.usable_expr_type_reference_uncached(id)
}

// usable_expr_type_reference_uncached retains checker and child references so
// repeated resolution does not copy and reintern an already canonical type.
fn (g &FlatGen) usable_expr_type_reference_uncached(id flat.NodeId) &types.Type {
	if int(id) >= 0 && int(id) < g.a.nodes.len {
		// Type resolution reads this AST; borrowing avoids promoting a copied node.
		node := unsafe { &g.a.nodes[int(id)] }
		if node.kind in [.string_literal, .string_interp] {
			return g.tc.intern_type_reference(types.builtin_type_value('string'))
		}
		if node.kind == .prefix && node.children_count > 0 {
			// Lowering can insert a storage dereference around mutable map values.
			// Its child keeps the source value type while the prefix annotation is
			// the semantic type after removing only the hidden C storage layer.
			// Prefer that exact annotation before deriving a source-level `*p` type.
			if node.typ != 0 {
				annotated := g.tc.parse_type(node.typ)
				usable_pointer := annotated is types.Pointer
					&& !decl_annotation_is_unusable(annotated, node.typ)
				if usable_pointer {
					return annotated
				}
			}
			if node.op in [.amp, .mul] {
				child_type := g.usable_expr_type(g.a.child(node, 0))
				if node.op == .amp {
					return g.tc.intern_type_reference(types.Type(types.Pointer{
						base_type: child_type
					}))
				}
				pointer := unalias_type(child_type)
				if pointer is types.Pointer {
					return pointer.base_type
				}
			}
		}
		if node.kind in [.selector, .prefix, .paren] {
			if typ := g.generated_variant_access_type(id) {
				return g.tc.intern_type_reference(typ)
			}
		}
		if node.kind in [.expr_stmt, .paren] && node.children_count > 0 {
			return g.usable_expr_type(g.a.child(node, 0))
		}
		if node.kind == .block && node.children_count > 0 {
			return g.usable_expr_type(g.a.child(node, node.children_count - 1))
		}
		if node.kind == .lock_expr {
			return g.tc.expr_type_reference(id) or { g.tc.intern_type_reference(g.lock_expr_result_type(*node)) }
		}
		if node.kind in [.as_expr, .cast_expr] {
			target_id := node.source_value_id()
			if target_id != 0 {
				target_type := g.canonical_import_alias_type_in_file(target_id, g.node_source_file(node))
				if !decl_annotation_is_unusable(target_type, target_id) {
					return g.tc.intern_type_reference(target_type)
				}
			}
		}
		if node.kind == .fn_literal || node.kind == .lambda_expr {
			if typ := g.tc.expr_type_reference(id) {
				if fnt := fn_type_from(typ) {
					return g.tc.intern_type_reference(types.Type(fnt))
				}
			}
			resolved := g.body_resolve_type(id)
			if fnt := fn_type_from(resolved) {
				return g.tc.intern_type_reference(types.Type(fnt))
			}
		}
		if node.kind == .ident {
			if typ := g.current_param_type(node.value) {
				// *A `shared T` parameter is typed `&T` (its wrapper pointer), but the
				// identifier is emitted as the wrapper's `val`, a `T` value, as for a
				// `shared` local.
				if typ is types.Pointer && g.local_shared_storage_by_owner.len > 0
					&& g.local_storage_is_shared(node.value) {
					return typ.base_type
				}
				return typ
			}
			// A global's C declaration follows its registered storage type. Its
			// lowered annotation can name a different view (`&[3]int` for storage
			// declared as `int*`), so indexing must not switch to that view.
			// Reannotation can also retain the type of a same-named guard local.
			is_local := g.cur_scope_has_local_name(node.value)
			if !is_local {
				if typ := g.global_type_for_ident(node.value) {
					return g.tc.intern_type_reference(typ)
				}
			}
			if typ := g.tc.expr_type_reference(id) {
				if typ !is types.Unknown && typ !is types.Void
					&& !g.type_contains_generic_placeholder(typ) {
					return typ
				}
			}
			// Lowering can replace the checked type with a concrete annotation for
			// a shadowed local. Use it before consulting a checker scope that no
			// longer follows the lexical scope of this identifier. A `shared T`
			// annotation parses as `T`, without the pointer the local is stored as,
			// so `&local` would be taken once more.
			if node.typ != 0 {
				if annotated := g.usable_ident_annotation_type(node.typ) {
					return annotated
				}
			}
			// The checker's current scope can contain a same-named local from a
			// different function (`batch := []Request` versus `batch := []Response`).
			if typ := g.tc.cur_scope.lookup_id(node.name_id()) {
				if typ !is types.Void {
					return g.tc.intern_type_reference(typ)
				}
			}
			// The module in `mod.name` has no type, even if a constant is named `mod`.
			if !is_local && g.selector_base_names_import(id, node) {
				return g.tc.intern_type_reference(types.Type(types.Unknown{}))
			}
			if is_local {
				if typ := g.global_type_for_ident(node.value) {
					return g.tc.intern_type_reference(typ)
				}
			}
			if typ := g.const_ident_type(node) {
				return g.tc.intern_type_reference(typ)
			}
			if typ := g.fn_value_type_for_ident(node.value) {
				return g.tc.intern_type_reference(typ)
			}
		}
		if node.kind == .selector && node.children_count > 0 {
			base_node := g.a.child_node(node, 0)
			if base_node.kind == .ident {
				if storage := g.current_module_selector_const_name(base_node.value, node.value, node) {
					if typ := g.tc.const_types[storage] {
						if typ !is types.Unknown && typ !is types.Void {
							return g.tc.intern_type_reference(typ)
						}
					}
				}
			}
			base_type0 := g.usable_expr_type(g.a.child(node, 0))
			base_type := types.unwrap_pointer(base_type0)
			collection_base_type := unalias_type(base_type)
			if collection_base_type is types.Array || collection_base_type is types.ArrayFixed {
				if typ := g.usable_struct_field_type_reference(flat.source_type_id('array'), node.value) {
					return typ
				}
			}
			if collection_base_type is types.Map {
				if typ := g.usable_struct_field_type_reference(flat.source_type_id('map'), node.value) {
					return typ
				}
			}
			// usable_struct_field_type consults checker_struct_field_type first, so a
			// miss there is a miss of the checker's field table as well.
			if base_type is types.Struct {
				if typ := g.usable_struct_field_type_reference(base_type.source_type_id(), node.value) {
					return typ
				}
			}
			if base_type is types.Alias {
				if base_type.base_type is types.Struct {
					if typ := g.usable_struct_field_type_reference(base_type.base_type.source_type_id(), node.value) {
						return typ
					}
				}
			}
			if base_type is types.String {
				if typ := g.usable_struct_field_type_reference(flat.source_type_string, node.value) {
					return typ
				}
			}
			if typ := g.sum_shared_field_type(base_type0, node.value) {
				return g.tc.intern_type_reference(typ)
			}
			if info := g.sum_unique_variant_field_info(base_type0, node.value) {
				return g.tc.intern_type_reference(info.typ)
			}
		}
		if node.kind == .index && node.children_count > 0 {
			base_type0 := g.usable_expr_type(g.a.child(node, 0))
			base_type := types.unwrap_pointer(base_type0)
			is_slice := node.value == 'range'
				|| (node.children_count > 1 && g.a.child_node(node, 1).kind == .range)
			if is_slice {
				slice_type := base_type
				if base_type is types.Array {
					return g.tc.intern_type_reference(slice_type)
				}
				if base_type is types.ArrayFixed {
					return g.tc.intern_type_reference(types.Type(types.Array{
						elem_type: base_type.elem_type
					}))
				}
				if base_type is types.String {
					return g.tc.intern_type_reference(types.builtin_type_value('string'))
				}
			}
			if base_type is types.Array {
				return base_type.elem_type
			}
			if base_type is types.ArrayFixed {
				return base_type.elem_type
			}
			if base_type is types.Map {
				return base_type.value_type
			}
			if base_type is types.String {
				return g.tc.intern_type_reference(types.builtin_type_value('u8'))
			}
		}
		if node.kind == .call && node.children_count > 0 {
			fn_node := g.a.child_node(node, 0)
			if fn_node.kind == .ident && fn_node.value == 'malloc' {
				if typ := g.tc.expr_type_reference(id) {
					if typ !is types.Unknown && typ !is types.Void {
						return typ
					}
				}
			}
			if ret := g.specialized_selector_method_call_return_type(*node, fn_node) {
				return g.tc.intern_type_reference(ret)
			}
			if node.typ != 0 {
				node_type := g.parse_node_type_reference(node)
				if !decl_annotation_is_unusable(node_type, node.typ) {
					if node_type is types.Pointer && node_type.base_type is types.Char
						&& fn_node.kind == .ident {
						if ret := g.fn_decl_return_type_for_call_name(fn_node.value) {
							is_string := ret is types.String
							if is_string {
								return g.tc.intern_type_reference(ret)
							}
						}
					}
					return node_type
				}
			}
			if map_return_type := g.array_map_call_return_type(*node, fn_node) {
				return g.tc.intern_type_reference(map_return_type)
			}
			if arr_return_type := g.array_method_call_return_type(fn_node) {
				return g.tc.intern_type_reference(arr_return_type)
			}
			if fn_node.kind == .ident {
				if typ := g.tc.cur_scope.lookup_id(fn_node.name_id()) {
					ret := fn_type_return_type(typ)
					if ret !is types.Unknown && ret !is types.Void {
						return g.tc.intern_type_reference(ret)
					}
				}
				if ret := g.fn_decl_return_type_for_call_name(fn_node.value) {
					if ret !is types.Unknown && ret !is types.Void {
						return g.tc.intern_type_reference(ret)
					}
				}
			}
		}
	}
	if typ := g.tc.expr_type_reference(id) {
		if typ !is types.Unknown && typ !is types.Void {
			return typ
		}
	} else {
		// Without a checked type, resolve_type_reference reaches resolve_type_slow,
		// whose answer for these kinds is fixed by the node alone; skip the body
		// memo and the checker's dispatch for them.
		if int(id) >= 0 && int(id) < g.a.nodes.len {
			if fixed := g.fixed_unchecked_node_type(unsafe { &g.a.nodes[int(id)] }) {
				return g.tc.intern_type_reference(fixed)
			}
		}
	}
	return g.body_resolve_type_reference(id)
}

// fixed_unchecked_node_type mirrors the checker's resolution of a node that has
// no checked expression type when that resolution does not depend on operands,
// scopes or memos: resolve_type_slow's literal table, the comparison/logical
// operator rule of resolve_type_nonliteral, which precedes every operand read
// (and is only bypassed by a diagnostic on the node, so it is skipped when any
// diagnostics exist), and its rule for an unannotated `!x`, which only the
// address-of and translated-file arithmetic rules precede.
fn (g &FlatGen) fixed_unchecked_node_type(node &flat.Node) ?types.Type {
	match node.kind {
		.int_literal {
			if g.tc.translated_files.len == 0 {
				return types.Type(types.int_)
			}
		}
		.float_literal {
			return types.Type(types.f64_)
		}
		.bool_literal {
			return types.Type(types.bool_)
		}
		.char_literal {
			if !node.value.starts_with('c:') {
				return types.Type(types.rune_)
			}
		}
		.nil_literal {
			return types.Type(types.voidptr_)
		}
		.sizeof_expr, .offsetof_expr {
			return types.Type(types.u32_)
		}
		.infix {
			if g.tc.errors.len == 0
				&& node.op in [.eq, .ne, .lt, .gt, .le, .ge, .logical_and, .logical_or] {
				return types.Type(types.bool_)
			}
		}
		.prefix {
			// An unannotated `!x` is a bool before its operand is read.
			if node.op == .not && node.typ == 0 {
				return types.Type(types.bool_)
			}
		}
		else {}
	}
	return none
}

fn (g &FlatGen) specialized_selector_method_call_return_type(node flat.Node, fn_node flat.Node) ?types.Type {
	if fn_node.kind != .selector || fn_node.children_count == 0 || fn_node.value.len == 0 {
		return none
	}
	receiver_type := types.unwrap_pointer(g.usable_expr_type(g.a.child(&fn_node, 0)))
	if ret := g.specialized_receiver_method_call_return_type(node, receiver_type.source_type_id(), fn_node.value) {
		return ret
	}
	if receiver_type is types.Alias {
		return g.specialized_receiver_method_call_return_type(node, receiver_type.base_type.source_type_id(),
			fn_node.value)
	}
	return none
}

fn (g &FlatGen) specialized_receiver_method_call_return_type(node flat.Node, receiver_id u32, method string) ?types.Type {
	if receiver_id == 0 {
		return none
	}
	query := g.receiver_method_query(receiver_id, method)
	if query.has_ret {
		return query.ret
	}
	if specialized := g.specialized_generic_method_name_for_call_args(node, query.method_name, int(node.children_count)) {
		if ret := g.tc.fn_ret_types[specialized] {
			return ret
		}
	}
	return none
}

// receiver_method_query resolves the call-independent part of a method call on a
// receiver spelling: an interface signature's return type, or the method's name.
// Method calls on one receiver type recur within a body, so it is memoized there.
@[direct_array_access]
fn (g &FlatGen) receiver_method_query(receiver_id u32, method string) BodyMethodQuery {
	mut memo := unsafe { g.body_context_type_memo() }
	if isnil(memo) || memo.method_queries.len == 0 {
		return g.receiver_method_query_uncached(receiver_id, method)
	}
	slot := body_owner_member_slot(receiver_id, method, body_method_query_slots)
	// The masked slot is in bounds; borrow the entry without copying it.
	entry := unsafe { &memo.method_queries[slot] }
	if entry.generation == memo.name_generation && entry.type_id == receiver_id
		&& entry.method == method {
		return *entry
	}
	mut query := g.receiver_method_query_uncached(receiver_id, method)
	query.generation = memo.name_generation
	memo.method_queries[slot] = query
	return query
}

fn (g &FlatGen) receiver_method_query_uncached(receiver_id u32, method string) BodyMethodQuery {
	if decl_key := g.tc.interface_method_signature_key(receiver_id, method) {
		_, ret := g.tc.specialized_interface_method_signature(receiver_id, decl_key)
		if ret !is types.Unknown && ret !is types.Void {
			return BodyMethodQuery{
				type_id: receiver_id
				method:  method
				has_ret: true
				ret:     ret
			}
		}
	}
	resolved_method := g.resolve_method_name(receiver_id, method)
	return BodyMethodQuery{
		type_id:     receiver_id
		method:      method
		method_name: if resolved_method.len > 0 {
			resolved_method
		} else {
			'${flat.source_type_name(receiver_id)}.${method}'
		}
	}
}

// body_owner_member_slot hashes an owner spelling ID and a member name into a
// power-of-two slot table; the entries compare the complete key.
@[inline]
fn body_owner_member_slot(owner_id u32, member string, slots int) int {
	mut hash := owner_id * 16777619 ^ u32(member.len)
	if member.len > 0 {
		hash = hash * 16777619 ^ u32(member[0])
		hash = hash * 16777619 ^ u32(member[member.len - 1])
	}
	return int((hash ^ (hash >> 15)) & u32(slots - 1))
}

fn (g &FlatGen) fn_value_type_for_ident(name string) ?types.Type {
	if name.len == 0 {
		return none
	}
	// A source function can spell another declaration's lowered C name. Its
	// exact module/source key must win over the shared aliases below.
	mut candidates := [
		fn_decl_module_key(g.tc.cur_module, name),
		name,
		g.cname(name),
	]
	if g.tc.cur_module.len > 0 && g.tc.cur_module != 'main' && g.tc.cur_module != 'builtin' {
		qname := '${g.tc.cur_module}.${name}'
		candidates << qname
		candidates << g.cname(qname)
	}
	for candidate in candidates {
		params := g.fn_decl_param_types[candidate] or { continue }
		ret := g.fn_decl_ret_types[candidate] or {
			fallback := g.tc.fn_ret_types[candidate] or { types.Type(types.void_) }
			g.tc.intern_type_reference(fallback)
		}
		return types.Type(g.tc.variadic_fn_type(params, ret, []bool{}, g.fn_decl_variadic[candidate] or { false }))
	}
	for candidate in candidates {
		params := g.tc.fn_param_types[candidate] or { continue }
		ret := g.tc.fn_ret_types[candidate] or { types.Type(types.void_) }
		return types.Type(g.tc.variadic_fn_type(params, &ret, []bool{}, g.tc.fn_variadic[candidate] or { false }))
	}
	return none
}

fn (g &FlatGen) decl_rhs_fn_value_type(rhs_id flat.NodeId) ?types.Type {
	rhs_type := g.usable_expr_type(rhs_id)
	if _ := fn_type_from(rhs_type) {
		return *rhs_type
	}
	return none
}

fn (g &FlatGen) array_method_call_return_type(fn_node &flat.Node) ?types.Type {
	if fn_node.kind != .selector || fn_node.children_count == 0 {
		return none
	}
	receiver_type := types.unwrap_pointer(g.usable_expr_type(g.a.child(fn_node, 0)))
	receiver_arr := array_like_type(receiver_type) or { return none }
	match fn_node.value {
		'first', 'last', 'pop', 'pop_left' {
			return *receiver_arr.elem_type
		}
		'filter', 'clone', 'reverse', 'sort', 'sorted', 'sorted_with_compare', 'repeat',
		'repeat_to_depth' {
			return types.Type(receiver_arr)
		}
		else {
			return none
		}
	}
}

fn (g &FlatGen) array_map_call_return_type(node flat.Node, fn_node &flat.Node) ?types.Type {
	if fn_node.kind != .selector || fn_node.value != 'map' || fn_node.children_count == 0
		|| node.children_count < 2 {
		return none
	}
	receiver_type := types.unwrap_pointer(g.usable_expr_type(g.a.child(fn_node, 0)))
	if _ := array_like_type(receiver_type) {
		map_expr_id := g.a.child(&node, 1)
		elem_type := g.usable_expr_type(map_expr_id)
		if elem_type !is types.Unknown && elem_type !is types.Void {
			return types.Type(types.Array{
				elem_type: elem_type
			})
		}
	}
	return none
}

// type_names_match returns type names match data for FlatGen.
fn (g &FlatGen) type_names_match(a &types.Type, b &types.Type) bool {
	a_id := a.source_type_id()
	b_id := b.source_type_id()
	if a_id == 0 || b_id == 0 {
		return false
	}
	if a_id == b_id {
		return true
	}
	return short_module_type_ids_equal(a_id, b_id)
}

// optional_interface_assignment_boxes_payload returns the C expression boxing a
// successful `?T` payload into a `?I` on assignment, mirroring what
// gen_interface_dispatch_wrapped_return already does for a returning method.
// Without it the option is copied as-is, and the interface loses its metadata.
fn (mut g FlatGen) optional_interface_assignment_boxes_payload(lhs_optional types.Type, rhs_optional types.Type, rhs_id flat.NodeId) ?string {
	if lhs_optional !is types.OptionType || rhs_optional !is types.OptionType {
		return none
	}
	lhs_iface_type := cgen_unalias_type(optional_result_wrapped_base(lhs_optional))
	if lhs_iface_type !is types.Interface {
		return none
	}
	expected_iface := lhs_iface_type as types.Interface
	rhs_clean := cgen_unalias_type(optional_result_wrapped_base(rhs_optional))
	actual_value := if rhs_clean is types.Pointer {
		rhs_clean.base_type
	} else {
		rhs_clean
	}
	if cgen_unalias_type(actual_value) is types.Interface {
		return none
	}
	type_id := g.iface_type_id_for_concrete(expected_iface.source_type_id(), actual_value)
	if type_id == 0 {
		return none
	}
	source_ct := g.optional_type_name_for_expr(rhs_id, rhs_optional)
	destination_ct := g.optional_type_name(lhs_optional)
	src := g.tmp_name()
	out := g.tmp_name()
	iface_ct := g.tc.c_type(lhs_iface_type)
	concrete_ct := g.tc.c_type(actual_value)
	expr := g.expr_to_string_with_expected_type(rhs_id, g.usable_expr_type(rhs_id))
	mut boxed := ''
	if rhs_clean is types.Pointer {
		boxed = '${src}.value, ._object_is_boxed = false'
	} else {
		boxed = 'memdup(&${src}.value, sizeof(${concrete_ct})), ._object_is_boxed = true'
	}
	for field in g.interface_cached_fields(expected_iface.source_type_id()) {
		field_ct := g.tc.c_type(field.typ)
		field_name := g.cname(field.name)
		if rhs_clean is types.Pointer {
			boxed += ', .${field_name} = ${src}.value ? ${src}.value->${field_name} : (${field_ct}){0}'
		} else {
			boxed += ', .${field_name} = ${src}.value.${field_name}'
		}
	}
	return '({ ${source_ct} ${src} = ${expr}; ${destination_ct} ${out} = {.ok = ${src}.ok}; if (${src}.ok) { ${out}.value = (${iface_ct}){._typ = ${type_id}, ._object = ${boxed}}; } ${out}; })'
}

fn optional_result_wrapped_base(typ types.Type) types.Type {
	clean := cgen_unalias_type(typ)
	match clean {
		types.OptionType, types.ResultType {
			return *cgen_unalias_type(clean.base_type)
		}
		else {
			return types.Type(types.void_)
		}
	}
}

fn (g &FlatGen) array_abi_types_match(a &types.Type, b &types.Type) bool {
	a0 := if a is types.Alias { a.base_type } else { a }
	b0 := if b is types.Alias { b.base_type } else { b }
	if a0 is types.Array && b0 is types.Array {
		return true
	}
	if a0 is types.Array {
		return generated_array_type_name(b0.source_type_id())
	}
	if b0 is types.Array {
		return generated_array_type_name(a0.source_type_id())
	}
	return false
}

fn generated_array_type_name(name_id u32) bool {
	clean := flat.source_type_syntax(name_id).unqualified()
	return flat.source_type_query(clean).has(.c_array_prefix)
		&& flat.source_type_id('Array_fixed') !in flat.source_type_syntax(clean).underscore_prefixes()
}

fn (g &FlatGen) map_abi_types_match(a &types.Type, b &types.Type) bool {
	a0 := if a is types.Alias { a.base_type } else { a }
	b0 := if b is types.Alias { b.base_type } else { b }
	if a0 is types.Map && b0 is types.Map {
		return true
	}
	if a0 is types.Map {
		return generated_map_type_name(b0.source_type_id())
	}
	if b0 is types.Map {
		return generated_map_type_name(a0.source_type_id())
	}
	return false
}

fn generated_map_type_name(name_id u32) bool {
	return flat.source_type_query(flat.source_type_syntax(name_id).unqualified()).has(.c_map_prefix)
}

fn (g &FlatGen) or_value_temp_matches_array_return(node flat.Node, expected &types.Type) bool {
	expected0 := if expected is types.Alias { expected.base_type } else { expected }
	return expected0 is types.Array && node.kind == .ident && node.value.starts_with('__Ov_')
}

// type_can_wrap_as_sum returns type can wrap as sum data for FlatGen.
fn (g &FlatGen) type_can_wrap_as_sum(actual &types.Type, expected &types.Type) bool {
	expected0 := if expected is types.Alias { expected.base_type } else { expected }
	if expected0 !is types.SumType {
		return false
	}
	actual0 := if actual is types.Alias { actual.base_type } else { actual }
	if actual0 is types.SumType {
		return false
	}
	sum_type := expected0 as types.SumType
	sum_name_id := g.resolve_sum_name(sum_type.source_type_id())
	variant_id := g.resolve_variant(sum_name_id, actual0.source_type_id())
	variants := g.tc.sum_types.type_ids(sum_name_id) or { return false }
	return variant_id in variants
}

fn (g &FlatGen) type_can_wrap_as_ierror_payload(actual &types.Type, expected &types.Type) bool {
	expected0 := if expected is types.Alias { expected.base_type } else { expected }
	if expected0 !is types.Interface || !g.is_ierror_type_name(expected0.source_type_id()) {
		return false
	}
	actual_base := g.ierror_payload_concrete_type(actual)
	if actual_base is types.Interface {
		return false
	}
	concrete_id := actual_base.source_type_id()
	if concrete_id == 0 {
		return false
	}
	return g.type_can_box_as_ierror(concrete_id)
}

// types_numeric_compatible compares numeric payloads through their aliases.
fn (g &FlatGen) types_numeric_compatible(a &types.Type, b &types.Type) bool {
	_ = g
	a0 := unalias_type(a)
	b0 := unalias_type(b)
	return (a0.is_integer() || a0.is_float()) && (b0.is_integer() || b0.is_float())
}

// call_constructs_type updates call constructs type state for FlatGen.
fn (g &FlatGen) call_constructs_type(id flat.NodeId, target &types.Type) bool {
	if int(id) < 0 {
		return false
	}
	node := g.a.nodes[int(id)]
	if node.kind != .call || node.children_count == 0 {
		return false
	}
	fn_node := g.a.child_node(&node, 0)
	if fn_node.kind != .ident {
		return false
	}
	target_name_id := target.source_type_id()
	if target_name_id == 0 {
		return false
	}
	return fn_node.source_value_id() == target_name_id
		|| fn_node.source_value_id() == flat.source_type_syntax(target_name_id).unqualified()
}

fn (g &FlatGen) multi_return_expr_type(id flat.NodeId) ?types.MultiReturn {
	rtype := g.tc.resolve_type(id)
	if rtype is types.MultiReturn {
		return rtype
	}
	utype := g.usable_expr_type(id)
	if utype is types.MultiReturn {
		return utype
	}
	return none
}

fn (g &FlatGen) multi_return_expr_type_for_lhs_count(id flat.NodeId, count int) ?types.MultiReturn {
	if int(id) >= 0 && int(id) < g.a.nodes.len {
		node := g.a.nodes[int(id)]
		if node.kind == .lock_expr {
			if multi := g.lock_expr_multi_return_type(node, count) {
				return multi
			}
		}
	}
	return g.multi_return_expr_type(id)
}

fn (g &FlatGen) lock_expr_multi_return_type(node flat.Node, count int) ?types.MultiReturn {
	if count <= 0 || node.children_count == 0 {
		return none
	}
	body_id := g.a.child(&node, node.children_count - 1)
	if int(body_id) < 0 || int(body_id) >= g.a.nodes.len {
		return none
	}
	body := g.a.nodes[int(body_id)]
	if body.kind != .block {
		return none
	}
	parts := g.multi_return_tail_parts(&body, count) or { return none }
	mut ret_types := []types.Type{cap: parts.values.len}
	for value_id in parts.values {
		ret_types << g.usable_expr_type(value_id)
	}
	return types.MultiReturn{
		types: ret_types
	}
}

// gen_static_local_lazy_init emits a `static` local whose initializer is not a
// compile-time constant as zero-initialized storage plus a one-shot guarded
// assignment, so the value persists across calls but is computed at runtime on
// first entry (C forbids `static T x = <runtime expr>`).
fn (mut g FlatGen) gen_static_local_lazy_init(lhs_id flat.NodeId, rhs_id flat.NodeId) {
	name := g.decl_lhs_str(lhs_id)
	var_type := g.usable_expr_type(rhs_id)
	ct := g.tc.c_type(var_type)
	// Register the lhs as a local before emitting: this path skips the normal
	// decl handling, so without this a later reference in the same function that
	// shadows a const/global of the same name would resolve to that global's C
	// name instead of the static local declared here. track_local_pointer_storage_decl
	// also records the shadowed-global mapping the ident emitter needs, otherwise
	// reads/writes of a static local shadowing a global still target the global.
	lhs := g.a.nodes[int(lhs_id)]
	if lhs.kind == .ident && lhs.value.len > 0 {
		owner := g.tc.cur_scope.insert_with_owner_id(lhs.name_id(), lhs.value, var_type)
		g.track_local_pointer_storage_decl(lhs, owner, var_type, ct)
	}
	guard := '${name}_v_static_inited'
	g.writeln('static ${ct} ${name};')
	g.writeln('static bool ${guard} = false;')
	g.writeln('if (!${guard}) {')
	// Set the guard only after the assignment completes: a non-constant
	// initializer may leave through an `or { return ... }` block, and marking
	// the variable initialized before that would skip the retry on the next
	// call and expose the zero value.
	g.write('\t${name} = ')
	g.gen_expr_with_expected_type(rhs_id, var_type)
	g.writeln(';')
	g.writeln('\t${guard} = true;')
	g.writeln('}')
}

fn (mut g FlatGen) gen_large_heap_struct_decl(lhs_id flat.NodeId, rhs_id flat.NodeId, v_type types.Type, decl_prefix string, lhs_is_defer_capture bool) bool {
	if lhs_is_defer_capture || decl_prefix == 'static ' {
		return false
	}
	pointer_type := match v_type {
		types.Pointer { v_type }
		else { return false }
	}
	lhs := g.a.node(lhs_id)
	rhs_outer := g.a.node(rhs_id)
	mut struct_init_id := rhs_id
	if rhs_outer.kind == .prefix && rhs_outer.op == .amp && rhs_outer.children_count == 1 {
		struct_init_id = g.a.child(rhs_outer, 0)
	}
	rhs := g.a.node(struct_init_id)
	if lhs.kind != .ident || rhs.kind != .struct_init {
		return false
	}
	base_type := unalias_type(pointer_type.base_type)
	if base_type !is types.Struct {
		return false
	}
	lookup_name := g.struct_init_fields_key(g.struct_init_lookup_type_name(rhs.source_value_id()),
		base_type.source_type_id())
	if !g.struct_has_large_fixed_array(lookup_name) {
		return false
	}
	// This direct heap path assigns fields through the allocated pointer. Keep
	// promoted/embedded initialization on the general struct-literal path.
	for i in 0 .. rhs.children_count {
		field := g.a.child_node(rhs, i)
		if field.kind != .field_init || field.children_count == 0 {
			continue
		}
		if field.value.len == 0 {
			if g.struct_field_at(lookup_name, i) == none {
				return false
			}
		} else if g.struct_field_named(lookup_name, field.value) == none {
			return false
		}
	}
	ct := g.value_c_type(v_type)
	base_ct := g.value_c_type(base_type)
	lhs_str := g.decl_lhs_str(lhs_id)
	g.writeln('${decl_prefix}${ct} ${lhs_str} = (${ct})vcalloc(sizeof(${base_ct}));')
	mut set_fields := map[string]bool{}
	for i in 0 .. rhs.children_count {
		field := g.a.child_node(rhs, i)
		if field.kind != .field_init || field.children_count == 0 {
			continue
		}
		field_info := if field.value.len > 0 {
			g.struct_field_named(lookup_name, field.value) or { continue }
		} else {
			g.struct_field_at(lookup_name, i) or { continue }
		}
		cfield := g.init_field_c_name(lookup_name, field_info.name)
		value_id := g.a.child(field, 0)
		if _ := array_fixed_type(field_info.typ) {
			g.write('memcpy(${lhs_str}->${cfield}, ')
			g.gen_fixed_array_copy_source(value_id, field_info.typ)
			g.writeln(', sizeof(${lhs_str}->${cfield}));')
		} else {
			g.write('${lhs_str}->${cfield} = ')
			g.gen_struct_field_expr_for_field(value_id, lookup_name, field_info.name,
				field_info.typ)
			g.writeln(';')
		}
		set_fields[field_info.name] = true
	}
	if source := g.struct_default_decl_source(lookup_name) {
		info := source.info
		old_ctx := g.enter_struct_default_source(source)
		for i in 0 .. info.node.children_count {
			field := g.a.child_node(&info.node, i)
			if field.kind != .field_decl || field.children_count == 0
				|| field.value in set_fields {
				continue
			}
			field_type := g.struct_default_field_type_for_source(source, field)
			cfield := g.init_field_c_name(source.owner_name, field.value)
			value_id := g.a.child(field, 0)
			if _ := array_fixed_type(field_type) {
				g.write('memcpy(${lhs_str}->${cfield}, ')
				g.gen_fixed_array_copy_source(value_id, field_type)
				g.writeln(', sizeof(${lhs_str}->${cfield}));')
			} else {
				g.write('${lhs_str}->${cfield} = ')
				g.gen_struct_field_expr_for_field(value_id, source.owner_name, field.value,
					field_type)
				g.writeln(';')
			}
		}
		g.restore_struct_default_context(old_ctx)
	}
	owner := g.tc.cur_scope.insert_with_owner_id(lhs.name_id(), lhs.value, v_type)
	g.track_local_pointer_storage_decl(lhs, owner, v_type, ct)
	g.track_ierror_owned_pointer_decl(owner, rhs_id, v_type)
	g.track_local_pointer_alias_source(lhs, owner, rhs_id, v_type)
	g.track_local_fn_value_decl(lhs, owner, rhs)
	g.declare_local_raw_type(owner, rhs.source_value_id())
	return true
}

fn (mut g FlatGen) static_local_initializer_needs_runtime(id flat.NodeId) bool {
	if !g.is_const_expr(id) {
		return true
	}
	unaliased := unalias_type(g.usable_expr_type(id))
	if unaliased is types.String {
		return true
	}
	expr := g.const_expr_to_string(id, []string{})
	return g.const_expr_needs_runtime_storage(expr)
}

fn (mut g FlatGen) gen_staging_value_decl(node flat.Node) {
	lhs_id := g.a.child(&node, 0)
	lhs := g.a.nodes[int(lhs_id)]
	typ := g.tc.parse_resolution_type(node.typ)
	ct := g.value_c_type(typ)
	name := g.decl_lhs_str(lhs_id)
	owner := g.tc.cur_scope.insert_with_owner_id(lhs.name_id(), lhs.value, typ)
	g.declare_local_raw_type(owner, node.typ)
	if alignment := g.tinyc_stack_value_alignment(typ, ct) {
		align := g.tmp_name()
		storage := g.tmp_name()
		address := g.tmp_name()
		g.writeln('size_t ${align} = (size_t)(${alignment});')
		g.writeln('void* ${storage} = alloca(sizeof(${ct}) + ${align} - 1);')
		g.writeln('uintptr_t ${address} = (uintptr_t)${storage} + ${align} - 1;')
		g.writeln('${ct}* ${name} = (${ct}*)(${address} / ${align} * ${align});')
		g.track_local_pointer_storage_decl(lhs, owner, typ, '${ct}*')
		g.writeln('memset(${name}, 0, sizeof(${ct}));')
		g.declare_local_indirect_value_type(owner, typ)
		g.declare_local_implicit_deref(owner, true)
		return
	}
	g.track_local_pointer_storage_decl(lhs, owner, typ, ct)
	if fixed := array_fixed_type(typ) {
		element, dimensions := g.fixed_array_decl_parts(fixed)
		g.write('${element} ${name}${dimensions}')
	} else {
		g.write('${ct} ${name}')
	}
	if g.has_zero_sized_leading_init_slot(typ) {
		g.writeln(' = {};')
	} else {
		g.writeln(' = {0};')
	}
}

// gen_decl_assign emits decl assign output for c.
@[direct_array_access]
fn (mut g FlatGen) gen_decl_assign(node flat.Node) {
	old_decl_is_mut := g.current_decl_is_mut
	g.current_decl_is_mut = node.is_mut
	defer {
		g.current_decl_is_mut = old_decl_is_mut
		if node.value == 'static' && node.children_count == 2 {
			lhs := g.a.child_node(&node, 0)
			if owner := g.local_storage_owner(lhs.value_text()) {
				g.local_static_by_owner[owner.storage_key()] = true
			}
		}
	}
	if node.value == '__v_zeroed_stack_value_decl'
		&& g.a.node(g.a.child(&node, 0)).value !in g.defer_capture_types {
		g.gen_staging_value_decl(node)
		return
	}
	if node.children_count >= 3 {
		if _ := g.multi_return_expr_type_for_lhs_count(g.a.child(&node, 1), node.children_count - 1) {
			g.gen_multi_return_decl(node)
			return
		}
		if g.a.nodes[int(g.a.child(&node, 1))].typ == 0 {
			// The checker skipped this arm of a `$if`, which portable cross output
			// still emits inside #if/#else, so its multi-return call has no type to
			// declare against. The C preprocessor drops the arm for the real target.
			return
		}
	}
	mut bad_decl_child := node.children_count % 2 == 1
	for i in 0 .. node.children_count {
		if int(g.a.child(&node, i)) < 0 {
			bad_decl_child = true
		}
	}
	if bad_decl_child {
		mut parts := []string{}
		for i in 0 .. node.children_count {
			child_id := g.a.child(&node, i)
			if int(child_id) < 0 {
				parts << '${i}:empty'
			} else {
				child := g.a.nodes[int(child_id)]
				parts << '${i}:${child.kind}:${child.value_text()}:${child.typ_text()}'
			}
		}
		panic('internal error: odd decl_assign in ${g.cur_fn_name}: count=${node.children_count} typ=${node.typ_text()} value=${node.value} children=${parts.join('|')}')
	}
	if node.children_count == 2 && g.autofree_string_join_parts() {
		lhs := g.a.child_node(&node, 0)
		if lhs.kind == .ident && (lhs.value.starts_with('__interp_part_')
			|| lhs.value.starts_with('__autofree_call_result_')) {
			// The string join that reads this hoisted part, or the result of a call
			// whose temporary arguments are already freed, frees it only when the
			// initializer made a new string, as it would free the part inline.
			g.owned_interp_part_temps[lhs.value] = g.string_join_part_is_owned(g.a.child(&node,
				1))
		} else if lhs.kind == .ident && lhs.value.starts_with('__interp_owned_') {
			// The transformer knows that this part is the new string of an unwrapped
			// call (see string_interp_part_is_fresh_or_value).
			g.owned_interp_part_temps[lhs.value] = true
		}
	}
	decl_prefix := if node.value == 'static' {
		'static '
	} else if node.value == 'volatile' || node.value.starts_with('volatile:') {
		'volatile '
	} else {
		''
	}
	decl_is_shared_alias := node.value == 'shared:alias'
	decl_is_shared := decl_assign_is_shared_marker(node.value)
	mut i := 0
	for i < node.children_count {
		lhs_id := g.a.child(&node, i)
		rhs_id := g.a.child(&node, i + 1)
		lhs := g.a.nodes[int(lhs_id)]
		rhs := g.a.nodes[int(rhs_id)]
		// A `static` local with a non-constant initializer cannot use a C static
		// initializer (`static Array x = array_new(...)` is rejected: not a
		// compile-time constant). Emit the storage once and run the initializer
		// lazily on first entry. Fixed-array statics need element memmove and are
		// left to the existing paths below.
		if node.value == 'static' && lhs.kind == .ident
			&& g.static_local_initializer_needs_runtime(rhs_id)
			&& array_fixed_type(g.usable_expr_type(rhs_id)) == none {
			g.gen_static_local_lazy_init(lhs_id, rhs_id)
			i += 2
			continue
		}
		lhs_is_defer_capture := lhs.kind == .ident && lhs.value in g.defer_capture_types
			&& g.renamed_local_cname(lhs.value) == none
		g.track_ierror_stack_pointer_alias(lhs, rhs)
		if decl_is_shared_alias && lhs.kind == .ident
			&& g.gen_shared_local_alias_decl(lhs_id, rhs_id, node.typ, decl_prefix, lhs_is_defer_capture) {
			i += 2
			continue
		}
		if decl_is_shared && lhs.kind == .ident {
			shared_type := g.usable_expr_type(rhs_id)
			if shared_type !is types.Unknown && shared_type !is types.Void {
				g.gen_shared_local_decl(lhs_id, rhs_id, shared_type, decl_prefix, lhs_is_defer_capture)
				i += 2
				continue
			}
		}
		mut va_list_init_id := rhs_id
		if rhs.kind == .prefix && rhs.op == .amp && rhs.children_count == 1 {
			va_list_init_id = g.a.child(&rhs, 0)
		}
		va_list_init := g.a.node(va_list_init_id)
		if va_list_init.kind == .struct_init
			&& flat.source_type_syntax(g.struct_init_effective_type_name(va_list_init_id, va_list_init)).pointer_raw_base() == flat.source_type_id('C.va_list')
			&& lhs.kind == .ident {
			if !lhs_is_defer_capture {
				g.write('${decl_prefix}va_list ')
			}
			g.gen_decl_lhs(lhs_id)
			g.writeln(';')
			va_type := g.tc.parse_type(flat.source_type_id('C.va_list'))
			owner := g.tc.cur_scope.insert_with_owner_id(lhs.name_id(), lhs.value, va_type)
			g.track_local_pointer_storage_decl(lhs, owner, va_type, 'va_list')
			g.declare_local_raw_type(owner, flat.source_type_id('C.va_list'))
			i += 2
			continue
		}
		if rhs.kind in [.cast_expr, .as_expr] && rhs.children_count > 0 {
			target_type := g.tc.parse_type(rhs.source_value_id())
			mut fixed := types.ArrayFixed{}
			mut has_fixed := false
			if direct_fixed := array_fixed_type(target_type) {
				fixed = direct_fixed
				has_fixed = true
			} else if alias_fixed := g.fixed_array_type_from_alias_text(rhs.source_value_id()) {
				fixed = alias_fixed
				has_fixed = true
			}
			if has_fixed {
				lhs_str := g.decl_lhs_str(lhs_id)
				if !lhs_is_defer_capture {
					c_elem, dims := g.fixed_array_decl_parts(fixed)
					g.writeln('${decl_prefix}${c_elem} ${lhs_str}${dims};')
				}
				g.gen_fixed_array_copy_from_node(lhs_str, g.a.child(&rhs, 0), fixed)
				if lhs.kind == .ident {
					owner := g.tc.cur_scope.insert_with_owner_id(lhs.name_id(), lhs.value, target_type)
					g.track_local_pointer_storage_decl(lhs, owner, target_type, '')
				}
				i += 2
				continue
			}
		}
		if rhs.kind == .array_literal {
			mut rhs_v_type := g.tc.resolve_type(rhs_id)
			if rhs.typ != 0 {
				annotated_type := g.parse_node_type(&rhs)
				if !(rhs.children_count == 0 && annotated_type is types.ArrayFixed
					&& rhs_v_type is types.Array) {
					rhs_v_type = annotated_type
				}
			}
			if node.typ != 0 {
				decl_type := g.tc.parse_resolution_type(node.typ)
				if !g.type_contains_generic_placeholder(decl_type) {
					if _ := array_like_type(decl_type) {
						rhs_v_type = decl_type
					} else if _ := array_fixed_type(decl_type) {
						rhs_v_type = decl_type
					}
				}
			}
			if lhs.typ != 0 {
				lhs_decl_type := g.parse_node_type(&lhs)
				if !g.type_contains_generic_placeholder(lhs_decl_type) {
					if _ := array_like_type(lhs_decl_type) {
						rhs_v_type = lhs_decl_type
					} else if _ := array_fixed_type(lhs_decl_type) {
						rhs_v_type = lhs_decl_type
					}
				}
			}
			if lhs.kind == .ident {
				lhs_type := g.usable_expr_type(lhs_id)
				if !g.type_contains_generic_placeholder(lhs_type) {
					if _ := array_like_type(lhs_type) {
						rhs_v_type = lhs_type
					} else if _ := array_fixed_type(lhs_type) {
						rhs_v_type = lhs_type
					}
				}
			}
			if arr := array_like_type(rhs_v_type) {
				canonical_elem := g.canonical_import_alias_type_for_node(arr.elem_type, &rhs)
				if canonical_elem.source_type_id() != arr.elem_type.source_type_id() {
					rhs_v_type = types.Type(types.Array{
						elem_type: types.new_type_reference(types.Type(canonical_elem))
					})
				}
			}
			if fixed := array_fixed_type(rhs_v_type) {
				lhs_str := g.decl_lhs_str(lhs_id)
				if !lhs_is_defer_capture {
					c_elem, dims := g.fixed_array_decl_parts(fixed)
					g.writeln('${decl_prefix}${c_elem} ${lhs_str}${dims};')
				}
				g.gen_fixed_array_copy_from_node(lhs_str, rhs_id, fixed)
				if lhs.kind == .ident {
					owner := g.tc.cur_scope.insert_with_owner_id(lhs.name_id(), lhs.value, rhs_v_type)
					g.track_local_pointer_storage_decl(lhs, owner, rhs_v_type, '')
				}
				i += 2
				continue
			}
			elem_type := if rhs_arr := array_like_type(rhs_v_type) {
				*rhs_arr.elem_type
			} else if rhs.children_count > 0 {
				g.tc.resolve_type(g.a.child(&rhs, 0))
			} else {
				types.Type(types.int_)
			}
			if !lhs_is_defer_capture {
				g.write('${decl_prefix}Array ')
			}
			g.gen_decl_lhs(lhs_id)
			g.write(' = ')
			g.gen_array_literal_value(rhs, elem_type)
			g.writeln(';')
			if lhs.kind == .ident {
				arr_type := types.Type(types.Array{
					elem_type: types.new_type_reference(types.Type(elem_type))
				})
				owner := g.tc.cur_scope.insert_with_owner_id(lhs.name_id(), lhs.value, arr_type)
				g.track_local_pointer_storage_decl(lhs, owner, arr_type, 'Array')
			}
		} else if rhs.kind == .or_expr {
			g.gen_decl_or_expr(lhs, rhs)
		} else if rhs.kind == .array_init {
			mut resolved_init_type := g.tc.resolve_type(rhs_id)
			raw_init_type := g.canonical_import_alias_type_in_file(rhs.source_value_id(), g.node_source_file(&node))
			mut init_type := raw_init_type
			if node.typ != 0 {
				decl_type := g.tc.parse_resolution_type(node.typ)
				if arr := array_like_type(decl_type) {
					resolved_init_type = decl_type
					init_type = arr.elem_type
				}
			}
			if lhs.typ != 0 {
				lhs_decl_type := g.parse_node_type(&lhs)
				if arr := array_like_type(lhs_decl_type) {
					resolved_init_type = lhs_decl_type
					init_type = arr.elem_type
				}
			}
			init_type = g.canonical_import_alias_type_for_node(init_type, &node)
			is_dynamic_array_init := resolved_init_type is types.Array || flat.source_type_shape(rhs.typ).has(.array_type)
				|| flat.source_type_shape(node.typ).has(.array_type) || flat.source_type_shape(lhs.typ).has(.array_type)
			if init_type is types.ArrayFixed && !is_dynamic_array_init {
				lhs_str := g.decl_lhs_str(lhs_id)
				if (node.value == 'static' || init_type.is_packed) && rhs.children_count == 0 {
					g.gen_fixed_array_zero_init_decl(lhs_id, init_type, decl_prefix, lhs_is_defer_capture)
				} else {
					if !lhs_is_defer_capture {
						c_elem, dims := g.fixed_array_decl_parts(init_type)
						g.writeln('${decl_prefix}${c_elem} ${lhs_str}${dims};')
					}
					g.gen_fixed_array_copy_from_node(lhs_str, rhs_id, init_type)
				}
				if lhs.kind == .ident {
					owner := g.tc.cur_scope.insert_with_owner_id(lhs.name_id(), lhs.value, raw_init_type)
					g.track_local_pointer_storage_decl(lhs, owner, raw_init_type, '')
				}
			} else {
				raw_decl_type := g.decl_raw_type_text(node, lhs, rhs)
				c_elem := if shared_inner := shared_array_inner_type_text(raw_decl_type) {
					qualified := g.shared_qualify_type_text(shared_inner, g.tc.cur_module)
					'${g.shared_wrapper_c_name(qualified)}*'
				} else {
					g.value_sizeof_target(init_type)
				}
				mut init_len := '0'
				mut init_cap := '0'
				mut init_val := ''
				for j in 0 .. rhs.children_count {
					child := g.a.node(g.a.child(&rhs, j))
					if child.kind == .field_init {
						if child.value == 'len' {
							init_len = g.expr_to_string(g.a.child(child, 0))
						} else if child.value == 'cap' {
							init_cap = g.expr_to_string(g.a.child(child, 0))
						} else if child.value == 'init' {
							init_val = g.expr_to_string(g.a.child(child, 0))
						}
					}
				}
				lhs_str := g.decl_lhs_str(lhs_id)
				allocation := if shared_array_inner_type_text(raw_decl_type) != none {
					'array_new(sizeof(${c_elem}), ${init_len}, ${init_cap})'
				} else {
					g.array_allocation_expr(init_type, init_len, init_cap)
				}
				if lhs_is_defer_capture {
					g.writeln('${lhs_str} = ${allocation};')
				} else {
					g.writeln('${decl_prefix}Array ${lhs_str} = ${allocation};')
				}
				if init_val.len > 0 {
					g.writeln('for (int _ai = 0; _ai < ${lhs_str}.len; _ai++) ((${c_elem}*)${lhs_str}.data)[_ai] = ${init_val};')
				}
				if lhs.kind == .ident {
					// Assign (not cast-in-if-expr): `types.Type(smartcast_mut)` in an
					// if-expression arm is miscompiled by the bootstrap compiler and
					// boxes the value with a wrong sum tag.
					mut arr_type := types.Type(types.Array{
						elem_type: types.new_type_reference(types.Type(init_type))
					})
					if resolved_init_type is types.Array {
						arr_type = resolved_init_type
					}
					owner := g.tc.cur_scope.insert_with_owner_id(lhs.name_id(), lhs.value, arr_type)
					g.track_local_pointer_storage_decl(lhs, owner, arr_type, 'Array')
					g.declare_local_raw_type(owner, raw_decl_type)
				}
			}
		} else if init_type := g.fixed_array_zero_init_block_type(rhs) {
			g.gen_fixed_array_zero_init_decl(lhs_id, init_type, decl_prefix, lhs_is_defer_capture)
			if lhs.kind == .ident {
				owner := g.tc.cur_scope.insert_with_owner_id(lhs.name_id(), lhs.value, init_type)
				g.track_local_pointer_storage_decl(lhs, owner, init_type, '')
			}
		} else if init_type := g.fixed_array_init_block_type(rhs) {
			lhs_str := g.decl_lhs_str(lhs_id)
			if !lhs_is_defer_capture {
				c_elem, dims := g.fixed_array_decl_parts(init_type)
				g.writeln('${decl_prefix}${c_elem} ${lhs_str}${dims};')
			}
			g.gen_fixed_array_copy_from_node(lhs_str, rhs_id, init_type)
			if lhs.kind == .ident {
				owner := g.tc.cur_scope.insert_with_owner_id(lhs.name_id(), lhs.value, init_type)
				g.track_local_pointer_storage_decl(lhs, owner, init_type, '')
			}
		} else if rhs.kind == .map_init {
			mut v_type := g.tc.resolve_type(rhs_id)
			if v_type is types.Map {
				v_type = types.Type(g.refined_map_init_type(rhs, v_type))
			}
			c_typ := g.tc.c_type(v_type)
			if !lhs_is_defer_capture {
				g.write('${decl_prefix}${c_typ} ')
			}
			g.gen_decl_lhs(lhs_id)
			g.write(' = ')
			g.gen_expr_with_expected_type(rhs_id, v_type)
			g.writeln(';')
			if lhs.kind == .ident {
				owner := g.tc.cur_scope.insert_with_owner_id(lhs.name_id(), lhs.value, v_type)
				g.track_local_pointer_storage_decl(lhs, owner, v_type, c_typ)
			}
		} else {
			mut v_type := if rhs_fn_type := g.decl_rhs_fn_value_type(rhs_id) {
				rhs_fn_type
			} else if lhs.typ != 0 {
				decl_type := g.parse_node_type(&lhs)
				if decl_type is types.Unknown || decl_annotation_is_unusable(decl_type, lhs.typ)
					|| g.type_contains_generic_placeholder(decl_type)
					|| (codegen_generic_arg_is_unresolved(lhs.typ)
						&& (!g.type_name_known(lhs.typ)
							|| g.cur_fn_declares_generic_param_name(flat.source_type_name(lhs.typ)))) {
					rhs_type := g.decl_rhs_fallback_type(rhs_id, rhs)
					if rhs_type is types.Unknown {
						types.Type(decl_type)
					} else {
						rhs_type
					}
				} else {
					decl_type
				}
			} else if node.typ != 0 {
				decl_type := g.tc.parse_resolution_type(node.typ)
				if decl_type is types.Struct && decl_type.source_type_id() == cgen_array_source_type {
					*g.usable_expr_type(rhs_id)
				} else if sum_field_type := g.selector_sum_shared_field_type(rhs_id) {
					sum_field_type
				} else if decl_type is types.Unknown
					|| decl_annotation_is_unusable(decl_type, node.typ)
					|| g.type_contains_generic_placeholder(decl_type)
					|| codegen_generic_arg_is_unresolved(node.typ) {
					// An unresolvable annotation (e.g. a leftover generic type parameter such
					// as `T` inlined verbatim from a generic function body) parses to Unknown,
					// whose C type would degrade to `int`. Recover the concrete type from the
					// RHS expression, which still carries the specialized type.
					rhs_type := g.decl_rhs_fallback_type(rhs_id, rhs)
					if rhs_type is types.Unknown {
						types.Type(decl_type)
					} else {
						rhs_type
					}
				} else {
					decl_type
				}
			} else if rhs.kind == .if_expr {
				g.if_expr_type(rhs_id, &rhs)
			} else {
				*g.usable_expr_type(rhs_id)
			}
			// Generic rewriting can qualify the declaration type after the LHS was built.
			if node.typ != lhs.typ && flat.source_type_shape(node.typ).has(.dotted) {
				decl_type := g.tc.parse_canonical_type(node.typ)
				rhs_type := g.usable_expr_type(rhs_id)
				if decl_type !is types.Unknown && decl_type !is types.Void
					&& g.type_names_match(decl_type, rhs_type) {
					v_type = decl_type
				}
			}
			if rhs.kind == .call && flat.source_type_syntax(lhs.typ).paren_prefix() && flat.source_type_syntax(lhs.typ).tuple_contains_comma() {
				mut declared_ret := g.declared_call_return_type(rhs_id)
				if rhs.children_count > 0 {
					callee := g.a.node(g.a.child(&rhs, 0))
					if specialized_ret := g.specialized_selector_method_call_return_type(rhs, callee) {
						declared_ret = specialized_ret
					}
				}
				if declared_ret is types.MultiReturn {
					v_type = declared_ret
				}
			}
			if rhs.kind == .call && rhs.children_count > 0 {
				callee := g.a.node(g.a.child(&rhs, 0))
				if callee.kind == .selector {
					if ret := g.selector_fn_field_return_type(callee) {
						v_type = ret
					}
				}
			}
			if rhs.kind in [.call, .ident] {
				// Unwrapped results are copied from temporaries. Keep their concrete
				// module identity just as for a direct call's return type.
				mut rhs_type := *g.usable_expr_type(rhs_id)
				if rhs.kind == .ident && g.local_storage_is_mutable(rhs.value)
					&& unalias_type(v_type) !is types.Pointer {
					if value_type := g.local_indirect_value_type(rhs.value) {
						// Mutable value iteration borrows storage but copies the value.
						// Explicit reference iteration keeps the declared pointer type.
						rhs_type = value_type
					}
				}
				current_value := unalias_type(types.unwrap_pointer(v_type))
				rhs_value := unalias_type(types.unwrap_pointer(rhs_type))
				if current_value is types.Struct && rhs_value is types.Struct
					&& cgen_type_pointer_depth(v_type) == cgen_type_pointer_depth(rhs_type)
					&& flat.source_type_shape(rhs_value.source_type_id()).has(.dotted)
					&& flat.source_type_syntax(current_value.source_type_id()).unqualified() == flat.source_type_syntax(rhs_value.source_type_id()).unqualified() {
					v_type = rhs_type
				}
			}
			if rhs.kind == .cast_expr && rhs.source_value_id() != 0 {
				cast_type_id := g.canonical_import_alias_type_text_in_file(rhs.source_value_id(), g.node_source_file(&rhs))
				cast_type := g.canonical_import_alias_type_in_file(rhs.source_value_id(), g.node_source_file(&rhs))
				if cast_type is types.SumType
					|| !decl_annotation_is_unusable(cast_type, cast_type_id) {
					v_type = cast_type
				}
			}
			if rhs.kind == .call && rhs.children_count > 0
				&& g.call_callee_uses_specialized_generic_abi(g.a.child(&rhs, 0)) {
				call_type := g.declared_call_return_type(rhs_id)
				if call_type !is types.Unknown && call_type !is types.Void {
					// Comptime field expansion can leave a local annotation as the
					// unqualified source spelling (`&App`). The concrete generic call
					// already carries its declaring module (`&gg.App`) and is the ABI
					// authority for the generated declaration.
					v_type = call_type
				}
			}
			if rhs.kind == .struct_init
				&& (v_type is types.OptionType || v_type is types.ResultType) {
				rhs_type := g.usable_expr_type(rhs_id)
				if rhs_type !is types.OptionType && rhs_type !is types.ResultType
					&& rhs_type !is types.Unknown && rhs_type !is types.Void {
					v_type = rhs_type
				}
			}
			if rhs.kind == .struct_init && v_type is types.Struct && v_type.source_type_id() in [
				struct_init_option_source_type,
				cgen_legacy_result_source_type,
			] {
				rhs_type := g.usable_expr_type(rhs_id)
				if rhs_type is types.OptionType || rhs_type is types.ResultType {
					v_type = rhs_type
				}
			}
			if rhs.kind == .struct_init {
				init_name := g.struct_init_effective_type_name(rhs_id, rhs)
				if flat.source_type_shape(init_name).has(.pointer) {
					pointer_init_type := g.tc.parse_resolution_type(init_name)
					if pointer_init_type is types.Pointer {
						v_type = pointer_init_type
					}
				} else if flat.source_type_shape(init_name).has(.channel_type) {
					channel_type := g.tc.parse_resolution_type(init_name)
					if channel_type is types.Channel {
						v_type = channel_type
					}
				} else {
					resolved_init_type := g.tc.parse_resolution_type(init_name)
					if resolved_init_type is types.Struct || resolved_init_type is types.Alias {
						v_type = resolved_init_type
					}
				}
			}
			// A bare struct literal always creates a value. Pointer context can leak back
			// from a later `return &local` while specializing a generic function; keeping
			// that contextual pointer here would declare `local` as `T*` but initialize it
			// with a `T` compound literal.
			if rhs.kind == .struct_init && v_type is types.Pointer
				&& !flat.source_type_shape(g.struct_init_effective_type_name(rhs_id, rhs)).has(.pointer) {
				v_type = types.unwrap_all_pointers(v_type)
			}
			if rhs.kind == .lock_expr && v_type !is types.MultiReturn {
				lock_type := g.usable_expr_type(rhs_id)
				if lock_type !is types.Unknown && lock_type !is types.Void {
					v_type = lock_type
				}
			}
			if rhs.kind == .ident && g.local_storage_is_shared(rhs.value) {
				// Reading a shared parameter yields its inner value. A specialized generic
				// declaration can still carry `shared T` as its annotation; do not use the
				// wrapper-pointer ABI for the value copied out through `storage->val`.
				if inner := shared_inner_type_text(node.typ) {
					v_type = g.tc.parse_type(g.shared_qualify_type_text(inner, g.tc.cur_module))
				} else if shared_alias_ptr := g.decl_shared_alias_pointer_type(node, lhs, rhs) {
					v_type = shared_alias_ptr
				}
			} else if shared_alias_ptr := g.decl_shared_alias_pointer_type(node, lhs, rhs) {
				v_type = shared_alias_ptr
			}
			if rhs.kind == .prefix && rhs.op == .amp && rhs.children_count > 0
				&& v_type !is types.Pointer {
				v_type = types.Type(types.Pointer{
					base_type: g.usable_expr_type(g.a.child(&rhs, 0))
				})
			}
			if rhs.kind == .prefix && rhs.op == .amp && rhs.children_count > 0 {
				child_id := g.a.child(&rhs, 0)
				child := g.a.node(child_id)
				if child.kind == .struct_init {
					child_type := g.usable_expr_type(child_id)
					if child_type !is types.Unknown && child_type !is types.Void {
						v_type = types.Type(types.Pointer{
							base_type: types.new_type_reference(types.Type(types.unwrap_all_pointers(child_type)))
						})
					}
				}
			}
			if fixed := g.to_fixed_size_call_fixed_type(rhs_id) {
				v_type = types.Type(fixed)
			}
			if rhs.kind == .ident {
				if rhs.value.starts_with('${g.cur_fn_name}_') {
					if capture_type := g.global_type_for_ident(rhs.value) {
						v_type = capture_type
					}
				}
				mut should_infer_fn_value := node.typ == 0
				if node.typ != 0 {
					decl_type := g.tc.parse_resolution_type(node.typ)
					if decl_annotation_is_unusable(decl_type, node.typ) {
						should_infer_fn_value = true
					}
				}
				if !should_infer_fn_value {
					if _ := fn_type_from(v_type) {
						should_infer_fn_value = true
					}
				}
				// A parameter or local (`show := callback` with `callback fn (T) string`)
				// keeps its own type: a function of the same name has another one.
				if should_infer_fn_value && !g.selector_base_is_local_value(rhs.value)
					&& g.tc.type_alias_attribute_value(v_type.source_type_id(), 'callconv') == none {
					if fn_typ := g.fn_value_type_for_ident(rhs.value) {
						v_type = fn_typ
					}
				}
			}
			if fixed := array_fixed_type(v_type) {
				if g.fixed_array_decl_is_unusable(fixed) {
					rhs_type := g.decl_rhs_fallback_type(rhs_id, rhs)
					if rhs_type !is types.Unknown {
						v_type = rhs_type
					}
				}
			}
			if node.typ != 0 && !flat.source_type_shape(node.typ).has(.dotted) && v_type is types.Struct {
				rhs_type := g.usable_expr_type(rhs_id)
				if rhs_type is types.Struct && flat.source_type_shape(rhs_type.source_type_id()).has(.dotted)
					&& flat.source_type_syntax(rhs_type.source_type_id()).unqualified() == flat.source_type_syntax(v_type.source_type_id()).unqualified() {
					v_type = rhs_type
				}
			}
			v_type = g.optional_source_type_for_expr(rhs_id, v_type)
			v_type = g.preserve_specialized_alias_decl_type(rhs_id, rhs, v_type)
			if rhs.kind == .struct_init && v_type is types.Pointer
				&& !flat.source_type_shape(g.struct_init_effective_type_name(rhs_id, rhs)).has(.pointer) {
				v_type = types.unwrap_all_pointers(v_type)
			}
			if g.gen_large_heap_struct_decl(lhs_id, rhs_id, v_type, decl_prefix,
				lhs_is_defer_capture) {
				i += 2
				continue
			}
			if fixed := array_fixed_type(v_type) {
				lhs_str := g.decl_lhs_str(lhs_id)
				if !lhs_is_defer_capture {
					c_elem, dims := g.fixed_array_decl_parts(fixed)
					g.writeln('${decl_prefix}${c_elem} ${lhs_str}${dims};')
				}
				g.gen_fixed_array_copy_from_node(lhs_str, rhs_id, fixed)
				if lhs.kind == .ident {
					owner := g.tc.cur_scope.insert_with_owner_id(lhs.name_id(), lhs.value, v_type)
					g.track_local_pointer_storage_decl(lhs, owner, v_type, '')
				}
				i += 2
				continue
			}
			v_type = g.canonical_import_alias_type_for_node(v_type, &rhs)
			semantic_v_type := unalias_type(v_type)
			// Ownership replacement temporaries carry the destination type. Box before
			// the concrete payload type is lost, preserving the later drop and store.
			boxed_optional := if semantic_v_type is types.OptionType
				&& cgen_unalias_type(optional_result_wrapped_base(semantic_v_type)) is types.Interface {
				g.optional_interface_assignment_boxes_payload(semantic_v_type,
					optional_result_unalias_type(g.usable_expr_type(rhs_id)), rhs_id) or { '' }
			} else {
				''
			}
			ct0 := if rhs.kind == .struct_init
				&& flat.source_type_shape(g.struct_init_effective_type_name(rhs_id, rhs)).has(.channel_type) {
				'chan'
			} else if semantic_v_type is types.MultiReturn {
				g.value_c_type(v_type)
			} else if fn_ptr_decl_pointer_depth(v_type) > 0 {
				// Keep the encoded fn type until the declarator is split below. Resolving
				// `fn_ptr:void|void*` here would mistake the pointer suffix for a `void*`
				// parameter and turn `&fn_value` into a different function signature.
				g.tc.c_type(v_type)
			} else if v_type is types.SumType {
				g.tc.c_type(v_type)
			} else if rhs.kind == .struct_init {
				g.struct_init_decl_c_type(rhs_id, rhs, v_type)
			} else {
				g.value_c_type(v_type)
			}
			ct := if boxed_optional.len > 0 {
				g.optional_type_name(semantic_v_type)
			} else if semantic_v_type is types.OptionType || semantic_v_type is types.ResultType {
				g.optional_type_name_for_expr(rhs_id, semantic_v_type)
			} else {
				ct0
			}
			if align := g.tinyc_stack_value_alignment(v_type, ct) {
				if lhs.kind == .ident && !lhs_is_defer_capture && decl_prefix != 'static ' {
					lhs_str := g.decl_lhs_str(lhs_id)
					align_tmp := g.tmp_name()
					storage_tmp := g.tmp_name()
					value_tmp := g.tmp_name()
					g.write('${decl_prefix}${ct}* ${lhs_str} = ({ size_t ${align_tmp} = (size_t)(${align}); ')
					g.write('void* ${storage_tmp} = alloca(sizeof(${ct}) + ${align_tmp} - 1); ')
					g.write('${ct}* ${value_tmp} = (${ct}*)((((uintptr_t)${storage_tmp} + ${align_tmp} - 1) / ${align_tmp}) * ${align_tmp}); ')
					g.write('*${value_tmp} = ')
					g.gen_decl_init_expr(rhs_id, rhs, v_type, ct, true, boxed_optional)
					g.writeln('; ${value_tmp}; });')
					owner := g.tc.cur_scope.insert_with_owner_id(lhs.name_id(), lhs.value, v_type)
					g.track_local_pointer_storage_decl(lhs, owner, v_type, '${ct}*')
					g.declare_local_indirect_value_type(owner, v_type)
					g.declare_local_implicit_deref(owner, true)
					g.track_ierror_owned_pointer_decl(owner, rhs_id, v_type)
					g.track_local_pointer_alias_source(lhs, owner, rhs_id, v_type)
					g.track_local_fn_value_decl(lhs, owner, rhs)
					g.declare_local_raw_type(owner, g.decl_raw_type_text(node, lhs, rhs))
					i += 2
					continue
				}
			}
			if ct.starts_with('fn_ptr:') {
				fp_ct, fp_suffix := fn_ptr_decl_type_parts(v_type, ct)
				fp_name := g.resolve_fn_ptr_type(fp_ct)
				if !lhs_is_defer_capture {
					g.write('${decl_prefix}${fp_name}${fp_suffix} ')
				}
			} else if ct.starts_with('Array_fixed_') {
				if ret_fixed := g.decl_rhs_fixed_array_return_type(rhs_id) {
					lhs_str := g.decl_lhs_str(lhs_id)
					if !lhs_is_defer_capture {
						g.writeln('${decl_prefix}${ct} ${lhs_str};')
					}
					g.gen_fixed_array_copy_from_node(lhs_str, rhs_id, ret_fixed)
					if lhs.kind == .ident {
						owner := g.tc.cur_scope.insert_with_owner_id(lhs.name_id(), lhs.value, types.Type(ret_fixed))
						g.track_local_pointer_storage_decl(lhs, owner, types.Type(ret_fixed), '')
					}
					i += 2
					continue
				}
				if ct.ends_with('*') && !lhs_is_defer_capture {
					g.write('${decl_prefix}${ct} ')
				}
			} else {
				if !lhs_is_defer_capture {
					g.write('${decl_prefix}${ct} ')
				}
			}
			g.gen_decl_lhs(lhs_id)
			g.write(' = ')
			if decl_prefix == 'static ' {
				// The initializer of a C static is a constant expression: it cannot hold
				// the statements of a checked operation.
				old_static_c_initializer := g.static_c_initializer
				g.static_c_initializer = true
				g.gen_decl_init_expr(rhs_id, rhs, v_type, ct, !lhs_is_defer_capture, boxed_optional)
				g.static_c_initializer = old_static_c_initializer
			} else {
				g.gen_decl_init_expr(rhs_id, rhs, v_type, ct, !lhs_is_defer_capture, boxed_optional)
			}
			g.writeln(';')
			if lhs.kind == .ident && lhs.value == '_' {
				g.gen_autofree_discard_decl_drop(lhs_id, rhs_id, v_type)
			}
			if lhs.kind == .ident {
				owner := g.tc.cur_scope.insert_with_owner_id(lhs.name_id(), lhs.value, v_type)
				g.track_local_pointer_storage_decl(lhs, owner, v_type, ct)
				g.track_ierror_owned_pointer_decl(owner, rhs_id, v_type)
				g.track_local_pointer_alias_source(lhs, owner, rhs_id, v_type)
				g.track_local_fn_value_decl(lhs, owner, rhs)
				g.declare_local_raw_type(owner, g.decl_raw_type_text(node, lhs, rhs))
			}
		}
		i += 2
	}
}

fn (g &FlatGen) decl_shared_alias_pointer_type(node flat.Node, lhs flat.Node, rhs flat.Node) ?types.Type {
	if shared_alias_ptr := g.shared_alias_pointer_type_from_text(lhs.typ) {
		return shared_alias_ptr
	}
	if shared_alias_ptr := g.shared_alias_pointer_type_from_text(node.typ) {
		return shared_alias_ptr
	}
	if rhs.kind in [.cast_expr, .as_expr] && rhs.source_value_id() != 0 {
		if shared_alias_ptr := g.shared_alias_pointer_type_from_text(rhs.source_value_id()) {
			return shared_alias_ptr
		}
	}
	return none
}

fn (mut g FlatGen) gen_shared_local_decl(lhs_id flat.NodeId, rhs_id flat.NodeId, inner_type types.Type, decl_prefix string, lhs_is_defer_capture bool) {
	lhs := g.a.nodes[int(lhs_id)]
	value_type := shared_local_value_type(inner_type)
	inner := g.shared_qualify_type_text(value_type.source_type_id(), g.tc.cur_module)
	mut wrapper := g.shared_wrapper_c_name(inner)
	if wrapper !in g.shared_type_names {
		short_inner := flat.source_type_syntax(inner).unqualified()
		mut matching_wrapper := ''
		mut ambiguous := false
		for candidate, info in g.shared_type_names {
			if flat.source_type_syntax(info.inner).unqualified() != short_inner {
				continue
			}
			if matching_wrapper.len > 0 {
				ambiguous = true
				break
			}
			matching_wrapper = candidate
		}
		if !ambiguous && matching_wrapper.len > 0 {
			wrapper = matching_wrapper
		}
	}
	if storage_expr := g.shared_arg_storage_c_expr(rhs_id) {
		if !lhs_is_defer_capture {
			g.write('${decl_prefix}${wrapper}* ')
		}
		g.gen_decl_lhs(lhs_id)
		g.writeln(' = ${storage_expr};')
		if lhs.kind == .ident {
			owner := g.tc.cur_scope.insert_with_owner_id(lhs.name_id(), lhs.value, value_type)
			g.track_local_pointer_storage_decl(lhs, owner, value_type, '${wrapper}*')
			g.declare_local_shared_storage(owner, true)
		}
		return
	}
	if !lhs_is_defer_capture {
		g.write('${decl_prefix}${wrapper}* ')
	}
	if fixed := array_fixed_type(value_type) {
		lhs_str := g.decl_lhs_str(lhs_id)
		g.gen_decl_lhs(lhs_id)
		g.writeln(' = (${wrapper}*)__dup${wrapper}(&(${wrapper}){.mtx = {0}}, sizeof(${wrapper}));')
		src := g.fixed_array_copy_source_string(rhs_id, types.Type(fixed))
		g.writeln('memmove(${lhs_str}->val, ${src}, sizeof(${lhs_str}->val));')
		if lhs.kind == .ident {
			owner := g.tc.cur_scope.insert_with_owner_id(lhs.name_id(), lhs.value, value_type)
			g.track_local_pointer_storage_decl(lhs, owner, value_type, '${wrapper}*')
			g.declare_local_shared_storage(owner, true)
		}
		return
	}
	g.gen_decl_lhs(lhs_id)
	g.write(' = (${wrapper}*)__dup${wrapper}(&(${wrapper}){.mtx = {0}, .val = ')
	if inner_type is types.Pointer {
		if g.a.nodes[int(rhs_id)].kind == .ident {
			g.write('*')
			g.gen_expr_with_expected_type(rhs_id, inner_type)
		} else {
			g.write('*(')
			g.gen_expr_with_expected_type(rhs_id, inner_type)
			g.write(')')
		}
	} else {
		g.gen_expr_with_expected_type(rhs_id, value_type)
	}
	g.writeln('}, sizeof(${wrapper}));')
	if lhs.kind == .ident {
		owner := g.tc.cur_scope.insert_with_owner_id(lhs.name_id(), lhs.value, value_type)
		g.track_local_pointer_storage_decl(lhs, owner, value_type, '${wrapper}*')
		g.declare_local_shared_storage(owner, true)
	}
}

fn (mut g FlatGen) gen_shared_local_alias_decl(lhs_id flat.NodeId, rhs_id flat.NodeId, raw_typ_id u32, decl_prefix string, lhs_is_defer_capture bool) bool {
	inner_text := shared_inner_type_text(raw_typ_id) or { return false }
	value_type := g.tc.parse_type(inner_text)
	if value_type is types.Unknown || value_type is types.Void {
		return false
	}
	lhs := g.a.nodes[int(lhs_id)]
	inner := g.shared_qualify_type_text(value_type.source_type_id(), g.tc.cur_module)
	wrapper := g.shared_wrapper_c_name(inner)
	if !lhs_is_defer_capture {
		g.write('${decl_prefix}${wrapper}* ')
	}
	g.gen_decl_lhs(lhs_id)
	g.write(' = ')
	if !g.gen_shared_storage_expr(rhs_id) {
		g.gen_expr(rhs_id)
	}
	g.writeln(';')
	if lhs.kind == .ident {
		owner := g.tc.cur_scope.insert_with_owner_id(lhs.name_id(), lhs.value, value_type)
		g.track_local_pointer_storage_decl(lhs, owner, value_type, '${wrapper}*')
		g.declare_local_shared_storage(owner, true)
	}
	return true
}

fn (g &FlatGen) decl_raw_type_text(node flat.Node, lhs flat.Node, rhs flat.Node) u32 {
	mut candidates := []u32{cap: 5}
	candidates << lhs.typ
	candidates << node.typ
	candidates << rhs.typ
	if rhs.kind == .array_init && rhs.source_value_id() != 0 {
		candidates << flat.source_type_id('[]${rhs.value_text()}')
	}
	for candidate in candidates {
		if _ := shared_array_inner_type_text(candidate) {
			return candidate
		}
	}
	return 0
}

fn (mut g FlatGen) decl_rhs_fixed_array_return_type(rhs_id flat.NodeId) ?types.ArrayFixed {
	ret_type := g.declared_call_return_type(rhs_id)
	return array_fixed_type(ret_type)
}

fn (mut g FlatGen) track_ierror_stack_pointer_alias(lhs flat.Node, rhs flat.Node) {
	if lhs.kind != .ident || lhs.value.len == 0 {
		return
	}
	needs_copy := g.ierror_pointer_payload_expr_needs_heap_copy(rhs)
	g.declare_ierror_pointer_alias(lhs.value, needs_copy)
}

fn (mut g FlatGen) track_ierror_owned_pointer_decl(owner types.ScopeBindingOwner, rhs_id flat.NodeId, typ types.Type) {
	g.declare_ierror_owned_pointer(owner, typ is types.Pointer
		&& g.pointer_variant_expr_creates_owned_value(rhs_id))
}

fn (mut g FlatGen) track_local_pointer_storage_decl(lhs flat.Node, owner types.ScopeBindingOwner, typ types.Type, c_type string) {
	if lhs.kind != .ident || lhs.value.len == 0 || lhs.value == '_' {
		return
	}
	key := owner.storage_key()
	if key.len == 0 {
		return
	}
	// Record all declaration facts under one key; deleting from an empty map is a no-op.
	if g.local_name_needs_global_suffix(lhs.value) {
		g.shadowed_global_locals[key] = true
	}
	if c_type.len > 0 {
		g.local_c_type_by_owner.set_id(key, flat.source_type_id(c_type))
	} else if g.local_c_type_by_owner.ids.len > 0 {
		g.local_c_type_by_owner.delete(key)
	}
	if g.current_decl_is_mut || lhs.is_mut {
		g.local_mutable_by_owner[key] = true
	} else if g.local_mutable_by_owner.len > 0 {
		g.local_mutable_by_owner.delete(key)
	}
	if typ is types.Pointer || c_type_is_pointer_storage(c_type) {
		g.local_pointer_storage_by_owner[key] = true
	} else if g.local_pointer_storage_by_owner.len > 0 {
		g.local_pointer_storage_by_owner.delete(key)
	}
}

fn (mut g FlatGen) track_local_fn_value_decl(lhs flat.Node, owner types.ScopeBindingOwner, rhs flat.Node) {
	if lhs.kind != .ident || lhs.value.len == 0 || lhs.value == '_' {
		return
	}
	if c_name := g.runtime_closure_lifted_c_name_in(&rhs) {
		g.declare_local_fn_value_c_name(owner, c_name)
	} else {
		g.declare_local_fn_value_c_name(owner, '')
	}
}

fn (g &FlatGen) runtime_closure_lifted_c_name(node flat.Node) ?string {
	return g.runtime_closure_lifted_c_name_in(&node)
}

// runtime_closure_lifted_c_name_in walks the tree in place: every declaration
// asks this about its whole initializer.
fn (g &FlatGen) runtime_closure_lifted_c_name_in(node &flat.Node) ?string {
	if node.kind == .ident {
		if node.value.len >= 10 && node.value.contains('__anon_fn_') {
			return g.cname(node.value)
		}
	}
	for i in 0 .. node.children_count {
		if c_name := g.runtime_closure_lifted_c_name_in(g.a.node(g.a.child(node, i))) {
			return c_name
		}
	}
	return none
}

fn c_type_is_pointer_storage(c_type string) bool {
	clean := trimmed_space(c_type)
	return clean.len > 0 && !clean.starts_with('fn_ptr:') && clean.ends_with('*')
}

fn fn_ptr_decl_type_parts(typ types.Type, c_type string) (string, string) {
	pointer_depth := fn_ptr_decl_pointer_depth(typ)
	mut clean := trimmed_space(c_type)
	mut suffix := ''
	for _ in 0 .. pointer_depth {
		if !clean.ends_with('*') {
			break
		}
		clean = clean[..clean.len - 1].trim_space()
		suffix += '*'
	}
	return clean, suffix
}

fn fn_ptr_decl_pointer_depth(typ types.Type) int {
	mut cur := typ
	mut depth := 0
	for {
		if cur is types.Alias {
			cur = cur.base_type
			continue
		}
		if cur is types.Pointer && fn_type_from(cur.base_type) != none {
			depth++
			cur = cur.base_type
			continue
		}
		break
	}
	return depth
}

fn (mut g FlatGen) track_ierror_stack_pointer_alias_assign(lhs flat.Node, rhs flat.Node) {
	if lhs.kind != .ident || lhs.value.len == 0 {
		return
	}
	g.assign_ierror_pointer_alias(lhs.value, g.ierror_pointer_payload_expr_needs_heap_copy(rhs))
}

fn (mut g FlatGen) track_local_pointer_alias_assign(lhs flat.Node, rhs_id flat.NodeId) {
	if lhs.kind != .ident || lhs.value.len == 0 || lhs.value == '_' {
		return
	}
	owner := g.local_storage_owner(lhs.value) or { return }
	lhs_type := g.local_ident_type(lhs.value) or {
		g.clear_local_pointer_alias_source_for_assignment(owner)
		return
	}
	ptr := match lhs_type {
		types.Pointer {
			lhs_type
		}
		else {
			g.clear_local_pointer_alias_source_for_assignment(owner)
			return
		}
	}

	source := g.pointer_alias_stack_source(rhs_id, ptr.base_type) or {
		g.clear_local_pointer_alias_source_for_assignment(owner)
		return
	}
	g.merge_local_pointer_alias_source_for_assignment(owner, source)
}

fn (mut g FlatGen) track_ierror_array_push_call_alias(node flat.Node) {
	if node.kind != .call || node.children_count < 3 {
		return
	}
	target := g.call_target_name(g.a.child(&node, 0))
	if target !in ['array_push', 'array__push'] {
		return
	}
	array_arg := g.a.nodes[int(g.a.child(&node, 1))]
	array_name := g.ierror_pointer_alias_name_from_addr(array_arg) or { return }
	value_arg := g.a.nodes[int(g.a.child(&node, 2))]
	needs_copy := g.ierror_array_push_value_needs_copy(value_arg)
	if needs_copy {
		g.assign_ierror_pointer_alias(array_name, true)
	}
}

fn (g &FlatGen) ierror_array_push_value_needs_copy(node flat.Node) bool {
	clean := g.ierror_pointer_payload_unwrapped_node(node)
	if clean.kind == .prefix && clean.op == .amp && clean.children_count > 0 {
		child := g.ierror_pointer_payload_unwrapped_node(g.a.nodes[int(g.a.child(&clean, 0))])
		if child.kind == .ident && g.ierror_pointer_alias_needs_copy(child.value) {
			return true
		}
	}
	return g.ierror_pointer_payload_expr_needs_heap_copy(clean)
}

fn (g &FlatGen) selector_sum_shared_field_type(id flat.NodeId) ?types.Type {
	if int(id) < 0 || int(id) >= g.a.nodes.len {
		return none
	}
	node := g.a.nodes[int(id)]
	if node.kind != .selector || node.children_count == 0 {
		return none
	}
	base_type0 := g.usable_expr_type(g.a.child(&node, 0))
	return g.sum_shared_field_type(base_type0, node.value)
}

fn (g &FlatGen) decl_rhs_fallback_type(rhs_id flat.NodeId, rhs flat.Node) types.Type {
	if rhs.kind == .index && rhs.value.len > 0 {
		index_type_id := rhs.source_value_id()
		index_type := g.tc.parse_type(index_type_id)
		if !decl_annotation_is_unusable(index_type, index_type_id) {
			return *index_type
		}
	}
	if alias_type := g.index_rhs_alias_elem_type(rhs) {
		return alias_type
	}
	if rhs.typ != 0 {
		rhs_type := g.parse_node_type(&rhs)
		if !decl_annotation_is_unusable(rhs_type, rhs.typ)
			&& !codegen_generic_arg_is_unresolved(rhs.typ) {
			return rhs_type
		}
	}
	if rhs.kind == .index && rhs.children_count > 0 {
		base_type := types.unwrap_pointer(g.usable_expr_type(g.a.child(&rhs, 0)))
		if base_type is types.Array {
			return *base_type.elem_type
		}
		if base_type is types.ArrayFixed {
			return *base_type.elem_type
		}
		if base_type is types.Map {
			return *base_type.value_type
		}
	}
	return *g.usable_expr_type(rhs_id)
}

fn (g &FlatGen) index_rhs_alias_elem_type(rhs flat.Node) ?types.Type {
	if rhs.kind != .index || rhs.children_count == 0 {
		return none
	}
	base_type := types.unwrap_pointer(g.usable_expr_type(g.a.child(&rhs, 0)))
	if arr := array_like_type(base_type) {
		if arr.elem_type is types.Alias {
			return arr.elem_type
		}
	}
	if base_type is types.Map {
		if base_type.value_type is types.Alias {
			return base_type.value_type
		}
	}
	return none
}

fn (g &FlatGen) preserve_specialized_alias_decl_type(rhs_id flat.NodeId, rhs flat.Node, v_type types.Type) types.Type {
	if v_type is types.Alias
		|| (!g.cur_fn_is_specialized && !g.name_uses_specialized_generic_abi(g.cur_fn_name)) {
		return v_type
	}
	rhs_type := g.decl_rhs_fallback_type(rhs_id, rhs)
	if rhs_type is types.Alias && g.alias_base_matches_type(rhs_type, v_type) {
		return rhs_type
	}
	return v_type
}

fn (g &FlatGen) struct_init_decl_type_is_bare_generic_instance(rhs flat.Node, v_type &types.Type) bool {
	if rhs.kind != .struct_init || flat.source_type_shape(rhs.source_value_id()).has(.bracketed) {
		return false
	}
	type_id := v_type.source_type_id()
	if !flat.source_type_shape(type_id).has(.bracketed) {
		return false
	}
	return flat.source_type_syntax(rhs.source_value_id()).unqualified() == flat.source_type_syntax(flat.source_type_syntax(type_id).generic_base()).unqualified()
}

fn (mut g FlatGen) struct_init_decl_c_type(rhs_id flat.NodeId, rhs flat.Node, v_type types.Type) string {
	if flat.source_type_shape(g.struct_init_effective_type_name(rhs_id, rhs)).has(.pointer) && v_type is types.Pointer {
		return g.value_c_type(v_type)
	}
	clean := g.value_unalias_type(types.unwrap_all_pointers(v_type))
	if clean is types.Struct {
		if ct := g.concrete_generic_struct_init_ct(clean.source_type_id()) {
			return ct
		}
		return g.struct_init_value_c_type(clean)
	}
	if clean is types.Enum || clean is types.Primitive || clean is types.String {
		return g.value_c_type(clean)
	}
	if g.struct_init_decl_type_is_bare_generic_instance(rhs, v_type) {
		return g.struct_init_value_c_type(v_type)
	}
	if ct := g.generic_struct_init_instance_ct_for_node(rhs) {
		return ct
	}
	return g.struct_init_c_type_name(rhs.source_value_id())
}

fn (g &FlatGen) alias_base_matches_type(alias_type types.Alias, typ &types.Type) bool {
	base := types.unwrap_pointer(alias_type.base_type)
	clean := types.unwrap_pointer(typ)
	if g.type_names_match(base, clean) {
		return true
	}
	return g.tc.c_type(base) == g.tc.c_type(clean)
}

// usable_ident_annotation_type returns the parsed annotation `type_id` of an
// identifier when it can stand for the identifier's type: not a `shared`
// spelling (which parses without the pointer its local is stored as), usable as
// a declaration type and free of generic placeholders. The answer depends on the
// spelling and the body's module and file, so it is kept with the other
// name-keyed body memo entries; a `typeof` spelling depends on local bindings
// and is never kept.
@[direct_array_access]
fn (g &FlatGen) usable_ident_annotation_type(type_id u32) ?&types.Type {
	mut memo := unsafe { g.body_context_type_memo() }
	if isnil(memo) || memo.ident_ann_gens.len == 0 || g.placeholder_check_forced
		|| flat.source_type_shape(type_id).has(.typeof_expr) {
		return g.usable_ident_annotation_type_uncached(type_id)
	}
	slot := int(type_id & u32(body_ident_annotation_slots - 1))
	if memo.ident_ann_gens[slot] == memo.name_generation && memo.ident_ann_ids[slot] == type_id {
		value := memo.ident_ann_values[slot]
		if isnil(value) {
			return none
		}
		return value
	}
	annotated := g.usable_ident_annotation_type_uncached(type_id) or {
		memo.ident_ann_ids[slot] = type_id
		memo.ident_ann_gens[slot] = memo.name_generation
		memo.ident_ann_values[slot] = unsafe { nil }
		return none
	}
	memo.ident_ann_ids[slot] = type_id
	memo.ident_ann_gens[slot] = memo.name_generation
	memo.ident_ann_values[slot] = annotated
	return annotated
}

fn (g &FlatGen) usable_ident_annotation_type_uncached(type_id u32) ?&types.Type {
	if flat.source_type_shape(flat.source_type_syntax(type_id).trimmed()).has(.shared_type) {
		return none
	}
	annotated := g.parse_annotation_type_reference(type_id)
	if !decl_annotation_is_unusable(annotated, type_id)
		&& !g.type_contains_generic_placeholder(annotated) {
		return annotated
	}
	return none
}

// usable_struct_field_type_reference is usable_struct_field_type with its result
// interned; the body memo keeps the reference beside the type.
@[direct_array_access]
fn (g &FlatGen) usable_struct_field_type_reference(type_name_id u32, field_name string) ?&types.Type {
	mut memo := unsafe { g.body_context_type_memo() }
	if isnil(memo) || memo.field_queries.len == 0 {
		typ := g.usable_struct_field_type_uncached(type_name_id, field_name) or { return none }
		return g.tc.intern_type_reference(typ)
	}
	slot := body_owner_member_slot(type_name_id, field_name, body_field_type_query_slots)
	// The masked slot is in bounds; borrow the entry without copying its type.
	mut entry := unsafe { &memo.field_queries[slot] }
	if entry.generation == memo.name_generation && entry.type_id == type_name_id
		&& entry.field == field_name {
		if !entry.found {
			return none
		}
		if isnil(entry.canonical) {
			entry.canonical = g.tc.intern_type_reference(entry.value)
		}
		return entry.canonical
	}
	if typ := g.usable_struct_field_type_uncached(type_name_id, field_name) {
		canonical := g.tc.intern_type_reference(typ)
		memo.field_queries[slot] = BodyFieldTypeQuery{
			type_id:    type_name_id
			generation: memo.name_generation
			found:      true
			field:      field_name
			value:      typ
			canonical:  canonical
		}
		return canonical
	}
	memo.field_queries[slot] = BodyFieldTypeQuery{
		type_id:    type_name_id
		generation: memo.name_generation
		field:      field_name
	}
	return none
}

@[direct_array_access]
fn (g &FlatGen) usable_struct_field_type(type_name_id u32, field_name string) ?types.Type {
	mut memo := unsafe { g.body_context_type_memo() }
	if isnil(memo) || memo.field_queries.len == 0 {
		return g.usable_struct_field_type_uncached(type_name_id, field_name)
	}
	slot := body_owner_member_slot(type_name_id, field_name, body_field_type_query_slots)
	// The masked slot is in bounds; borrow the entry without copying its type.
	entry := unsafe { &memo.field_queries[slot] }
	if entry.generation == memo.name_generation && entry.type_id == type_name_id
		&& entry.field == field_name {
		if entry.found {
			return entry.value
		}
		return none
	}
	if typ := g.usable_struct_field_type_uncached(type_name_id, field_name) {
		memo.field_queries[slot] = BodyFieldTypeQuery{
			type_id:    type_name_id
			generation: memo.name_generation
			found:      true
			field:      field_name
			value:      typ
		}
		return typ
	}
	memo.field_queries[slot] = BodyFieldTypeQuery{
		type_id:    type_name_id
		generation: memo.name_generation
		field:      field_name
	}
	return none
}

fn (g &FlatGen) usable_struct_field_type_uncached(type_name_id u32, field_name string) ?types.Type {
	if checker_typ := g.checker_struct_field_type(type_name_id, field_name) {
		return g.usable_resolved_sum_type(checker_typ)
	}
	if field_typ := g.struct_field_type(type_name_id, field_name) {
		return g.usable_resolved_sum_type(field_typ)
	}
	return none
}

fn (g &FlatGen) usable_resolved_sum_type(typ types.Type) types.Type {
	if typ is types.Struct {
		sum_name := if flat.source_type_shape(typ.source_type_id()).has(.dotted) {
			typ.source_type_id()
		} else {
			g.resolve_sum_name(typ.source_type_id())
		}
		if g.tc.sum_types.contains(sum_name) {
			return types.Type(types.SumType{
				name_id: sum_name
			})
		}
	}
	return typ
}

fn (g &FlatGen) checker_struct_field_type(type_name_id u32, field_name string) ?types.Type {
	// Candidate owners are tried in order; most fields resolve on the first one,
	// so the declaration and qualified-name lookups run only when it misses.
	if type_name_id != 0 {
		if typ := g.checker_owner_field_type(type_name_id, field_name) {
			return typ
		}
	}
	if info := g.find_struct_decl(type_name_id) {
		if info.full_name != type_name_id || type_name_id == 0 {
			if typ := g.checker_owner_field_type(info.full_name, field_name) {
				return typ
			}
		}
	}
	if flat.source_type_shape(type_name_id).has(.dotted) {
		syntax := flat.source_type_syntax(type_name_id)
		short_id := syntax.unqualified()
		// The last dot of `mod.Box[main.Doc]` is inside its arguments. The rest,
		// `Doc]`, names no owner, but can match another specialization's suffix.
		if syntax.application_valid() && !flat.source_type_syntax(short_id).application_valid() {
			return none
		}
		return g.checker_owner_field_type(short_id, field_name)
	}
	qname := g.tc.qualify_type_name(type_name_id)
	if qname != type_name_id {
		return g.checker_owner_field_type(qname, field_name)
	}
	return none
}

fn (g &FlatGen) checker_owner_field_type(owner_id u32, field_name string) ?types.Type {
	raw_source_id := g.tc.struct_field_type_name(owner_id, field_name) or { return none }
	typ := g.tc.parse_type(raw_source_id)
	if typ !is types.Unknown && typ !is types.Void {
		return *typ
	}
	return none
}

fn field_type_needs_checker_authority(raw string) bool {
	return flat.source_type_syntax(flat.source_type_id(raw)).cgen_decl_authority()
}

fn (mut g FlatGen) fixed_array_decl_is_unusable(typ types.ArrayFixed) bool {
	c_elem, _ := g.fixed_array_decl_parts(typ)
	return c_elem == 'void'
}

fn decl_annotation_is_unusable(typ &types.Type, raw_id u32) bool {
	if typ is types.ArrayFixed && fixed_array_contains_void(typ) {
		return true
	}
	return flat.source_type_syntax(raw_id).cgen_decl_unusable()
}

fn decl_annotation_text_is_unusable(raw string) bool {
	return flat.source_type_syntax(flat.source_type_id(raw)).cgen_decl_unusable()
}

fn fixed_array_contains_void(typ &types.Type) bool {
	if typ is types.ArrayFixed {
		return fixed_array_contains_void(typ.elem_type)
	}
	return typ is types.Void
}

fn (mut g FlatGen) gen_fixed_array_zero_init_decl(lhs_id flat.NodeId, init_type types.ArrayFixed, decl_prefix string, lhs_is_defer_capture bool) {
	c_elem, dims := g.fixed_array_decl_parts(init_type)
	lhs_str := g.decl_lhs_str(lhs_id)
	if g.fixed_array_len_is_zero(init_type) {
		if !lhs_is_defer_capture {
			g.writeln('${decl_prefix}${c_elem} ${lhs_str}${dims};')
		}
	} else if lhs_is_defer_capture {
		init := g.empty_fixed_array_initializer_string(init_type)
		source := g.cpp_copy_source('(${c_elem}${dims})${init}')
		g.writeln('memmove(${lhs_str}, ${source}, sizeof(${lhs_str}));')
	} else {
		init := g.empty_fixed_array_initializer_string(init_type)
		g.writeln('${decl_prefix}${c_elem} ${lhs_str}${dims} = ${init};')
	}
}

fn (mut g FlatGen) empty_fixed_array_initializer_string(fixed types.ArrayFixed) string {
	mut builder := strings.new_builder(64)
	g.write_empty_fixed_array_initializer(mut builder, fixed)
	result := builder.str()
	unsafe { builder.free() }
	return result
}

fn (mut g FlatGen) fixed_array_zero_init_block_type(node flat.Node) ?types.ArrayFixed {
	if node.kind != .block || node.children_count != 1 {
		return none
	}
	stmt_id := g.a.child(&node, 0)
	if int(stmt_id) < 0 {
		return none
	}
	stmt := g.a.nodes[int(stmt_id)]
	expr_id := if stmt.kind == .expr_stmt && stmt.children_count == 1 {
		g.a.child(&stmt, 0)
	} else {
		stmt_id
	}
	if int(expr_id) < 0 {
		return none
	}
	expr := g.a.nodes[int(expr_id)]
	if expr.kind != .array_init || expr.children_count != 0 {
		return none
	}
	typ := g.tc.parse_type(expr.source_value_id())
	if typ is types.ArrayFixed {
		return typ
	}
	return none
}

fn (mut g FlatGen) fixed_array_init_block_type(node flat.Node) ?types.ArrayFixed {
	if node.kind != .block || node.children_count != 1 {
		return none
	}
	stmt_id := g.a.child(&node, 0)
	if int(stmt_id) < 0 {
		return none
	}
	stmt := g.a.nodes[int(stmt_id)]
	expr_id := if stmt.kind == .expr_stmt && stmt.children_count == 1 {
		g.a.child(&stmt, 0)
	} else {
		stmt_id
	}
	if int(expr_id) < 0 {
		return none
	}
	expr := g.a.nodes[int(expr_id)]
	if expr.kind != .array_init {
		return none
	}
	typ := g.tc.parse_type(expr.source_value_id())
	if typ is types.ArrayFixed {
		return typ
	}
	return none
}

// gen_decl_init_expr emits decl init expr output for c.
fn (mut g FlatGen) gen_decl_init_expr(rhs_id flat.NodeId, rhs flat.Node, v_type types.Type, c_type string, is_declaration bool, boxed_optional string) {
	if boxed_optional.len > 0 {
		g.write(boxed_optional)
		return
	}
	if rhs.kind == .int_literal && rhs.value == '0' && v_type !is types.OptionType
		&& v_type !is types.ResultType && g.is_aggregate_zero_init_type(v_type, c_type) {
		if is_declaration {
			g.write('{0}')
		} else {
			g.write('(${c_type}){0}')
		}
		return
	}
	if v_type is types.Pointer && rhs.kind == .ident && g.local_storage_is_shared(rhs.value) {
		g.write('&(${g.shared_storage_ident_c_name(rhs.value)}->val)')
		return
	}
	if v_type is types.Pointer && rhs.kind == .ident && !g.local_storage_is_pointer(rhs.value) {
		if local_type := g.local_ident_type(rhs.value) {
			if local_type !is types.Pointer
				&& g.type_names_match(unalias_type(local_type), unalias_type(v_type.base_type)) {
				expr := g.expr_to_string(rhs_id)
				if trimmed_space(expr).starts_with('&') {
					g.write(expr)
				} else {
					g.write('&${expr}')
				}
				return
			}
		}
	}
	if v_type is types.Pointer {
		if unalias_type(v_type.base_type).source_type_id() == flat.source_type_u8 {
			rhs_type := g.usable_expr_type(rhs_id)
			if g.fixed_array_address_to_byte_pointer_expr_compatible(rhs_id, v_type, rhs_type) {
				g.gen_fixed_array_address_to_byte_pointer_expr(rhs_id, v_type)
				return
			}
		}
	}
	g.gen_expr_with_expected_type(rhs_id, v_type)
}

// gen_multi_return_decl emits multi return decl output for c.
fn (g &FlatGen) multi_return_types_have_fixed_array(ret_types []types.Type) bool {
	for typ in ret_types {
		if _ := array_fixed_type(typ) {
			return true
		}
	}
	return false
}

fn (mut g FlatGen) gen_multi_return_temp(ct string, ret_types []types.Type, node flat.Node) string {
	tmp := g.tmp_name()
	g.writeln('${ct} ${tmp};')
	for i in 0 .. node.children_count {
		field := '${tmp}.arg${i}'
		child_id := g.a.child(&node, i)
		if i < ret_types.len {
			if fixed := array_fixed_type(ret_types[i]) {
				g.gen_fixed_array_copy_from_node(field, child_id, fixed)
				continue
			}
			g.write('${field} = ')
			if !g.gen_heap_local_address_expr(child_id, ret_types[i])
				&& !g.gen_bare_value_pointer_return_expr(child_id, ret_types[i])
				&& !g.gen_pointer_value_return_expr(child_id, ret_types[i]) {
				g.gen_expr_with_expected_type(child_id, ret_types[i])
			}
			g.writeln(';')
			continue
		}
		g.write('${field} = ')
		g.gen_expr(child_id)
		g.writeln(';')
	}
	return tmp
}

fn (mut g FlatGen) gen_multi_return_temp_return(ct string, ret_types []types.Type, node flat.Node) {
	tmp := g.gen_multi_return_temp(ct, ret_types, node)
	g.writeln('return ${tmp};')
}

fn (mut g FlatGen) gen_fixed_array_copy_from_node(dst string, rhs_id flat.NodeId, fixed types.ArrayFixed) {
	g.write('memmove(${dst}, ')
	g.gen_fixed_array_copy_data_arg(rhs_id, fixed)
	g.writeln(', sizeof(${dst}));')
}

fn (mut g FlatGen) gen_multi_return_decl(node flat.Node) {
	rhs_id := g.a.child(&node, 1)
	rhs_multi := g.multi_return_expr_type_for_lhs_count(rhs_id, node.children_count - 1) or {
		return
	}
	rhs_type := types.Type(rhs_multi)
	ct := g.value_c_type(rhs_type)
	tmp := g.tmp_name()
	if or_rhs := g.unwrap_or_expr_node(rhs_id) {
		g.gen_multi_return_or_rhs(or_rhs, rhs_multi, ct, tmp)
	} else {
		g.write('${ct} ${tmp} = ')
		g.gen_expr_with_expected_type(rhs_id, rhs_type)
		g.writeln(';')
	}
	num_lhs := node.children_count - 1
	multi_types := rhs_multi.types.clone()
	for j in 0 .. num_lhs {
		lhs_idx := if j == 0 { 0 } else { j + 1 }
		lhs_id := g.a.child(&node, lhs_idx)
		lhs := g.a.nodes[int(lhs_id)]
		if lhs.kind == .ident && lhs.value == '_' {
			continue
		}
		field_type := if j < multi_types.len {
			g.value_c_type(multi_types[j])
		} else {
			'int'
		}
		lhs_name := g.local_decl_cname(lhs.value)
		if j < multi_types.len {
			if fixed := array_fixed_type(multi_types[j]) {
				c_elem, dims := g.fixed_array_decl_parts(fixed)
				g.writeln('${c_elem} ${lhs_name}${dims};')
				g.writeln('memmove(${lhs_name}, ${tmp}.arg${j}, sizeof(${lhs_name}));')
				if lhs.kind == .ident {
					owner := g.tc.cur_scope.insert_with_owner_id(lhs.name_id(), lhs.value, multi_types[j])
					g.track_local_pointer_storage_decl(lhs, owner, multi_types[j], '')
				}
				continue
			}
		}
		g.writeln('${field_type} ${lhs_name} = ${tmp}.arg${j};')
		if lhs.kind == .ident {
			inner := if j < multi_types.len {
				multi_types[j]
			} else {
				types.Type(types.int_)
			}
			owner := g.tc.cur_scope.insert_with_owner_id(lhs.name_id(), lhs.value, inner)
			g.track_local_pointer_storage_decl(lhs, owner, inner, field_type)
		}
	}
}

fn (g &FlatGen) unwrap_or_expr_node(id flat.NodeId) ?flat.Node {
	if int(id) < 0 || int(id) >= g.a.nodes.len {
		return none
	}
	node := g.a.nodes[int(id)]
	if node.kind == .or_expr {
		return node
	}
	if node.kind in [.paren, .expr_stmt] && node.children_count > 0 {
		return g.unwrap_or_expr_node(g.a.child(&node, 0))
	}
	if node.kind == .block && node.children_count == 1 {
		return g.unwrap_or_expr_node(g.a.child(&node, 0))
	}
	return none
}

fn (mut g FlatGen) gen_multi_return_or_rhs(or_node flat.Node, rhs_multi types.MultiReturn, ct string, tmp string) {
	if or_node.children_count < 2 {
		g.writeln('${ct} ${tmp} = (${ct}){};')
		return
	}
	expr_id := g.a.child(&or_node, 0)
	or_body_id := g.a.child(&or_node, 1)
	or_body := g.a.nodes[int(or_body_id)]
	expr_node := g.a.nodes[int(expr_id)]
	expr_type := g.optional_source_type_for_expr(expr_id, g.or_expr_source_type(expr_id, expr_node))
	if !type_is_optional_result(expr_type) {
		g.write('${ct} ${tmp} = ')
		g.gen_expr_with_expected_type(expr_id, types.Type(rhs_multi))
		g.writeln(';')
		return
	}
	opt_ct := g.optional_type_name_for_expr(expr_id, expr_type)
	opt_tmp := g.tmp_name()
	g.write('${opt_ct} ${opt_tmp} = ')
	g.gen_expr_with_expected_type(expr_id, expr_type)
	g.writeln(';')
	g.writeln('${ct} ${tmp} = (${ct}){};')
	if or_node.value in ['!', '?'] {
		g.writeln('if (_likely_(${opt_tmp}.ok)) {')
	} else {
		g.writeln('if (${opt_tmp}.ok) {')
	}
	g.indent++
	g.writeln('${tmp} = ${opt_tmp}.value;')
	g.indent--
	g.writeln('} else {')
	g.push_scope()
	g.indent++
	g.gen_or_error_binding(expr_type, opt_tmp)
	if or_node.value in ['!', '?'] {
		g.gen_propagation_failure(or_node, expr_type)
	} else {
		g.gen_or_body_value(or_body, tmp, types.Type(rhs_multi))
		g.gen_scope_ownership_drops()
	}
	g.indent--
	g.pop_scope()
	g.writeln('}')
}

fn (mut g FlatGen) gen_single_fixed_array_elem_assign_to_scalar_local(lhs flat.Node, lhs_id flat.NodeId, rhs_id flat.NodeId, fixed types.ArrayFixed) bool {
	if lhs.kind != .ident || g.fixed_array_len_value(fixed) != '1' {
		return false
	}
	local_ct := g.local_storage_c_type(lhs.value) or { return false }
	elem_ct := g.value_c_type(fixed.elem_type)
	if local_ct != elem_ct {
		return false
	}
	g.gen_expr(lhs_id)
	g.write(' = *((${elem_ct}*)')
	g.gen_fixed_array_data_arg(rhs_id, fixed)
	g.writeln(');')
	return true
}

fn (g &FlatGen) fixed_array_address_to_byte_pointer_expr_compatible(rhs_id flat.NodeId, target_type &types.Type, rhs_type &types.Type) bool {
	target_ptr := if target_type is types.Pointer {
		target_type
	} else {
		return false
	}
	rhs_ptr := if rhs_type is types.Pointer {
		rhs_type
	} else {
		return false
	}
	rhs_base := unalias_type(rhs_ptr.base_type)
	if unalias_type(target_ptr.base_type).source_type_id() != flat.source_type_u8 || rhs_base !is types.ArrayFixed {
		return false
	}
	rhs_fixed := rhs_base as types.ArrayFixed
	if unalias_type(rhs_fixed.elem_type).source_type_id() != flat.source_type_u8 {
		return false
	}
	rhs := g.a.nodes[int(rhs_id)]
	if rhs.kind != .prefix || rhs.op != .amp || rhs.children_count == 0 {
		return false
	}
	return true
}

fn (mut g FlatGen) gen_fixed_array_address_to_byte_pointer_expr(rhs_id flat.NodeId, target_type types.Type) {
	rhs := g.a.nodes[int(rhs_id)]
	g.write('((${g.tc.c_type(target_type)})(')
	g.gen_expr(g.a.child(&rhs, 0))
	g.write('))')
}

fn (mut g FlatGen) gen_fixed_array_address_to_byte_pointer_assign(lhs_id flat.NodeId, rhs_id flat.NodeId, lhs_type types.Type, rhs_type types.Type) bool {
	if !g.fixed_array_address_to_byte_pointer_expr_compatible(rhs_id, lhs_type, rhs_type) {
		return false
	}
	g.gen_expr(lhs_id)
	g.write(' = ')
	g.gen_fixed_array_address_to_byte_pointer_expr(rhs_id, lhs_type)
	g.writeln(';')
	return true
}

// fixed_array_literal returns the fixed array literal `id`, without its parentheses, and
// its type.
fn (mut g FlatGen) fixed_array_literal(id flat.NodeId) ?(flat.NodeId, types.ArrayFixed) {
	mut value_id := id
	mut node := g.a.node(value_id)
	for node.kind == .paren && node.children_count == 1 {
		value_id = g.a.child(node, 0)
		node = g.a.node(value_id)
	}
	if node.kind != .array_literal { return none }
	fixed := array_fixed_type(g.usable_expr_type(value_id)) or { return none }
	return value_id, fixed
}

// gen_assign emits assign output for c.
@[direct_array_access]
fn (mut g FlatGen) gen_assign(node flat.Node) {
	if node.children_count >= 3 {
		rhs_id := g.a.child(&node, 1)
		if _ := g.multi_return_expr_type_for_lhs_count(rhs_id, node.children_count - 1) {
			g.gen_multi_return_assign(node)
			return
		}
	}
	mut i := 0
	for i < node.children_count {
		lhs_id := g.a.child(&node, i)
		rhs_id := g.a.child(&node, i + 1)
		lhs := g.a.nodes[int(lhs_id)]
		rhs_for_alias := g.a.nodes[int(rhs_id)]
		if node.op == .assign {
			g.track_ierror_stack_pointer_alias_assign(lhs, rhs_for_alias)
			g.track_local_pointer_alias_assign(lhs, rhs_id)
		}
		if g.vrace && node.op in [.assign, .plus_assign, .minus_assign, .mul_assign, .div_assign,
			.mod_assign, .amp_assign, .pipe_assign, .xor_assign, .left_shift_assign,
			.right_shift_assign, .right_shift_unsigned_assign, .power_assign] {
			g.gen_vrace_write(lhs_id)
		}
		if lhs.kind == .ident && lhs.value == '_' {
			if !g.gen_race_blank_read(rhs_id) && !g.gen_autofree_discarded_owned_call(rhs_id, rhs_for_alias) {
				g.write('(void)(')
				if value_id, fixed := g.fixed_array_literal(rhs_id) {
					// A bare `{1, 2}` initializer is not a C expression.
					g.gen_fixed_array_data_arg(value_id, fixed)
				} else {
					g.gen_expr(rhs_id)
				}
				g.writeln(');')
			}
		} else if node.op == .left_shift_assign && lhs.kind == .ident
			&& node.value in ['push', 'push_many'] {
			if node.value == 'push_many' {
				lhs_arr_type := types.unwrap_pointer(g.usable_expr_type(lhs_id))
				if lhs_arr := array_like_type(lhs_arr_type) {
					if g.array_push_rhs_is_sum_variant_value(rhs_id, lhs_arr.elem_type) {
						g.gen_array_push_one_stmt(lhs_id, rhs_id, lhs_arr.elem_type)
						i += 2
						continue
					}
				}
				g.gen_array_push_many_stmt(lhs_id, rhs_id)
			} else if node.value == 'push' {
				lhs_arr_type := types.unwrap_pointer(g.usable_expr_type(lhs_id))
				if lhs_arr := array_like_type(lhs_arr_type) {
					push_rhs_clean := types.unwrap_pointer(g.usable_expr_type(rhs_id))
					if rhs_arr := array_like_type(push_rhs_clean) {
						if g.tc.c_type(lhs_arr.elem_type) !in ['array', 'Array'] && !g.array_push_rhs_is_sum_variant_value(rhs_id, lhs_arr.elem_type)
							&& g.tc.c_type(lhs_arr.elem_type) == g.tc.c_type(rhs_arr.elem_type) {
							g.gen_array_push_many_stmt(lhs_id, rhs_id)
							i += 2
							continue
						}
					} else if rhs_fixed := array_fixed_type(push_rhs_clean) {
						if g.tc.c_type(lhs_arr.elem_type) !in ['array', 'Array'] && !g.array_push_rhs_is_sum_variant_value(rhs_id, lhs_arr.elem_type)
							&& g.tc.c_type(lhs_arr.elem_type) == g.tc.c_type(rhs_fixed.elem_type) {
							g.gen_array_push_many_stmt(lhs_id, rhs_id)
							i += 2
							continue
						}
					}
					lhs_is_ptr := g.tc.resolve_type(g.a.child(&node, i)) is types.Pointer
					c_elem := g.tc.c_type(lhs_arr.elem_type)
					g.write('array_push(')
					g.gen_array_push_target(g.a.child(&node, i), lhs_is_ptr)
					g.write(', &(${c_elem}[]){')
					g.gen_expr_with_expected_type(g.a.child(&node, i + 1), lhs_arr.elem_type)
					g.writeln('});')
				} else {
					// Array appends are annotated by the transformer; an un-annotated
					// `<<=` here is the integer bit-shift-assign operator.
					g.gen_expr(lhs_id)
					g.write(' <<= ')
					g.gen_expr(rhs_id)
					g.writeln(';')
				}
			} else {
				g.gen_expr(lhs_id)
				g.write(' <<= ')
				g.gen_expr(rhs_id)
				g.writeln(';')
			}
		} else {
			rhs_node := g.a.nodes[int(rhs_id)]
			if rhs_node.kind == .or_expr {
				g.gen_assign_or_expr(node, i, rhs_node)
				i += 2
				continue
			}
			if node.op == .assign && lhs.kind == .ident && g.local_storage_is_mutable(lhs.value) {
				if indirect := g.local_indirect_value_type(lhs.value) {
					if _ := array_fixed_type(indirect) {
						dst := '*${g.expr_to_string(lhs_id)}'
						g.write('memmove(${dst}, ')
						g.gen_fixed_array_copy_source(rhs_id, indirect)
						g.writeln(', sizeof(${dst}));')
						i += 2
						continue
					}
				}
			}
			if rhs_node.kind == .array_literal {
				lhs_raw_type := g.usable_expr_type(lhs_id)
				lhs_type := types.unwrap_pointer(lhs_raw_type)
				if node.op == .assign && unalias_type(lhs_raw_type) is types.Pointer {
					if rhs_fixed := array_fixed_type(g.usable_expr_type(rhs_id)) {
						lhs_ptr := unalias_type(lhs_raw_type) as types.Pointer
						if elem_fixed := array_fixed_type(rhs_fixed.elem_type) {
							if g.fixed_array_literal_needs_runtime_copy(rhs_node, elem_fixed) {
								c_elem, dims := g.fixed_array_decl_parts(rhs_fixed)
								tmp := g.tmp_name()
								g.writeln('${c_elem} ${tmp}${dims};')
								g.gen_fixed_array_copy_from_node(tmp, rhs_id, rhs_fixed)
								g.gen_expr(lhs_id)
								g.write(' = ')
								if g.fixed_array_decay_byte_compatible(rhs_fixed.elem_type, lhs_ptr.base_type)
									&& !cgen_types_equal_after_alias_erasure(rhs_fixed.elem_type, lhs_ptr.base_type) {
									g.write('(${g.cast_c_type(lhs_raw_type)})')
								}
								g.writeln('${tmp};')
								i += 2
								continue
							}
						}
						g.gen_expr(lhs_id)
						g.write(' = ')
						if g.fixed_array_decay_byte_compatible(rhs_fixed.elem_type, lhs_ptr.base_type)
							&& !cgen_types_equal_after_alias_erasure(rhs_fixed.elem_type, lhs_ptr.base_type) {
							g.write('(${g.cast_c_type(lhs_raw_type)})')
						}
						g.gen_fixed_array_data_arg(rhs_id, rhs_fixed)
						g.writeln(';')
						i += 2
						continue
					}
				}
				if lhs_type is types.ArrayFixed {
					if g.gen_single_fixed_array_elem_assign_to_scalar_local(lhs, lhs_id, rhs_id, lhs_type) {
						i += 2
						continue
					}
					// A fixed-array field/var can't be `=`-assigned an array literal (which
					// lowers to a dynamic `Array`); memcpy the element bytes instead.
					g.write('memcpy(')
					g.gen_expr(lhs_id)
					g.write(', ')
					g.gen_fixed_array_copy_data_arg(rhs_id, lhs_type)
					g.write(', sizeof(')
					g.gen_expr(lhs_id)
					g.writeln('));')
					i += 2
					continue
				}
				elem_type := if lhs_arr := array_like_type(lhs_type) {
					*lhs_arr.elem_type
				} else if rhs_arr := array_like_type(g.usable_expr_type(rhs_id)) {
					*rhs_arr.elem_type
				} else if rhs_node.children_count > 0 {
					g.tc.resolve_type(g.a.child(&rhs_node, 0))
				} else {
					types.Type(types.int_)
				}
				g.gen_expr(g.a.child(&node, i))
				g.write(' = ')
				g.gen_array_literal_value(rhs_node, elem_type)
				g.writeln(';')
			} else {
				lhs_type := if lhs.kind == .ident {
					g.local_ident_type(lhs.value) or { *g.usable_expr_type(lhs_id) }
				} else {
					*g.usable_expr_type(lhs_id)
				}
				rhs_type := g.usable_expr_type(rhs_id)
				if node.op == .assign && unalias_type(lhs_type) is types.Pointer {
					if rhs_fixed := array_fixed_type(unalias_type(rhs_type)) {
						lhs_ptr := unalias_type(lhs_type) as types.Pointer
						needs_byte_cast := g.fixed_array_decay_byte_compatible(rhs_fixed.elem_type,
							lhs_ptr.base_type)
							&& !cgen_types_equal_after_alias_erasure(rhs_fixed.elem_type,
								lhs_ptr.base_type)
						if !g.expr_is_addressable(rhs_id) {
							c_elem, dims := g.fixed_array_decl_parts(rhs_fixed)
							tmp := g.tmp_name()
							g.writeln('${c_elem} ${tmp}${dims};')
							g.gen_fixed_array_copy_from_node(tmp, rhs_id, rhs_fixed)
							g.gen_expr(lhs_id)
							g.write(' = ')
							if needs_byte_cast {
								g.write('(${g.cast_c_type(lhs_type)})')
							}
							g.writeln('${tmp};')
							i += 2
							continue
						}
						if needs_byte_cast {
							g.gen_expr(lhs_id)
							g.write(' = (${g.cast_c_type(lhs_type)})')
							g.gen_fixed_array_data_arg(rhs_id, rhs_fixed)
							g.writeln(';')
							i += 2
							continue
						}
					}
				}
				if node.op == .assign
					&& g.gen_fixed_array_address_to_byte_pointer_assign(lhs_id, rhs_id, lhs_type, rhs_type) {
					i += 2
					continue
				}
				if node.op == .assign {
					if lhs_fixed := array_fixed_type(lhs_type) {
						if g.gen_single_fixed_array_elem_assign_to_scalar_local(lhs, lhs_id, rhs_id, lhs_fixed) {
							i += 2
							continue
						}
						if _ := array_fixed_type(rhs_type) {
							dst := g.expr_to_string(lhs_id)
							if rhs_node.kind == .block && rhs_node.children_count == 1 {
								// `unsafe { [1]map[string]int{} }`: gen_expr would emit its
								// fixed-array literal as an untyped `{...}` list.
								g.write('memmove(${dst}, ')
								g.gen_fixed_array_copy_source(rhs_id, lhs_type)
								g.writeln(', sizeof(${dst}));')
							} else {
								g.writeln('memmove(${dst}, ${g.cpp_copy_source(g.expr_to_string(rhs_id))}, sizeof(${dst}));')
							}
							i += 2
							continue
						} else {
							dst := g.expr_to_string(lhs_id)
							g.write('memmove(${dst}, ')
							g.gen_fixed_array_copy_data_arg(rhs_id, lhs_fixed)
							g.writeln(', sizeof(${dst}));')
							i += 2
							continue
						}
					}
				}
				// An alias of string that declares `+` calls it below instead.
				if node.op == .plus_assign && (lhs_type is types.String || rhs_type is types.String)
					&& g.assign_struct_operator_method(lhs_type, node.op) == none {
					g.gen_expr(g.a.child(&node, i))
					g.write(' = string__plus(')
					g.gen_expr(g.a.child(&node, i))
					g.write(', ')
					g.gen_expr(rhs_id)
					g.writeln(');')
					i += 2
					continue
				}
				if g.gen_translated_numeric_compound_assign(lhs_id, rhs_id, lhs_type, rhs_type,
					node.op) {
					g.expected_enum = 0
					i += 2
					continue
				}
				if g.gen_width_update(node.op, lhs_id, rhs_id, lhs_type, rhs_type)
					|| g.gen_checked_integer_assign(lhs_id, rhs_id, lhs_type, rhs_type, node.op) {
					g.expected_enum = 0
					i += 2
					continue
				}
				if method_name := g.assign_struct_operator_method(lhs_type, node.op) {
					g.gen_expr(lhs_id)
					g.write(' = ${g.cname(method_name)}(')
					g.gen_expr(lhs_id)
					g.write(', ')
					g.gen_expr(rhs_id)
					g.writeln(');')
					i += 2
					continue
				}
				if g.gen_checked_integer_division_assign(lhs_id, rhs_id, lhs_type, rhs_type,
					node.op) {
					g.expected_enum = 0
					i += 2
					continue
				}
				if lhs_type is types.Enum {
					g.expected_enum = lhs_type.source_type_id()
				}
				if node.op == .assign && lhs.kind == .ident {
					if _ := g.fn_capture_shared_global_c_type(lhs.value) {
						if expr := g.shared_local_arg_c_expr(rhs_id) {
							g.gen_expr(lhs_id)
							g.writeln(' = ${expr};')
							g.expected_enum = 0
							i += 2
							continue
						}
					}
				}
				if g.gen_int128_compound_assign(node.op, g.a.child(&node, i), rhs_id, lhs_type, rhs_type) {
					g.expected_enum = 0
					i += 2
					continue
				}
				if node.op == .power_assign {
					lhs_assign_id := g.a.child(&node, i)
					if g.a.nodes[int(lhs_assign_id)].kind == .ident {
						mut lhs_text := g.expr_to_string(lhs_assign_id)
						if g.assign_lhs_needs_deref(lhs_assign_id, lhs_type, rhs_type, node.op) {
							lhs_text = '*${lhs_text}'
						}
						g.write('${lhs_text} = ')
						power_type := g.assign_rhs_expected_type(lhs_assign_id, lhs_type)
						g.gen_power_expr_from_lhs_text(lhs_text, rhs_id, power_type)
						g.writeln(';')
					} else {
						lhs_ct := g.value_c_type(lhs_type)
						addr_tmp := g.tmp_name()
						g.write('{ ${lhs_ct}* ${addr_tmp} = &(')
						g.gen_expr(lhs_assign_id)
						g.write('); *${addr_tmp} = ')
						g.gen_power_expr_from_lhs_text('*${addr_tmp}', rhs_id, lhs_type)
						g.writeln('; }')
					}
					g.expected_enum = 0
					i += 2
					continue
				}
				if node.op in [.left_shift_assign, .right_shift_assign, .right_shift_unsigned_assign] {
					shift_op := match node.op {
						.left_shift_assign { flat.Op.left_shift }
						.right_shift_assign { flat.Op.right_shift }
						else { flat.Op.right_shift_unsigned }
					}

					lhs_assign_id := g.a.child(&node, i)
					if g.a.nodes[int(lhs_assign_id)].kind == .ident {
						mut lhs_text := g.expr_to_string(lhs_assign_id)
						if g.assign_lhs_needs_deref(lhs_assign_id, lhs_type, rhs_type, node.op) {
							lhs_text = '*${lhs_text}'
						}
						g.write('${lhs_text} = ')
						g.gen_compound_shift_value(lhs_text, lhs_assign_id, rhs_id, lhs_type, shift_op)
						g.writeln(';')
					} else {
						// Compound assignment evaluates its lvalue once; spill the
						// address so `arr[next()] >>>= 1` runs the index expr once.
						lhs_ct := g.value_c_type(lhs_type)
						addr_tmp := g.tmp_name()
						g.write('{ ${lhs_ct}* ${addr_tmp} = &(')
						g.gen_expr(lhs_assign_id)
						g.write('); *${addr_tmp} = ')
						g.gen_compound_shift_value('*${addr_tmp}', lhs_assign_id, rhs_id, lhs_type, shift_op)
						g.writeln('; }')
					}
					g.expected_enum = 0
					i += 2
					continue
				}
				if node.op == .assign
					&& g.gen_optional_abi_assignment(lhs_id, rhs_id, lhs, lhs_type, rhs_type) {
					g.expected_enum = 0
					i += 2
					continue
				}
				if node.op == .assign && g.assign_lhs_needs_rhs_first(lhs_id)
					&& !g.assert_operand_is_pure(rhs_id) {
					if g.gen_index_lvalue_rhs_first_assign(lhs_id, rhs_id, lhs_type, rhs_type) {
						g.expected_enum = 0
						i += 2
						continue
					}
				}
				if g.assign_lhs_needs_deref(g.a.child(&node, i), lhs_type, rhs_type, node.op) {
					g.write('*')
				}
				gen_expr_lvalue(mut g, g.a.child(&node, i))
				g.write(' ${g.op_str(node.op)} ')
				rhs_expected_type := if g.mut_value_param_pointer_rebind(lhs_id, lhs_type,
					rhs_type, node.op) {
					lhs_type
				} else {
					g.assign_rhs_expected_type(lhs_id, lhs_type)
				}
				if _ := fn_type_from(rhs_expected_type) {
					if c_abi_fn := g.assign_lhs_c_abi_fn_ptr_type(lhs_id) {
						if g.gen_callback_fn_value_for_field_c_abi(rhs_id, rhs_expected_type, c_abi_fn) {
							g.writeln(';')
							g.expected_enum = 0
							i += 2
							continue
						}
					}
					g.gen_expr_with_expected_type(rhs_id, rhs_expected_type)
				} else {
					g.gen_expr_with_expected_type(rhs_id, rhs_expected_type)
				}
				g.writeln(';')
				g.expected_enum = 0
			}
		}
		i += 2
	}
}

fn (mut g FlatGen) gen_translated_numeric_compound_assign(lhs_id flat.NodeId, rhs_id flat.NodeId, lhs_type types.Type, rhs_type types.Type, op flat.Op) bool {
	operator := g.translated_numeric_compound_operator(lhs_id, lhs_type, rhs_type, op) or {
		return false
	}
	storage_ct := g.value_c_type(lhs_type)
	address := g.tmp_name()
	g.write('{ ${storage_ct}* ${address} = &(')
	if g.assign_lhs_needs_deref(lhs_id, lhs_type, rhs_type, op) {
		g.write('*')
	}
	gen_expr_lvalue(mut g, lhs_id)
	g.write('); *${address} = ')
	g.gen_translated_numeric_compound_value('*${address}', lhs_id, rhs_id, lhs_type, rhs_type,
		operator)
	g.writeln('; }')
	return true
}

fn (g &FlatGen) translated_numeric_compound_operator(lhs_id flat.NodeId, lhs_type &types.Type, rhs_type &types.Type, op flat.Op) ?string {
	if !g.expr_is_in_translated_file(lhs_id) || op !in [.plus_assign, .minus_assign, .mul_assign,
		.div_assign, .mod_assign, .amp_assign, .pipe_assign, .xor_assign] {
		return none
	}
	lhs_clean := unalias_type(lhs_type)
	rhs_clean := unalias_type(rhs_type)
	if op in [.plus_assign, .minus_assign] && type_is_void_pointer(lhs_clean)
		&& translated_integer_scalar_type(rhs_clean) {
		// C translated to V offsets a `void*` by bytes; the value is written as
		// `u8*` arithmetic, since standard C (and MSVC) has none on `void*`.
		return if op == .plus_assign { '+' } else { '-' }
	}
	if !(translated_integer_scalar_type(lhs_clean) || lhs_clean.is_float())
		|| !(translated_integer_scalar_type(rhs_clean) || rhs_clean.is_float()) {
		return none
	}
	return match op {
		.plus_assign { '+' }
		.minus_assign { '-' }
		.mul_assign { '*' }
		.div_assign { '/' }
		.mod_assign { '%' }
		.amp_assign { '&' }
		.pipe_assign { '|' }
		else { '^' }
	}
}

fn (mut g FlatGen) gen_translated_numeric_compound_value(lhs_text string, lhs_id flat.NodeId, rhs_id flat.NodeId, lhs_type types.Type, rhs_type types.Type, operator string) {
	if type_is_void_pointer(lhs_type) {
		g.write('((${g.value_c_type(lhs_type)})((u8*)(${lhs_text}) ${operator} (')
		g.gen_expr(rhs_id)
		g.write(')))')
		return
	}
	lhs_ct := g.translated_numeric_c_type(lhs_id, lhs_type)
	rhs_ct := g.translated_numeric_c_type(rhs_id, rhs_type)
	normalize_bool := g.translated_bool_destination(lhs_id, lhs_type)
	if normalize_bool { g.write('((') } else { g.write('(${lhs_ct})(') }
	if translated_integer_scalar_type(lhs_type) && translated_integer_scalar_type(rhs_type) {
		mut common_type := g.tc.translated_common_numeric_type(lhs_type, rhs_type)
		if common_type.source_type_id() == flat.source_type_int {
			common_type = types.Type(types.i32_)
		}
		op := match operator {
			'+' { flat.Op.plus }
			'-' { flat.Op.minus }
			'*' { flat.Op.mul }
			else { flat.Op.assign }
		}
		if helper := g.integer_overflow_helper(common_type, op) {
			common_ct := g.value_c_type(common_type)
			g.write('${helper}((${common_ct})(${lhs_text}), (${common_ct})(')
			g.gen_expr(rhs_id)
			g.write('))')
			if normalize_bool { g.write(') != 0)') } else { g.write(')') }
			return
		}
	}
	g.write('((${lhs_ct})(${lhs_text})) ${operator} ((${rhs_ct})(')
	g.gen_expr(rhs_id)
	g.write('))')
	if normalize_bool { g.write(') != 0)') } else { g.write(')') }
}

fn (mut g FlatGen) gen_checked_integer_assign(lhs_id flat.NodeId, rhs_id flat.NodeId, lhs_type types.Type, rhs_type types.Type, op flat.Op) bool {
	value_type := g.assign_rhs_expected_type(lhs_id, lhs_type)
	helper := g.integer_overflow_helper(value_type, op) or { return false }
	c_type := g.value_c_type(value_type)
	if c_type.len == 0 {
		return false
	}
	address := g.tmp_name()
	g.write('{ ${c_type}* ${address} = &(')
	if g.assign_lhs_needs_deref(lhs_id, lhs_type, rhs_type, op) {
		g.write('*')
	}
	gen_expr_lvalue(mut g, lhs_id)
	g.write('); *${address} = ${helper}(*${address}, ')
	g.gen_expr_with_expected_type(rhs_id, value_type)
	g.writeln('); }')
	return true
}

// compound_division_operands selects the divisor type and signed overflow bound
// shared by scalar assignments and both dynamic array store paths.
fn (mut g FlatGen) compound_division_operands(lhs_id flat.NodeId, rhs_id flat.NodeId, value_type types.Type, rhs_type types.Type) ?(types.Type, string) {
	if !g.has_builtins || g.expr_is_in_translated_file(lhs_id) {
		return none
	}
	// Positive literals that fit even i8 cannot cause either panic. Keep
	// freestanding startup code independent of the panic runtime.
	rhs := g.a.node(rhs_id)
	if rhs.kind == .int_literal {
		if divisor := g.tc.const_int_value(rhs.value, []) {
			if divisor > 0 && divisor <= max_i8 {
				return none
			}
		}
	}
	// Preserve the divisor's width until the quotient or remainder is stored.
	// Checked arithmetic uses the destination type's overflow helper.
	operand_type := if g.overflow_checks_active() { value_type } else { rhs_type }
	divisor := g.checked_int_kind(operand_type) or { return none }
	bounds := g.checked_integer_bounds(value_type) or { return none }
	return operand_type, if divisor.unsigned { '' } else { bounds.min_value }
}

// gen_checked_integer_division_assign applies the same checks as / and %,
// evaluating the assignment target once.
fn (mut g FlatGen) gen_checked_integer_division_assign(lhs_id flat.NodeId, rhs_id flat.NodeId, lhs_type types.Type, rhs_type types.Type, op flat.Op) bool {
	if op !in [.div_assign, .mod_assign] {
		return false
	}
	value_type := g.assign_rhs_expected_type(lhs_id, lhs_type)
	operand_type, min_value := g.compound_division_operands(lhs_id, rhs_id, value_type, rhs_type) or { return false }
	c_type := g.value_c_type(value_type)
	if c_type.len == 0 {
		return false
	}
	address := g.tmp_name()
	g.write('{ ${c_type}* ${address} = &(')
	if g.assign_lhs_needs_deref(lhs_id, lhs_type, rhs_type, op) {
		g.write('*')
	}
	gen_expr_lvalue(mut g, lhs_id)
	g.write('); *${address} = ({ ')
	g.gen_checked_integer_division_value('*${address}', g.tmp_name(), rhs_id, operand_type,
		c_type, op, min_value, true)
	g.writeln('; }); }')
	return true
}

fn (mut g FlatGen) gen_optional_abi_assignment(lhs_id flat.NodeId, rhs_id flat.NodeId, lhs flat.Node, lhs_type types.Type, rhs_type types.Type) bool {
	if lhs.kind !in [.ident, .selector] {
		return false
	}
	lhs_optional := optional_result_unalias_type(lhs_type)
	rhs_optional := optional_result_unalias_type(rhs_type)
	if !(lhs_optional is types.OptionType || lhs_optional is types.ResultType)
		|| !(rhs_optional is types.OptionType || rhs_optional is types.ResultType) {
		return false
	}
	destination_ct := if lhs.kind == .ident {
		g.local_storage_c_type(lhs.value) or { return false }
	} else {
		// Struct fields use the ordinary optional ABI (`?int` is `__v_option`),
		// while a specialized generic callee deliberately returns the concrete
		// ABI (`__Vo_int`). Convert at the assignment boundary just as local
		// storage does above.
		g.optional_type_name(lhs_optional)
	}
	if !is_wrapped_c_type(destination_ct) {
		return false
	}
	rhs := g.a.nodes[int(rhs_id)]
	source_ct := if rhs.kind == .struct_init {
		g.optional_type_name(rhs_optional)
	} else {
		g.optional_type_name_for_expr(rhs_id, rhs_optional)
	}
	if source_ct == destination_ct {
		return false
	}
	lhs_base := if lhs_optional is types.OptionType {
		lhs_optional.base_type
	} else {
		(lhs_optional as types.ResultType).base_type
	}
	rhs_base := if rhs_optional is types.OptionType {
		rhs_optional.base_type
	} else {
		(rhs_optional as types.ResultType).base_type
	}
	if !g.type_names_match(lhs_base, rhs_base) {
		// Assigning `?&S` to a `?I` field still needs the payload boxed: the two
		// options hold different payload types, so a bare copy leaves the interface
		// without its method table.
		if assigned_expr := g.optional_interface_assignment_boxes_payload(lhs_optional,
			rhs_optional, rhs_id)
		{
			g.gen_expr(lhs_id)
			g.writeln(' = ${assigned_expr};')
			return true
		}
		return false
	}
	expr := g.expr_to_string_with_expected_type(rhs_id, rhs_type)
	converted := g.optional_forward_return_abi_wrap_expr(source_ct,
		destination_ct, lhs_base, expr)
	g.gen_expr(lhs_id)
	g.writeln(' = ${converted};')
	return true
}

fn (g &FlatGen) expr_c_abi_fn_ptr_type(id flat.NodeId) ?string {
	if int(id) < 0 || int(id) >= g.a.nodes.len {
		return none
	}
	expr := g.a.nodes[int(id)]
	if expr.kind in [.expr_stmt, .paren, .postfix] && expr.children_count > 0 {
		return g.expr_c_abi_fn_ptr_type(g.a.child(&expr, 0))
	}
	if expr.kind != .selector || expr.children_count == 0 || expr.value.len == 0 {
		return none
	}
	base_id := g.a.child(&expr, 0)
	clean := cgen_unalias_unwrap_all_pointers(g.usable_expr_type(base_id))
	if clean is types.Struct {
		return g.struct_field_c_abi_fn_ptr_type(clean.source_type_id(), expr.value)
	}
	return none
}

fn (g &FlatGen) assign_lhs_c_abi_fn_ptr_type(lhs_id flat.NodeId) ?string {
	return g.expr_c_abi_fn_ptr_type(lhs_id)
}

fn (g &FlatGen) assign_struct_operator_method(lhs_type &types.Type, op flat.Op) ?string {
	clean := types.unwrap_pointer(lhs_type)
	if clean !is types.Struct && clean !is types.Alias {
		return none
	}
	if clean is types.Struct
		&& g.tc.c_type(clean) in ['bool', 'char', 'i8', 'i16', 'i32', 'int', 'i64', 'u8', 'u16',
			'u32', 'u64', 'f32', 'f64', 'isize', 'uint', 'voidptr'] {
		return none
	}
	op_symbol := assign_struct_operator_symbol(op) or { return none }
	mut type_name_ids := [clean.source_type_id()]
	if clean is types.Alias {
		base_name_id := types.unwrap_pointer(clean.base_type).source_type_id()
		if base_name_id != 0 && base_name_id !in type_name_ids {
			type_name_ids << base_name_id
		}
	}
	for type_name_id in type_name_ids {
		for receiver_source_id in g.assign_struct_operator_receivers(type_name_id) {
			receiver := flat.source_type_name(receiver_source_id)

			resolved_method := g.resolve_method_name(receiver_source_id, op_symbol)
			if resolved_method.len > 0 {
				return resolved_method
			}
			method_name := '${receiver}.${op_symbol}'
			if method_name in g.tc.fn_param_types || method_name in g.tc.fn_ret_types {
				return method_name
			}
			cmethod_name := g.cname(method_name)
			if cmethod_name in g.tc.fn_param_types || cmethod_name in g.tc.fn_ret_types {
				return cmethod_name
			}
		}
	}
	return none
}

fn (g &FlatGen) assign_struct_operator_receivers(type_name_id u32) []u32 {
	mut receivers := []u32{cap: 2}
	if type_name_id == 0 {
		return receivers
	}
	receivers << type_name_id
	if !flat.source_type_shape(type_name_id).has(.dotted) && g.tc.cur_module.len > 0 && g.tc.cur_module != 'main'
		&& g.tc.cur_module != 'builtin' {
		receivers << flat.source_type_composition_two(.qualified, flat.source_type_id(g.tc.cur_module), type_name_id)
	}
	return receivers
}

fn assign_struct_operator_symbol(op flat.Op) ?string {
	match op {
		.plus_assign {
			return '+'
		}
		.minus_assign {
			return '-'
		}
		.mul_assign {
			return '*'
		}
		.power_assign {
			return '**'
		}
		.div_assign {
			return '/'
		}
		.mod_assign {
			return '%'
		}
		else {}
	}

	return none
}

fn (g &FlatGen) assign_rhs_expected_type(lhs_id flat.NodeId, lhs_type types.Type) types.Type {
	lhs := g.a.nodes[int(lhs_id)]
	if lhs.kind == .ident && g.current_param_is_mut(lhs.value) {
		if lhs_type is types.Pointer {
			return *lhs_type.base_type
		}
	}
	return lhs_type
}

// assign_lhs_needs_deref supports assign lhs needs deref handling for FlatGen.
fn (g &FlatGen) assign_lhs_needs_deref(lhs_id flat.NodeId, lhs_type &types.Type, rhs_type &types.Type, op flat.Op) bool {
	lhs := g.a.nodes[int(lhs_id)]
	if lhs.kind != .ident {
		return false
	}
	if g.current_param_is_mut(lhs.value) {
		if g.mut_value_param_pointer_rebind(lhs_id, lhs_type, rhs_type, op) {
			return false
		}
		return true
	}
	if op != .assign {
		return false
	}
	if lhs_type is types.Pointer {
		return lhs_type.base_type.source_type_id() == rhs_type.source_type_id()
	}
	return false
}

fn (g &FlatGen) mut_value_param_pointer_rebind(lhs_id flat.NodeId, lhs_type &types.Type, rhs_type &types.Type, op flat.Op) bool {
	if op != .assign {
		return false
	}
	lhs := g.a.nodes[int(lhs_id)]
	if lhs.kind != .ident || !g.current_param_is_mut(lhs.value)
		|| (g.cur_explicit_mut_pointer_params[lhs.value] or { false }) {
		return false
	}
	param_type := unalias_type(g.current_param_type(lhs.value) or { return false })
	param_pointer := match param_type {
		types.Pointer { param_type }
		else { return false }
	}
	// A value parameter has one ABI pointer level (`mut value T` -> `T*`).
	// Pointer values use a pointer slot (`mut value &T` -> `T**`) and assignment
	// must update that caller-owned slot instead of rebinding the local ABI pointer.
	if unalias_type(param_pointer.base_type) is types.Pointer {
		return false
	}
	clean_lhs := unalias_type(lhs_type)
	clean_rhs := unalias_type(rhs_type)
	lhs_pointer := match clean_lhs {
		types.Pointer { clean_lhs }
		else { return false }
	}
	rhs_pointer := match clean_rhs {
		types.Pointer { clean_rhs }
		else { return false }
	}
	return unalias_type(lhs_pointer.base_type).source_type_id() == unalias_type(rhs_pointer.base_type).source_type_id()
}

// assign_lhs_needs_rhs_first reports whether the left-hand side of a plain `=`
// assignment reads through an index (an array, string, or map element, possibly
// under selectors), so the generated C must evaluate the right-hand side before
// taking the address of the indexed element. C leaves the evaluation order of
// `lhs = rhs` unsequenced; when `rhs` reallocates the indexed container (as in
// `a[i].field = f()` where `f` appends to `a`), an address taken first dangles
// and the stored value is lost.
fn (g &FlatGen) assign_lhs_needs_rhs_first(id flat.NodeId) bool {
	if int(id) < 0 || int(id) >= g.a.nodes.len {
		return false
	}
	node := g.a.nodes[int(id)]
	if node.kind == .index {
		return true
	}
	for i in 0 .. node.children_count {
		if g.assign_lhs_needs_rhs_first(g.a.child(&node, i)) {
			return true
		}
	}
	return false
}

// gen_index_lvalue_rhs_first_assign emits a plain `=` assignment whose left-hand
// side reads through an index as `{ <rhs type> <tmp> = <rhs>; <lhs> = <tmp>; }`,
// so the right-hand side (which may reallocate the indexed container) runs before
// the address of the indexed element is taken. It returns false when the value
// cannot live in a temporary (fixed arrays, function values with a field ABI
// adapter), leaving the caller on the previous single-statement output.
fn (mut g FlatGen) gen_index_lvalue_rhs_first_assign(lhs_id flat.NodeId, rhs_id flat.NodeId, lhs_type types.Type, rhs_type types.Type) bool {
	rhs_expected_type := if g.mut_value_param_pointer_rebind(lhs_id, lhs_type, rhs_type,
		flat.Op.assign) {
		lhs_type
	} else {
		g.assign_rhs_expected_type(lhs_id, lhs_type)
	}
	if _ := fn_type_from(rhs_expected_type) {
		return false
	}
	if _ := array_fixed_type(unalias_type(rhs_expected_type)) {
		return false
	}
	rhs_ct := g.value_c_type(rhs_expected_type)
	if rhs_ct.len == 0 {
		return false
	}
	if lhs_type is types.Enum {
		g.expected_enum = lhs_type.source_type_id()
	}
	rhs_tmp := g.tmp_name()
	g.write('{ ${rhs_ct} ${rhs_tmp} = ')
	g.gen_expr_with_expected_type(rhs_id, rhs_expected_type)
	g.write('; ')
	if g.assign_lhs_needs_deref(lhs_id, lhs_type, rhs_type, flat.Op.assign) {
		g.write('*')
	}
	gen_expr_lvalue(mut g, lhs_id)
	g.writeln(' = ${rhs_tmp}; }')
	return true
}

// gen_multi_return_assign emits multi return assign output for c.
fn (mut g FlatGen) gen_multi_return_assign(node flat.Node) {
	rhs_id := g.a.child(&node, 1)
	rhs_multi := g.multi_return_expr_type_for_lhs_count(rhs_id, node.children_count - 1) or {
		return
	}
	rhs_type := types.Type(rhs_multi)
	ct := g.value_c_type(rhs_type)
	tmp := g.tmp_name()
	g.write('${ct} ${tmp} = ')
	g.gen_expr_with_expected_type(rhs_id, rhs_type)
	g.writeln(';')
	num_lhs := node.children_count - 1
	multi_types := rhs_multi.types.clone()
	for j in 0 .. num_lhs {
		lhs_idx := if j == 0 { 0 } else { j + 1 }
		lhs_id := g.a.child(&node, lhs_idx)
		lhs := g.a.nodes[int(lhs_id)]
		if lhs.kind == .ident && lhs.value == '_' {
			continue
		}
		if j < multi_types.len {
			if _ := array_fixed_type(multi_types[j]) {
				dst := g.expr_to_string(lhs_id)
				g.writeln('memmove(${dst}, ${tmp}.arg${j}, sizeof(${dst}));')
				continue
			}
		}
		gen_expr_lvalue(mut g, lhs_id)
		g.writeln(' = ${tmp}.arg${j};')
	}
}

// gen_decl_lhs emits decl lhs output for c.
fn (mut g FlatGen) gen_decl_lhs(id flat.NodeId) {
	node := g.a.nodes[int(id)]
	if node.kind == .ident {
		if node.value == '_' {
			g.write(g.discard_name(id))
			return
		}
		g.write(g.local_decl_cname(node.value))
	} else {
		g.gen_expr(id)
	}
}

// decl_lhs_str supports decl lhs str handling for FlatGen.
fn (mut g FlatGen) decl_lhs_str(id flat.NodeId) string {
	node := g.a.nodes[int(id)]
	if node.kind == .ident {
		if node.value == '_' {
			return g.discard_name(id)
		}
		return g.local_decl_cname(node.value)
	}
	return g.expr_to_string(id)
}

// discard_name derives ignored-local names from their source file and span.
// NodeIds and file table indices both change when cached modules replace sources.
fn (g &FlatGen) discard_name(id flat.NodeId) string {
	return g.a.discard_name(g.a.nodes[int(id)].pos)
}

// The name a current parameter is read under. The identifier path reads one that
// needs the global suffix the way it was declared, and one that merely shadows a
// type the way it reads every other local; anything reading a parameter directly has
// to make the same distinction or it names something that is not there.
fn (g &FlatGen) current_param_use_cname(name string) string {
	if g.local_name_needs_global_suffix(name) {
		return g.local_decl_cname(name)
	}
	return g.local_cname(name)
}

// The collected suffix, typedef and global-name tables are immutable during
// body generation. Workers share this union to reject ordinary local names
// with one lookup, preserving the full identifier path for every exception.
@[heap]
struct LocalNameExceptions {
	names            map[string]bool
	global_name_bits [64]u64
	// name_bits holds one bit per key of `names`; a clear bit proves a miss.
	name_bits [local_name_bit_words]u64
}

const local_name_bit_words = 1024

// local_name_bit returns the `name_bits` slot of `name`.
@[direct_array_access; inline]
fn local_name_bit(name string) u32 {
	mut hash := u32(2166136261)
	for i in 0 .. name.len {
		hash = (hash ^ u32(name[i])) * 16777619
	}
	return hash & u32(local_name_bit_words * 64 - 1)
}

@[direct_array_access; inline]
fn (ex &LocalNameExceptions) has(name string) bool {
	slot := local_name_bit(name)
	if ex.name_bits[slot >> 6] & (u64(1) << (slot & 63)) == 0 {
		return false
	}
	return name in ex.names
}

fn (mut g FlatGen) precompute_local_name_exceptions() {
	if !g.local_global_suffix_names_ready || !g.c_typedef_shadow_names_ready {
		g.local_name_exceptions = unsafe { nil }
		return
	}
	mut names := map[string]bool{}
	for name, _ in g.local_global_suffix_names { names[name] = true }
	for name, _ in g.c_typedef_shadow_names { names[name] = true }
	mut global_name_bits := [64]u64{}
	for name, _ in g.global_modules {
		names[name] = true
		mark_global_name_filter(mut global_name_bits, name)
	}
	// Module-local lookups qualify a bare name before consulting global_types.
	// Include exact keys and their final component, plus every fallback alias.
	for name, _ in g.global_types {
		mark_global_name_filter(mut global_name_bits, name)
		mark_global_name_filter(mut global_name_bits, name.all_after_last('.'))
	}
	mut name_bits := [local_name_bit_words]u64{}
	for name, _ in names {
		slot := local_name_bit(name)
		name_bits[slot >> 6] |= u64(1) << (slot & 63)
	}
	g.local_name_exceptions = &LocalNameExceptions{
		names:            names
		global_name_bits: global_name_bits
		name_bits:        name_bits
	}
}

// A missing bit proves that none of the immutable global tables can resolve
// the name. Collisions only retain the complete lookup.
@[direct_array_access; inline]
fn global_name_filter_slot(name string) int {
	mut hash := u32(name.len) * 131
	if name.len > 0 {
		hash ^= u32(name[0]) * 31 ^ u32(name[name.len - 1]) * 17 ^ u32(name[name.len / 2]) * 7
	}
	return int(hash & 4095)
}

fn mark_global_name_filter(mut bits [64]u64, name string) {
	slot := global_name_filter_slot(name)
	bits[slot >> 6] |= u64(1) << (slot & 63)
}

// ordinary_local_cname accepts only a live, typed local with no storage or
// spelling override. Void bindings remain on the function-placeholder path.
@[inline]
fn (g &FlatGen) ordinary_local_cname(name string, owner types.ScopeBindingOwner) ?string {
	if isnil(g.local_name_exceptions) || local_name_shadows_c_runtime(name) {
		return none
	}
	typ := owner.bound_type() or { return none }
	if typ is types.Void { return none }
	key := owner.storage_key()
	if (g.local_shared_storage_by_owner.len > 0 && g.local_shared_storage_by_owner[key])
		|| (g.local_implicit_deref_by_owner.len > 0 && g.local_implicit_deref_by_owner[key])
		|| (g.shadowed_global_locals.len > 0 && key in g.shadowed_global_locals) {
		return none
	}
	if g.renamed_err_by_owner.len > 0 {
		if renamed := g.renamed_err_by_owner[key] {
			return renamed
		}
	}
	cname := g.cname(name)
	if g.cur_c_fn_calls.len > 0 && cname in g.cur_c_fn_calls {
		return none
	}
	// Some source names acquire a reserved-word prefix. Check the emitted
	// spelling too, so a typedef named v_abs still protects a local named abs.
	// An unchanged spelling (usually the same buffer) needs no second lookup.
	if g.local_name_exceptions.has(name) || ((cname.str != name.str || cname.len != name.len)
		&& g.local_name_exceptions.has(cname)) {
		return none
	}
	return cname
}

fn (g &FlatGen) local_cname(name string) string {
	if renamed := g.renamed_local_cname(name) {
		return renamed
	}
	if g.local_shadows_global(name) || local_name_shadows_c_runtime(name)
		|| g.local_name_shadows_c_typedef(name) || g.local_name_shadows_c_function(name) {
		return naming.local_rename(g.cname(name))
	}
	return g.cname(name)
}

fn (g &FlatGen) local_decl_cname(name string) string {
	if renamed := g.renamed_local_cname(name) {
		return renamed
	}
	if local_name_shadows_c_runtime(name) || g.local_name_shadows_c_typedef(name)
		|| g.local_name_shadows_c_function(name) {
		return naming.local_rename(g.cname(name))
	}
	if g.local_name_needs_global_suffix(name) {
		return naming.local_rename(g.cname(name))
	}
	return g.cname(name)
}

fn (g &FlatGen) local_name_needs_global_suffix(name string) bool {
	if g.local_global_suffix_names_ready {
		return cgen_name_may_be_in(g.local_global_suffix_len_bits, name)
			&& name in g.local_global_suffix_names
	}
	mut cache := g.local_global_shadow_facts
	if !isnil(cache) {
		cache.select_context(g.tc.cur_file, g.tc.cur_module)
		cached := cache.get(name)
		if cached != 0 {
			return cached > 0
		}
	}
	mut result := 'C.${name}' in g.tc.c_globals
	if !result {
		if _ := g.global_type_for_ident(name) {
			module_name := g.global_modules[name] or { g.tc.cur_module }
			result = module_name.len == 0 || module_name in ['main', 'builtin']
		}
	}
	if !isnil(cache) {
		cache.put(name, if result { i8(1) } else { i8(-1) })
	}
	return result
}

fn (mut g FlatGen) precompute_local_global_suffix_names() {
	for name, _ in g.tc.c_globals {
		if name.starts_with('C.') && name.len > 2 {
			g.local_global_suffix_names[name[2..]] = true
		}
	}
	for name, module_name in g.global_modules {
		if module_name.len == 0 || module_name in ['main', 'builtin'] {
			g.local_global_suffix_names[name] = true
		}
	}
	g.local_global_suffix_len_bits = cgen_name_len_bits(g.local_global_suffix_names)
	g.local_global_suffix_names_ready = true
}

// cgen_name_len_bits indexes a name set by first byte and length: bit
// min(len, 63) of entry names[0] is set for every name in `names`. A name whose
// bit is clear is not in the set, so hot lookups skip hashing most misses.
@[direct_array_access]
fn cgen_name_len_bits(names map[string]bool) []u64 {
	mut bits := []u64{len: 256}
	for name, _ in names {
		if name.len > 0 {
			bits[name[0]] |= u64(1) << cgen_name_len_bit(name.len)
		}
	}
	return bits
}

@[inline]
fn cgen_name_len_bit(len int) int {
	return if len < 63 { len } else { 63 }
}

// cgen_name_may_be_in reports whether `bits` (see cgen_name_len_bits) admits `name`.
@[direct_array_access; inline]
fn cgen_name_may_be_in(bits []u64, name string) bool {
	return bits.len != 256 || name.len == 0
		|| bits[name[0]] & (u64(1) << cgen_name_len_bit(name.len)) != 0
}

// The runtime's own `array` struct is typed into C under that name, and a local
// taking the name for its own hides the type from the rest of the function it is in:
// a slice of `a.values` inside a function whose parameter is called `array` is built
// with an `(array[]){...}` literal, and the literal no longer names a type. `map` and
// `string` cannot arise the same way -- the parser refuses them as identifiers.
const v_runtime_typedef_names = {
	'array': true
}

fn (g &FlatGen) local_name_shadows_c_typedef(name string) bool {
	if g.c_typedef_shadow_names_ready {
		// cname keeps an identifier of letters, digits and `_` as it is or
		// renames it to a spelling that no shadow name has (see
		// precompute_c_typedef_shadow_names), so only a shadow name itself can
		// map to one.
		if g.c_typedef_shadow_names_plain && cgen_is_word_identifier(name)
			&& (!cgen_name_may_be_in(g.c_typedef_shadow_len_bits, name)
				|| name !in g.c_typedef_shadow_names) {
			return false
		}
		cname := g.cname(name)
		return cgen_name_may_be_in(g.c_typedef_shadow_len_bits, cname)
			&& cname in g.c_typedef_shadow_names
	}
	if !isnil(g.local_typedef_shadow_facts) {
		mut cache := g.local_typedef_shadow_facts
		cached := cache.get(name)
		if cached != 0 {
			return cached > 0
		}
	}
	cname := g.cname(name)
	mut result := cname in v_runtime_typedef_names || cname in g.inlined_c_typedef_names
	if !result {
		if type_id := flat.source_type_existing_id(cname) {
			result = type_id in g.tc.c_typedef_structs
		}
	}
	if !result {
		if type_id := cgen_existing_qualified_type_id('C', cname) {
			result = type_id in g.tc.c_typedef_structs
		}
	}
	if !isnil(g.local_typedef_shadow_facts) {
		mut cache := g.local_typedef_shadow_facts
		cache.put(name, if result { i8(1) } else { i8(-1) })
	}
	return result
}

fn (g &FlatGen) local_name_shadows_c_function(name string) bool {
	if g.cur_c_fn_calls.len == 0 {
		return false
	}
	return g.cname(name) in g.cur_c_fn_calls
}

// precompute_c_typedef_shadow_names collects every C name that
// local_name_shadows_c_typedef accepts. The typedef tables are complete once the
// declarations and directives are collected, and fixed for the rest of cgen.
fn (mut g FlatGen) precompute_c_typedef_shadow_names() {
	for name, _ in v_runtime_typedef_names {
		g.c_typedef_shadow_names[name] = true
	}
	for name, _ in g.inlined_c_typedef_names {
		g.c_typedef_shadow_names[name] = true
	}
	for registry_name_id, _ in g.tc.c_typedef_structs {
		name := flat.source_type_name(registry_name_id)
		g.c_typedef_shadow_names[name] = true
		if name.starts_with('C.') {
			g.c_typedef_shadow_names[name[2..]] = true
		}
	}
	mut plain := true
	for name, _ in g.c_typedef_shadow_names {
		if name.starts_with('v_') || name.starts_with('_v_') || name == 'int__str'
			|| name.starts_with('__internal_symbol_') {
			plain = false
			break
		}
	}
	g.c_typedef_shadow_names_plain = plain
	g.c_typedef_shadow_len_bits = cgen_name_len_bits(g.c_typedef_shadow_names)
	g.c_typedef_shadow_names_ready = true
}

// cgen_is_word_identifier reports a non-empty name of ASCII letters, digits and `_`.
@[direct_array_access; inline]
fn cgen_is_word_identifier(name string) bool {
	if name.len == 0 {
		return false
	}
	for i in 0 .. name.len {
		c := name[i]
		if (c < `a` || c > `z`) && (c < `A` || c > `Z`) && (c < `0` || c > `9`) && c != `_` {
			return false
		}
	}
	return true
}

fn local_name_shadows_c_runtime(name string) bool {
	return match name.len {
		4 { name == 'argc' || name == 'argv' }
		7 { name == 'int_str' || name == 'new_map' }
		9 { name == 'array_get' }
		10 { name == 'string__eq' || name == 'string__lt' }
		11 { name == 'array_slice' }
		12 { name == 'string__plus' }
		else {
			false
		}
	}
}

fn (g &FlatGen) local_shadows_global(name string) bool {
	if g.shadowed_global_locals.len == 0 {
		return false
	}
	owner := g.local_storage_owner(name) or { return false }
	key := owner.storage_key()
	return key.len > 0 && key in g.shadowed_global_locals
}

fn (mut g FlatGen) track_shadowed_global_local(name string, owner types.ScopeBindingOwner) {
	if name.len == 0 || name == '_' {
		return
	}
	if g.local_name_needs_global_suffix(name) {
		key := owner.storage_key()
		if key.len > 0 {
			g.shadowed_global_locals[key] = true
		}
	}
}

// gen_assign_or_expr emits assign or expr output for c.
fn (mut g FlatGen) gen_assign_or_expr(node flat.Node, lhs_idx int, or_node flat.Node) {
	expr_id := g.a.child(&or_node, 0)
	or_body_id := g.a.child(&or_node, 1)
	or_body := g.a.nodes[int(or_body_id)]
	expr_node := g.a.nodes[int(expr_id)]
	tmp := g.tmp_name()
	expr_type := g.optional_source_type_for_expr(expr_id, g.or_expr_source_type(expr_id, expr_node))
	if !type_is_optional_result(expr_type) {
		g.gen_expr(g.a.child(&node, lhs_idx))
		g.write(' = ')
		g.gen_expr_with_expected_type(expr_id, expr_type)
		g.writeln(';')
		return
	}
	opt_ct := g.optional_type_name_for_expr(expr_id, expr_type)
	g.write('${opt_ct} ${tmp} = ')
	g.gen_expr(expr_id)
	g.writeln(';')
	if or_node.value in ['!', '?'] {
		g.writeln('if (_likely_(${tmp}.ok)) {')
	} else {
		g.writeln('if (${tmp}.ok) {')
	}
	g.indent++
	g.gen_expr(g.a.child(&node, lhs_idx))
	g.writeln(' = ${tmp}.value;')
	g.indent--
	g.writeln('} else {')
	g.push_scope()
	g.indent++
	g.gen_or_error_binding(expr_type, tmp)
	if or_node.value in ['!', '?'] {
		g.gen_propagation_failure(or_node, expr_type)
	} else {
		for j in 0 .. or_body.children_count {
			child_id := g.a.child(&or_body, j)
			g.gen_node(child_id)
		}
		g.gen_scope_ownership_drops()
	}
	g.indent--
	g.pop_scope()
	g.writeln('}')
}

// gen_decl_or_expr emits decl or expr output for c.
fn (mut g FlatGen) gen_decl_or_expr(lhs flat.Node, or_node flat.Node) {
	expr_id := g.a.child(&or_node, 0)
	or_body_id := g.a.child(&or_node, 1)
	or_body := g.a.nodes[int(or_body_id)]
	expr_node := g.a.nodes[int(expr_id)]
	if expr_node.kind == .index {
		base_type := g.tc.resolve_type(g.a.child(&expr_node, 0))
		clean := types.unwrap_pointer(base_type)
		if clean is types.Map {
			g.gen_decl_or_map_index(lhs, expr_node, clean, or_body)
			return
		}
	}
	tmp := g.tmp_name()
	expr_type := g.optional_source_type_for_expr(expr_id, g.or_expr_source_type(expr_id, expr_node))
	if !type_is_optional_result(expr_type) {
		lhs_name := g.local_decl_cname(lhs.value)
		val_ct := g.value_c_type(expr_type)
		owner := g.tc.cur_scope.insert_with_owner_id(lhs.name_id(), lhs.value, expr_type)
		g.track_local_pointer_storage_decl(lhs, owner, expr_type, val_ct)
		g.write('${val_ct} ${lhs_name} = ')
		g.gen_expr_with_expected_type(expr_id, expr_type)
		g.writeln(';')
		// The or block is elided (a preceding none check proved the value
		// present), but the checker still recorded scope-drop slots for it and
		// for every scope nested in it.
		g.take_scope_ownership_drop_count(or_body_scope_slot_count(or_body))
		return
	}
	opt_ct := g.optional_type_name_for_expr(expr_id, expr_type)
	val_ct, val_type := g.optional_value_info(expr_type, opt_ct)
	lhs_name := g.local_decl_cname(lhs.value)
	owner := g.tc.cur_scope.insert_with_owner_id(lhs.name_id(), lhs.value, val_type)
	g.track_local_pointer_storage_decl(lhs, owner, val_type, val_ct)
	g.write('${opt_ct} ${tmp} = ')
	g.gen_expr_with_expected_type(expr_id, expr_type)
	g.writeln(';')
	g.writeln('${val_ct} ${lhs_name};')
	if or_node.value in ['!', '?'] {
		g.writeln('if (_likely_(${tmp}.ok)) {')
	} else {
		g.writeln('if (${tmp}.ok) {')
	}
	g.indent++
	g.writeln('${lhs_name} = ${tmp}.value;')
	g.indent--
	g.writeln('} else {')
	g.push_scope()
	g.indent++
	g.gen_or_error_binding(expr_type, tmp)
	if or_node.value in ['!', '?'] {
		g.gen_propagation_failure(or_node, expr_type)
	} else {
		if or_body.children_count > 0 {
			for i in 0 .. or_body.children_count {
				child_id := g.a.child(&or_body, i)
				child := g.a.nodes[int(child_id)]
				if i == or_body.children_count - 1 && child.kind == .expr_stmt {
					inner_id := g.a.child(&child, 0)
					if g.is_noreturn_call(inner_id) {
						g.gen_node(child_id)
					} else {
						g.write('${lhs_name} = ')
						g.gen_expr(g.a.child(&child, 0))
						g.writeln(';')
					}
				} else {
					g.gen_node(child_id)
				}
			}
		}
		g.gen_scope_ownership_drops()
	}
	g.indent--
	g.pop_scope()
	g.writeln('}')
}

// gen_decl_or_map_index emits decl or map index output for c.
fn (mut g FlatGen) gen_decl_or_map_index(lhs flat.Node, expr_node flat.Node, m types.Map, or_body flat.Node) {
	tmp := g.tmp_name()
	c_val := g.tc.c_type(m.value_type)
	c_key := g.map_key_temp_c_type(m.key_type)
	lhs_name := g.local_decl_cname(lhs.value)
	owner := g.tc.cur_scope.insert_with_owner_id(lhs.name_id(), lhs.value, m.value_type)
	g.track_local_pointer_storage_decl(lhs, owner, m.value_type, c_val)
	g.write('void* ${tmp} = map__get_check(&')
	g.gen_map_value_expr(g.a.child(&expr_node, 0))
	g.write(', &(${c_key}[]){')
	g.gen_expr(g.a.child(&expr_node, 1))
	g.writeln('});')
	fixed := array_fixed_type(m.value_type)
	if fa := fixed {
		c_elem, dims := g.fixed_array_decl_parts(fa)
		g.writeln('${c_elem} ${lhs_name}${dims};')
	} else {
		g.writeln('${c_val} ${lhs_name};')
	}
	g.writeln('if (${tmp}) {')
	g.indent++
	if fixed != none {
		g.writeln('memmove(${lhs_name}, ${tmp}, sizeof(${lhs_name}));')
	} else {
		g.writeln('${lhs_name} = *(${c_val}*)${tmp};')
	}
	g.indent--
	g.writeln('} else {')
	g.indent++
	if or_body.children_count > 0 {
		for i in 0 .. or_body.children_count {
			child_id := g.a.child(&or_body, i)
			child := g.a.nodes[int(child_id)]
			if i == or_body.children_count - 1 && child.kind == .expr_stmt {
				inner_id := g.a.child(&child, 0)
				if g.is_noreturn_call(inner_id) {
					g.gen_node(child_id)
				} else if fa := fixed {
					g.gen_fixed_array_copy_from_node(lhs_name, inner_id, fa)
				} else {
					g.write('${lhs_name} = ')
					g.gen_expr(g.a.child(&child, 0))
					g.writeln(';')
				}
			} else {
				g.gen_node(child_id)
			}
		}
	}
	g.gen_scope_ownership_drops()
	g.indent--
	g.writeln('}')
}

fn (g &FlatGen) noreturn_call_id(id flat.NodeId) ?flat.NodeId {
	if int(id) < 0 || int(id) >= g.a.nodes.len {
		return none
	}
	node := g.a.nodes[int(id)]
	match node.kind {
		.expr_stmt, .paren {
			if node.children_count == 0 {
				return none
			}
			return g.noreturn_call_id(g.a.child(&node, 0))
		}
		.call {
			if node.children_count == 0 {
				return none
			}
			return id
		}
		else {
			return none
		}
	}
}

// is_noreturn_call reports whether is noreturn call applies in c.
fn (g &FlatGen) is_noreturn_call(id flat.NodeId) bool {
	call_id := g.noreturn_call_id(id) or { return false }
	if g.resolved_call_name(call_id) != none {
		return g.tc.resolved_call_never_returns(call_id)
	}
	call := g.a.nodes[int(call_id)]
	if call.children_count > 0 {
		fn_node := g.a.child_node(&call, 0)
		if fn_node.kind == .ident && fn_node.value in ['panic', 'exit'] {
			local_type := g.tc.cur_scope.lookup_id(fn_node.name_id()) or { types.Type(types.void_) }
			return local_type is types.Void
		}
	}
	return false
}

// stmt_tail_exits reports whether a statement or expression always leaves the
// enclosing control-flow scope. Lowered exhaustive matches are represented as
// if/else chains, and do not produce a value when every arm exits.
fn (g &FlatGen) stmt_tail_exits(id flat.NodeId) bool {
	if !g.valid_node_id(id) {
		return false
	}
	node := g.a.nodes[int(id)]
	match node.kind {
		.return_stmt, .break_stmt, .continue_stmt {
			return true
		}
		.block, .expr_stmt {
			if node.children_count == 0 {
				return false
			}
			return g.stmt_tail_exits(g.a.child(&node, node.children_count - 1))
		}
		.call {
			return g.is_noreturn_call(id)
		}
		.if_expr {
			if node.children_count < 3 {
				return false
			}
			return g.stmt_tail_exits(g.a.child(&node, 1)) && g.stmt_tail_exits(g.a.child(&node, 2))
		}
		else {
			return false
		}
	}
}

// tmp_name supports tmp name handling for FlatGen.
fn (mut g FlatGen) tmp_name() string {
	g.tmp_count++
	return '_t${g.tmp_count}'
}

// gen_or_expr emits or expr output for c.
fn (mut g FlatGen) gen_or_expr(node flat.Node) {
	expr_id := g.a.child(&node, 0)
	or_body_id := g.a.child(&node, 1)
	or_body := g.a.nodes[int(or_body_id)]
	expr_node := g.a.nodes[int(expr_id)]
	if expr_node.kind == .index {
		base_type := g.tc.resolve_type(g.a.child(&expr_node, 0))
		clean := types.unwrap_pointer(base_type)
		if clean is types.Map {
			g.gen_or_map_index(expr_node, clean, or_body)
			return
		}
	}
	tmp := g.tmp_name()
	expr_type := g.optional_source_type_for_expr(expr_id, g.or_expr_source_type(expr_id, expr_node))
	if !type_is_optional_result(expr_type) {
		g.gen_expr_with_expected_type(expr_id, expr_type)
		return
	}
	opt_ct := g.optional_type_name_for_expr(expr_id, expr_type)
	no_value := if expr_type is types.OptionType {
		expr_type.base_type is types.Void
	} else if expr_type is types.ResultType {
		expr_type.base_type is types.Void
	} else {
		false
	}
	val_ct, val_type := g.optional_value_info(expr_type, opt_ct)
	val := g.tmp_name()
	g.write('({${opt_ct} ${tmp} = ')
	g.gen_expr_with_expected_type(expr_id, expr_type)
	g.write('; ')
	if !no_value {
		g.write('${val_ct} ${val}; ')
	}
	if node.value in ['!', '?'] {
		g.write('if (_unlikely_(!${tmp}.ok)) { ')
	} else {
		g.write('if (!${tmp}.ok) { ')
	}
	g.push_scope()
	g.gen_or_error_binding(expr_type, tmp)
	if node.value in ['!', '?'] {
		g.gen_propagation_failure(node, expr_type)
	} else if no_value {
		for i in 0 .. or_body.children_count {
			g.gen_node(g.a.child(&or_body, i))
		}
	} else {
		g.gen_or_body_value(or_body, val, val_type)
	}
	g.gen_scope_ownership_drops()
	g.pop_scope()
	if no_value {
		g.write(' } 0;})')
		return
	}
	g.write(' } else { ${val} = ${tmp}.value; } ${val};})')
}

fn (mut g FlatGen) gen_channel_send_or(channel_id flat.NodeId, channel_type types.Channel, or_node flat.Node) {
	value_id := g.a.child(&or_node, 0)
	body := g.a.child_node(&or_node, 1)
	tmp := g.tmp_count
	g.tmp_count += 2
	channel_tmp := '__chan_send_${tmp}'
	value_tmp := '__chan_value_${tmp + 1}'
	channel_ct := g.tc.c_type(types.Type(channel_type))
	elem_ct := g.value_c_type(channel_type.elem_type)
	g.write('({${channel_ct} ${channel_tmp} = ')
	g.gen_channel_try_receiver(channel_id)
	if fixed := array_fixed_type(channel_type.elem_type) {
		src := g.fixed_array_copy_source_string(value_id, types.Type(fixed))
		g.write('; ${elem_ct} ${value_tmp}; memmove(${value_tmp}, ${src}, sizeof(${value_tmp}))')
	} else if type_is_optional_result(channel_type.elem_type) {
		g.write('; ${elem_ct} ${value_tmp} = ')
		// A `chan ?T`/`chan !T` carries the optional/result container itself, so the
		// `or` here guards only the channel push (the closed-channel handler emitted
		// below), not the produced value. Materialize the container as-is — including
		// a `none` — instead of unwrapping it, which would both mistype `value_tmp`
		// and misread a `none` value as a send failure.
		g.gen_expr_with_expected_type(value_id, channel_type.elem_type)
	} else {
		g.write('; ${elem_ct} ${value_tmp} = ')
		// The `or` applies both to producing the value and to pushing it into the
		// channel. Unwrap an optional/result source before trying the push; the
		// same handler is emitted again below for a closed channel.
		g.gen_or_expr(or_node)
	}
	g.push_scope()
	err_name := g.declare_or_err()
	if or_node.value in ['!', '?'] {
		g.write('; if (_unlikely_(sync__Channel__try_push_priv(${channel_tmp}, &${value_tmp}, false) == 2)) { IError ${err_name} = sync__Channel__closed_error(${channel_tmp}); (void)${err_name}; ')
	} else {
		g.write('; if (sync__Channel__try_push_priv(${channel_tmp}, &${value_tmp}, false) == 2) { IError ${err_name} = sync__Channel__closed_error(${channel_tmp}); (void)${err_name}; ')
	}
	if or_node.value in ['!', '?'] {
		if g.cur_fn_ret_is_optional {
			fn_opt_ct := g.optional_type_name(g.cur_fn_ret)
			g.gen_propagation_return_cleanup()
			error_field := if unalias_type(g.cur_fn_ret) is types.ResultType {
				', .err = ${err_name}'
			} else {
				''
			}
			g.write('return (${fn_opt_ct}){.ok = false${error_field}};')
		} else {
			g.write('v_panic(IError__str(${err_name}));')
		}
	} else {
		for i in 0 .. body.children_count {
			g.gen_node(g.a.child(body, i))
		}
		g.gen_scope_ownership_drops()
	}
	g.pop_scope()
	g.write(' } 0;})')
}

fn (g &FlatGen) optional_payload_c_type_for_optional_ct(opt_ct string, fallback string) string {
	if payload_source_id := g.needed_optional_types.type_id(opt_ct) {
		payload := flat.source_type_name(payload_source_id)

		return payload
	}
	prefix_len := match true {
		opt_ct.starts_with('__Vo_') { '__Vo_'.len }
		opt_ct.starts_with('__Vr_') { '__Vr_'.len }
		else { return fallback }
	}
	payload := opt_ct[prefix_len..]
	if payload.ends_with('ptr') {
		return payload[..payload.len - 3] + '*'
	}
	return payload
}

fn (g &FlatGen) or_expr_source_type(expr_id flat.NodeId, expr_node flat.Node) types.Type {
	if expr_node.kind in [.paren, .expr_stmt] && expr_node.children_count > 0 {
		inner_id := g.a.child(&expr_node, 0)
		return g.or_expr_source_type(inner_id, g.a.nodes[int(inner_id)])
	}
	if expr_node.kind == .call {
		if thread_ret := g.thread_wait_expr_return_type(expr_node) {
			return thread_ret
		}
		if expr_node.typ != 0 {
			node_type := g.parse_node_type(&expr_node)
			if node_type is types.OptionType || node_type is types.ResultType {
				return node_type
			}
		}
		if resolved := g.tc.expr_type(expr_id) {
			if resolved is types.OptionType || resolved is types.ResultType {
				return resolved
			}
		}
		local_type := g.local_fn_call_return_type(expr_id, expr_node)
		if local_type is types.OptionType || local_type is types.ResultType {
			return local_type
		}
		decl_type := g.declared_call_return_type(expr_id)
		if decl_type is types.OptionType || decl_type is types.ResultType {
			return decl_type
		}
	}
	if expr_node.kind == .selector {
		decl_type := g.selector_declared_type(expr_id) or { types.Type(types.Unknown{}) }
		if decl_type is types.OptionType || decl_type is types.ResultType {
			return decl_type
		}
	}
	// Flag enums lower `<Enum>.from(<int>)` to a `__v_result` compound expression
	// in `gen_flag_enum_from_call`. Keep that result type visible to `gen_or_expr`
	// when this call appears as `expr!`/`expr?`, otherwise the propagation and
	// unwrap machinery is skipped and the compound expression leaks through.
	if expr_node.kind == .call && expr_node.children_count > 0 {
		call_node := g.a.child_node(&expr_node, 0)
		if call_node.kind == .selector && call_node.value == 'from' && call_node.children_count > 0 {
			base_id := g.a.child(call_node, 0)
			base := g.a.nodes[int(base_id)]
			if base.kind == .ident && g.selector_base_is_value(base.value) {
				return *g.usable_expr_type(expr_id)
			}
			if enum_name := g.enum_from_selector_base_name(base_id) {
				if enum_name in g.tc.flag_enums
					&& !g.selector_call_resolves_to_user_fn(expr_id, enum_name, call_node.value) {
					return types.Type(types.ResultType{
						base_type: g.tc.intern_type_reference(types.Type(types.Enum{ name_id: enum_name }))
					})
				}
			}
		}
	}
	return *g.usable_expr_type(expr_id)
}

fn (g &FlatGen) thread_wait_expr_return_type(call flat.Node) ?types.Type {
	if call.children_count == 0 {
		return none
	}
	callee := g.a.child_node(&call, 0)
	if callee.kind != .selector || callee.value != 'wait' || callee.children_count == 0 {
		return none
	}
	base_type := types.unwrap_pointer(g.usable_expr_type(g.a.child(callee, 0)))
	mut thread_type := base_type
	if base_type is types.Array {
		thread_type = types.unwrap_pointer(base_type.elem_type)
	} else if base_type is types.ArrayFixed {
		thread_type = types.unwrap_pointer(base_type.elem_type)
	}
	if thread_type !is types.Struct {
		return none
	}
	thread_struct := thread_type as types.Struct
	thread_name := flat.source_type_syntax(thread_struct.source_type_id()).trimmed()
	if thread_name == flat.source_type_id('thread') {
		return types.Type(types.void_)
	}
	if !flat.source_type_shape(thread_name).has(.thread_type) {
		return none
	}
	payload := g.tc.parse_type(flat.source_type_syntax(flat.source_type_syntax(thread_name).raw_base()).trimmed())
	if base_type !is types.Array && base_type !is types.ArrayFixed {
		return *payload
	}
	if payload is types.OptionType {
		if payload.base_type is types.Void {
			return payload
		}
		return types.Type(types.OptionType{
			base_type: types.new_type_reference(types.Type(types.Array{
				elem_type: payload.base_type
			}))
		})
	}
	if payload is types.ResultType {
		if payload.base_type is types.Void {
			return payload
		}
		return types.Type(types.ResultType{
			base_type: types.new_type_reference(types.Type(types.Array{
				elem_type: payload.base_type
			}))
		})
	}
	return types.Type(types.Array{
		elem_type: payload
	})
}

// gen_or_body emits or body output for c.
fn (mut g FlatGen) gen_or_body(or_body flat.Node) {
	if or_body.children_count == 1 {
		last_id := g.a.child(&or_body, or_body.children_count - 1)
		last := g.a.nodes[int(last_id)]
		if last.kind == .expr_stmt {
			g.gen_expr(g.a.child(&last, 0))
		} else {
			g.gen_expr(last_id)
		}
	} else {
		g.write('({')
		for i in 0 .. or_body.children_count {
			child_id := g.a.child(&or_body, i)
			child := g.a.nodes[int(child_id)]
			if i == or_body.children_count - 1 && child.kind == .expr_stmt {
				g.gen_expr(g.a.child(&child, 0))
				g.write(';')
			} else {
				g.gen_node(child_id)
			}
		}
		g.write('})')
	}
}

fn (mut g FlatGen) gen_or_body_value(or_body flat.Node, value_name string, value_type types.Type) {
	if value_type is types.MultiReturn {
		if g.gen_or_body_multi_return_value(or_body, value_name, value_type) {
			return
		}
	}
	for i in 0 .. or_body.children_count {
		child_id := g.a.child(&or_body, i)
		child := g.a.nodes[int(child_id)]
		is_last := i == or_body.children_count - 1
		if is_last && child.kind == .expr_stmt {
			expr_id := g.a.child(&child, 0)
			if g.expr_is_error_call(expr_id) && unalias_type(g.cur_fn_ret) is types.ResultType {
				fn_opt_ct := g.optional_type_name(g.cur_fn_ret)
				g.gen_propagation_return_cleanup()
				g.write('return ')
				g.gen_optional_error_from_call(fn_opt_ct, g.a.nodes[int(expr_id)])
				g.write(';')
			} else if g.stmt_tail_exits(expr_id) && !g.is_noreturn_call(expr_id) {
				// A control-flow tail that always exits (e.g. a lowered exhaustive
				// match rendered as an if/else chain) is emitted as a statement.
				// A bare noreturn call (`panic(..)`/`exit(..)`) is not a statement
				// node, so it is left to the branch below, which emits it as an
				// expression statement; gen_node cannot render a bare `.call`.
				g.gen_node(expr_id)
			} else if g.is_noreturn_call(expr_id) || g.tc.resolve_type(expr_id) is types.Void {
				g.gen_expr(expr_id)
				g.write(';')
			} else {
				g.write('${value_name} = ')
				g.gen_expr_with_expected_type(expr_id, value_type)
				g.write(';')
			}
		} else {
			g.gen_node(child_id)
		}
	}
}

fn (mut g FlatGen) gen_or_body_multi_return_value(or_body flat.Node, value_name string, value_type types.MultiReturn) bool {
	if g.gen_multi_return_block_field_assigns(value_name, value_type, &or_body) {
		return true
	}
	if or_body.kind == .expr_stmt && or_body.children_count == value_type.types.len {
		for i in 0 .. or_body.children_count {
			field := '${value_name}.arg${i}'
			expr_id := g.a.child(&or_body, i)
			g.write('${field} = ')
			g.gen_expr_with_expected_type(expr_id, value_type.types[i])
			g.writeln(';')
		}
		return true
	}
	if or_body.children_count == 1 {
		child_id := g.a.child(&or_body, 0)
		if int(child_id) >= 0 && int(child_id) < g.a.nodes.len {
			child := g.a.nodes[int(child_id)]
			if child.kind in [.block, .expr_stmt, .paren] {
				return g.gen_or_body_multi_return_value(child, value_name, value_type)
			}
		}
	}
	return false
}

fn (g &FlatGen) expr_is_error_call(id flat.NodeId) bool {
	if int(id) < 0 || int(id) >= g.a.nodes.len {
		return false
	}
	node := g.a.nodes[int(id)]
	if node.kind != .call || node.children_count == 0 {
		return false
	}
	fn_node := g.a.child_node(&node, 0)
	if fn_node.value !in ['error', 'error_with_code'] {
		return false
	}
	if resolved := g.resolved_call_name(id) {
		return resolved in ['error', 'error_with_code', 'builtin.error', 'builtin.error_with_code']
	}
	if fn_node.kind != .ident {
		return false
	}
	module_name := if g.tc.cur_module.len > 0 { g.tc.cur_module } else { 'main' }
	return !g.non_generic_fn_decl_exists_in_module(fn_node.value, module_name)
}

// gen_or_map_index emits or map index output for c.
fn (mut g FlatGen) gen_or_map_index(expr_node flat.Node, m types.Map, or_body flat.Node) {
	tmp := g.tmp_name()
	c_val := g.tc.c_type(m.value_type)
	c_key := g.map_key_temp_c_type(m.key_type)
	val := g.tmp_name()
	g.write('({void* ${tmp} = map__get_check(&')
	g.gen_map_value_expr(g.a.child(&expr_node, 0))
	g.write(', &(${c_key}[]){')
	g.gen_expr(g.a.child(&expr_node, 1))
	g.write('}); ${c_val} ${val}; if (${tmp}) { ${val} = *(${c_val}*)${tmp}; } else { ')
	g.gen_or_body_value(or_body, val, m.value_type)
	g.gen_scope_ownership_drops()
	g.write(' } ${val};})')
}

// gen_or_expr_stmt emits or expr stmt output for c.
fn (mut g FlatGen) gen_or_expr_stmt(node flat.Node) {
	expr_id := g.a.child(&node, 0)
	or_body_id := g.a.child(&node, 1)
	or_body := g.a.nodes[int(or_body_id)]
	tmp := g.tmp_name()
	expr_node := g.a.nodes[int(expr_id)]
	expr_type := g.optional_source_type_for_expr(expr_id, g.or_expr_source_type(expr_id, expr_node))
	opt_ct := g.optional_type_name_for_expr(expr_id, expr_type)
	g.writeln('${opt_ct} ${tmp} = ')
	g.gen_expr_with_expected_type(expr_id, expr_type)
	g.writeln(';')
	if node.value in ['!', '?'] {
		g.writeln('if (_unlikely_(!${tmp}.ok)) {')
	} else {
		g.writeln('if (!${tmp}.ok) {')
	}
	g.push_scope()
	g.indent++
	g.gen_or_error_binding(expr_type, tmp)
	if node.value in ['!', '?'] {
		g.gen_propagation_failure(node, expr_type)
	} else {
		for i in 0 .. or_body.children_count {
			g.gen_node(g.a.child(&or_body, i))
		}
		g.gen_scope_ownership_drops()
	}
	g.indent--
	g.pop_scope()
	g.writeln('}')
}

fn (g &FlatGen) is_current_test_fn() bool {
	return g.cur_fn_name.starts_with('test_') && g.test_files.len > 0
}

// is_current_option_test_fn reports whether the current fn is an Option-returning
// `test_*` fn declared in one of the test files. Same-named fns in imported modules
// may be built as separate objects without the harness-only propagation globals.
fn (g &FlatGen) is_current_option_test_fn() bool {
	if g.test_files.len == 0 || !g.cur_fn_name.starts_with('test_')
		|| g.cur_fn_ret !is types.OptionType {
		return false
	}
	return g.test_files[g.cur_fn_source_file]
		|| g.test_files[g.a.real_source_path(g.cur_fn_source_file)]
}

fn (mut g FlatGen) gen_test_propagation_failure(node flat.Node, is_result bool) {
	message := if is_result {
		'IError__msg(&${g.local_decl_cname('err')})'
	} else {
		g.interface_str_lit('none')
	}
	g.gen_test_report_propagation_error(node, message)
	g.write('return;')
}

fn (mut g FlatGen) gen_test_report_propagation_error(node flat.Node, message string) {
	position := g.a.source_position(node.pos) or {
		g.write('__test_failures++; ')
		return
	}
	err_msg := g.tmp_name()
	g.write('string ${err_msg} = ${message}; ')
	g.write('v_eprintf("%s:%d: fn %s failed propagation with error: %.*s\\n", "${c_escape(position.filename)}", ${position.line}, "${c_escape(g.cur_fn_name)}", ${test_error_printf_args(err_msg)}); ')
	g.write('__test_failures++; ')
}

fn (mut g FlatGen) gen_or_error_binding(typ types.Type, source string) {
	if unalias_type(typ) !is types.ResultType {
		return
	}
	err_name := g.declare_or_err()
	g.writeln('IError ${err_name} = ${source}.err; (void)${err_name};')
}

fn (mut g FlatGen) gen_propagation_failure(node flat.Node, typ types.Type) {
	is_result := unalias_type(typ) is types.ResultType
	if g.cur_fn_ret_is_optional {
		ct := g.optional_type_name(g.cur_fn_ret)
		error_field := if is_result { ', .err = ${g.local_decl_cname('err')}' } else { '' }
		g.gen_propagation_return_cleanup()
		g.writeln('return (${ct}){.ok = false${error_field}};')
		return
	}
	if g.is_current_test_fn() {
		g.gen_test_propagation_failure(node, is_result)
		return
	}
	message := if is_result {
		'IError__str(${g.local_decl_cname('err')})'
	} else {
		g.interface_str_lit('none')
	}
	g.writeln('v_panic(${message});')
}

// value_type_text resolves the indexed source type spelling.
@[inline]
fn (value &DebuggerSmartcastVar) value_type_text() string {
	return flat.source_type_name(value.value_type)
}
