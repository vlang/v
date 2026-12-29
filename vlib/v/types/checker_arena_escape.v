module types

import v.flat

// ArenaBinding separates an arena/allocator scope handle from a value whose
// storage or view is tied to that scope. Only values need escape checking:
// returning a factory-created Arena handle is legitimate.
enum ArenaBinding {
	unbound
	handle
	value
}

struct ArenaEscapeScan {
mut:
	tc           &TypeChecker = unsafe { nil }
	lowered      bool
	global_names map[string]bool
	modules      map[string]bool
	reported     map[string]bool
	fn_id        flat.NodeId = flat.empty_node
	fn_name      string
	bindings     map[string]ArenaBinding
	expr_binding map[int]ArenaBinding
	changed      bool
}

// check_arena_escape reports arena-derived values that escape the scope that
// created them. The pass is opt-in via `-strict-arena` and runs over the flat
// AST before and after lowering, using the same error reporting as the other
// post-check contract scans.
pub fn (mut tc TypeChecker) check_arena_escape(lowered bool, enabled bool) {
	if !enabled {
		return
	}
	mut scan := ArenaEscapeScan{
		tc:      &tc
		lowered: lowered
	}
	scan.collect_globals_and_modules()
	for index, node in tc.a.nodes {
		if node.kind != .fn_decl || node.generic_params().len > 0 {
			continue
		}
		if node.is_mut || tc.cur_file.ends_with('.vh') {
			continue
		}
		if file := tc.a.source_files[node.pos.id] {
			if file.name.ends_with('.vh') {
				continue
			}
		}
		scan.check_function(flat.NodeId(index))
	}
}

fn (mut s ArenaEscapeScan) collect_globals_and_modules() {
	for name, _ in s.tc.global_names {
		if !name.contains('.') {
			s.global_names[name] = true
		}
	}
	for index, node in s.tc.a.nodes {
		match node.kind {
			.module_decl {
				s.modules[node.value] = true
			}
			.global_decl {
				for i in 0 .. node.children_count {
					field := s.tc.a.child_node(node, i)
					if field.value != '' {
						s.global_names[field.value] = true
					}
				}
			}
			.assign {
				parent := s.tc.a.parent(flat.NodeId(index))
				if parent != flat.empty_node && s.tc.a.node(parent).kind == .file
					&& node.children_count >= 2 {
					lhs := s.tc.a.child_node(node, 0)
					if lhs.kind == .infix && lhs.children_count > 0 {
						name := s.tc.a.child_node(lhs, 0)
						if name.kind == .ident {
							s.global_names[name.value] = true
						}
					} else if lhs.kind == .ident {
						s.global_names[lhs.value] = true
					}
				}
			}
			else {}
		}
	}
}

fn (mut s ArenaEscapeScan) check_function(id flat.NodeId) {
	old_module := s.tc.cur_module
	old_file := s.tc.cur_file
	defer {
		s.tc.cur_module = old_module
		s.tc.cur_file = old_file
	}
	node := s.tc.a.node(id)
	s.fn_id = id
	s.fn_name = node.value
	if file := s.tc.a.source_files[node.pos.id] {
		module_name := s.tc.file_modules[file.name] or { 'main' }
		if module_name != '' && module_name != 'main' {
			s.fn_name = '${module_name}.${node.value}'
		}
		s.tc.cur_module = module_name
		s.tc.cur_file = file.name
	}
	s.bindings.clear()
	s.expr_binding.clear()
	// Two passes let assignments in later statements or loop bodies feed back
	// into expressions seen earlier without a full SSA construction.
	for pass in 0 .. 3 {
		s.changed = false
		for i in 0 .. node.children_count {
			child := s.tc.a.child(node, i)
			if s.tc.a.child_node(node, i).kind != .param {
				s.visit(child, false, 0)
			}
		}
		if !s.changed {
			break
		}
		if pass == 2 {
			break
		}
	}
}

fn (mut s ArenaEscapeScan) report(id flat.NodeId, kind string, message string) {
	if !s.tc.valid_node_id(id) {
		return
	}
	key := '${int(s.fn_id)}:${int(id)}:${kind}'
	if s.reported[key] {
		return
	}
	s.reported[key] = true
	at := s.source_node(id)
	position := s.tc.node_position_string(at)
	full_message := 'strict-arena: `${s.fn_name}` ${message} (${position})'
	s.tc.record_transform_error(at, s.tc.a.node(at).pos, full_message)
}

fn (s &ArenaEscapeScan) source_node(id flat.NodeId) flat.NodeId {
	mut current := id
	for _ in 0 .. 8 {
		if !s.tc.valid_node_id(current) {
			return id
		}
		pos := s.tc.a.node(current).pos
		if pos.end > 0 && s.tc.a.source_position(pos) != none {
			return current
		}
		current = s.tc.a.parent(current)
		if current == flat.empty_node {
			break
		}
	}
	return id
}

fn (mut s ArenaEscapeScan) set_binding(key string, binding ArenaBinding) {
	old := s.bindings[key] or { ArenaBinding.unbound }
	if old == binding {
		return
	}
	if binding == .unbound {
		s.bindings.delete(key)
	} else {
		s.bindings[key] = binding
	}
	// Cached expression results may depend on this local or field.
	s.expr_binding.clear()
	s.changed = true
}

fn (s &ArenaEscapeScan) lhs_key(id flat.NodeId) string {
	if !s.tc.valid_node_id(id) {
		return ''
	}
	node := s.tc.a.node(id)
	return match node.kind {
		.ident { node.value }
		.infix {
			if node.children_count > 0 {
				s.lhs_key(s.tc.a.child(node, 0))
			} else {
				''
			}
		}
		.selector {
			if node.children_count > 0 {
				base := s.lhs_key(s.tc.a.child(node, 0))
				if base != '' {
					'${base}.${node.value}'
				} else {
					''
				}
			} else {
				''
			}
		}
		.index {
			if node.children_count > 0 {
				s.lhs_key(s.tc.a.child(node, 0))
			} else {
				''
			}
		}
		.paren, .prefix {
			if node.children_count > 0 {
				s.lhs_key(s.tc.a.child(node, 0))
			} else {
				''
			}
		}
		else { '' }
	}
}

fn (s &ArenaEscapeScan) is_global(id flat.NodeId) bool {
	if !s.tc.valid_node_id(id) {
		return false
	}
	node := s.tc.a.node(id)
	if node.kind == .ident {
		return s.global_names[node.value]
	}
	if node.kind == .selector && node.children_count > 0 {
		base := s.tc.a.child_node(node, 0)
		if base.kind == .ident && s.modules[base.value] {
			return s.global_names[node.value]
		}
	}
	return false
}

fn (s &ArenaEscapeScan) is_carrier_type(id flat.NodeId) bool {
	typ := s.expr_source_type(id)
	return !arena_scalar_type(typ)
}

fn (s &ArenaEscapeScan) expr_source_type(id flat.NodeId) Type {
	if !s.tc.valid_node_id(id) {
		return Type(Unknown{})
	}
	if typ := s.tc.expr_type(id) {
		return typ
	}
	raw := s.tc.a.node(id).typ
	if raw == 0 {
		return Type(Unknown{})
	}
	return s.tc.parse_type(raw)
}

fn arena_scalar_type(typ Type) bool {
	clean := unalias_type(typ)
	return match clean {
		Primitive, Char, Rune, ISize, USize, Enum, Void, Nil, None { true }
		OptionType, ResultType { arena_scalar_type(clean.base_type) }
		else { false }
	}
}

fn arena_is_handle_type(typ Type) bool {
	clean := unalias_type(typ)
	if clean is Struct {
		return clean.name().all_after_last('.') in ['Arena', 'Allocator', 'Temp', 'VArenaSelection',
			'LifetimeToken']
	}
	return false
}

fn arena_copy_out_method(name string) bool {
	return name in ['clone', 'to_string', 'str', 'string', 'bytes', 'copy', 'deep_copy', 'dup',
		'clone_deep', 'len', 'cap', 'used', 'capacity', 'owns', 'is_current', 'matches', 'chunk_usage',
		'allocation_failure', 'budget_active', 'msg', 'code']
}

fn arena_is_arena_module(name string) bool {
	base := name.all_before('.').to_lower()
	return base == 'arena' || base.ends_with('_arena') || base.ends_with('arena')
}

fn arena_handle_root(name string) bool {
	clean := name.all_before('[')
	method := clean.all_after_last('.')
	base := clean.all_before_last('.')
	if base == '' {
		return clean in ['prealloc_scope_begin', 'prealloc_scope_begin_for_v3']
	}
	if !arena_is_arena_module(base) && !arena_is_handle_type_name(base) {
		return false
	}
	return method in ['new', 'try_new', 'allocator', 'current_allocator', 'temp', 'temp_begin',
		'enter', 'run', 'temp_keep']
}

fn arena_is_handle_type_name(name string) bool {
	base := name.all_before('[').all_after_last('.')
	return base in ['Arena', 'Allocator', 'Temp', 'VArenaSelection']
}

fn arena_value_root(name string) bool {
	clean := name.all_before('[')
	method := clean.all_after_last('.')
	base := clean.all_before_last('.')
	if arena_is_arena_module(base) && method in ['lifetime_token', 'alloc', 'alloc_slice', 'calloc',
		'try_calloc', 'temp', 'temp_begin'] {
		return true
	}
	return method in ['alloc', 'alloc_slice', 'calloc', 'try_calloc'] && arena_is_handle_type_name(base)
}

// arena_call_name returns a normalized name for a call node. Resolved names
// win when available; display names keep selector calls recognizable even
// before specialization or when a call is synthesized.
fn (s &ArenaEscapeScan) arena_call_name(id flat.NodeId, node flat.Node) string {
	if name := s.tc.resolved_call_name(id) {
		return name
	}
	return s.tc.call_display_name(node)
}

// binding_of_expr computes the arena binding of an expression without assuming
// that a scalar copied out of arena memory inherits the arena's lifetime.
fn (mut s ArenaEscapeScan) binding_of_expr(id flat.NodeId, depth int) ArenaBinding {
	if !s.tc.valid_node_id(id) || depth > 24 {
		return .unbound
	}
	if cached := s.expr_binding[int(id)] {
		return cached
	}
	node := s.tc.a.node(id)
	mut result := match node.kind {
		.block, .expr_stmt, .paren {
			if node.kind == .block && node.value == 'unsafe' {
				tail := s.tc.branch_tail_expr_id(id)
				if s.tc.valid_node_id(tail) {
					s.binding_of_expr(tail, depth + 1)
				} else {
					ArenaBinding.unbound
				}
			} else if node.children_count > 0 {
				s.binding_of_expr(s.tc.a.child(node, node.children_count - 1), depth + 1)
			} else {
				ArenaBinding.unbound
			}
		}
		.ident {
			s.bindings[node.value] or { ArenaBinding.unbound }
		}
		.selector {
			s.binding_of_selector(id, node, depth)
		}
		.index {
			key := s.lhs_key(id)
			if key != '' {
				if bound := s.bindings[key] {
					return bound
				}
			}
			if node.children_count > 0 && s.is_carrier_type(id) {
				base := s.binding_of_expr(s.tc.a.child(node, 0), depth + 1)
				if base == .handle { .value } else { base }
			} else {
				ArenaBinding.unbound
			}
		}
		.prefix {
			if node.children_count > 0 {
				inner := s.binding_of_expr(s.tc.a.child(node, 0), depth + 1)
				if node.op == .amp {
					if inner == .handle { .handle } else { inner }
				} else if node.op == .mul && s.is_carrier_type(id) {
					if inner == .handle { .value } else { inner }
				} else {
					ArenaBinding.unbound
				}
			} else {
				ArenaBinding.unbound
			}
		}
		.cast_expr, .as_expr {
			if node.children_count > 0 && s.is_carrier_type(id) {
				s.binding_of_expr(s.tc.a.child(node, 0), depth + 1)
			} else {
				ArenaBinding.unbound
			}
		}
		.infix {
			if s.is_carrier_type(id) && node.children_count >= 2 {
				left := s.binding_of_expr(s.tc.a.child(node, 0), depth + 1)
				right := s.binding_of_expr(s.tc.a.child(node, 1), depth + 1)
				if left != .unbound { left } else { right }
			} else {
				ArenaBinding.unbound
			}
		}
		.struct_init, .assoc {
			mut bound := false
			for i in 0 .. node.children_count {
				field := s.tc.a.child_node(node, i)
				if field.kind == .field_init && field.children_count > 0 {
					b := s.binding_of_expr(s.tc.a.child(field, 0), depth + 1)
					if b == .value {
						bound = true
						break
					}
				}
			}
			if bound { ArenaBinding.value } else { ArenaBinding.unbound }
		}
		.call {
			s.binding_of_call(id, node, depth)
		}
		.fn_literal, .lambda_expr {
			if cached := s.expr_binding[int(id)] {
				return cached
			}
			mut captured := false
			for i in 0 .. node.children_count {
				if s.closure_captures_arena(s.tc.a.child(node, i), 0) {
					captured = true
					break
				}
			}
			if captured { ArenaBinding.value } else { ArenaBinding.unbound }
		}
		.if_expr, .match_stmt {
			mut bound := ArenaBinding.unbound
			for i in 0 .. node.children_count {
				b := s.binding_of_expr(s.tc.a.child(node, i), depth + 1)
				if b == .value {
					bound = .value
					break
				}
				if bound == .unbound && b == .handle {
					bound = .handle
				}
			}
			bound
		}
		else { ArenaBinding.unbound }
	}
	if !s.is_carrier_type(id) && node.kind !in [.fn_literal, .lambda_expr] {
		result = .unbound
	}
	// Arena handles are structural roots; carrier-type filtering above still
	// applies to concrete allocations and views.
	if arena_value_root(s.arena_call_name(id, node)) || arena_handle_root(s.arena_call_name(id, node)) {
		if arena_value_root(s.arena_call_name(id, node)) {
			result = .value
		} else {
			result = .handle
		}
	}
	if result != .unbound && node.kind !in [.fn_literal, .lambda_expr] {
		s.expr_binding[int(id)] = result
	}
	return result
}

fn (mut s ArenaEscapeScan) binding_of_selector(id flat.NodeId, node flat.Node, depth int) ArenaBinding {
	key := s.lhs_key(id)
	if key != '' {
		if bound := s.bindings[key] {
			return bound
		}
	}
	if arena_copy_out_method(node.value) {
		return .unbound
	}
	if node.children_count == 0 || !s.is_carrier_type(id) {
		return .unbound
	}
	base := s.binding_of_expr(s.tc.a.child(node, 0), depth + 1)
	if base == .unbound {
		return .unbound
	}
	if base == .handle && arena_is_handle_type(s.expr_source_type(id)) {
		return .handle
	}
	return .value
}

fn (mut s ArenaEscapeScan) binding_of_call(id flat.NodeId, node flat.Node, depth int) ArenaBinding {
	name := s.arena_call_name(id, node)
	method := name.all_before('[').all_after_last('.')
	if arena_copy_out_method(method) {
		return .unbound
	}
	if arena_value_root(name) && s.is_carrier_type(id) {
		return .value
	}
	if arena_handle_root(name) && s.is_carrier_type(id) {
		return .handle
	}
	if !s.is_carrier_type(id) {
		return .unbound
	}
	mut receiver_bound := ArenaBinding.unbound
	mut argument_bound := ArenaBinding.unbound
	for i in 0 .. node.children_count {
		child := s.tc.a.child(node, i)
		if i == 0 && node.children_count > 1 {
			callee := s.tc.a.child_node(node, 0)
			if callee.kind == .selector && callee.children_count > 0 {
				receiver_bound = s.binding_of_expr(s.tc.a.child(callee, 0), depth + 1)
				continue
			}
		}
		bound := s.binding_of_expr(child, depth + 1)
		if bound == .value {
			argument_bound = .value
		} else if bound != .unbound && receiver_bound == .unbound {
			receiver_bound = bound
		}
	}
	if receiver_bound != .unbound {
		if receiver_bound == .handle && arena_is_handle_type(s.expr_source_type(id)) {
			return .handle
		}
		return .value
	}
	if argument_bound == .value {
		return .value
	}
	return .unbound
}

fn (mut s ArenaEscapeScan) closure_captures_arena(id flat.NodeId, depth int) bool {
	if !s.tc.valid_node_id(id) || depth > 24 {
		return false
	}
	node := s.tc.a.node(id)
	if node.kind in [.fn_literal, .lambda_expr] {
		return false
	}
	if node.kind == .ident {
		return s.bindings[node.value] == .value
	}
	for i in 0 .. node.children_count {
		if s.closure_captures_arena(s.tc.a.child(node, i), depth + 1) {
			return true
		}
	}
	return false
}

fn (mut s ArenaEscapeScan) spawn_uses_arena(id flat.NodeId, depth int) bool {
	if !s.tc.valid_node_id(id) || depth > 24 {
		return false
	}
	node := s.tc.a.node(id)
	if node.kind in [.fn_literal, .lambda_expr] {
		return s.binding_of_expr(id, 0) == .value
	}
	if node.kind == .ident {
		return s.bindings[node.value] == .value
	}
	for i in 0 .. node.children_count {
		if s.spawn_uses_arena(s.tc.a.child(node, i), depth + 1) {
			return true
		}
	}
	return false
}

fn (mut s ArenaEscapeScan) visit(id flat.NodeId, in_closure bool, depth int) {
	if !s.tc.valid_node_id(id) || depth > 200 {
		return
	}
	node := s.tc.a.node(id)
	match node.kind {
		.fn_literal, .lambda_expr {
			for i in 0 .. node.children_count {
				if s.closure_captures_arena(s.tc.a.child(node, i), 0) {
					s.expr_binding[int(id)] = .value
					break
				}
			}
		}
		.return_stmt {
			if !in_closure {
				for i in 0 .. node.children_count {
					child := s.tc.a.child(node, i)
					child_node := s.tc.a.child_node(node, i)
					if s.binding_of_expr(child, 0) == .value {
						message := if child_node.kind in [.fn_literal, .lambda_expr] {
							'captures an arena-derived value in an escaping closure; clone/copy it before returning'
						} else {
							'returns an arena-derived value that may outlive its arena scope; clone/copy it before returning'
						}
						s.report(child, 'return', message)
					}
				}
			}
		}
		.assign, .decl_assign, .selector_assign, .index_assign {
			for i := 0; i + 1 < node.children_count; i += 2 {
				lhs := s.tc.a.child(node, i)
				rhs := s.tc.a.child(node, i + 1)
				s.visit(rhs, in_closure, depth + 1)
				binding := s.binding_of_expr(rhs, 0)
				target := s.tc.a.child_node(node, i)
				if binding == .value {
					if s.is_global(lhs) {
						s.report(lhs, 'global',
							'stores an arena-derived value in global `${s.tc.a.node(lhs).value_text()}`; clone/copy it before the arena scope ends')
					} else if node.kind in [.selector_assign, .index_assign] && target.children_count > 0 {
						base := s.tc.a.child(target, 0)
						base_binding := s.binding_of_expr(base, 0)
						if base_binding == .unbound {
							field := if target.kind == .selector {
								'field `${target.value}`'
							} else {
								'element'
							}
							s.report(lhs, 'field',
								'stores an arena-derived value in ${field} of a non-arena receiver; allocate the receiver in the same arena or clone/copy the value')
						}
					}
				}
				if !in_closure {
					key := s.lhs_key(lhs)
					if key != '' {
						s.set_binding(key, binding)
					}
				}
			}
		}
		.spawn_expr {
			for i in 0 .. node.children_count {
				child := s.tc.a.child(node, i)
				if s.spawn_uses_arena(child, 0) {
					s.report(child, 'spawn',
						'passes an arena-derived value to a spawned scope; clone/copy it before spawning')
				}
			}
		}
		.call {
			s.binding_of_expr(id, 0)
		}
		else {}
	}
	for i in 0 .. node.children_count {
		child := s.tc.a.child(node, i)
		child_node := s.tc.a.child_node(node, i)
		// Assignment LHS targets are handled above; do not visit them as
		// independent reads that could cache stale bindings.
		if node.kind in [.assign, .decl_assign, .selector_assign, .index_assign] && i % 2 == 0 {
			continue
		}
		s.visit(child, in_closure || node.kind in [.fn_literal, .lambda_expr], depth + 1)
	}
}
