module types

import v.flat

struct NoSuspendFunction {
	id     flat.NodeId
	module string
	name   string
}

struct NoSuspendScan {
mut:
	tc        &TypeChecker = unsafe { nil }
	functions map[string]NoSuspendFunction
	root      NoSuspendFunction
	lowered   bool
	visited   map[int]bool
	reported  map[string]bool
	// located is the innermost walked node with a source position. Lowered
	// builtin calls carry a zero position, so reports fall back to it.
	located flat.NodeId = flat.empty_node
}

// has_nosuspend_contracts reports whether suspension contracts need validation.
// Foreign declarations alone do not require walking the program. A `@[blocking]`
// declaration also activates validation so its callers can be checked.
pub fn (tc &TypeChecker) has_nosuspend_contracts() bool {
	for index, attributes in tc.declaration_attributes {
		if tc.declaration_has_attribute(flat.NodeId(index), 'blocking') {
			return true
		}
		if !tc.declaration_has_attribute(flat.NodeId(index), 'nosuspend') {
			continue
		}
		node := tc.a.nodes[index]
		if node.kind !in [.fn_decl, .c_fn_decl] || !nosuspend_foreign(node) {
			return true
		}
		for attribute in attributes {
			if attribute.all_before(':').trim_space() == 'nosuspend' && attribute.contains(':') {
				return true
			}
		}
	}
	return false
}

// check_nosuspend_contracts checks every annotated V function and its reachable
// callees. Suspension points cover `spawn`, channel operations, `select`,
// `lock`, and known blocking calls. Unknown operations fail conservatively.
// Overloaded operators and string interpolation lower to calls only during a
// build, so the scan resolves those implicit callees itself to keep `-check`
// (which never runs the transformer) in agreement with builds.
pub fn (mut tc TypeChecker) check_nosuspend_contracts(lowered bool, unsupported_modes string) {
	if !tc.has_nosuspend_contracts() {
		return
	}
	mut roots := map[string]bool{}
	for index, attributes in tc.declaration_attributes {
		if !tc.declaration_has_attribute(flat.NodeId(index), 'nosuspend') {
			continue
		}
		node := tc.a.nodes[index]
		if node.kind !in [.fn_decl, .c_fn_decl] && !(lowered && node.kind == .empty) {
			tc.record_transform_error(flat.NodeId(index), node.pos,
				'@[nosuspend] is only supported on V and C function declarations')
			continue
		}
		for attribute in attributes {
			if attribute.all_before(':').trim_space() != 'nosuspend' {
				continue
			}
			if attribute.contains(':') {
				tc.record_transform_error(flat.NodeId(index), node.pos,
					'@[nosuspend] accepts no arguments')
			}
		}
		if !nosuspend_foreign(node) {
			roots[nosuspend_position_key(node)] = true
		}
	}
	mut scan := NoSuspendScan{
		tc:      &tc
		lowered: lowered
	}
	mut declarations := []NoSuspendFunction{}
	for index, node in tc.a.nodes {
		if node.kind !in [.fn_decl, .c_fn_decl] {
			continue
		}
		file := tc.a.source_files[node.pos.id] or { continue }
		raw_module := tc.a.specialized_fn_modules[index] or { tc.file_modules[file.name] or { 'main' } }
		module_name := if raw_module == '' { 'main' } else { raw_module }
		name := if nosuspend_foreign(node) {
			if node.value.starts_with('C.') { node.value } else { 'C.${node.value}' }
		} else {
			checker_qualified_fn_name(module_name, node.value)
		}
		decl := NoSuspendFunction{
			id:     flat.NodeId(index)
			module: module_name
			name:   name
		}
		declarations << decl
		scan.functions[name] = decl
		scan.functions['${module_name}\x01${node.value}'] = decl
		if module_name == 'builtin' || nosuspend_foreign(node) {
			scan.functions[node.value] = decl
		}
	}
	for decl in declarations {
		node := tc.a.node(decl.id)
		if !roots[nosuspend_position_key(*node)] || node.generic_params().len > 0 {
			continue
		}
		scan.root = decl
		scan.visited.clear()
		if unsupported_modes != '' {
			scan.report(decl.id, [decl.name], flat.empty_node,
				'compiler-generated ${unsupported_modes} operations cannot be proven non-suspending')
			continue
		}
		scan.walk_function(decl, [decl.name], flat.empty_node)
	}
}

fn nosuspend_position_key(node flat.Node) string {
	return '${node.pos.id}:${node.pos.offset}:${node.pos.end}'
}

fn nosuspend_foreign(node flat.Node) bool {
	return node.kind == .c_fn_decl || node.value.starts_with('C.')
}

fn (mut s NoSuspendScan) report(id flat.NodeId, chain []string, anchor flat.NodeId, reason string) {
	if !s.tc.valid_node_id(id) {
		return
	}
	key := '${s.root.id}:${id}:${reason}'
	if s.reported[key] {
		return
	}
	s.reported[key] = true
	// Compiler-lowered nodes have no source position; report them at the
	// innermost enclosing source node, or at the function being checked.
	mut located := id
	if !s.has_source_position(located) {
		located = if s.has_source_position(s.located) { s.located } else { s.root.id }
	}
	position := if source_pos := s.tc.a.source_position(s.tc.a.node(located).pos) {
		' (${source_pos.str()})'
	} else {
		''
	}
	message := '@[nosuspend] `${s.root.name}` may suspend: ${chain.join(' -> ')}: ${reason}${position}'
	at := if s.tc.valid_node_id(anchor) { anchor } else { located }
	s.tc.record_transform_error(at, s.tc.a.node(at).pos, message)
}

fn (s &NoSuspendScan) has_source_position(id flat.NodeId) bool {
	if !s.tc.valid_node_id(id) {
		return false
	}
	pos := s.tc.a.node(id).pos
	return pos.end > 0 && s.tc.a.source_position(pos) != none
}

// nosuspend_lowered_container_call maps the builtin helpers that a build
// lowers map indexing, map membership, and array append to. Their bodies hash
// through function pointers and may allocate, so they are rejected with the
// same reason the source scan reports for the unlowered operation.
fn nosuspend_lowered_container_call(name string) ?string {
	clean := name.all_after('builtin.')
	if clean in ['map__get', 'map__get_check', 'map__get_and_set', 'map__set', 'map__exists', 'map.get',
		'map.get_check', 'map.get_and_set', 'map.set', 'map.exists'] {
		return nosuspend_map_access_reason
	}
	if clean in ['array_push', 'array_push_noscan', 'array__push', 'array__push_many',
		'array__push_noscan', 'array__push_many_noscan', 'array.push', 'array.push_many',
		'array.push_noscan', 'array.push_many_noscan'] {
		return nosuspend_array_append_reason
	}
	if clean in ['__new_array', '__new_array_aligned', '__new_array_noscan', 'array_new'] {
		return nosuspend_array_init_reason
	}
	return none
}

const nosuspend_map_access_reason = 'map lookup, insertion, or membership may suspend'
const nosuspend_array_init_reason = 'array initialization `[]T{}` may suspend'
const nosuspend_array_append_reason = 'array append `<<` may suspend'

fn (s &NoSuspendScan) function(name string, module_name string) ?NoSuspendFunction {
	if found := s.functions[name] {
		return found
	}
	if found := s.functions['${module_name}\x01${name}'] {
		return found
	}
	if !s.lowered && name.contains('[') {
		base := name.all_before('[')
		if found := s.functions[base] {
			if s.tc.a.node(found.id).generic_params().len > 0 {
				return found
			}
		}
		if found := s.functions['${module_name}\x01${base}'] {
			if s.tc.a.node(found.id).generic_params().len > 0 {
				return found
			}
		}
	}
	return none
}

// nosuspend_blocking_call reports whether a resolved call is a known blocking
// primitive or a V declaration marked `@[blocking]`. Unlisted V calls are still
// checked transitively; foreign declarations are handled by
// follow_nosuspend_call, so a trusted `@[nosuspend]` C contract stays accepted
// and a `@[blocking]` C declaration gets its own diagnostic.
fn (s &NoSuspendScan) nosuspend_blocking_call(name string, display string, caller_module string) bool {
	clean := name.all_before('[')
	base := clean.all_after_last('.')
	if clean in ['time.sleep', 'os.wait', 'os.Process.wait', 'sync.channel_select',
		'sync.WaitGroup.wait', 'sync.Barrier.wait', 'sync.Cond.wait', 'sync.Latch.wait',
		'sync.Phaser.arrive_and_wait', 'sync.Semaphore.wait', 'sync.Semaphore.timed_wait',
		'sync.WaitGroup.go'] {
		return true
	}
	if display in ['time.sleep', 'os.wait', 'Process.wait', 'channel_select', 'WaitGroup.wait',
		'Barrier.wait', 'Cond.wait', 'Latch.wait', 'Semaphore.wait', 'Semaphore.timed_wait'] {
		return true
	}
	// Methods on sync primitives suspend even when reached through a short name.
	if clean.starts_with('sync.') {
		if base in ['sleep', 'wait', 'timed_wait', 'arrive_and_wait', 'lock', 'rlock', 'read_lock',
			'write_lock', 'push', 'pop', 'go'] {
			if base in ['push', 'pop'] {
				return clean.contains('Channel')
			}
			return true
		}
	}
	if base == 'sleep' && (clean.starts_with('time.') || display.starts_with('time.')) {
		return true
	}
	if target := s.function(name, caller_module) {
		if !nosuspend_foreign(*s.tc.a.node(target.id))
			&& s.tc.declaration_has_attribute(target.id, 'blocking') {
			return true
		}
	}
	return false
}

fn (mut s NoSuspendScan) walk_function(decl NoSuspendFunction, chain []string, anchor flat.NodeId) {
	if s.visited[int(decl.id)] {
		return
	}
	s.visited[int(decl.id)] = true
	node := s.tc.a.node(decl.id)
	if node.generic_params().len > 0 {
		if s.lowered {
			s.report(decl.id, chain, anchor, 'generic body has not been specialized')
		}
		return
	}
	old_module := s.tc.cur_module
	old_file := s.tc.cur_file
	s.tc.cur_module = decl.module
	if file := s.tc.a.source_files[node.pos.id] {
		s.tc.cur_file = file.name
	}
	defer {
		s.tc.cur_module = old_module
		s.tc.cur_file = old_file
	}
	if nosuspend_foreign(*node) {
		if s.tc.declaration_has_attribute(decl.id, 'blocking') {
			s.report(decl.id, chain, anchor, 'C function `${decl.name}` is marked @[blocking]')
		} else if !s.tc.declaration_has_attribute(decl.id, 'nosuspend') {
			s.report(decl.id, chain, anchor, 'C function has no @[nosuspend] contract')
		}
		return
	}
	if s.tc.declaration_has_attribute(decl.id, 'blocking') {
		s.report(decl.id, chain, anchor, 'call to `${decl.name}` may suspend')
		return
	}
	if node.is_mut || s.tc.cur_file.ends_with('.vh') {
		s.report(decl.id, chain, anchor, 'function body is unavailable')
		return
	}
	old_located := s.located
	s.located = decl.id
	defer {
		s.located = old_located
	}
	mut bindings := map[string]u32{}
	for i in 0 .. node.children_count {
		child := s.tc.a.child_node(node, i)
		if child.kind == .param {
			bindings[child.value] = child.typ
		}
	}
	// Function bodies are direct children after the parameters, not block nodes.
	// Walk statements in order with lexical scopes so expired block bindings do
	// not shadow later direct calls and tuple bindings are all visible.
	for i in 0 .. node.children_count {
		if s.tc.a.child_node(node, i).kind != .param {
			s.walk(s.tc.a.child(node, i), decl, chain, anchor, mut bindings, false)
		}
	}
}

// nosuspend_decl_slots returns the child indices holding LHS declaration targets
// and RHS value expressions of a `decl_assign` node. The flat layout varies:
// a single `x := y` is `[LHS, RHS...]`; an if-guard `a, b := expr` is
// `[LHS0, RHS, LHS1, ...]` (one RHS, value = lhs count); a multi
// `a, b := c, d` interleaves as `[LHS0, RHS0, LHS1, RHS1, ...]`.
fn nosuspend_decl_slots(node flat.Node) ([]int, []int) {
	count := int(node.children_count)
	n := node.value.int()
	if n >= 2 && count == n + 1 {
		mut lhs := []int{cap: n}
		lhs << 0
		for i in 2 .. count {
			lhs << i
		}
		return lhs, [1]
	}
	if n >= 2 && count == 2 * n {
		mut lhs := []int{cap: n}
		mut rhs := []int{cap: n}
		for i in 0 .. count {
			if i % 2 == 0 {
				lhs << i
			} else {
				rhs << i
			}
		}
		return lhs, rhs
	}
	mut rhs := []int{cap: if count > 1 { count - 1 } else { 0 }}
	for i in 1 .. count {
		rhs << i
	}
	return [0], rhs
}

fn (mut s NoSuspendScan) add_nosuspend_binding(mut bindings map[string]u32, lhs_id flat.NodeId, rhs_id flat.NodeId) {
	lhs := s.tc.a.node(lhs_id)
	if lhs.kind != .ident || lhs.value == '' || lhs.value == '_' {
		return
	}
	mut typ := s.type_name(lhs_id, bindings)
	if typ == flat.source_type_unknown && s.tc.valid_node_id(rhs_id) {
		typ = s.type_name(rhs_id, bindings)
	}
	bindings[lhs.value] = typ
}

fn (s &NoSuspendScan) type_name(id flat.NodeId, parameters map[string]u32) u32 {
	if typ := s.tc.expr_type(id) { return typ.source_type_id() }
	node := s.tc.a.node(id)
	if node.typ != 0 { return node.typ }
	if node.kind == .ident {
		typ := parameters[node.value] or { flat.source_type_unknown }
		return if typ == 0 { flat.source_type_unknown } else { typ }
	}
	if node.kind == .selector && node.value in ['len', 'cap'] { return flat.source_type_int }
	if node.kind in [.struct_init, .cast_expr] && node.source_value_id() != 0 {
		return node.source_value_id()
	}
	if node.kind in [.paren, .prefix, .postfix] && node.children_count > 0 {
		child_id := s.tc.a.child(node, 0)
		if node.kind == .postfix && node.op == .not && s.tc.a.node(child_id).kind == .array_literal {
			literal := s.tc.a.node(child_id)
			return flat.source_type_fixed_array(literal.children_count, '', s.tc.array_literal_elem_type(*literal).source_type_id(), false)
		}
		child_type := s.type_name(child_id, parameters)
		if node.kind == .prefix && node.op == .amp {
			return flat.source_type_composition_one(.pointer, child_type)
		}
		if node.kind == .prefix && node.op == .mul {
			if !flat.source_type_shape(child_type).has(.pointer) {
				return child_type
			}
			return flat.source_type_syntax(child_type).raw_base()
		}
		return child_type
	}
	return match node.kind {
		.int_literal { flat.source_type_int }
		.float_literal { flat.source_type_f64 }
		.bool_literal { flat.source_type_bool }
		.string_literal { flat.source_type_string }
		.char_literal { flat.source_type_char }
		else { flat.source_type_unknown }
	}
}

// container_type returns the unaliased, dereferenced type of a container
// expression, falling back to the checker's resolved type.
fn (s &NoSuspendScan) container_type(id flat.NodeId, bindings map[string]u32) Type {
	mut sid := s.type_name(id, bindings)
	if sid == 0 || sid == flat.source_type_unknown {
		sid = s.tc.resolve_type(id).source_type_id()
	}
	if sid == 0 || sid == flat.source_type_unknown {
		return unknown_type('unresolved container')
	}
	return *unalias_type(unwrap_pointer(s.tc.parse_type(sid)))
}

fn (s &NoSuspendScan) has_control_exit(id flat.NodeId) bool {
	node := s.tc.a.node(id)
	if node.kind in [.return_stmt, .break_stmt, .continue_stmt, .goto_stmt] {
		return true
	}
	if node.kind in [.fn_literal, .lambda_expr] {
		return false
	}
	for i in 0 .. node.children_count {
		if s.has_control_exit(s.tc.a.child(node, i)) {
			return true
		}
	}
	return false
}

fn (s &NoSuspendScan) terminal(id flat.NodeId, decl NoSuspendFunction, bindings map[string]u32) bool {
	node := s.tc.a.node(id)
	if node.kind in [.block, .expr_stmt] && node.children_count > 0 {
		return s.terminal(s.tc.a.child(node, node.children_count - 1), decl, bindings)
	}
	if node.kind != .call || node.children_count == 0 {
		return false
	}
	callee := s.tc.a.child_node(node, 0)
	// A local binding spelling a terminal name is a function value, not the
	// terminating declaration. This covers both bare `exit()` and shadowed
	// module spellings such as `os.exit()` on a local `os`.
	if callee.kind == .ident && callee.value in bindings {
		return false
	}
	if callee.kind == .selector && callee.children_count > 0 {
		base := s.tc.a.child_node(callee, 0)
		if base.kind == .ident && base.value in bindings {
			return false
		}
	}
	name := s.tc.resolved_call_name(id) or { s.tc.call_display_name(*node) }
	if name in ['builtin.panic', 'os.exit', 'C.exit', 'C.abort'] {
		// Display names alone prove nothing: a local struct field can spell
		// `os.exit`. Require the resolved declaration from the intended module.
		if target := s.function(name, decl.module) {
			return target.module in ['builtin', 'os'] || target.name.starts_with('C.')
		}
		return false
	}
	if name in ['panic', 'exit', 'abort'] {
		if target := s.function(name, decl.module) {
			return target.module in ['builtin', 'os'] || target.name.starts_with('C.')
		}
	}
	return false
}

fn (mut s NoSuspendScan) walk(id flat.NodeId, decl NoSuspendFunction, chain []string, anchor flat.NodeId,
	mut bindings map[string]u32, callee_position bool) {
	if !s.tc.valid_node_id(id) {
		return
	}
	node := s.tc.a.node(id)
	old_located := s.located
	if s.has_source_position(id) {
		s.located = id
	}
	defer {
		s.located = old_located
	}
	// Lexical scopes: bindings added inside a block, loop body, branch, or
	// closure are visible only there and in later statements of the same scope.
	// Walking statements in order with cloned scope maps keeps expired inner
	// bindings from shadowing later direct calls.
	if node.kind == .decl_assign {
		lhs_slots, rhs_slots := nosuspend_decl_slots(*node)
		for rhs_idx in rhs_slots {
			if rhs_idx < int(node.children_count) {
				s.walk(s.tc.a.child(node, rhs_idx), decl, chain, anchor, mut bindings, false)
			}
		}
		for li in 0 .. lhs_slots.len {
			lhs_idx := lhs_slots[li]
			if lhs_idx >= int(node.children_count) {
				continue
			}
			rhs_idx := if li < rhs_slots.len {
				rhs_slots[li]
			} else if rhs_slots.len > 0 {
				rhs_slots[0]
			} else {
				-1
			}
			rhs_id := if rhs_idx >= 0 && rhs_idx < int(node.children_count) {
				s.tc.a.child(node, rhs_idx)
			} else {
				flat.empty_node
			}
			s.add_nosuspend_binding(mut bindings, s.tc.a.child(node, lhs_idx), rhs_id)
		}
		return
	}
	if node.kind == .block {
		mut inner := bindings.clone()
		for i in 0 .. node.children_count {
			s.walk(s.tc.a.child(node, i), decl, chain, anchor, mut inner, false)
		}
		return
	}
	if node.kind == .for_in_stmt {
		// `for x in ch` receives until the channel closes, which suspends.
		// The header is key, value, iterable, followed by direct body statements.
		if node.children_count >= 3 && node.value != '4'
			&& s.tc.a.child_node(node, 2).kind != .range {
			iterable := unalias_type(s.tc.parse_type(s.type_name(s.tc.a.child(node, 2),
				bindings)))
			if iterable is Channel {
				s.report(id, chain, anchor, 'channel iteration may suspend')
			}
		}
		mut header := node.value.int()
		if header < 3 {
			header = 3
		}
		if header > int(node.children_count) {
			header = int(node.children_count)
		}
		for i in 2 .. header {
			s.walk(s.tc.a.child(node, i), decl, chain, anchor, mut bindings, false)
		}
		mut body_scope := bindings.clone()
		for i in 0 .. 2 {
			if i >= int(node.children_count) {
				break
			}
			binding := s.tc.a.child_node(node, i)
			if binding.kind == .ident && binding.value != '' && binding.value != '_' {
				body_scope[binding.value] = s.type_name(s.tc.a.child(node, i), bindings)
			}
		}
		for i in header .. int(node.children_count) {
			s.walk(s.tc.a.child(node, i), decl, chain, anchor, mut body_scope, false)
		}
		return
	}
	if node.kind == .for_stmt {
		mut loop_scope := bindings.clone()
		for i in 0 .. node.children_count {
			s.walk(s.tc.a.child(node, i), decl, chain, anchor, mut loop_scope, false)
		}
		return
	}
	if node.kind == .if_expr && node.children_count > 0 {
		cond_node := s.tc.a.child_node(node, 0)
		if cond_node.kind == .decl_assign {
			lhs_slots, rhs_slots := nosuspend_decl_slots(*cond_node)
			for rhs_idx in rhs_slots {
				if rhs_idx < int(cond_node.children_count) {
					s.walk(s.tc.a.child(cond_node, rhs_idx), decl, chain, anchor, mut bindings, false)
				}
			}
			mut then_scope := bindings.clone()
			for li in 0 .. lhs_slots.len {
				lhs_idx := lhs_slots[li]
				if lhs_idx >= int(cond_node.children_count) {
					continue
				}
				rhs_idx := if li < rhs_slots.len {
					rhs_slots[li]
				} else if rhs_slots.len > 0 {
					rhs_slots[0]
				} else {
					-1
				}
				rhs_id := if rhs_idx >= 0 && rhs_idx < int(cond_node.children_count) {
					s.tc.a.child(cond_node, rhs_idx)
				} else {
					flat.empty_node
				}
				s.add_nosuspend_binding(mut then_scope, s.tc.a.child(cond_node, lhs_idx), rhs_id)
			}
			if node.children_count > 1 {
				s.walk(s.tc.a.child(node, 1), decl, chain, anchor, mut then_scope, false)
			}
			for i in 2 .. node.children_count {
				s.walk(s.tc.a.child(node, i), decl, chain, anchor, mut bindings, false)
			}
			return
		}
		s.walk(s.tc.a.child(node, 0), decl, chain, anchor, mut bindings, false)
		for i in 1 .. node.children_count {
			mut branch_scope := bindings.clone()
			s.walk(s.tc.a.child(node, i), decl, chain, anchor, mut branch_scope, false)
		}
		return
	}
	if node.kind in [.fn_literal, .lambda_expr] {
		mut closure_scope := bindings.clone()
		for i in 0 .. node.children_count {
			child := s.tc.a.child_node(node, i)
			if child.kind == .param {
				if child.value != '' && child.value != '_' {
					closure_scope[child.value] = child.typ
				}
				continue
			}
			s.walk(s.tc.a.child(node, i), decl, chain, anchor, mut closure_scope, false)
		}
		return
	}
	if node.kind == .select_stmt {
		s.report(id, chain, anchor, '`select` may suspend')
		if node.children_count > 0 {
			s.walk(s.tc.a.child(node, 0), decl, chain, anchor, mut bindings, false)
			for i in 1 .. node.children_count {
				mut branch_scope := bindings.clone()
				s.walk(s.tc.a.child(node, i), decl, chain, anchor, mut branch_scope, false)
			}
		}
		return
	}
	if node.kind in [.match_stmt, .comptime_if] {
		if node.children_count > 0 {
			s.walk(s.tc.a.child(node, 0), decl, chain, anchor, mut bindings, false)
			for i in 1 .. node.children_count {
				mut branch_scope := bindings.clone()
				s.walk(s.tc.a.child(node, i), decl, chain, anchor, mut branch_scope, false)
			}
			return
		}
	}
	if node.kind == .comptime_for {
		mut loop_scope := bindings.clone()
		for i in 0 .. node.children_count {
			s.walk(s.tc.a.child(node, i), decl, chain, anchor, mut loop_scope, false)
		}
		return
	}
	mut reason := ''
	match node.kind {
		.spawn_expr { reason = '`spawn` may suspend' }
		.asm_stmt { reason = 'inline assembly may suspend' }
		.debugger_stmt { reason = 'interactive debugger statement may suspend' }
		.lock_expr { reason = '`lock` may suspend' }
		.select_stmt { reason = '`select` may suspend' }
		.sql_expr { reason = 'SQL query may suspend on IO' }
		.comptime_if, .comptime_for {
			if !s.lowered {
				reason = 'unexpanded compile-time code cannot be proven non-suspending'
			}
		}
		.selector {
			if !callee_position && s.tc.expr_is_method_value(id) {
				reason = 'bound method value may suspend'
			}
		}
		.array_init {
			// A build lowers `[]T{...}` to builtin `__new_array*` calls, whose
			// bodies reach unannotated C allocation and panic paths.
			if s.tc.resolve_type(id) is Array {
				reason = nosuspend_array_init_reason
			}
		}
		.map_init {
			// Map literal entries lower to builtin `map__set` calls.
			if node.children_count > 0 {
				reason = nosuspend_map_access_reason
			}
		}
		.index {
			// A build lowers map indexing to builtin `map__get`/`map__set`
			// calls; reject it here too so `-check` agrees with builds.
			if !callee_position && node.children_count > 0
				&& s.container_type(s.tc.a.child(node, 0), bindings) is Map {
				reason = nosuspend_map_access_reason
			}
		}
		.prefix {
			if node.op == .arrow {
				reason = 'channel receive may suspend'
			}
		}
		.infix {
			if node.op == .arrow {
				reason = 'channel send may suspend'
			} else if node.op == .left_shift && node.children_count > 1
				&& s.container_type(s.tc.a.child(node, 0), bindings) is Array {
				// A build lowers `a << x` to builtin `array_push`/`push_many`.
				reason = nosuspend_array_append_reason
			} else {
				// The check-only tree never runs the transformer, so an
				// overloaded `a + b` is still an `.infix` node while a build
				// lowers it to a call. Resolve the operator method here so
				// both modes follow the same callee.
				s.walk_infix_operator(id, *node, decl, chain, anchor, bindings)
			}
		}
		.string_interp {
			// Like overloaded operators, interpolation still holds the
			// unexpanded `.string_interp` node in check mode while a build
			// lowers each part to explicit `str` calls.
			s.walk_string_interp(id, decl, chain, anchor, bindings)
		}
		.assign, .decl_assign, .selector_assign, .index_assign {
			// Compound assignment lowers to the LHS type's operator method.
			if node.kind != .decl_assign && node.op !in [.assign, .none]
				&& node.children_count >= 2 {
				operator := compound_assignment_infix_op(node.op) or { node.op }
				s.walk_implicit_operator(id, s.tc.a.child(node, 0), operator, decl, chain,
					anchor, bindings)
			}
		}
		.postfix {
			// `x++`/`x--` lower to the operand type's `+`/`-` method.
			if node.children_count > 0 && node.op in [.inc, .dec] {
				operator := if node.op == .inc { flat.Op.plus } else { flat.Op.minus }
				s.walk_implicit_operator(id, s.tc.a.child(node, 0), operator, decl, chain,
					anchor, bindings)
			}
		}
		.in_expr {
			// Map membership lowers to builtin `map__exists`.
			if node.children_count > 1
				&& s.container_type(s.tc.a.child(node, 1), bindings) is Map {
				reason = nosuspend_map_access_reason
			}
			// Membership compares each operand with the container's `==`.
			for i in 0 .. node.children_count {
				s.walk_implicit_operator(id, s.tc.a.child(node, i), .eq, decl, chain, anchor,
					bindings)
			}
		}
		.call {
			name := s.tc.resolved_call_name(id) or { s.tc.call_display_name(*node) }
			display := s.tc.call_display_name(*node)
			callee := s.tc.a.child_node(node, 0)
			mut indirect := false
			if callee.kind == .ident && callee.value in bindings {
				indirect = true
			}
			if callee.kind in [.index, .paren, .prefix, .call] {
				mut base := callee
				for base.children_count > 0 && base.kind in [.index, .paren, .prefix, .call] {
					base = s.tc.a.child_node(base, 0)
				}
				if base.kind == .ident && base.value in bindings {
					indirect = true
				}
			}
			if callee.kind == .selector && callee.children_count > 0 {
				receiver := unalias_type(unwrap_pointer(s.tc.parse_type(s.type_name(s.tc.a.child(callee,
					0), bindings))))
				if receiver is Interface {
					indirect = true
				} else if receiver is Struct {
					for field in s.tc.struct_fields_for_type(receiver.source_type_id()) {
						if field.name == callee.value && unalias_type(field.typ) is FnType {
							indirect = true
						}
					}
				} else if receiver is Unknown {
					// A local binding can shadow a module name (`os := ...; os.exit()`).
					// Without a proven receiver type the selector may be a
					// function field, so fail closed before any terminal exemption.
					base := s.tc.a.child_node(callee, 0)
					if base.kind == .ident && base.value in bindings {
						indirect = true
					}
				}
			}
			if callee.kind in [.fn_literal, .lambda_expr] {
				// An immediately invoked closure: its body is walked below as
				// the callee child, so there is no separate target to follow.
			} else if indirect {
				reason = 'indirect or interface call may suspend'
			} else if container_reason := nosuspend_lowered_container_call(name) {
				reason = container_reason
			} else if s.terminal(id, decl, bindings) && !s.has_control_exit(id) {
				// Terminating calls never resume, but their arguments are still
				// evaluated. Walk arguments below without following the callee.
				for i in 1 .. node.children_count {
					s.walk(s.tc.a.child(node, i), decl, chain, anchor, mut bindings, false)
				}
				return
			} else if s.nosuspend_blocking_call(name, display, decl.module) {
				reason = 'call to `${name}` may suspend'
			} else {
				if target_reason := s.follow_nosuspend_call(name, decl, chain, anchor, id) {
					reason = target_reason
				}
			}
		}
		else {}
	}
	if reason != '' {
		s.report(id, chain, anchor, reason)
	}
	for i in 0 .. node.children_count {
		if node.kind == .call && i == 0 {
			s.walk(s.tc.a.child(node, i), decl, chain, anchor, mut bindings, true)
		} else {
			s.walk(s.tc.a.child(node, i), decl, chain, anchor, mut bindings, false)
		}
	}
}

// follow_nosuspend_call walks a resolved callee for suspension effects. It
// returns a reason when the callee itself must be reported, and none after
// following the callee (nested reports are recorded during that walk).
fn (mut s NoSuspendScan) follow_nosuspend_call(name string, decl NoSuspendFunction, chain []string, anchor flat.NodeId, at flat.NodeId) ?string {
	target := s.function(name, decl.module) or {
		// Unresolvable targets include interface dispatch and missing bodies.
		return 'call to `${name}` has no analyzable function body or C contract'
	}
	target_node := s.tc.a.node(target.id)
	if nosuspend_foreign(*target_node) {
		if s.tc.declaration_has_attribute(target.id, 'blocking') {
			return 'C function `${target.name}` is marked @[blocking]'
		}
		if !s.tc.declaration_has_attribute(target.id, 'nosuspend') {
			return 'C function `${target.name}` has no @[nosuspend] contract'
		}
		return none
	}
	// Interface declarations have no body to verify.
	if target_node.kind == .empty {
		return 'call to `${name}` has no analyzable function body'
	}
	mut next_chain := chain.clone()
	next_chain << target.name
	// The first root call anchors reports in callees; a compiler-lowered call
	// has no position, so anchor at its enclosing source node instead.
	first_call := if s.tc.valid_node_id(anchor) {
		anchor
	} else if s.has_source_position(at) {
		at
	} else if s.has_source_position(s.located) {
		s.located
	} else {
		s.root.id
	}
	s.walk_function(target, next_chain, first_call)
	return none
}

// nosuspend_infix_operator_symbol maps an overloadable operator to its method
// name, matching the transformer's struct_operator_symbol.
fn nosuspend_infix_operator_symbol(op flat.Op) ?string {
	match op {
		.plus {
			return '+'
		}
		.minus {
			return '-'
		}
		.mul {
			return '*'
		}
		.power {
			return '**'
		}
		.div {
			return '/'
		}
		.mod {
			return '%'
		}
		.eq {
			return '=='
		}
		.ne {
			return '!='
		}
		.lt {
			return '<'
		}
		.gt {
			return '>'
		}
		.le {
			return '<='
		}
		.ge {
			return '>='
		}
		else {
			return none
		}
	}
}

// walk_infix_operator follows the user-defined operator method backing an
// infix expression. The check-only tree never runs the transformer, so an
// overloaded `a + b` is still an `.infix` node while a build lowers it to a
// call that the lowered scan follows. Resolving the method here keeps both
// modes in agreement.
fn (mut s NoSuspendScan) walk_infix_operator(id flat.NodeId, node flat.Node, decl NoSuspendFunction, chain []string, anchor flat.NodeId, bindings map[string]u32) {
	if node.op == .arrow || node.children_count < 2 {
		return
	}
	if node.op in [.plus, .eq, .ne, .lt, .gt, .le, .ge]
		&& s.nosuspend_infix_lowes_to_string_call(node, bindings) {
		// String concatenation, comparison, and ordering lower to builtin
		// `string__plus`/`string__eq`/comparison calls that have no
		// analyzable body (a literal `+` is folded instead and needs no
		// call), so the lowered scan always rejects them.
		s.report(id, chain, anchor, 'string operation may suspend')
	}
	if nosuspend_infix_operator_symbol(node.op) == none {
		return
	}
	lhs := s.tc.a.child(node, 0)
	lhs_sid := s.type_name(lhs, bindings)
	mut typ := *s.tc.parse_type(lhs_sid)
	if lhs_sid == 0 || lhs_sid == flat.source_type_unknown {
		typ = s.tc.resolve_type(lhs)
	}
	if typ.source_type_id() == 0 || typ.source_type_id() == flat.source_type_unknown {
		return
	}
	if !s.tc.comparison_calls_operator_method(&typ, node.op) {
		return
	}
	mut seen := map[u32]bool{}
	s.walk_operator_overloads(typ, node.op, decl, chain, anchor, id, mut seen)
}

// walk_implicit_operator follows the operator method behind a node that a
// build lowers to a call but which stays a plain node in check mode: compound
// assignment, postfix increment/decrement, and membership.
fn (mut s NoSuspendScan) walk_implicit_operator(id flat.NodeId, operand_id flat.NodeId, op flat.Op, decl NoSuspendFunction, chain []string, anchor flat.NodeId, bindings map[string]u32) {
	mut typ := *s.tc.parse_type(s.type_name(operand_id, bindings))
	if typ.source_type_id() == 0 || typ.source_type_id() == flat.source_type_unknown {
		typ = s.tc.resolve_type(operand_id)
	}
	if typ.source_type_id() == 0 || typ.source_type_id() == flat.source_type_unknown {
		return
	}
	if !s.tc.comparison_calls_operator_method(&typ, op) {
		return
	}
	mut seen := map[u32]bool{}
	s.walk_operator_overloads(typ, op, decl, chain, anchor, id, mut seen)
}

// nosuspend_infix_lowes_to_string_call reports whether an infix expression
// lowers to a builtin string helper call. It mirrors the transformer's string
// operator handling: with a string on either side the operation becomes a
// `string__plus`, `string__eq`, or comparison call, except a `+` of two string
// literals, which is folded into a single literal and needs no call.
fn (s &NoSuspendScan) nosuspend_infix_lowes_to_string_call(node flat.Node, bindings map[string]u32) bool {
	if node.op == .plus && node.children_count >= 2
		&& s.tc.a.child_node(node, 0).kind == .string_literal
		&& s.tc.a.child_node(node, 1).kind == .string_literal {
		return false
	}
	for i in 0 .. 2 {
		if i >= int(node.children_count) {
			break
		}
		sid := s.type_name(s.tc.a.child(node, i), bindings)
		mut clean := sid
		if clean == 0 || clean == flat.source_type_unknown {
			clean = s.tc.resolve_type(s.tc.a.child(node, i)).source_type_id()
		}
		if clean == 0 || clean == flat.source_type_unknown {
			continue
		}
		if unalias_type(s.tc.parse_type(clean)) is String {
			return true
		}
	}
	return false
}

// walk_operator_overloads walks every user-defined operator method that an
// infix operation on `typ` can invoke. It mirrors the checker's overload
// predicate: a direct method on the type itself, or (for `==`/`!=`) the
// element, field, and variant overloads a structural comparison expands to.
fn (mut s NoSuspendScan) walk_operator_overloads(typ Type, op flat.Op, decl NoSuspendFunction, chain []string, anchor flat.NodeId, at flat.NodeId, mut seen map[u32]bool) {
	// `!=` lowers to `==`, and `>`, `>=`, `<=` all lower to the type's `<`
	// method (reversed or negated); normalize to the underlying operator so
	// the overload is found however the comparison is spelled.
	sem_op := match op {
		.ne { flat.Op.eq }
		.gt, .ge, .le { flat.Op.lt }
		else { op }
	}
	raw := unalias_type(unwrap_pointer(typ))
	key := raw.source_type_id()
	// `seen` holds every type visited, not just the current path, matching the
	// checker's predicate: the question is whether any reachable type overloads
	// the operator, and a type explored once answers it.
	if seen[key] {
		return
	}
	seen[key] = true
	if raw is Struct || raw is Alias {
		if s.tc.type_has_infix_operator_method(raw, sem_op) {
			lookup := match op {
				.ne { '==' }
				.gt, .ge, .le { '<' }
				else { nosuspend_infix_operator_symbol(op) or { '' } }
			}
			mut resolved := false
			if lookup != '' {
				if info := s.tc.c_struct_infix_operator_call_info(op, typ) {
					if reason := s.follow_nosuspend_call(info.name, decl, chain,
						anchor, at)
					{
						s.report(at, chain, anchor, reason)
					}
					return
				}
				recv := resolve_type_name_for_method(raw)
				if recv != 0 {
					if method_key := s.tc.concrete_method_signature_key(recv, lookup) {
						if reason := s.follow_nosuspend_call(method_key, decl, chain,
							anchor, at)
						{
							s.report(at, chain, anchor, reason)
						}
						resolved = true
					}
				}
			}
			if !resolved {
				s.report(at, chain, anchor, 'operator `${lookup}` on this type may suspend')
			}
			return
		}
	}
	if sem_op != .eq {
		return
	}
	match raw {
		Alias {
			s.walk_operator_overloads(raw.base_type, op, decl, chain, anchor, at, mut seen)
		}
		Array, ArrayFixed {
			s.walk_operator_overloads(raw.elem_type, op, decl, chain, anchor, at, mut seen)
		}
		Map {
			s.walk_operator_overloads(raw.key_type, op, decl, chain, anchor, at, mut seen)
			s.walk_operator_overloads(raw.value_type, op, decl, chain, anchor, at, mut seen)
		}
		OptionType, ResultType {
			s.walk_operator_overloads(raw.base_type, op, decl, chain, anchor, at, mut seen)
		}
		Struct {
			for field in s.tc.struct_fields_for_type(raw.source_type_id()) {
				s.walk_operator_overloads(field.typ, op, decl, chain, anchor, at, mut seen)
			}
		}
		Interface {
			for impl_name_source_id in s.tc.interface_impl_names(raw.source_type_id()) {
				s.walk_operator_overloads(s.tc.parse_type(impl_name_source_id), op, decl,
					chain, anchor, at, mut seen)
			}
		}
		SumType {
			base := s.tc.sum_base_name(raw.source_type_id())
			for variant_source_id in s.tc.sum_types.type_ids(base) or { []u32{} } {
				variant_type := s.tc.parse_type(s.tc.concrete_sum_variant_name(raw.source_type_id(),
					variant_source_id))
				s.walk_operator_overloads(variant_type, op, decl, chain, anchor, at, mut seen)
			}
		}
		String {
			// A structural comparison reaching a string expands to a builtin
			// `string__eq` call, which the lowered scan cannot resolve.
			s.report(at, chain, anchor, 'string comparison may suspend')
		}
		else {}
	}
}

// walk_string_interp resolves the `str` conversions a string interpolation
// performs. The check-only tree still holds the unexpanded `.string_interp`
// node while a build lowers each part to explicit conversions; mirroring that
// lowering here keeps both modes in agreement: an interpolation that lowers
// to no calls (a single part of exactly `string` type, or nothing at all) is
// accepted, a part with a custom `str` method follows that method, and every
// other shape lowers to builtin conversion or join calls that the lowered
// scan rejects, so it is rejected here as well.
fn (mut s NoSuspendScan) walk_string_interp(id flat.NodeId, decl NoSuspendFunction, chain []string, anchor flat.NodeId, bindings map[string]u32) {
	node := s.tc.a.node(id)
	if node.children_count == 0 {
		return
	}
	if node.children_count == 1 {
		part := s.tc.a.child(node, 0)
		part_node := s.tc.a.child_node(node, 0)
		if part_node.kind != .directive {
			sid := s.type_name(part, bindings)
			mut clean := sid
			if clean == 0 || clean == flat.source_type_unknown {
				clean = s.tc.resolve_type(part).source_type_id()
			}
			if clean == flat.source_type_string {
				return
			}
			if clean != 0 && clean != flat.source_type_unknown {
				typ := s.tc.parse_type(clean)
				raw := unalias_type(unwrap_pointer(typ))
				if s.tc.array_accessor_type_has_custom_str_method(raw) {
					recv := resolve_type_name_for_method(raw)
					if recv != 0 {
						if method_key := s.tc.concrete_method_signature_key(recv, 'str') {
							if reason := s.follow_nosuspend_call(method_key, decl, chain,
								anchor, part)
							{
								s.report(part, chain, anchor, reason)
							}
							return
						}
					}
				}
			}
		}
	}
	s.report(id, chain, anchor, 'string interpolation may suspend')
}
