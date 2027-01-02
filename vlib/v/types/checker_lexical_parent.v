module types

import v.flat

// Each checker owns its topology memo, including read-only reachability forks.
// Scope bindings and smartcast types are deliberately not cached here.
@[heap]
struct LexicalParentMemo {
mut:
	generation  u32 = 1
	nodes_len   int
	parents_len int
	ids         [2048]int
	generations [2048]u32
	parents     [2048]flat.NodeId
	children    [2048]flat.NodeId
	depths      [2048]int
}

fn (mut memo LexicalParentMemo) invalidate() {
	memo.generation++
	if memo.generation == 0 {
		memo.generations = [2048]u32{}
		memo.generation = 1
	}
}

fn (tc &TypeChecker) invalidate_lexical_parent_memo() {
	if !isnil(tc.lexical_parent_memo) {
		mut memo := tc.lexical_parent_memo
		memo.invalidate()
	}
}

// lexical_parent_link skips ancestors that cannot affect lexical narrowing.
// `child` is the immediate child of the returned parent, so branch selection and
// preceding-write checks still use the same node as the ordinary parent walk.
// Keep the full distance: match narrowing has a 64-parent limit, while if/for
// narrowing remains available beyond that limit.
@[direct_array_access; inline]
fn (tc &TypeChecker) lexical_parent_link(id flat.NodeId) (flat.NodeId, flat.NodeId, int) {
	initial_idx := int(id)
	if initial_idx < 0 || initial_idx >= tc.parsed_nodes_len {
		return flat.empty_node, id, 1
	}
	memo := tc.lexical_parent_memo
	if !isnil(memo) && memo.nodes_len == tc.a.nodes.len
		&& memo.parents_len == tc.parsed_nodes_len {
		slot := initial_idx & 2047
		if memo.generations[slot] == memo.generation && memo.ids[slot] == initial_idx {
			return memo.parents[slot], memo.children[slot], memo.depths[slot]
		}
	}
	return tc.lexical_parent_link_miss(id)
}

@[direct_array_access]
fn (tc &TypeChecker) lexical_parent_link_miss(id flat.NodeId) (flat.NodeId, flat.NodeId, int) {
	initial_idx := int(id)
	mut wtc := unsafe { tc }
	if isnil(wtc.lexical_parent_memo) {
		wtc.lexical_parent_memo = &LexicalParentMemo{
			nodes_len:   tc.a.nodes.len
			parents_len: tc.parsed_nodes_len
		}
	}
	mut memo := wtc.lexical_parent_memo
	if memo.nodes_len != tc.a.nodes.len || memo.parents_len != tc.parsed_nodes_len {
		memo.invalidate()
		memo.nodes_len = tc.a.nodes.len
		memo.parents_len = tc.parsed_nodes_len
	}
	initial_slot := initial_idx & 2047
	if memo.generations[initial_slot] == memo.generation && memo.ids[initial_slot] == initial_idx {
		return memo.parents[initial_slot], memo.children[initial_slot], memo.depths[initial_slot]
	}
	// The walk stops at the nearest branch or function, a few levels up; the
	// rare deeper nodes of a path are not memoized rather than zeroing a large
	// buffer on every miss (nearly every queried leaf is one).
	mut path := [16]flat.NodeId{}
	mut path_len := 0
	mut current := id
	mut parent := flat.empty_node
	mut child := id
	mut depth := 0
	for {
		idx := int(current)
		if idx < 0 || idx >= tc.parsed_nodes_len {
			break
		}
		slot := idx & 2047
		if memo.generations[slot] == memo.generation && memo.ids[slot] == idx {
			parent = memo.parents[slot]
			child = memo.children[slot]
			depth += memo.depths[slot]
			break
		}
		if path_len < path.len {
			path[path_len] = current
			path_len++
		}
		child = current
		parent = tc.parsed_parent_id(current)
		depth++
		if !tc.valid_node_id(parent)
			|| tc.a.nodes[int(parent)].kind in [.if_expr, .for_stmt, .match_branch, .match_stmt,
				.fn_decl, .fn_literal, .lambda_expr] {
			break
		}
		current = parent
	}
	for i in 0 .. path_len {
		idx := int(path[i])
		slot := idx & 2047
		memo.ids[slot] = idx
		memo.parents[slot] = parent
		memo.children[slot] = child
		memo.depths[slot] = depth - i
		memo.generations[slot] = memo.generation
	}
	return parent, child, depth
}

// SmartcastKeyFilter holds every expression key that a lexical smartcast in the
// node range [lo, hi] of one function can narrow: the subjects of its `is`
// tests (negated or not), the operands of its `== none` / `!= none` (or nil)
// comparisons, and its match subjects. Every narrowing the lexical walk finds
// is named by one of them, also through a bool condition saved in a local
// (whose initializer is in the same function). It also records whether the
// range has an `unsafe` block at all. Both are taken on the first query of the
// range.
@[heap]
struct SmartcastKeyFilter {
mut:
	lo               int = -1
	hi               int = -1
	ready            bool
	has_unsafe_block bool
	// Whether the range has an identifier spelled as a bare generic name (one
	// uppercase letter) and a match branch with several patterns: the walks
	// that look for one in a subtree or up the parents skip a range without.
	has_bare_generic_ident         bool
	has_multi_pattern_match_branch bool
	has_goto                       bool
	keys                           []string
	index                          map[string]bool
	// For a local name, whether the subtree of each node of the range may write
	// it. The table of `queried_name` is in use during an option narrowing query.
	name_writes    map[string][]bool
	queried_name   string
	queried_writes []bool
	// The source text last read for a node of the bodies checked with this
	// filter (see checked_body_source_text): the nodes of a body share a file.
	source_id    int = -1
	source       string
	by_file_id   int = -1
	by_file_text string
}

const smartcast_key_filter_linear = 16

fn (mut filter SmartcastKeyFilter) arm(lo int, hi int) {
	filter.lo = lo
	filter.hi = hi
	filter.ready = false
}

fn (mut filter SmartcastKeyFilter) add(key string) {
	if key.len == 0 {
		return
	}
	if filter.index.len > 0 {
		filter.index[key] = true
		return
	}
	if key in filter.keys {
		return
	}
	filter.keys << keep_string(key)
	if filter.keys.len > smartcast_key_filter_linear {
		for k in filter.keys {
			filter.index[k] = true
		}
	}
}

fn (filter &SmartcastKeyFilter) has(key string) bool {
	if filter.index.len > 0 {
		return key in filter.index
	}
	return key in filter.keys
}

@[direct_array_access]
fn (tc &TypeChecker) collect_smartcast_keys(mut filter SmartcastKeyFilter) {
	filter.keys.clear()
	if filter.index.len > 0 {
		filter.index.clear()
	}
	filter.has_unsafe_block = false
	filter.has_bare_generic_ident = false
	filter.has_multi_pattern_match_branch = false
	filter.has_goto = false
	if filter.name_writes.len > 0 {
		filter.name_writes.clear()
	}
	hi := int_min(filter.hi, tc.a.nodes.len - 1)
	for i in filter.lo .. hi + 1 {
		node := unsafe { &tc.a.nodes[i] }
		match node.kind {
			.block {
				if node.value == 'unsafe' {
					filter.has_unsafe_block = true
				}
			}
			.ident {
				// value_text() is the value when there is one; only a nameless
				// identifier spells its text from its source id.
				if !filter.has_bare_generic_ident {
					if node.value.len > 0 {
						filter.has_bare_generic_ident = source_text_is_bare_generic(node.value)
					} else {
						filter.has_bare_generic_ident = source_text_is_bare_generic(node.value_text())
					}
				}
			}
			.goto_stmt {
				filter.has_goto = true
			}
			.match_branch {
				if !filter.has_multi_pattern_match_branch && node.value != 'else'
					&& node.value.int() >= 2 {
					filter.has_multi_pattern_match_branch = true
				}
			}
			.is_expr, .match_stmt {
				if node.children_count > 0 {
					filter.add(tc.expr_key(tc.a.child(node, 0)))
				}
			}
			.infix {
				if node.op in [.eq, .ne] && node.children_count >= 2 {
					lhs := tc.a.child(node, 0)
					rhs := tc.a.child(node, 1)
					if tc.a.node(lhs).kind in [.none_expr, .nil_literal]
						|| tc.a.node(rhs).kind in [.none_expr, .nil_literal] {
						filter.add(tc.expr_key(lhs))
						filter.add(tc.expr_key(rhs))
					}
				}
			}
			else {}
		}
	}
	filter.ready = true
}

// checked_body_source_text is `tc.source_texts_by_id[file_id]`. While function
// bodies are checked (see check_fn_items_serial) the source texts are complete,
// and the text of the file asked for last is answered without a map lookup.
@[inline]
fn (tc &TypeChecker) checked_body_source_text(file_id int) ?string {
	mut filter := tc.smartcast_key_filter
	if isnil(filter) {
		return tc.source_texts_by_id[file_id] or { return none }
	}
	if filter.source_id == file_id {
		return filter.source
	}
	source := tc.source_texts_by_id[file_id] or { return none }
	filter.source_id = file_id
	filter.source = source
	return source
}

@[inline]
fn (tc &TypeChecker) ensure_smartcast_filter(idx int) bool {
	if isnil(tc.smartcast_key_filter) {
		return false
	}
	mut filter := tc.smartcast_key_filter
	if idx < filter.lo || idx > filter.hi || filter.lo < 0 {
		return false
	}
	if !filter.ready {
		tc.collect_smartcast_keys(mut filter)
	}
	return true
}

// begin_name_write_query makes subtree_ends_narrowing skip the subtrees of the function
// being checked that cannot write the local `name`, until end_name_write_query. Each of
// many reads in a long body scans the same statements; the table is taken once.
fn (tc &TypeChecker) begin_name_write_query(id flat.NodeId, name string) {
	// A write through a pointer alias names another binding.
	if tc.fn_context.pointer_binding_value_keys.len > 0 || !tc.ensure_smartcast_filter(int(id)) {
		return
	}
	mut filter := tc.smartcast_key_filter
	if name !in filter.name_writes {
		filter.name_writes[name] = tc.collect_name_writes(filter.lo, int_min(filter.hi, tc.a.nodes.len - 1), name)
	}
	filter.queried_name = name
	filter.queried_writes = filter.name_writes[name]
}

fn (tc &TypeChecker) end_name_write_query() {
	if !isnil(tc.smartcast_key_filter) {
		mut filter := tc.smartcast_key_filter
		filter.queried_name = ''
	}
}

// subtree_lacks_name_write reports that the query in progress is about `key` and that
// nothing below `id` can write it.
@[direct_array_access; inline]
fn (tc &TypeChecker) subtree_lacks_name_write(id flat.NodeId, key string) bool {
	if isnil(tc.smartcast_key_filter) || tc.smartcast_key_filter.queried_name.len == 0 {
		return false
	}
	filter := tc.smartcast_key_filter
	offset := int(id) - filter.lo
	return offset >= 0 && offset < filter.queried_writes.len && !filter.queried_writes[offset]
		&& filter.queried_name == key
}

// collect_name_writes marks the nodes in [lo, hi] that may write the local `name`, and
// their parents. It covers every write that subtree_ends_narrowing finds; the receiver
// of any method call counts, as the method is not resolved here.
@[direct_array_access]
fn (tc &TypeChecker) collect_name_writes(lo int, hi int, name string) []bool {
	mut writes := []bool{len: hi - lo + 1}
	for i in lo .. hi + 1 {
		if !tc.node_may_write_name(unsafe { &tc.a.nodes[i] }, name) {
			continue
		}
		mut current := flat.NodeId(i)
		for int(current) >= lo && int(current) <= hi && !writes[int(current) - lo] {
			writes[int(current) - lo] = true
			current = tc.direct_parent_id(current)
		}
	}
	return writes
}

fn (tc &TypeChecker) node_may_write_name(node &flat.Node, name string) bool {
	if node.kind in [.assign, .decl_assign] {
		// `lhs0, rhs0, lhs1, rhs1` or, for multiple returns, `lhs0, rhs, lhs1, lhs2`.
		for i, child_id in tc.a.children_of(node) {
			if i != 1 && tc.expr_key_matches(child_id, name) {
				return true
			}
		}
	} else if node.kind == .call {
		for i, child_id in tc.a.children_of(node) {
			if i == 0 {
				callee := tc.nonempty_node_of_kind(child_id, .selector) or { continue }
				if tc.expr_key_matches(tc.a.child(callee, 0), name) {
					return true
				}
			} else if key := tc.expr_mut_arg_key(child_id) {
				if key == name {
					return true
				}
			}
		}
	}
	return false
}

// node_outside_unsafe_blocks reports that the node `idx` of the function being
// checked has no `unsafe` block around it, as that function has none.
fn (tc &TypeChecker) node_outside_unsafe_blocks(idx int) bool {
	return tc.ensure_smartcast_filter(idx) && !tc.smartcast_key_filter.has_unsafe_block
}

// lexical_smartcast_key_unused reports that no lexical smartcast of the
// function being checked can narrow `key` at the node `idx`.
@[inline]
fn (tc &TypeChecker) lexical_smartcast_key_unused(idx int, key string) bool {
	return tc.ensure_smartcast_filter(idx) && !tc.smartcast_key_filter.has(key)
}

// fn_range_lacks_bare_generic_ident reports that no identifier of the function
// being checked, which the node `idx` is in, is spelled as a bare generic name
// (see expr_has_unresolved_generic_name_ident).
@[inline]
fn (tc &TypeChecker) fn_range_lacks_bare_generic_ident(idx int) bool {
	return tc.ensure_smartcast_filter(idx) && !tc.smartcast_key_filter.has_bare_generic_ident
}

// fn_range_lacks_multi_pattern_match reports that no match branch of the
// function being checked, which the node `idx` is in, has several patterns
// (see ident_is_multi_pattern_match_subject).
@[inline]
fn (tc &TypeChecker) fn_range_lacks_multi_pattern_match(idx int) bool {
	return tc.ensure_smartcast_filter(idx) && !tc.smartcast_key_filter.has_multi_pattern_match_branch
}

// lexical_smartcasts_unused rules out lexical narrowing of this expression
// without allocating its composite key when the function has few smartcasts.
@[inline]
fn (tc &TypeChecker) lexical_smartcasts_unused(idx int) bool {
	if !tc.ensure_smartcast_filter(idx) {
		return false
	}
	filter := tc.smartcast_key_filter
	if filter.index.len > 0 {
		// A function with many keys indexes them. An identifier's key is its
		// own text, so its absence is answered without building anything;
		// other expressions still take the keyed path.
		node := tc.node_of_kind(flat.NodeId(idx), .ident) or { return false }
		key := node.value_text()
		return key.len > 0 && valid_string_data(key) && key !in filter.index
	}
	return !filter.keys.any(tc.expr_key_matches(flat.NodeId(idx), it))
}
