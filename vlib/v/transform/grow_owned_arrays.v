module transform

import v.flat
import v.types

// Growing an array (`ensure_cap`) copies its elements to a new buffer. The old
// buffer can only be freed when no other array header, slice or pointer still
// refers to it, which the runtime cannot know: array copies share `.data`
// without any tracking. Under -autofree and without a garbage collector, every
// outgrown buffer therefore leaks.
//
// collect_grow_owned_arrays proves the common case where it is safe: a local
// `mut a := []T{...}` (or a literal) declared directly in the statement list
// `body_ids` (a function body or any block nested in it, such as a loop body),
// whose every later use in that list is one of
//   - `a << x` as a statement, where `x` does not mention `a`,
//   - `a.len` and `a.cap`,
//   - `a[i]` as a plain element read or write (never sliced, never with `&`
//     or `mut`, never as a method receiver, and only bound to a local when the
//     element is a scalar), and
//   - `for x in a` (not `for mut`) whose body does not push to `a`,
// plus an optional `return a` as the last statement of the list. Nothing can
// then hold the buffer while `a` grows, so the transformer sets `.noslices`
// right after the declaration (ensure_cap then frees each outgrown buffer, as
// it already does for builtin code that sets the flag itself) and clears it
// again before `return a`, so the caller's copy keeps the default behaviour.
// The local goes out of scope at the end of the list, so later statements of
// enclosing lists cannot refer to it. transform_stmts calls this for each list
// while grow_owned_enabled is set for the current function.
fn (mut t Transformer) collect_grow_owned_arrays(body_ids []flat.NodeId) {
	if body_ids.len == 0 {
		return
	}
	for i, id in body_ids {
		name, elem := t.grow_owned_candidate(id) or { continue }
		mut scan := GrowOwnedScan{
			name:      name
			decl:      id
			elem:      elem
			last_stmt: body_ids[body_ids.len - 1]
		}
		for j in i + 1 .. body_ids.len {
			t.grow_owned_scan(mut scan, body_ids[j], 0)
			if scan.rejected {
				break
			}
		}
		if scan.rejected || !scan.grows {
			continue
		}
		t.grow_owned_decls[int(id)] = name
		if scan.returned {
			t.grow_owned_returns[int(scan.last_stmt)] = name
		}
	}
}

struct GrowOwnedScan {
	name      string
	decl      flat.NodeId
	elem      string
	last_stmt flat.NodeId
mut:
	rejected bool
	grows    bool
	returned bool
	// path holds the ancestors of the node being scanned, with the position of
	// the next one among their children.
	path []GrowOwnedStep
}

struct GrowOwnedStep {
	node flat.NodeId
	pos  int
}

// grow_owned_candidate returns the name and element type of `mut a := []T{...}`
// or `mut a := [x, y]` (a fresh buffer that nothing else refers to yet).
fn (t &Transformer) grow_owned_candidate(id flat.NodeId) ?(string, string) {
	if int(id) < 0 || int(id) >= t.a.nodes.len {
		return none
	}
	node := t.a.nodes[int(id)]
	if node.kind != .decl_assign || !node.is_mut || node.op != .assign || node.children_count != 2 {
		return none
	}
	lhs_id := t.a.child(&node, 0)
	rhs_id := t.a.child(&node, 1)
	if int(lhs_id) < 0 || int(rhs_id) < 0 {
		return none
	}
	lhs := t.a.nodes[int(lhs_id)]
	rhs := t.a.nodes[int(rhs_id)]
	name := lhs.value_text()
	if lhs.kind != .ident || name.len == 0 || name == '_' {
		return none
	}
	match rhs.kind {
		.array_init {
			typ := flat.source_type_name(rhs.typ)
			if !typ.starts_with('[]') {
				return none
			}
			return name, typ[2..]
		}
		.array_literal {
			if rhs.children_count == 0 {
				return none
			}
			return name, ''
		}
		else {
			return none
		}
	}
}

// grow_owned_scan rejects the candidate on any use of `name` that is not listed
// on collect_grow_owned_arrays. `iterating` counts the enclosing `for x in a`.
fn (t &Transformer) grow_owned_scan(mut s GrowOwnedScan, id flat.NodeId, iterating int) {
	if s.rejected || int(id) < 0 || int(id) >= t.a.nodes.len {
		return
	}
	node := t.a.nodes[int(id)]
	match node.kind {
		.ident {
			if node.value_text() == s.name && !t.grow_owned_ident_use_ok(mut s) {
				s.rejected = true
			}
			return
		}
		.infix {
			if node.op == .left_shift && node.children_count == 2
				&& t.grow_owned_is_name(t.a.child(&node, 0), s.name) {
				// `a << x`: only as a statement, outside defers, closures and loops
				// over `a`, and `x` must not refer to the buffer being replaced.
				if s.path.len == 0 || t.a.nodes[int(s.path.last().node)].kind != .expr_stmt
					|| iterating > 0 || t.grow_owned_mentions(t.a.child(&node, 1), s.name) {
					s.rejected = true
					return
				}
				s.grows = true
				return
			}
		}
		.for_in_stmt {
			if node.children_count > 2 && t.grow_owned_is_name(t.a.child(&node, 2), s.name) {
				if node.op != .none || node.value_text() != '3' {
					s.rejected = true
					return
				}
				for i in 0 .. node.children_count {
					if i == 2 {
						continue
					}
					s.path << GrowOwnedStep{id, i}
					t.grow_owned_scan(mut s, t.a.child(&node, i), iterating + 1)
					s.path.pop()
					if s.rejected {
						return
					}
				}
				return
			}
		}
		.defer_stmt, .fn_literal, .lambda_expr, .spawn_expr, .comptime_for, .asm_stmt, .sql_expr {
			// Code that may run later, elsewhere, or that this scan cannot read.
			if t.grow_owned_mentions(id, s.name) {
				s.rejected = true
			}
			return
		}
		else {}
	}
	for i in 0 .. node.children_count {
		s.path << GrowOwnedStep{id, i}
		t.grow_owned_scan(mut s, t.a.child(&node, i), iterating)
		s.path.pop()
		if s.rejected {
			return
		}
	}
}

// grow_owned_ident_use_ok reports whether one occurrence of `a` is a use that
// keeps no reference to its buffer. Pushes and loops are handled by the caller.
fn (t &Transformer) grow_owned_ident_use_ok(mut s GrowOwnedScan) bool {
	if s.path.len == 0 {
		return false
	}
	parent := s.path.last().node
	pos := s.path.last().pos
	p := t.a.nodes[int(parent)]
	match p.kind {
		.selector {
			return pos == 0 && p.value_text() in ['len', 'cap'] && p.op in [.none, .dot]
		}
		.index {
			if pos != 0 || p.is_mut || p.op != .none || p.value_text().len > 0 || p.children_count != 2 {
				return false
			}
			return t.grow_owned_index_use_ok(s)
		}
		.return_stmt {
			if parent == s.last_stmt && p.children_count == 1 {
				s.returned = true
				return true
			}
			return false
		}
		else {
			return false
		}
	}
}

// grow_owned_index_use_ok checks how the element read `a[i]` is consumed: it may
// be computed with, passed by value, written, or (for scalars) copied, but never
// addressed, borrowed by a loop, called as a receiver or kept as a view.
fn (t &Transformer) grow_owned_index_use_ok(s GrowOwnedScan) bool {
	if s.path.len < 2 {
		return false
	}
	user := t.a.nodes[int(s.path[s.path.len - 2].node)]
	pos := s.path[s.path.len - 2].pos
	match user.kind {
		.infix, .string_interp {
			return true
		}
		.call {
			return pos > 0 && t.grow_owned_call_arg_by_value(s.path[s.path.len - 2].node, user,
				pos)
		}
		.index {
			return pos > 0
		}
		.index_assign {
			return true
		}
		.postfix {
			return user.op in [.inc, .dec]
		}
		.decl_assign, .assign {
			return pos > 0 && s.elem in grow_owned_scalar_types
		}
		else {
			return false
		}
	}
}

// grow_owned_call_arg_by_value reports whether argument `pos` of `call` is proven to be
// passed by value. A `&T` parameter takes `a[i]` by address implicitly, and an interface
// or sum type parameter can keep a reference to it, so a later append would leave the
// callee holding freed memory. Calls whose parameters can't be resolved are rejected.
fn (t &Transformer) grow_owned_call_arg_by_value(call_id flat.NodeId, call flat.Node, pos int) bool {
	if isnil(t.tc) || call.children_count == 0 {
		return false
	}
	callee := t.a.child_node(&call, 0)
	if callee.kind == .ident && t.var_type(callee.value_text()) != 0 {
		// A function value: its parameters aren't known here.
		return false
	}
	name := t.call_name_for_node(call_id, call)
	if name == '' || (t.tc.fn_variadic[name] or { false }) {
		return false
	}
	params := t.tc.fn_param_types[name] or { return false }
	idx := pos - 1 + t.call_param_offset(name, call, params)
	if idx < 0 || idx >= params.len {
		return false
	}
	param := types.unalias_type(&params[idx])
	return match param {
		types.Pointer, types.Interface, types.SumType, types.Unknown, types.Void { false }
		else { true }
	}
}

const grow_owned_scalar_types = ['int', 'i8', 'i16', 'i32', 'i64', 'u8', 'u16', 'u32', 'u64', 'byte',
	'rune', 'f32', 'f64', 'bool', 'isize', 'usize', 'char']

fn (t &Transformer) grow_owned_is_name(id flat.NodeId, name string) bool {
	if int(id) < 0 || int(id) >= t.a.nodes.len {
		return false
	}
	node := t.a.nodes[int(id)]
	return node.kind == .ident && node.value_text() == name
}

// grow_owned_mentions reports whether an identifier spelled `name` occurs in `id`.
fn (t &Transformer) grow_owned_mentions(id flat.NodeId, name string) bool {
	if int(id) < 0 || int(id) >= t.a.nodes.len {
		return false
	}
	node := t.a.nodes[int(id)]
	if node.kind == .ident && node.value_text() == name {
		return true
	}
	for i in 0 .. node.children_count {
		if t.grow_owned_mentions(t.a.child(&node, i), name) {
			return true
		}
	}
	return false
}

// make_grow_owned_flag_stmt builds `a.own_grown_buffers()` or `a.share_grown_buffers()`.
fn (mut t Transformer) make_grow_owned_flag_stmt(name string, method string) flat.NodeId {
	t.mark_fn_used('array.${method}')
	return t.make_expr_stmt(t.make_method_call(t.make_ident(name), method, []flat.NodeId{}))
}
