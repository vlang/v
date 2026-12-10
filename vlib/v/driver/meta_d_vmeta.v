module driver

import v.eval
import v.flat
import v.meta
import v.pref
import v.types

struct MetaRequest {
	id            flat.NodeId
	expression    flat.NodeId
	module_name   string
	file_name     string
	implicit_enum bool
}

// prepare_meta_expressions evaluates before declaration collection so the resulting
// constants can also supply enum values and fixed-array bounds. The original expression
// stays attached for normal type checking, including generic instance validation.
fn prepare_meta_expressions(mut a flat.FlatAst, prefs &pref.Preferences) []types.TypeError {
	return prepare_meta_pass(mut a, prefs, unsafe { nil })
}

// The second pass sees checked generic instances and can select deferred type
// conditions. Evaluating an unknown branch before that would execute dead code.
fn prepare_deferred_meta_expressions(mut a flat.FlatAst, prefs &pref.Preferences,
	tc &types.TypeChecker) []types.TypeError {
	return prepare_meta_pass(mut a, prefs, tc)
}

fn prepare_meta_pass(mut a flat.FlatAst, prefs &pref.Preferences,
	tc &types.TypeChecker) []types.TypeError {
	if !a.has_meta_requests {
		return []
	}
	mut runner := eval.new(prefs)
	runner.prepare_comptime(&a) or {
		return [types.TypeError{
			kind: .compile_error
			msg:  'compile-time evaluation failed: ${err.msg()}'
		}]
	}
	mut requests := []MetaRequest{}
	mut seen := map[int]bool{}
	mut errors := []types.TypeError{}
	for file in a.nodes {
		if file.kind != .file {
			continue
		}
		mut module_name := 'main'
		for i in 0 .. file.children_count {
			child := a.child_node(&file, i)
			if child.kind == .module_decl {
				module_name = child.value
				break
			}
		}
		for i in 0 .. file.children_count {
			collect_meta_requests(&a, a.child(&file, i), module_name, file.value,
				tc, mut runner, mut seen, mut requests, mut errors)
		}
	}
	if !isnil(tc) {
		// Concrete instances have explicit roots but are not children of the
		// source file: monomorphization appends separate file-context markers.
		for id, _ in a.specialized_fn_nodes {
			collect_meta_requests(&a, flat.NodeId(id), a.specialized_fn_modules[id],
				a.specialized_fn_files[id], tc, mut runner, mut seen, mut requests, mut errors)
		}
	}
	if requests.len == 0 {
		return errors
	}
	if prefs.check_overflow {
		for request in requests {
			errors << meta_expression_error(a.nodes[int(request.id)], request,
				'compile-time evaluation does not support `-check-overflow`')
		}
		return errors
	}
	runtime_bindings := meta_request_runtime_bindings(&a, requests, tc)
	for request in requests {
		original := a.nodes[int(request.id)]
		context := (runtime_bindings[int(request.id)] or { map[string]u32{} }).clone()
		runner.comptime_runtime_bindings = context.keys()
		runner.comptime_runtime_types = context.clone()
		if !isnil(tc) {
			meta_annotate_request_types(mut a, request.expression, tc)
		}
		value := runner.evaluate_comptime(request.expression, request.module_name,
			request.file_name, prefs.meta_limit) or {
			// Existing enum expressions may mix C symbols with known attributed calls.
			// Keep that symbolic lowering, but never hide an explicit execution error
			// or a failed assertion, panic, or exhausted evaluation budget.
			if request.implicit_enum && meta_enum_depends_on_c(err.msg()) {
				continue
			}
			errors << meta_expression_error(original, request, err.msg())
			continue
		}
		// Make a separate literal and preserve the original source subtree, so a
		// successful interpreter result cannot erase an invalid argument or expression.
		literal := a.add_node(flat.Node{
			...original
			typ: runner.comptime_result_type
		})
		meta.materialize(mut a, value, literal, &runner) or {
			errors << meta_expression_error(original, request, err.msg())
			continue
		}
		source := if request.id == request.expression {
			a.add_node(original)
		} else {
			request.expression
		}
		start := a.children.len
		a.add_child(literal)
		a.add_child(source)
		a.set_node(request.id, flat.Node{
			kind:           .paren
			value:          '__v3_comptime_value'
			children_start: i32(start)
			children_count: 2
			pos:            original.pos
		})
	}
	return errors
}

// Semantic checking caches expression types before the later annotation pass.
// Make those types available to sizeof/typeof without reading a runtime value.
fn meta_annotate_request_types(mut a flat.FlatAst, root flat.NodeId, tc &types.TypeChecker) {
	mut stack := [root]
	mut seen := map[int]bool{}
	for stack.len > 0 {
		id := stack.pop()
		if int(id) < 0 || int(id) >= a.nodes.len || seen[int(id)] {
			continue
		}
		seen[int(id)] = true
		mut node := a.nodes[int(id)]
		if node.typ == 0 {
			if checked := tc.expr_type(id) {
				if checked !is types.Unknown && checked !is types.Void {
					node.typ = checked.source_type_id()
					a.set_node(id, node)
				}
			}
		}
		for i in 0 .. node.children_count {
			stack << a.child(&node, i)
		}
	}
}

fn meta_enum_depends_on_c(message string) bool {
	mut reason := message.all_before('\ncompile-time call stack:')
	for _ in 0 .. 64 {
		if reason.starts_with('v.eval: unknown variable `C` in `')
			|| reason.starts_with('v.eval: unsupported native constant `C.')
			|| reason == 'preceding enum member depends on C' {
			return true
		}
		if reason.starts_with('v.eval: C-backed enum field `') && reason.ends_with(')') {
			separator := '` is not supported ('
			start := reason.index(separator) or { return false }
			reason = reason[start + separator.len..reason.len - 1]
		} else if reason.starts_with('vmeta: constant `') {
			separator := '`: '
			start := reason.index(separator) or { return false }
			reason = reason[start + separator.len..]
		} else {
			return false
		}
	}
	return false
}

fn meta_has_explicit_request(a &flat.FlatAst, id flat.NodeId) bool {
	if int(id) < 0 || int(id) >= a.nodes.len {
		return false
	}
	node := a.node(id)
	if node.kind == .paren && node.value == '__v3_comptime' {
		return true
	}
	for i in 0 .. node.children_count {
		if meta_has_explicit_request(a, a.child(node, i)) {
			return true
		}
	}
	return false
}

fn collect_meta_requests(a &flat.FlatAst, id flat.NodeId, module_name string, file_name string,
	tc &types.TypeChecker, mut runner eval.Eval, mut seen map[int]bool,
	mut requests []MetaRequest, mut errors []types.TypeError) {
	if int(id) < 0 || int(id) >= a.nodes.len || seen[int(id)] {
		return
	}
	seen[int(id)] = true
	node := a.node(id)
	if node.kind == .paren && node.value == '__v3_comptime_value' {
		// The original computation is retained only for checking. Revisiting it would
		// execute nested markers twice on another preparation pass.
		return
	}
	if isnil(tc) && node.kind in [.fn_decl, .fn_literal, .lambda_expr] {
		// Body requests need checked lexical types. In particular, sizeof a
		// parameter must not accidentally use a same-named module constant.
		return
	}
	if !isnil(tc) && tc.meta_is_generic_template(id, module_name, file_name) {
		// Source templates have no concrete type bindings. Their instances are
		// visited separately after the normal generic-body check.
		return
	}
	if node.kind in [.comptime_if, .comptime_for] {
		if isnil(tc) {
			return
		}
		if node.kind == .comptime_if {
			if branch := tc.meta_comptime_branch(id) {
				if branch < node.children_count {
					collect_meta_requests(a, a.child(node, branch), module_name, file_name,
						tc, mut runner, mut seen, mut requests, mut errors)
				}
				return
			}
		}
		if meta_subtree_contains_request(a, id, module_name, file_name, mut runner) {
			errors << meta_expression_error(*node, MetaRequest{
				id:        id
				file_name: file_name
			}, 'cannot evaluate a request inside an unresolved compile-time ${if node.kind == .comptime_if {
				'condition'
			} else {
				'reflection loop'
			}}')
		}
		return
	}
	if node.kind in [.const_field, .enum_field] {
		for i in 0 .. node.children_count {
			initializer := a.child(node, i)
			if meta_initializer_is_selected(a, initializer, module_name, file_name, mut runner) {
				// Evaluate the complete initializer, so if/match branches and boolean
				// short circuiting select which calls are actually executed.
				requests << MetaRequest{
					id:            initializer
					expression:    initializer
					module_name:   module_name
					file_name:     file_name
					implicit_enum: node.kind == .enum_field
						&& !meta_has_explicit_request(a, initializer)
				}
			} else {
				collect_meta_requests(a, initializer, module_name, file_name, tc, mut runner,
					mut seen, mut requests, mut errors)
			}
		}
		return
	}
	if node.kind == .paren && node.value == '__v3_comptime' && node.children_count == 1 {
		requests << MetaRequest{
			id:          id
			expression:  a.child(node, 0)
			module_name: module_name
			file_name:   file_name
		}
		return
	}
	for i in 0 .. node.children_count {
		collect_meta_requests(a, a.child(node, i), module_name, file_name,
			tc, mut runner, mut seen, mut requests, mut errors)
	}
}

// A deferred branch may contain a closure whose marker is not part of the
// surrounding initializer. An unresolved branch must not hide such a request
// and leave it to ordinary runtime lowering.
fn meta_subtree_contains_request(a &flat.FlatAst, id flat.NodeId, module_name string,
	file_name string, mut runner eval.Eval) bool {
	if int(id) < 0 || int(id) >= a.nodes.len {
		return false
	}
	node := a.node(id)
	if node.kind == .paren {
		if node.value == '__v3_comptime_value' {
			return false
		}
		if node.value == '__v3_comptime' {
			return true
		}
	}
	if node.kind in [.const_field, .enum_field]
		&& meta_initializer_is_selected(a, id, module_name, file_name, mut runner) {
		return true
	}
	for i in 0 .. node.children_count {
		if meta_subtree_contains_request(a, a.child(node, i), module_name, file_name,
			mut runner) {
			return true
		}
	}
	return false
}

// meta_initializer_is_selected finds requests in the initializer's evaluation context.
// Creating a closure does not execute its body; its ordinary calls stay runtime calls.
fn meta_initializer_is_selected(a &flat.FlatAst, id flat.NodeId, module_name string,
	file_name string, mut runner eval.Eval) bool {
	if int(id) < 0 {
		return false
	}
	node := a.node(id)
	if node.kind in [.fn_decl, .fn_literal, .lambda_expr] {
		return false
	}
	if node.kind == .paren && node.value == '__v3_comptime' {
		return true
	}
	if node.kind == .paren && node.value == '__v3_comptime_value' {
		return false
	}
	if node.kind == .call && runner.is_comptime_call(id, module_name, file_name) {
		return true
	}
	for i in 0 .. node.children_count {
		if meta_initializer_is_selected(a, a.child(node, i), module_name, file_name, mut runner) {
			return true
		}
	}
	return false
}

fn meta_expression_error(node flat.Node, request MetaRequest, detail string) types.TypeError {
	return types.TypeError{
		kind: .compile_error
		msg:  'compile-time evaluation failed: ${detail}'
		node: request.id
		file: request.file_name
		pos:  node.pos
	}
}

// finish_meta_expressions removes checked source computations before reachability and
// code generation. Only their materialized values belong in the runtime program.
fn finish_meta_expressions(mut a flat.FlatAst) {
	mut sources := []flat.NodeId{}
	for node in a.nodes {
		if node.kind == .paren && node.value == '__v3_comptime_value'
			&& node.children_count == 2 {
			sources << a.child(&node, 1)
		}
	}
	if sources.len == 0 {
		return
	}
	// A checked source subtree can share nodes with a surviving computation or
	// a materialized aggregate. Keep every node reachable without diagnostic
	// children, including the separate roots of generated generic instances.
	mut live := []bool{len: a.nodes.len}
	mut stack := []flat.NodeId{}
	for i, node in a.nodes {
		if node.kind == .file {
			stack << flat.NodeId(i)
		}
	}
	for id, _ in a.specialized_fn_nodes {
		stack << flat.NodeId(id)
	}
	for stack.len > 0 {
		id := stack.pop()
		if int(id) < 0 || int(id) >= a.nodes.len || live[int(id)] {
			continue
		}
		live[int(id)] = true
		node := a.node(id)
		children := if node.kind == .paren && node.value == '__v3_comptime_value' {
			1
		} else {
			int(node.children_count)
		}
		for i in 0 .. children {
			stack << a.child(node, i)
		}
	}
	for i in 0 .. a.nodes.len {
		node := a.nodes[i]
		if node.kind == .paren && node.value == '__v3_comptime_value'
			&& node.children_count == 2 {
			value := a.child_node(&node, 0)
			a.set_node(flat.NodeId(i), flat.Node{
				...value
				pos: node.pos
			})
		}
	}
	// Some compiler indexes scan the arena rather than following file children.
	// Erase the source-only nodes too, so those scans cannot rediscover a call
	// that existed solely to validate a compile-time computation.
	mut erased := []bool{len: a.nodes.len}
	stack = sources.clone()
	for stack.len > 0 {
		id := stack.pop()
		if int(id) < 0 || int(id) >= a.nodes.len || live[int(id)] || erased[int(id)] {
			continue
		}
		erased[int(id)] = true
		node := a.nodes[int(id)]
		for i in 0 .. node.children_count {
			stack << a.child(&node, i)
		}
		a.set_node(id, flat.Node{ kind: .empty, pos: node.pos })
	}
}
