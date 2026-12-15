module driver

import v.eval
import v.flat
import v.meta
import v.pref
import v.types

struct MetaRequest {
	id          flat.NodeId
	expression  flat.NodeId
	module_name string
	file_name   string
	initializer bool // selected by an `@[comptime]` call in a const or enum initializer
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
	if !meta_has_possible_requests(&a) {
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
	// Type annotations refer to detached expressions by node id. The trailing
	// file node supplies the module and import context for those expressions.
	mut witnesses := []flat.NodeId{}
	for index, file in a.nodes {
		if isnil(tc) && file.kind == .paren && file.typ == 0 && file.value == '__v3_comptime_type' {
			witnesses << flat.NodeId(index)
		}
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
		for id in witnesses {
			requests << MetaRequest{
				id:          id
				expression:  a.child(a.node(id), 0)
				module_name: module_name
				file_name:   file.value
			}
		}
		witnesses.clear()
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
			errors << types.TypeError{
				kind: .compile_error
				msg:  'compile-time evaluation does not support `-check-overflow`'
				node: request.id
				file: request.file_name
				pos:  a.node(request.id).pos
			}
		}
		return errors
	}
	runtime_bindings := meta_request_runtime_bindings(&a, requests, tc)
	mut has_type_results := false
	mut next := 0
	for next < requests.len {
		request := requests[next]
		next++
		original := a.nodes[int(request.id)]
		context := (runtime_bindings[int(request.id)] or { map[string]u32{} }).clone()
		runner.comptime_runtime_bindings = context.keys()
		runner.comptime_runtime_types = context.clone()
		if !isnil(tc) {
			meta_annotate_request_types(mut a, request.expression, tc)
		}
		value := runner.evaluate_comptime(request.expression, request.module_name,
			request.file_name, prefs.meta_limit) or {
			if request.initializer && runner.comptime_reads_c {
				// The initializer itself reads a value only the C compiler knows, such as
				// an enum member computed from a C constant. Keep its normal behavior, but
				// still evaluate the explicit requests it contains.
				collect_meta_requests(&a, request.expression, request.module_name,
					request.file_name, tc, mut runner, mut seen, mut requests, mut errors)
				continue
			}
			errors << meta_expression_error(original, request, err.msg())
			continue
		}
		if original.value == '__v3_comptime_type' {
			if value is eval.TypeValue {
				if value.name in runner.comptime_structs {
					a.add_node(flat.Node{ kind: .file, value: request.file_name })
					a.add_node(flat.Node{ kind: .module_decl, value: request.module_name })
					register_meta_struct(mut a, &runner, value.name, original)
				}
				a.nodes[int(request.id)].typ = value.name
				has_type_results = true
			} else {
				errors << meta_expression_error(original, request, 'expected a type in this annotation')
			}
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
	if has_type_results && errors.len == 0 {
		resolve_meta_annotations(mut a)
	}
	return errors
}

// Emit only the returned builder and its nested field types. The ordered maps
// preserve the order of add_field calls, including calls made inside loops.
fn register_meta_struct(mut a flat.FlatAst, runner &eval.Eval, name u32, original flat.Node) {
	if name in a.synthesized_anon_struct_types { return }
	a.synthesized_anon_struct_types[name] = true
	fields := runner.comptime_structs[name]
	for _, typ in fields {
		if typ in runner.comptime_structs {
			register_meta_struct(mut a, runner, typ, original)
		}
	}
	start := a.children.len
	for field, typ in fields {
		id := a.add_node(flat.Node{ kind: .field_decl, value: field, typ: typ, pos: original.pos })
		a.add_child(id)
	}
	a.add_node(flat.Node{
		kind:           .struct_decl
		value:          flat.source_type_name(name)
		pos:            original.pos
		children_start: i32(start)
		children_count: flat.child_count(fields.len)
	})
}

// Publish concrete annotations before declaration collection so layout, reflection
// and code generation see the same types. Keep ordinary typeof witnesses intact.
fn resolve_meta_annotations(mut a flat.FlatAst) {
	for i, node in a.nodes {
		if node.typ == 0 || !flat.source_type_query(node.typ).has(.inferred_witness) {
			continue
		}
		syntax := flat.source_type_syntax(node.typ)
		mut parts := []u32{}
		mut changed := false
		for j, annotation in syntax.inferred_annotations() {
			parts << syntax.inferred_parts()[j]
			id := int(syntax.inferred_expr_ids()[j])
			if id >= 0 && id < a.nodes.len && a.nodes[id].kind == .paren
				&& a.nodes[id].value == '__v3_comptime_type' {
				parts << a.nodes[id].typ
				changed = true
			} else {
				parts << annotation
			}
		}
		if changed {
			parts << syntax.inferred_parts().last()
			a.meta_type_annotations[i] = node.typ
			a.nodes[i].typ = flat.source_type_composition(.concat, parts)
		}
	}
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

fn meta_has_possible_requests(a &flat.FlatAst) bool {
	for node in a.nodes {
		if node.kind == .paren && node.value in ['__v3_comptime', '__v3_comptime_type'] {
			return true
		}
		if node.kind == .directive && node.value.starts_with('@attributes:')
			&& 'comptime' in node.generic_params() {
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
			collect_meta_initializer_requests(a, a.child(node, i), module_name, file_name, tc, mut
				runner, mut seen, mut requests, mut errors)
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

// collect_meta_initializer_requests evaluates a selected initializer as a whole, so
// if/match branches and boolean short circuiting select which calls are executed.
// C values exist only in the C compiler. An initializer part that reads one stays in
// the generated program, while each selected part without C values is evaluated.
fn collect_meta_initializer_requests(a &flat.FlatAst, id flat.NodeId, module_name string,
	file_name string, tc &types.TypeChecker, mut runner eval.Eval, mut seen map[int]bool,
	mut requests []MetaRequest, mut errors []types.TypeError) {
	if int(id) < 0 || int(id) >= a.nodes.len {
		return
	}
	if !meta_initializer_is_selected(a, id, module_name, file_name, mut runner) {
		collect_meta_requests(a, id, module_name, file_name, tc, mut runner, mut seen, mut
			requests, mut errors)
		return
	}
	node := a.node(id)
	if node.kind == .paren && node.value == '__v3_comptime' {
		// An explicit request is always evaluated, so a C value it reads is reported.
		collect_meta_requests(a, id, module_name, file_name, tc, mut runner, mut seen, mut
			requests, mut errors)
		return
	}
	if meta_is_value_expression(node.kind) && !meta_reads_c_value(a, id) {
		requests << MetaRequest{
			id:          id
			expression:  id
			module_name: module_name
			file_name:   file_name
			initializer: true
		}
		return
	}
	for i in 0 .. node.children_count {
		collect_meta_initializer_requests(a, a.child(node, i), module_name, file_name, tc, mut
			runner, mut seen, mut requests, mut errors)
	}
}

// meta_is_value_expression reports whether a node can be replaced by a materialized value.
fn meta_is_value_expression(kind flat.NodeKind) bool {
	return u8(kind) > u8(flat.NodeKind.empty) && u8(kind) <= u8(flat.NodeKind.in_expr)
		&& kind !in [.field_init, .fn_literal, .lambda_expr]
}

// meta_reads_c_value reports whether evaluating an initializer part reads a `C.` value.
// Creating a closure does not execute its body.
fn meta_reads_c_value(a &flat.FlatAst, id flat.NodeId) bool {
	if int(id) < 0 || int(id) >= a.nodes.len {
		return false
	}
	node := a.node(id)
	if node.kind == .ident {
		return node.value == 'C'
	}
	if node.kind in [.fn_decl, .fn_literal, .lambda_expr]
		|| (node.kind == .paren && node.value == '__v3_comptime_value') {
		return false
	}
	for i in 0 .. node.children_count {
		if meta_reads_c_value(a, a.child(node, i)) {
			return true
		}
	}
	return false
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

// erase_meta_library_instances removes the instances of library generics that the meta
// check cloned without lowering their bodies. Code generation emits each instance the
// check keeps as it is, so their `$for` loops, matches and interpolations reached C
// unlowered (`int__str(array)`). The transform stage specializes them again (see
// transform.request_meta_library_instances).
fn erase_meta_library_instances(mut a flat.FlatAst, tc &types.TypeChecker) {
	for instance in tc.meta_library_instances {
		if instance.node < 0 || instance.node >= a.nodes.len
			|| !a.specialized_fn_nodes[instance.node] {
			continue
		}
		a.specialized_fn_nodes.delete(instance.node)
		a.specialized_fn_modules.delete(instance.node)
		a.specialized_fn_files.delete(instance.node)
		a.set_node(flat.NodeId(instance.node), flat.Node{
			kind: .empty
			pos:  a.nodes[instance.node].pos
		})
	}
}

// finish_meta_expressions removes checked source computations before reachability and
// code generation. Only their materialized values belong in the runtime program.
fn finish_meta_expressions(mut a flat.FlatAst) {
	mut sources := []flat.NodeId{}
	for index, node in a.nodes {
		if node.kind == .fn_decl && node.typ == flat.source_type_meta {
			a.set_node(flat.NodeId(index), flat.Node{ kind: .empty, pos: node.pos })
			continue
		}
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
