// Partial evaluation over the flat AST: constant propagation, constant
// folding and removal of branches whose condition is known at compile time.
//
// The pass is deliberately small and conservative. It rewrites only what it
// can justify from literals and `const` declarations, never reassociates
// floating point, and leaves a branch in place whenever the enclosing context
// expects an expression instead of a statement.
//
// The flat AST has no resolved symbols, so names are matched by text with
// conservative rules: constants and functions are keyed by `module.name` and
// looked up in the module of the file being rewritten. A short module name
// declared in more than one directory (`io.util` and `os.util` are both
// `module util`) is ambiguous, so nothing is collected or substituted for it.
// Inside a function
// every name bound locally (parameters, declarations, loop variables, closure
// captures, lambda parameters and implicit `it`/`err`/`a`/`b`) is never
// substituted, even outside the block that binds it. Top-level statements of a
// script-mode file form one such scope as well.
module transform

import strconv
import v.flat

// ConstValue is a literal known at compile time, stored the way the flat AST
// stores it: `kind` is the literal node kind and `value` is its raw text (a
// string literal keeps its content without quotes).
pub struct ConstValue {
pub:
	kind  flat.NodeKind
	value string
}

// PartialEvalConfig holds the constants and constant functions the pass may
// substitute, keyed by their module-qualified name (`main.limit`). Use
// collect_partial_eval_config to build it from a file.
pub struct PartialEvalConfig {
pub:
	consts    map[string]ConstValue
	fn_consts map[string]ConstValue
pub mut:
	// targets restricts the pass to these function names (qualified or bare).
	// Empty means every function.
	targets map[string]bool
	// param_bindings fixes parameters to constants per function name.
	param_bindings map[string]map[string]ConstValue
	// param_refs fixes parameters to the fields of a named constant.
	param_refs map[string]map[string]string
}

// PartialEvalResult reports what one pass changed.
pub struct PartialEvalResult {
pub mut:
	folded_idents      int
	folded_calls       int
	folded_expressions int
	pruned_branches    int
	seen_ifs           int
	// seen_targets lists the functions the pass visited when targets are set.
	seen_targets []string
}

// partial_eval runs the pass over every file root of `a`.
pub fn partial_eval(mut a flat.FlatAst, config PartialEvalConfig) PartialEvalResult {
	mut result := PartialEvalResult{}
	ambiguous := ambiguous_module_names(a)
	for raw_id in a.file_node_ids {
		root := flat.NodeId(raw_id)
		mod := file_module_name(a, root)
		scope := PartialEvalScope{
			mod:       mod
			ambiguous: mod in ambiguous
			locals:    file_local_names(a, root)
		}
		partial_eval_node(mut a, root, config, scope, mut result)
	}
	return result
}

// PartialEvalScope is the name context of the node being rewritten: the module
// of its file and the names bound locally in the enclosing function.
struct PartialEvalScope {
	mod string
	// ambiguous is set when `mod` names modules in several directories, so a
	// bare name cannot be resolved by its text and is never substituted.
	ambiguous bool
	locals    map[string]bool
	// bindings fixes parameters of the function being rewritten.
	bindings map[string]ConstValue
}

// binding returns the constant a name is bound to, if any.
fn (s &PartialEvalScope) binding(name string) ?ConstValue {
	return s.bindings[name] or { none }
}

// implicit_local_names are bound by the compiler without a declaration: `err`
// in `or` blocks and `it`, `a`, `b` in array method arguments.
const implicit_local_names = ['err', 'it', 'a', 'b']

// is_local reports whether `name` may refer to a local binding.
fn (s &PartialEvalScope) is_local(name string) bool {
	return name in s.locals
}

// key returns the config key a bare `name` resolves to in this scope, or ''
// (never a config key) when the module of the scope is ambiguous.
fn (s &PartialEvalScope) key(name string) string {
	if s.ambiguous {
		return ''
	}
	return '${s.mod}.${name}'
}

// ambiguous_module_names returns the short module names declared by files in
// more than one directory. The flat AST keys modules by that short name only,
// so constants of such modules could be confused with each other.
fn ambiguous_module_names(a &flat.FlatAst) map[string]bool {
	mut dirs := map[string]string{}
	mut ambiguous := map[string]bool{}
	for raw_id in a.file_node_ids {
		root := flat.NodeId(raw_id)
		file_node := a.node(root)
		// Empty `.file` markers precede each parsed file and declare nothing.
		if file_node.children_count == 0 {
			continue
		}
		mod := file_module_name(a, root)
		dir := file_dir(file_node.value_text())
		if prev := dirs[mod] {
			if prev != dir {
				ambiguous[mod] = true
			}
		} else {
			dirs[mod] = dir
		}
	}
	return ambiguous
}

// file_dir returns the directory part of a file path, accepting both `/` and
// `\` separators.
fn file_dir(path string) string {
	idx := path.replace('\\', '/').last_index_u8(`/`)
	return if idx < 0 { '' } else { path[..idx] }
}

// file_module_name returns the module declared by a file root, `main` if none.
fn file_module_name(a &flat.FlatAst, file_id flat.NodeId) string {
	for child in a.children_of(a.node(file_id)) {
		child_node := a.node(child)
		if child_node.kind == .module_decl {
			return child_node.value_text()
		}
	}
	return 'main'
}

// fn_local_names collects every name a function binds anywhere in its body.
fn fn_local_names(a &flat.FlatAst, fn_id flat.NodeId) map[string]bool {
	mut names := map[string]bool{}
	for name in implicit_local_names {
		names[name] = true
	}
	collect_local_names(a, fn_id, mut names)
	return names
}

// file_local_names collects every name bound by the top-level statements of a
// script-mode file. Function bodies get their own scope from fn_local_names.
fn file_local_names(a &flat.FlatAst, file_id flat.NodeId) map[string]bool {
	mut names := map[string]bool{}
	mut has_stmts := false
	for child in a.children_of(a.node(file_id)) {
		if a.node(child).kind in top_level_decl_kinds {
			continue
		}
		has_stmts = true
		collect_local_names(a, child, mut names)
	}
	if has_stmts {
		for name in implicit_local_names {
			names[name] = true
		}
	}
	return names
}

// top_level_decl_kinds are file children that are declarations, not script
// statements, and therefore bind no file-scope local names.
const top_level_decl_kinds = [flat.NodeKind.module_decl, .import_decl, .fn_decl, .c_fn_decl,
	.spec_fn_decl, .struct_decl, .global_decl, .const_decl, .enum_decl, .type_decl, .interface_decl,
	.directive]

fn collect_local_names(a &flat.FlatAst, id flat.NodeId, mut names map[string]bool) {
	node := a.node(id)
	kids := a.children_of(node)
	match node.kind {
		.param {
			names[node.value_text()] = true
		}
		.decl_assign {
			// A single declaration has its target first; a multi declaration
			// interleaves targets with values, so take every direct ident.
			for i, kid in kids {
				if (i == 0 || node.value_text() != '') && a.node(kid).kind == .ident {
					names[a.node(kid).value_text()] = true
				}
			}
		}
		.for_in_stmt {
			for i, kid in kids {
				if i < 2 && a.node(kid).kind == .ident {
					names[a.node(kid).value_text()] = true
				}
			}
		}
		.fn_literal, .lambda_expr {
			// Closure captures and lambda parameters are direct idents.
			for kid in kids {
				if a.node(kid).kind == .ident {
					names[a.node(kid).value_text()] = true
				}
			}
		}
		.comptime_for {
			names[node.value_text().all_before('|')] = true
		}
		.select_branch {
			// `n := <-ch` declares its receive variable as the first child.
			if node.value_text() == 'recv' && kids.len > 0 && a.node(kids[0]).kind == .ident {
				names[a.node(kids[0]).value_text()] = true
			}
		}
		else {}
	}
	for kid in kids {
		collect_local_names(a, kid, mut names)
	}
}

// collect_partial_eval_config gathers scalar `const` declarations and
// zero-argument functions whose body is a single constant return.
//
// The function scan is one level deep on purpose: a later pass can iterate it
// to a fixed point, but one level is enough to remove the common
// `default_x()` accessors without risking unbounded unfolding.
pub fn collect_partial_eval_config(a &flat.FlatAst) PartialEvalConfig {
	ambiguous := ambiguous_module_names(a)
	mut consts := map[string]ConstValue{}
	for raw_id in a.file_node_ids {
		root := flat.NodeId(raw_id)
		mod := file_module_name(a, root)
		if mod !in ambiguous {
			collect_const_values(a, root, mod, mut consts)
		}
	}
	mut fn_consts := map[string]ConstValue{}
	for raw_id in a.file_node_ids {
		root := flat.NodeId(raw_id)
		mod := file_module_name(a, root)
		if mod !in ambiguous {
			collect_fn_constants(a, root, mod, consts, mut fn_consts)
		}
	}
	return PartialEvalConfig{
		consts:    consts
		fn_consts: fn_consts
	}
}

// collect_const_values records every const field whose value is a scalar literal.
fn collect_const_values(a &flat.FlatAst, id flat.NodeId, mod string, mut consts map[string]ConstValue) {
	node := a.node(id)
	if node.kind == .const_field {
		kids := a.children_of(node)
		if kids.len > 0 {
			prefix := '${mod}.${node.value_text()}'
			if value := literal_value(a, kids[0]) {
				consts[prefix] = value
			} else if a.node(kids[0]).kind == .struct_init {
				collect_struct_field_values(a, kids[0], prefix, mut consts)
			}
		}
	}
	for child in a.children_of(node) {
		collect_const_values(a, child, mod, mut consts)
	}
}

// collect_struct_field_values records the literal leaves of a struct literal
// as `prefix.field.subfield` paths.
fn collect_struct_field_values(a &flat.FlatAst, id flat.NodeId, prefix string, mut consts map[string]ConstValue) {
	node := a.node(id)
	if node.kind == .field_init {
		name := node.value_text()
		kids := a.children_of(node)
		if kids.len > 0 {
			child := kids[0]
			if value := literal_value(a, child) {
				consts['${prefix}.${name}'] = value
			} else {
				collect_struct_field_values(a, child, '${prefix}.${name}', mut consts)
			}
		}
		return
	}
	for child in a.children_of(node) {
		collect_struct_field_values(a, child, prefix, mut consts)
	}
}

// collect_fn_constants records parameterless functions that just return a
// constant. A function qualifies only when its declared return type is the
// type the literal has on its own, so inlining the literal keeps the call's
// type; this also excludes option, result and generic returns.
fn collect_fn_constants(a &flat.FlatAst, id flat.NodeId, mod string, consts map[string]ConstValue, mut fn_consts map[string]ConstValue) {
	node := a.node(id)
	if node.kind == .fn_decl {
		kids := a.children_of(node)
		name := node.value_text()
		if kids.len == 1 && a.node(kids[0]).kind == .return_stmt && !name.contains('.')
			&& node.generic_params().len == 0 {
			ret_kids := a.children_of(a.node(kids[0]))
			if ret_kids.len == 1 {
				scope := PartialEvalScope{
					mod: mod
				}
				if value := eval_const_expr(a, ret_kids[0], consts, scope) {
					if node.typ_text() == literal_default_type(value.kind) {
						fn_consts['${mod}.${name}'] = value
					}
				}
			}
		}
	}
	for child in a.children_of(node) {
		collect_fn_constants(a, child, mod, consts, mut fn_consts)
	}
}

// literal_default_type is the type V infers for a literal of `kind`.
fn literal_default_type(kind flat.NodeKind) string {
	return match kind {
		.int_literal { 'int' }
		.float_literal { 'f64' }
		.bool_literal { 'bool' }
		.char_literal { 'rune' }
		.string_literal { 'string' }
		else { '' }
	}
}

// literal_value reads a plain literal node as a ConstValue. Literals carrying
// extra spelling metadata in their annotation (such as raw strings) are not
// representable by a ConstValue and are skipped.
fn literal_value(a &flat.FlatAst, id flat.NodeId) ?ConstValue {
	node := a.node(id)
	if node.typ != 0 {
		return none
	}
	match node.kind {
		.int_literal, .float_literal, .bool_literal, .char_literal, .string_literal {
			return ConstValue{
				kind:  node.kind
				value: node.value_text()
			}
		}
		else {
			return none
		}
	}
}

// eval_const_expr evaluates the constant subset used by the pass.
fn eval_const_expr(a &flat.FlatAst, id flat.NodeId, consts map[string]ConstValue, scope &PartialEvalScope) ?ConstValue {
	node := a.node(id)
	if value := literal_value(a, id) {
		return value
	}
	match node.kind {
		.ident {
			name := node.value_text()
			if bound := scope.binding(name) {
				return bound
			}
			if scope.is_local(name) {
				return none
			}
			return consts[scope.key(name)] or { none }
		}
		.selector {
			path := selector_path(a, id)
			if path != '' {
				if bound := scope.binding(path) {
					return bound
				}
				if !scope.ambiguous {
					if value := consts['${scope.mod}.${path}'] {
						return value
					}
				}
			}
			return none
		}
		.paren {
			kids := a.children_of(node)
			if kids.len == 1 {
				return eval_const_expr(a, kids[0], consts, scope)
			}
		}
		.infix {
			kids := a.children_of(node)
			if kids.len == 2 {
				left := eval_const_expr(a, kids[0], consts, scope) or { return none }
				right := eval_const_expr(a, kids[1], consts, scope) or { return none }
				return fold_binary(left, node.op, right)
			}
		}
		else {}
	}
	return none
}

// partial_eval_node rewrites one node and its children, returning the node
// that should replace `id` in its parent.
fn partial_eval_node(mut a flat.FlatAst, id flat.NodeId, config PartialEvalConfig, scope &PartialEvalScope, mut result PartialEvalResult) flat.NodeId {
	node := a.node(id)
	match node.kind {
		.ident {
			name := node.value_text()
			if bound := scope.binding(name) {
				result.folded_idents++
				return const_node(mut a, bound)
			}
			if !scope.is_local(name) {
				if value := config.consts[scope.key(name)] {
					result.folded_idents++
					return const_node(mut a, value)
				}
			}
		}
		.selector {
			path := selector_path(a, id)
			if path != '' {
				if bound := scope.binding(path) {
					result.folded_idents++
					return const_node(mut a, bound)
				}
				if !scope.ambiguous {
					if value := config.consts['${scope.mod}.${path}'] {
						result.folded_idents++
						return const_node(mut a, value)
					}
				}
			}
		}
		.infix {
			return fold_infix(mut a, id, config, scope, mut result)
		}
		.call {
			return fold_call(mut a, id, config, scope, mut result)
		}
		.if_expr {
			return fold_if(mut a, id, config, scope, mut result)
		}
		.decl_assign {
			// Declaration targets are bindings, never substituted; only the
			// values are rewritten.
			kids := a.children_of(node)
			for i, kid in kids {
				if is_decl_target(a, node, i, kid) {
					continue
				}
				new_kid := partial_eval_node(mut a, kid, config, scope, mut result)
				if new_kid != kid {
					a.set_child_slot(id, int(node.children_start) + i, new_kid)
				}
			}
			return id
		}
		.select_branch {
			// The lvalue of a receive (`n := <-ch`, `n = <-ch`, `n += <-ch`) is a
			// binding or assignment target, never substituted.
			kids := a.children_of(node)
			skip_target := is_select_recv_target_branch(node)
			for i, kid in kids {
				if i == 0 && skip_target {
					continue
				}
				new_kid := partial_eval_node(mut a, kid, config, scope, mut result)
				if new_kid != kid {
					a.set_child_slot(id, int(node.children_start) + i, new_kid)
				}
			}
			return id
		}
		.spawn_expr, .expr_stmt {
			// `spawn f()` and `go f()` need a call operand to start a thread, and
			// a call statement `f()` would become an unused bare literal, so the
			// call itself is never folded; only its arguments are rewritten.
			for i, kid in a.children_of(node) {
				if a.node(kid).kind == .call {
					partial_eval_call_args(mut a, kid, config, scope, mut result)
					continue
				}
				new_kid := partial_eval_node(mut a, kid, config, scope, mut result)
				if new_kid != kid {
					a.set_child_slot(id, int(node.children_start) + i, new_kid)
				}
			}
			return id
		}
		.fn_decl {
			fn_name := node.value_text()
			qualified := '${scope.mod}.${fn_name}'
			if config.targets.len > 0 && qualified !in config.targets && fn_name !in config.targets {
				// Keep the children untouched: this function is out of scope.
				return id
			}
			result.seen_targets << qualified
			if fn_name != qualified {
				result.seen_targets << fn_name
			}
			mut bindings := map[string]ConstValue{}
			if bound := config.param_bindings[qualified] {
				bindings = bound.clone()
			} else if bound := config.param_bindings[fn_name] {
				bindings = bound.clone()
			}
			mut refs := map[string]string{}
			if r := config.param_refs[qualified] {
				refs = r.clone()
			} else if r := config.param_refs[fn_name] {
				refs = r.clone()
			}
			for param_name, ref in refs {
				prefix := scope.key(ref)
				if prefix == '' {
					continue
				}
				for key, value in config.consts {
					if key == prefix {
						bindings[param_name] = value
					} else if key.starts_with(prefix + '.') {
						bindings['${param_name}${key[prefix.len..]}'] = value
					}
				}
			}
			fn_scope := PartialEvalScope{
				mod:       scope.mod
				ambiguous: scope.ambiguous
				locals:    fn_local_names(a, id)
				bindings:  bindings
			}
			partial_eval_children(mut a, id, config, fn_scope, mut result)
			return id
		}
		// Names inside these are types, columns or assembly operands, not values.
		.sql_expr, .sizeof_expr, .typeof_expr, .offsetof_expr, .asm_stmt {
			return id
		}
		else {}
	}
	partial_eval_children(mut a, id, config, scope, mut result)
	return id
}

// is_decl_target reports whether child `i` of a decl_assign is a declared
// name, using the same layout rule as collect_local_names.
fn is_decl_target(a &flat.FlatAst, node flat.Node, i int, kid flat.NodeId) bool {
	return (i == 0 || node.value_text() != '') && a.node(kid).kind == .ident
}

// is_select_recv_target_branch reports whether a select_branch stores a
// receive target as its first child.
fn is_select_recv_target_branch(node flat.Node) bool {
	value := node.value_text()
	return value == 'recv' || value == 'recv_assign' || value.starts_with('recv_compound:')
}

// partial_eval_children rewrites every child of `id` in place.
fn partial_eval_children(mut a flat.FlatAst, id flat.NodeId, config PartialEvalConfig, scope &PartialEvalScope, mut result PartialEvalResult) {
	node := a.node(id)
	kids := a.children_of(node)
	for i, kid in kids {
		new_kid := partial_eval_node(mut a, kid, config, scope, mut result)
		if new_kid != kid {
			a.set_child_slot(id, int(node.children_start) + i, new_kid)
		}
	}
}

// partial_eval_call_args rewrites the arguments of a call, leaving its callee
// (the first child) and the call node itself in place.
fn partial_eval_call_args(mut a flat.FlatAst, id flat.NodeId, config PartialEvalConfig, scope &PartialEvalScope, mut result PartialEvalResult) {
	node := a.node(id)
	kids := a.children_of(node)
	for i, kid in kids {
		if i == 0 {
			continue
		}
		new_kid := partial_eval_node(mut a, kid, config, scope, mut result)
		if new_kid != kid {
			a.set_child_slot(id, int(node.children_start) + i, new_kid)
		}
	}
}

// fold_infix folds constant operands and short-circuits logical operators.
fn fold_infix(mut a flat.FlatAst, id flat.NodeId, config PartialEvalConfig, scope &PartialEvalScope, mut result PartialEvalResult) flat.NodeId {
	node := a.node(id)
	kids := a.children_of(node)
	mut new_kids := []flat.NodeId{cap: kids.len}
	for i, kid in kids {
		new_kid := partial_eval_node(mut a, kid, config, scope, mut result)
		if new_kid != kid {
			a.set_child_slot(id, int(node.children_start) + i, new_kid)
		}
		new_kids << new_kid
	}
	if new_kids.len != 2 {
		return id
	}
	left := a.node(new_kids[0])
	if left.kind == .bool_literal {
		left_value := left.value_text() == 'true'
		if node.op == .logical_and {
			result.folded_expressions++
			return if left_value { new_kids[1] } else { new_kids[0] }
		}
		if node.op == .logical_or {
			result.folded_expressions++
			return if left_value { new_kids[0] } else { new_kids[1] }
		}
	}
	if left_value := literal_value(a, new_kids[0]) {
		if right_value := literal_value(a, new_kids[1]) {
			if folded := fold_binary(left_value, node.op, right_value) {
				result.folded_expressions++
				return const_node(mut a, folded)
			}
		}
	}
	return id
}

// fold_call replaces a call to a parameterless constant function with its value.
fn fold_call(mut a flat.FlatAst, id flat.NodeId, config PartialEvalConfig, scope &PartialEvalScope, mut result PartialEvalResult) flat.NodeId {
	node := a.node(id)
	kids := a.children_of(node)
	if kids.len == 1 {
		callee := a.node(kids[0])
		callee_name := callee.value_text()
		if callee.kind == .ident && !scope.is_local(callee_name) {
			if value := config.fn_consts[scope.key(callee_name)] {
				result.folded_calls++
				return const_node(mut a, value)
			}
		}
	}
	for i, kid in kids {
		new_kid := partial_eval_node(mut a, kid, config, scope, mut result)
		if new_kid != kid {
			a.set_child_slot(id, int(node.children_start) + i, new_kid)
		}
	}
	return id
}

// fold_if keeps exactly one branch when the condition is a known boolean and
// the if is a statement. In expression position the if is left intact.
fn fold_if(mut a flat.FlatAst, id flat.NodeId, config PartialEvalConfig, scope &PartialEvalScope, mut result PartialEvalResult) flat.NodeId {
	node := a.node(id)
	result.seen_ifs++
	kids := a.children_of(node)
	if kids.len < 2 {
		return id
	}
	cond_id := partial_eval_node(mut a, kids[0], config, scope, mut result)
	if cond_id != kids[0] {
		a.set_child_slot(id, int(node.children_start), cond_id)
	}
	cond := a.node(cond_id)
	if cond.kind != .bool_literal {
		for i in 1 .. kids.len {
			new_branch := partial_eval_node(mut a, kids[i], config, scope, mut result)
			if new_branch != kids[i] {
				a.set_child_slot(id, int(node.children_start) + i, new_branch)
			}
		}
		return id
	}
	if !is_stmt_position(a, id) {
		return id
	}
	want_true := cond.value_text() == 'true'
	chosen := if want_true {
		if kids.len > 1 { kids[1] } else { a.add(.block) }
	} else {
		if kids.len > 2 { kids[2] } else { a.add(.block) }
	}
	result.pruned_branches++
	return partial_eval_node(mut a, chosen, config, scope, mut result)
}

// is_stmt_position reports whether the value of node `id` is discarded, so an
// `if` there can be replaced by one of its branch blocks. The flat AST stores
// the trailing value of an expression block (an `if` branch, an `or { }`
// block, an `unsafe { }` or `lock { }` value) as a direct child of that block,
// so the last child of a block is a statement only when the block itself is.
fn is_stmt_position(a &flat.FlatAst, id flat.NodeId) bool {
	parent := a.parent(id)
	if parent == flat.empty_node {
		return true
	}
	parent_node := a.node(parent)
	match parent_node.kind {
		.fn_decl {
			return true
		}
		.block {
			kids := a.children_of(parent_node)
			if kids.len > 0 && kids[kids.len - 1] != id {
				return true
			}
			return block_discards_value(a, parent)
		}
		else {
			return false
		}
	}
}

// block_discards_value reports whether the value of the last statement of
// `block_id` is unused by the block's parent.
fn block_discards_value(a &flat.FlatAst, block_id flat.NodeId) bool {
	parent := a.parent(block_id)
	if parent == flat.empty_node {
		return false
	}
	match a.node(parent).kind {
		.fn_decl, .defer_stmt, .for_stmt, .for_in_stmt {
			return true
		}
		.block {
			return is_stmt_position(a, block_id)
		}
		.if_expr {
			return if_discards_value(a, parent)
		}
		else {
			return false
		}
	}
}

// if_discards_value reports whether an `if`, possibly an `else if` link of a
// chain, is used as a statement.
fn if_discards_value(a &flat.FlatAst, if_id flat.NodeId) bool {
	parent := a.parent(if_id)
	if parent != flat.empty_node && a.node(parent).kind == .if_expr {
		return if_discards_value(a, parent)
	}
	return is_stmt_position(a, if_id)
}

// const_node appends a literal node for `value`.
fn const_node(mut a flat.FlatAst, value ConstValue) flat.NodeId {
	return a.add_val(value.kind, value.value)
}

// fold_binary computes a literal operation, or returns none when the result
// is not exactly representable or the operation is not supported.
fn fold_binary(left ConstValue, op flat.Op, right ConstValue) ?ConstValue {
	if left.kind == .int_literal && right.kind == .int_literal {
		// Operands outside the 32-bit range are rejected so that no operation
		// below can overflow i64, and the fold matches 32-bit `int` targets.
		l := int_literal_value(left.value) or { return none }
		r := int_literal_value(right.value) or { return none }
		if (op == .div || op == .mod) && r == 0 {
			return none
		}
		if op in [.left_shift, .right_shift] && (r < 0 || r >= 32) {
			return none
		}
		value := match op {
			.plus { l + r }
			.minus { l - r }
			.mul { l * r }
			.div { l / r }
			.mod { l % r }
			.eq { i64(bool_to_int(l == r)) }
			.ne { i64(bool_to_int(l != r)) }
			.lt { i64(bool_to_int(l < r)) }
			.gt { i64(bool_to_int(l > r)) }
			.le { i64(bool_to_int(l <= r)) }
			.ge { i64(bool_to_int(l >= r)) }
			.amp { l & r }
			.pipe { l | r }
			.xor { l ^ r }
			.left_shift { l << u64(r) }
			.right_shift { l >> u64(r) }
			else { return none }
		}
		if op in [.eq, .ne, .lt, .gt, .le, .ge] {
			return ConstValue{
				kind:  .bool_literal
				value: if value != 0 { 'true' } else { 'false' }
			}
		}
		// Keep the value in the 32-bit range so the fold is valid for both
		// 32-bit and 64-bit `int` targets.
		if value < i64(-2147483648) || value > i64(2147483647) {
			return none
		}
		return ConstValue{
			kind:  .int_literal
			value: value.str()
		}
	}
	if left.kind == .string_literal && right.kind == .string_literal && op == .plus {
		return ConstValue{
			kind:  .string_literal
			value: left.value + right.value
		}
	}
	if left.kind == .bool_literal && right.kind == .bool_literal {
		l := left.value == 'true'
		r := right.value == 'true'
		value := match op {
			.eq { l == r }
			.ne { l != r }
			.logical_and { l && r }
			.logical_or { l || r }
			else { return none }
		}
		return ConstValue{
			kind:  .bool_literal
			value: if value { 'true' } else { 'false' }
		}
	}
	return none
}

// int_literal_value parses an int literal spelling, returning none when it does
// not fit the 32-bit range.
fn int_literal_value(text string) ?i64 {
	prefixed := text.len > 2 && text[0] == `0` && text[1] in [`b`, `B`, `o`, `O`, `x`, `X`]
	value := if prefixed {
		strconv.parse_int(text, 0, 64) or { return none }
	} else {
		strconv.parse_int(text.replace('_', ''), 10, 64) or { return none }
	}
	if value < i64(-2147483648) || value > i64(2147483647) {
		return none
	}
	return value
}

fn bool_to_int(value bool) int {
	return if value { 1 } else { 0 }
}

// parse_const_value parses a scalar V literal accepted by -partial-eval-arg:
// booleans, decimal integers and unescaped string literals.
pub fn parse_const_value(text string) ?ConstValue {
	value := text.trim_space()
	if value == '' {
		return none
	}
	if value == 'true' || value == 'false' {
		return ConstValue{
			kind:  .bool_literal
			value: value
		}
	}
	if value.len >= 2 {
		if (value.starts_with("'") && value.ends_with("'"))
			|| (value.starts_with('"') && value.ends_with('"')) {
			inner := value[1..value.len - 1]
			if inner.contains('\\') {
				return none
			}
			return ConstValue{
				kind:  .string_literal
				value: inner
			}
		}
	}
	if parsed := int_literal_value(value) {
		return ConstValue{
			kind:  .int_literal
			value: parsed.str()
		}
	}
	return none
}

// parse_const_arg parses `name=value`.
pub fn parse_const_arg(text string) !(string, ConstValue) {
	idx := text.index_u8(`=`)
	if idx <= 0 {
		return error('expected name=value, got `${text}`')
	}
	name := text[..idx]
	value := parse_const_value(text[idx + 1..]) or {
		return error('cannot parse the value of `${name}` as a scalar literal')
	}
	return name, value
}

// configure_partial_eval applies target selection and parameter bindings.
pub fn configure_partial_eval(mut config PartialEvalConfig, targets []string, args []string) ! {
	mut target_set := map[string]bool{}
	for target in targets {
		target_set[target] = true
	}
	config.targets = target_set
	mut literal_args := []string{}
	mut refs := map[string]string{}
	for arg in args {
		if arg.contains('=') {
			literal_args << arg
		} else {
			refs[arg] = arg
		}
	}
	config.param_bindings = const_arg_bindings(targets, literal_args)!
	mut param_refs := map[string]map[string]string{}
	if refs.len > 0 {
		if targets.len == 0 {
			return error('constant arguments require at least one target')
		}
		for target in targets {
			param_refs[target] = refs.clone()
		}
	}
	config.param_refs = param_refs
}

// selector_path returns `recv.field` for a one-level selector on a plain ident.
fn selector_path(a &flat.FlatAst, id flat.NodeId) string {
	node := a.node(id)
	kids := a.children_of(node)
	if kids.len == 0 {
		return ''
	}
	recv := a.node(kids[0])
	if recv.kind != .ident {
		return ''
	}
	return '${recv.value_text()}.${node.value_text()}'
}

// const_arg_bindings turns the target and `name=value` lists into per-function
// parameter bindings.
pub fn const_arg_bindings(targets []string, args []string) !map[string]map[string]ConstValue {
	mut bindings := map[string]map[string]ConstValue{}
	if args.len == 0 {
		return bindings
	}
	if targets.len == 0 {
		return error('constant arguments require at least one target')
	}
	mut parsed := map[string]ConstValue{}
	for arg in args {
		name, value := parse_const_arg(arg)!
		parsed[name] = value
	}
	for target in targets {
		bindings[target] = parsed.clone()
	}
	return bindings
}
