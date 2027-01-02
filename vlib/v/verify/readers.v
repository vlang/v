module verify

import v.flat

// Functions that only read, such as `fn (s &Scanner) peek() bool`. What a caller knows about
// the memory behind the arguments still holds after it calls one of them.
//
// Only the source decides this, so it also holds for functions that are skipped. Everything a
// body can do has to be listed here, and a call is allowed if every function of that name
// only reads. So no types are needed, and anything new or unknown counts as a write.

// reading_builtin_methods read their receiver and arguments, call no other code and keep
// nothing. They are methods of built-in types, whose bodies are not looked at.
const reading_builtin_methods = ['is_letter', 'is_digit', 'is_alnum', 'is_space', 'is_capital',
	'is_hex_digit', 'is_bin_digit', 'is_oct_digit', 'starts_with', 'ends_with', 'contains_u8',
	'contains', 'contains_any', 'index_u8', 'last_index_u8', 'count']

const reading_nodes = [flat.NodeKind.empty, .int_literal, .float_literal, .bool_literal, .char_literal,
	.string_literal, .paren, .selector, .if_expr, .array_literal, .as_expr, .is_expr, .enum_val,
	.range, .nil_literal, .none_expr, .sizeof_expr, .expr_stmt, .return_stmt, .block, .for_stmt,
	.break_stmt, .continue_stmt, .match_stmt, .match_branch, .cast_expr]

const number_results = ['bool', 'int', 'i8', 'i16', 'i32', 'i64', 'isize', 'u8', 'byte', 'u16',
	'u32', 'u64', 'usize', 'rune']

// reads_arguments reports whether a call of `name` changes nothing its caller can see, and
// gives back a number, which cannot point into the arguments.
fn (mut g Generator) reads_arguments(name string, signature Signature) bool {
	result := signature.result.trim_left('?!')
	return (result in number_results || g.type_name_in(signature.module_name, result) in g.enums)
		&& !signature.ambiguous && !signature.parameters.any(it.is_mut) && g.only_reads(name)
}

// only_reads reports whether neither the function nor anything it can call writes.
fn (mut g Generator) only_reads(name string) bool {
	if known := g.readers[name] { return known }
	// Functions can call each other, so look at all that can be reached together.
	mut reached := {
		name: true
	}
	mut pending := [name]
	for pending.len > 0 {
		current := pending.pop()
		if known := g.readers[current] {
			if known { continue }
			g.readers[name] = false
			return false
		}
		used := g.names_used_by_reader(current) or {
			g.readers[current] = false
			g.readers[name] = false
			return false
		}
		for callee in used {
			if callee !in reached {
				reached[callee] = true
				pending << callee
			}
		}
	}
	for current, _ in reached { g.readers[current] = true }
	return true
}

// ReaderScan is what a body declares and calls.
struct ReaderScan {
mut:
	// Variables of the body, or `false` for its parameters.
	locals map[string]bool
	// All functions that its calls and operators can mean.
	callees []string
}

// names_used_by_reader gives the functions that a function calls, or none if it can write.
fn (mut g Generator) names_used_by_reader(name string) ?[]string {
	signature := g.signatures[name] or { return none }
	if signature.ambiguous || name.starts_with('C.') || name.starts_with('JS.')
		|| name in g.override_groups || g.conditional_functions[name] {
		return none
	}
	if signature.module_name == 'builtin' {
		method := name.all_after('.')
		if method in overloadable_operators || method in ['[]', '[]=']
			|| (name.all_before('.') in ['string', 'u8', 'rune'] && method in reading_builtin_methods) {
			return []string{}
		}
		return none
	}
	if signature.decl == flat.empty_node { return none }
	decl := g.a.node(signature.decl)
	if decl.kind != .fn_decl || declared_generics(g.a, decl).len > 0 { return none }
	mut scan := ReaderScan{}
	mut body := []flat.NodeId{}
	for id in g.a.children_of(decl) {
		child := g.a.node(id)
		match child.kind {
			.param {
				if child.is_mut || child.typ_text().starts_with('shared ') { return none }
				scan.locals[child.value] = false
			}
			.fn_contract {}
			else { body << id }
		}
	}
	// A function without a body is implemented elsewhere.
	if body.len == 0 { return none }
	for id in body {
		if !g.node_only_reads(id, mut scan) { return none }
	}
	return scan.callees
}

// node_only_reads checks a part of a body and collects what it calls.
fn (mut g Generator) node_only_reads(id flat.NodeId, mut scan ReaderScan) bool {
	if id == flat.empty_node { return true }
	if int(id) < 0 || int(id) >= g.a.nodes.len { return false }
	node := g.a.node(id)
	children := g.a.children_of(node)
	if node.is_mut && node.kind != .decl_assign { return false }
	match node.kind {
		.ident { return children.len == 0 }
		.decl_assign {
			if node.value != '' || children.len != 2 { return false }
			target := g.a.node(children[0])
			if target.kind != .ident || target.children_count != 0 { return false }
			if !g.node_only_reads(children[1], mut scan) { return false }
			scan.locals[target.value] = true
			return true
		}
		.assign {
			return children.len == 2 && g.names_own_variable(children[0], scan)
				&& (node.op == .assign || g.operator_only_reads(infix_operator(node.op), mut scan))
				&& g.node_only_reads(children[1], mut scan)
		}
		.postfix {
			return node.op in [.inc, .dec] && children.len == 1
				&& g.names_own_variable(children[0], scan)
		}
		.prefix {
			if node.op !in [.minus, .not, .bit_not, .plus] { return false }
		}
		.infix {
			// `a << b` can also append.
			if node.op in [.left_shift, .arrow] || !g.operator_only_reads(node.op, mut scan) {
				return false
			}
		}
		.index { g.use_all_named('[]', mut scan) }
		.in_expr, .match_stmt { g.operator_only_reads(.eq, mut scan) }
		.call {
			if children.len == 0 || !g.callee_only_reads(children[0], mut scan) { return false }
			return g.nodes_only_read(children[1..], mut scan)
		}
		else {
			if node.kind !in reading_nodes { return false }
		}
	}
	return g.nodes_only_read(children, mut scan)
}

fn (mut g Generator) nodes_only_read(ids []flat.NodeId, mut scan ReaderScan) bool {
	for id in ids {
		if !g.node_only_reads(id, mut scan) { return false }
	}
	return true
}

// names_own_variable reports whether an assignment writes a variable of the body.
fn (g &Generator) names_own_variable(id flat.NodeId, scan &ReaderScan) bool {
	target := g.without_parens(id)
	if target.kind != .ident || target.children_count != 0 { return false }
	for _, globals in g.global_decls {
		if target.value in globals { return false }
	}
	return scan.locals[target.value]
}

// operator_only_reads adds all overloads of an operator.
fn (mut g Generator) operator_only_reads(op flat.Op, mut scan ReaderScan) bool {
	symbols := match op {
		.logical_and, .logical_or { []string{} }
		.amp { ['&'] }
		.pipe { ['|'] }
		.xor { ['^'] }
		.right_shift { ['>>'] }
		// These can use each other's declarations.
		.eq, .ne, .lt, .gt, .le, .ge { ['==', '!=', '<', '>', '<=', '>='] }
		.plus, .minus, .mul, .div, .mod { [operator_symbol(op)] }
		else { return false }
	}
	for symbol in symbols { g.use_all_named(symbol, mut scan) }
	return true
}

// use_all_named adds all functions and methods whose name ends in `.last`, and reports
// whether there is one.
fn (mut g Generator) use_all_named(last string, mut scan ReaderScan) bool {
	if g.signature_names.len == 0 {
		for name, _ in g.signatures { g.signature_names[name.all_after_last('.')] << name }
	}
	names := g.signature_names[last] or { return false }
	for name in names {
		if name !in scan.callees { scan.callees << name }
	}
	return true
}

// callee_only_reads adds every function a call can mean. The receiver of a method is read.
fn (mut g Generator) callee_only_reads(id flat.NodeId, mut scan ReaderScan) bool {
	callee := g.a.node(id)
	if callee.is_mut { return false }
	match callee.kind {
		.ident {
			// A variable can hold any function.
			if callee.value in scan.locals || callee.children_count != 0 { return false }
		}
		.selector {
			if callee.children_count != 1 { return false }
			if !g.node_only_reads(g.a.child(callee, 0), mut scan) { return false }
		}
		else { return false }
	}
	last := callee.value.all_after_last('.')
	return last != '' && !g.holds_function(last) && g.use_all_named(last, mut scan)
}

// holds_function reports whether a field, a constant, a global or an interface method has that
// name, so that a call of it can run any function.
fn (mut g Generator) holds_function(name string) bool {
	if g.held_names.len == 0 {
		g.held_names[''] = true
		for node in g.a.nodes {
			if node.kind in [.field_decl, .const_field, .global_decl, .interface_field] {
				g.held_names[node.value] = true
			}
		}
	}
	return g.held_names[name]
}
