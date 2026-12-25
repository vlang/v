module verify

import v.flat

// V does not protect the buffer of a constant array: after
// `mut s := Table{items: values}`, `s.items[0] = 9` writes the constant
// `values`. The contents of a constant array are therefore only known when the
// program just reads it, wherever it names it.

// ConstantLeaks lists the names of constants that some code can write, matched
// by name alone, which can only add constants.
struct ConstantLeaks {
mut:
	// Used where the value of a dynamic array would share its buffer.
	shared map[string]bool
	// Used where a pointer into any array is taken, as `&a[0]` or `a[1..]`.
	addressed map[string]bool
}

// Fields and `builtin` methods of an array that do not give access to its
// buffer. Methods of the elements' type, such as `str`, receive copies.
const reading_array_members = ['len', 'cap', 'clone', 'contains', 'index', 'last_index', 'any',
	'all', 'count', 'map', 'filter', 'join', 'hex', 'bytestr', 'str']

// current_constant returns the value that a read of a constant gives.
fn (mut g Generator) current_constant(name string, value Value) Value {
	if value.typ != .array { return value }
	if g.constant_leaks == unsafe { nil } { g.constant_leaks = g.find_constant_leaks() }
	leaks := g.constant_leaks
	if !(name in leaks.addressed || (value.fixed_length < 0 && (name in leaks.shared
		|| g.aliases_memory))) {
		return value
	}
	term := g.fresh_array(value.element_type)
	g.escaped_terms[term] = true
	return Value{
		...value
		term: term
	}
}

fn (g &Generator) find_constant_leaks() &ConstantLeaks {
	mut leaks := &ConstantLeaks{}
	mut names := map[string]bool{}
	for _, constants in g.module_constants {
		for name, id in constants {
			if int(id) >= 0 && int(id) < g.a.nodes.len { names[name] = true }
		}
	}
	for node in g.a.nodes {
		if node.children_count == 0 { continue }
		for index, id in g.a.children_of(&node) {
			if int(id) < 0 || int(id) >= g.a.nodes.len { continue }
			child := g.a.node(id)
			if node.kind == .prefix && node.op == .amp { g.mark_addressed(id, names, mut leaks) }
			if child.kind !in [.ident, .selector] || !names[child.value] { continue }
			match node.kind {
				.index {
					if index == 1 && node.children_count == 2 { continue }
					if index == 0 && node.children_count == 2 && node.op == .none
						&& node.value == '' && g.a.child_node(&node, 1).kind != .range {
						continue
					}
					leaks.addressed[child.value] = true
				}
				.selector {
					if node.value !in reading_array_members { leaks.addressed[child.value] = true }
				}
				.in_expr {}
				.infix {
					if node.op !in [.eq, .ne] { leaks.shared[child.value] = true }
				}
				.for_in_stmt {
					if index != 2 { leaks.shared[child.value] = true }
				}
				else {
					leaks.shared[child.value] = true
				}
			}
		}
	}
	return leaks
}

// mark_addressed records the constants that an operand of `&` points into.
fn (g &Generator) mark_addressed(id flat.NodeId, names map[string]bool, mut leaks ConstantLeaks) {
	if int(id) < 0 || int(id) >= g.a.nodes.len { return }
	node := g.a.node(id)
	if node.kind !in [.ident, .selector, .index, .paren] { return }
	if names[node.value] { leaks.addressed[node.value] = true }
	if node.children_count > 0 { g.mark_addressed(g.a.child(node, 0), names, mut leaks) }
}

// function_name_value gives the value of a function name that is not called, as
// in `at_exit(cleanup)`: a pointer to code.
fn (g &Generator) function_name_value(name string) ?Value {
	if g.in_contract || g.constant_stack.len > 0 || name !in g.signatures { return none }
	if g.signatures[name].has_requires || g.takes_checked_type(g.signatures[name]) { return none }
	return Value{
		typ:       .opaque
		type_name: 'voidptr'
		pointer:   true
	}
}

// imported_function_value gives the value of `sha256.sum` that is not called.
fn (g &Generator) imported_function_value(node &flat.Node, state State) ?Value {
	owner := g.a.child_node(node, 0)
	if owner.kind != .ident || owner.children_count != 0 || owner.value in state.bindings {
		return none
	}
	file, _ := g.node_source(node)
	module_name := g.file_imports[file][owner.value] or { return none }
	return g.function_name_value('${module_name}.${node.value}')
}

// type_name_value gives `T.name` and `typeof(x).name`, a string that the compiler
// knows. `typeof` does not run its operand.
fn (mut g Generator) type_name_value(node &flat.Node, mut state State) ?Value {
	owner := g.a.child_node(node, 0)
	is_type := owner.kind == .typeof_expr || (owner.kind == .ident && owner.children_count == 0
		&& owner.value in g.current_generics && owner.value !in state.bindings)
	if !is_type || g.in_contract || g.constant_stack.len > 0 { return none }
	if node.value == 'name' { return g.fresh_text(g.source_text(node)) }
	return if owner.kind == .typeof_expr { Value{ typ: .opaque } } else { none }
}

// called_constant gives the value of a constant whose initializer is a call, as
// `const started = time.now()`. The call runs once, before the program starts, so
// the constant has one unknown value of the result type.
fn (mut g Generator) called_constant(id flat.NodeId, name string) ?Value {
	mut call_id := g.unwrap_value(id)
	mut call := g.a.node(call_id)
	if call.kind == .or_expr && call.children_count > 0 {
		call_id = g.unwrap_value(g.a.child(call, 0))
		call = g.a.node(call_id)
	}
	if call.kind != .call || call.children_count == 0 { return none }
	unknown := Value{ typ: .opaque }
	callee := g.a.child_node(call, 0)
	file, _ := g.node_source(call)
	module_name := g.modules[file]
	target := if callee.kind == .ident && callee.children_count == 0 {
		own := qualified_function(module_name, callee.value)
		if own in g.signatures { own } else { callee.value }
	} else if callee.kind == .selector && callee.children_count == 1
		&& g.a.child_node(callee, 0).kind == .ident {
		imported := g.file_imports[file][g.a.child_node(callee, 0).value] or { return unknown }
		'${imported}.${callee.value}'
	} else {
		return unknown
	}
	if scalar_cast_name(target) { return none }
	signature := g.signatures[target] or { return unknown }
	if signature.ambiguous || signature.result_unknown { return unknown }
	text := signature.result.trim_left('?!')
	if text == 'string' { return g.fresh_text(name) }
	if text in builtin_type_names {
		typ := g.scalar(call, text) or { return unknown }
		if typ.is_integer() || typ == .boolean || typ.is_float() {
			return g.fresh_scalar(name, typ)
		}
	}
	if text == '' || text == 'void' || text.starts_with('(') { return unknown }
	return Value{
		typ:       .opaque
		type_name: g.type_name_in(signature.module_name, text)
		pointer:   is_pointer_type(text)
		pointee:   scalar_pointee(text)
	}
}
