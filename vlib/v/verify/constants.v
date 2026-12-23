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
	if !(name in leaks.addressed || (value.fixed_length < 0 && name in leaks.shared)) {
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
