module verify

import v.flat

// Dynamic array assignment can share storage. A literal, clone or fixed array slice
// owns its buffer. A mutable alias can make every later write affect all arrays.
fn (mut g Generator) check_array_source(id flat.NodeId, value Value, mutable bool, state State) ! {
	inner := g.unwrap_value(id)
	if inner != id {
		g.check_array_source(inner, value, mutable, state)!
		return
	}
	node := g.a.node(id)
	if node.kind in [.array_literal, .array_init]
		|| (value.alias_name != '' && g.fresh_array_constructor(node)) {
		if value.element_type != .opaque {
			g.array_buffers[value.term] = value.term
			if mutable && value.alias_name == '' {
				if spare := g.initial_array_spare(node) { g.array_spare[value.term] = spare }
			}
		}
		return
	}
	if node.kind == .index && node.value == 'range' && value.term in g.array_copies
		&& !g.escaped_terms[value.term] {
		return
	}
	if node.kind == .call && node.children_count == 1 {
		callee := g.a.child_node(node, 0)
		if callee.kind == .selector && callee.value == 'clone' { return }
	}
	forwarded := node.kind in [.block, .comptime_if, .if_expr, .match_stmt, .or_expr]
	if mutable || forwarded || (node.kind == .ident && state.bindings[node.value].is_mut) {
		if forwarded && !mutable {
			g.check_forwarded_arrays(id, state) or { g.alias_array(node, value, state)! }
			return
		}
		g.alias_array(node, value, state)!
	}
}

// A plain literal starts full. The runtime allocates max(len, cap) slots
// for an initializer. Read only literal sizes, without evaluating them again.
fn (g &Generator) initial_array_spare(node &flat.Node) ?int {
	if node.kind == .array_literal && !g.a.children_of(node).any(g.is_spread(it)) {
		return 0
	}
	if node.kind != .array_init { return none }
	mut length := 0
	mut capacity := 0
	for id in g.a.children_of(node) {
		field := g.a.node(id)
		if field.value !in ['len', 'cap'] { continue }
		if field.children_count != 1 { return none }
		size := g.a.child_node(field, 0)
		if size.kind != .int_literal { return none }
		value := g.integer_literal(size, false) or { return none }
		if value.literal_integer > max_i32 { return none }
		if field.value == 'len' {
			length = int(value.literal_integer)
		} else {
			capacity = int(value.literal_integer)
		}
	}
	return if capacity > length { capacity - length } else { 0 }
}

// alias_array records that `value`, which becomes a local array, can share its
// buffer with any array or struct that the function can reach.
fn (mut g Generator) alias_array(node &flat.Node, value Value, state State) ! {
	// The contents of an array of strings, pointers or maps are not modeled,
	// and no other array the proof models can share its buffer.
	element := element_type_name(value.type_name)
	if value.element_type == .opaque && (element == 'string' || element.starts_with('&')
		|| element.starts_with('map[') || element.starts_with('[]')) {
		return
	}
	if g.in_induction || g.in_contract || g.constant_stack.len > 0 {
		return g.failure(node, 'mutable array aliases are unsupported here, use .clone()')
	}
	g.shares_locals = true
	g.aliases_memory = true
	if value.term != '' { g.escaped_terms[value.term] = true }
	for name, binding in state.bindings {
		if binding.value.typ == .array {
			g.escape_local(name, state)
			if binding.value.term != '' && binding.value.fixed_length < 0 {
				g.escaped_terms[binding.value.term] = true
			}
		} else if binding.value.typ == .record
			&& g.record_leaves(binding.value.record_name, '', 0).any(it.field.typ == .array) {
			g.escaped[name] = true
		}
	}
}

// unwrap_value removes parentheses and `unsafe` around one expression, which
// name the same storage as the expression inside.
fn (g &Generator) unwrap_value(id flat.NodeId) flat.NodeId {
	mut current := id
	for int(current) >= 0 && int(current) < g.a.nodes.len {
		node := g.a.node(current)
		if node.kind == .paren && node.children_count == 1 && node.value == '' {
			current = g.a.child(node, 0)
		} else if node.kind == .block && node.value == 'unsafe' && node.children_count == 1
			&& g.a.child_node(node, 0).kind == .expr_stmt
			&& g.a.child_node(node, 0).children_count == 1 {
			current = g.a.child(g.a.child_node(node, 0), 0)
		} else {
			break
		}
	}
	return current
}

// leaves_block reports whether a block ends in `return`, `break` or `continue`.
fn (g &Generator) leaves_block(id flat.NodeId) bool {
	node := g.a.node(id)
	return node.kind == .block && node.children_count > 0
		&& g.a.child_node(node, node.children_count - 1).kind in [.return_stmt, .break_stmt,
			.continue_stmt]
}

// gives_plain_value reports whether a branch only consists of a number, a comparison or a
// new array, none of which names the storage of a local.
fn (g &Generator) gives_plain_value(id flat.NodeId) bool {
	node := g.a.node(g.unwrap_value(id))
	return match node.kind {
		.block {
			node.children_count == 1 && g.a.child_node(node, 0).kind == .expr_stmt
				&& g.a.child_node(node, 0).children_count == 1
				&& g.gives_plain_value(g.a.child(g.a.child_node(node, 0), 0))
		}
		.if_expr {
			node.children_count == 3 && g.gives_plain_value(g.a.child(node, 1))
				&& g.gives_plain_value(g.a.child(node, 2))
		}
		.int_literal, .float_literal, .char_literal, .bool_literal, .string_literal {
			true
		}
		.infix {
			node.op in [.eq, .ne, .lt, .le, .gt, .ge, .logical_and, .logical_or]
		}
		.selector {
			node.value in ['len', 'cap'] && !g.redefines_length
		}
		.array_init {
			// Only the elements of `init` could name a local.
			!g.a.children_of(node).any(g.a.node(it).value == 'init')
		}
		else {
			false
		}
	}
}

// forward_arrays records that the value of a branch, handler or block can share the buffer
// of any local array that it names.
fn (mut g Generator) forward_arrays(id flat.NodeId, state State) ! {
	g.check_forwarded_arrays(id, state) or {
		g.alias_array(g.a.node(id), Value{ typ: .array }, state)!
	}
}

// check_forwarded_arrays rejects a branch, handler or block whose value can be
// a local dynamic array, as `$if x { a } $else { b }` or `f() or { a }`. The
// result shares the buffer of a local that the expression does not name.
fn (g &Generator) check_forwarded_arrays(id flat.NodeId, state State) ! {
	node := g.a.node(g.unwrap_value(id))
	if node.kind !in [.block, .comptime_if, .if_expr, .match_stmt, .or_expr] { return }
	// The call in `f(a) or { b }` or `f(a)!` checks its own arguments.
	children := g.a.children_of(node)
	mut parts := if node.kind == .or_expr && children.len > 0 { children[1..] } else { children }
	// A block that ends in a jump, as `f() or { a << 1 return }`, has no value.
	parts = parts.filter(!g.leaves_block(it))
	if node.kind == .if_expr && children.len == 3 {
		// The condition is no part of the value.
		parts = parts.filter(it != children[0] && !g.gives_plain_value(it))
	}
	for name, binding in state.bindings {
		if binding.value.typ == .array && binding.value.fixed_length < 0
			&& parts.any(g.mentions_ident(it, name)) {
			return g.failure(node, 'the value can share storage with the array `${name}`')
		}
	}
}

// Explicit stores keep the default Z3 and cvc5 array theories compatible.
const max_zero_elements = 64

// The largest length an array initializer may request.
const max_i32 = 2147483647

fn (g &Generator) array_init_type_name(node &flat.Node, file string) string {
	// A qualified main.Entry names the local declaration even when this
	// file also imports an Entry from another module.
	if node.typ_text().starts_with('[]main.') {
		item := g.type_key_at(node, node.value_text())
		if g.unambiguous_array_type(item) in g.boxed_types { return '[]${item}' }
	}
	return g.type_name_at(file, node.typ_text())
}

fn (mut g Generator) zero_array(node &flat.Node, mut state State) !Value {
	text := node.typ_text()
	fixed := text.starts_with('[') && !text.starts_with('[]')
	if !fixed && text != '[]${node.value_text()}' {
		return g.failure(node, 'unsupported dynamic array initializer')
	}
	mut element := Scalar.opaque
	mut fixed_length := -1
	if fixed {
		element, fixed_length = g.array_shape(node, text)!
	} else {
		element = g.scalar(node, node.value_text()) or { Scalar.opaque }
		if element != .boolean && !element.is_integer() && !element.is_float() {
			element = .opaque
		}
	}
	return g.initialized_array(node, element, fixed_length, mut state)
}

// Array aliases use struct initializer syntax for the same len, cap and init fields.
fn (mut g Generator) initialized_array(node &flat.Node, element Scalar, fixed_length int, mut state State) !Value {
	fixed := fixed_length >= 0
	mut len_id := flat.empty_node
	mut cap_id := flat.empty_node
	mut init_id := flat.empty_node
	for id in g.a.children_of(node) {
		field := g.a.node(id)
		if field.kind != .field_init || field.children_count != 1 {
			return g.failure(node, 'unsupported array initializer field')
		}
		match field.value {
			'len' { len_id = g.a.child(field, 0) }
			'cap' { cap_id = g.a.child(field, 0) }
			'init' { init_id = g.a.child(field, 0) }
			else { return g.failure(node, 'unsupported array initializer field') }
		}
	}
	if fixed && (len_id != flat.empty_node || cap_id != flat.empty_node) {
		return g.failure(node, 'unsupported fixed array initializer')
	}
	// Zero values of other types can run their defaults.
	file, _ := g.node_source(node)
	runs_defaults := element == .opaque && (fixed_length > 0 || len_id != flat.empty_node)
		&& init_id == flat.empty_node
		&& g.type_runs_code(g.modules[file], node.value_text(), 0)
	if runs_defaults {
		if g.in_contract || g.constant_stack.len > 0 {
			return g.failure(node, 'array elements with computed defaults are unsupported')
		}
		// The default of an element is unseen code that can run before the length
		// is evaluated or after it.
		g.unseen_effect(node, true, mut state)!
	}
	mut length := '(_ bv${if fixed { fixed_length } else { 0 }} ${g.word_bits})'
	operands := [len_id, cap_id, init_id].filter(it != flat.empty_node)
	active := operands.len > 1 && operands.any(g.can_change(it))
	mut marks := [g.order_mark(active, state)]
	for id in [len_id, cap_id] {
		if id == flat.empty_node { continue }
		mut value := g.expression(id, mut state)!
		if value.typ == .opaque && !value.pointer && !g.in_contract && g.constant_stack.len == 0 {
			value = g.fresh_scalar(g.source_text(g.a.node(id)), .signed64)
		}
		if active {
			marks << g.order_mark(true, state)
			restart_operand(marks, mut state)
		}
		if !value.typ.is_integer() { return g.failure(node, 'an array length must be an integer') }
		value_type := g.actual_type(value)
		wide := g.resize(value.term, value_type, .unsigned64)
		nonnegative := if value_type.is_unsigned() {
			'true'
		} else {
			'(bvsge ${wide} (_ bv0 64))'
		}
		// The allocation multiplies the capacity by the element size in 64
		// bits; at most 2^31 - 1 elements never wraps.
		fits := '(bvule ${wide} (_ bv${max_i32} 64))'
		condition := '(and ${nonnegative} ${fits})'
		g.safety(node, 'array length or capacity is not negative and below 2^31', condition, mut
			state)
		state.path = g.path_and(state.path, condition)
		if id == len_id {
			length = g.resize(wide, .unsigned64, .integer)
		}
	}
	if active {
		if marks.len > 1 { g.join_operands(operands, marks, mut state) }
		g.check_operand_order(operands, marks, state)!
	}
	if runs_defaults { g.unseen_effect(node, true, mut state)! }
	g.uses_arrays = true
	if element.is_float() { g.uses_floats = true }
	// `init` runs once per element, so only when the length is positive. In a
	// dynamic array, `index` and `it` name the element's index.
	numbered := init_id != flat.empty_node && (g.mentions_ident(init_id, 'index')
		|| (!fixed && g.mentions_ident(init_id, 'it')))
	mut row := State{ bindings: state.bindings.clone() }
	row.bindings['index'] = Binding{ value: Value{ typ: .integer } }
	if numbered && g.is_steady_place(init_id, row) && !g.in_contract && g.constant_stack.len == 0
		&& 'index' !in state.bindings && 'it' !in state.bindings {
		// Checked for any index of an element. The elements are not known.
		position := g.fresh_scalar('index', .integer)
		mut one := State{
			bindings: state.bindings.clone()
			path:     g.path_and(if active { marks[0].path } else { state.path }, '(bvult ${position.term} ${length})')
		}
		one.bindings['index'] = Binding{ value: position }
		one.bindings['it'] = Binding{ value: position }
		g.forget_value(init_id, mut one)!
		if element == .opaque && runs_defaults { g.unseen_effect(node, true, mut state)! }
		return Value{
			typ:          .array
			element_type: element
			term:         g.fresh_array(element)
			length:       length
			fixed_length: fixed_length
			type_name:    if element == .opaque { g.array_init_type_name(node, file) } else { '' }
		}
	}
	mut type_name := ''
	mut rows := false
	if element == .opaque {
		if fixed {
			// A slice needs the declared element type to count appends. For rows, keep
			// only the shape, since a stored row can share its buffer.
			item := g.record_literal_element(node)
			if item in g.boxed_types {
				type_name = '[${fixed_length}]${item}'
			} else {
				rows = g.is_row_type(item)
			}
		} else {
			type_name = g.array_init_type_name(node, file)
		}
	}
	// `init: []int{len: n}` allocates every row, and runs no code of its own.
	allocates := element == .opaque && init_id != flat.empty_node
		&& g.a.node(init_id).kind == .array_init && g.a.node(init_id).children_count > 0
		&& !g.a.children_of(g.a.node(init_id)).any(g.can_change(it))
		&& !g.type_runs_code(g.modules[file], g.a.node(init_id).value_text(), 0)
	if numbered || (init_id != flat.empty_node && g.can_change(init_id) && !allocates) {
		if g.in_contract || g.constant_stack.len > 0 || g.array_range(node) != '' {
			return g.failure(node, 'array init expressions with calls, `index` or `it` are unsupported')
		}
		position := g.fresh_scalar('index', .integer)
		mut given := {
			'index': Binding{
				value: position
			}
		}
		if !fixed { given['it'] = Binding{ value: position } }
		before := g.order_mark(true, state)
		mut each := State{
			bindings: state.bindings.clone()
			path:     if active { marks[0].path } else { state.path }
		}
		g.each_element(node, init_id, given, '(bvult ${position.term} ${length})', mut each)!
		if active {
			effects := g.effects_since(before, each)
			for id in [len_id, cap_id].filter(it != flat.empty_node) {
				g.check_order(id, effects, state)!
			}
			state.path = g.path_and(state.path, each.path)
		} else {
			state.path = each.path
		}
		state.bindings = each.bindings.clone()
		if element == .opaque && runs_defaults { g.unseen_effect(node, true, mut state)! }
		return Value{
			typ:           .array
			element_type:  element
			term:          g.fresh_array(element)
			length:        length
			fixed_length:  fixed_length
			type_name:     type_name
			inferred_rows: rows
		}
	}
	positive := '(bvsgt ${length} (_ bv0 ${g.word_bits}))'
	mut filled := State{
		bindings: state.bindings.clone()
		path:     g.path_and(if active { marks[0].path } else { state.path }, positive)
	}
	if element == .opaque {
		// Elements of other types are not modeled; `init` is still checked.
		if init_id != flat.empty_node { g.forget_value(init_id, mut filled)! }
		if runs_defaults { g.unseen_effect(node, true, mut state)! }
		// The declared type names the methods of `[]string{}` and the like.
		return Value{
			typ:           .array
			type_name:     type_name
			inferred_rows: rows
			element_type:  element
			term:          g.fresh_array(element)
			length:        length
			fixed_length:  fixed_length
		}
	}
	mut fill := g.zero_term(element)
	if init_id != flat.empty_node {
		value := g.expecting_enum(init_id, g.enum_key(node, node.value_text()), mut filled)!
		fill = g.stored_value(g.coerce(node, value, element, false)!).term
	}
	// Facts that `init` established only hold when it ran.
	state.path = g.path_and(state.path, '(or (not ${positive}) ${filled.path})')
	return Value{
		typ:            .array
		element_type:   element
		element_bounds: g.array_range(node)
		term:           g.array_term(element, '((as const ${g.array_sort(element)}) ${fill})')
		length:         length
		fixed_length:   fixed_length
	}
}

// mentions_ident reports whether an expression uses the identifier `name`.
fn (g &Generator) mentions_ident(id flat.NodeId, name string) bool {
	if int(id) < 0 || int(id) >= g.a.nodes.len { return false }
	node := g.a.node(id)
	if node.kind == .ident && node.value == name { return true }
	return g.a.children_of(node).any(g.mentions_ident(it, name))
}

// contains_call reports whether an expression contains a call.
fn (g &Generator) contains_call(id flat.NodeId) bool {
	if int(id) < 0 || int(id) >= g.a.nodes.len { return false }
	node := g.a.node(id)
	if node.kind == .call && node.children_count == 2 && g.a.child_node(node, 0).kind == .ident
		&& scalar_cast_name(g.a.child_node(node, 0).value) {
		// `int(x)`
		return g.contains_call(g.a.child(node, 1))
	}
	if node.kind in [.call, .string_interp, .struct_init, .array_init, .map_init]
		|| runs_type_defaults(node) {
		return true
	}
	// A C macro can expand to code with effects.
	if node.kind == .selector && node.children_count == 1 && g.a.child_node(node, 0).kind == .ident
		&& g.a.child_node(node, 0).value == 'C' {
		return true
	}
	return g.a.children_of(node).any(g.contains_call(it))
}

fn (mut g Generator) fresh_array(element Scalar) string {
	if element.is_float() { g.uses_floats = true }
	symbol := 'a${g.next_symbol}'
	g.next_symbol++
	g.definitions << '(declare-fun ${symbol} () ${g.array_sort(element)})'
	return symbol
}

fn (mut g Generator) array_term(element Scalar, term string) string {
	if element.is_float() { g.uses_floats = true }
	symbol := 'a${g.next_symbol}'
	g.next_symbol++
	g.definitions << '(define-fun ${symbol} () ${g.array_sort(element)} ${term})'
	return symbol
}

// The new term starts with the same cells, including unread slice elements.
// Only a definite copy gets a private buffer. A later write through an alias
// can invalidate the contents of a prefix whose storage is uncertain.
fn (mut g Generator) copied_array_term(array Value, detached bool) string {
	term := g.array_term(array.element_type, array.term)
	if array.element_type != .opaque {
		if detached {
			g.array_buffers[term] = term
		} else if g.escaped_terms[array.term] {
			g.escaped_terms[term] = true
		}
		if origin := g.array_copies[array.term] { g.array_copies[term] = origin }
	}
	return term
}

fn (g &Generator) mutable_array(owner &flat.Node, state State) !Value {
	binding := state.bindings[owner.value] or { return g.failure(owner, 'unknown array local') }
	if owner.kind != .ident || owner.children_count != 0 || !binding.is_mut || binding.value.typ != .array {
		return g.failure(owner, 'expected a mutable array local')
	}
	return binding.value
}

// Casting an existing array can share its storage. Only a literal or
// initializer inside the cast gives the alias a new buffer.
fn (g &Generator) fresh_array_constructor(node &flat.Node) bool {
	if node.kind == .struct_init {
		return g.a.children_of(node).all(g.a.node(it).kind == .field_init
			&& g.a.node(it).value in ['len', 'cap', 'init'])
	}
	if node.kind != .cast_expr || node.children_count != 1 { return false }
	source := g.a.node(g.unparenthesized(g.a.child(node, 0)))
	return (source.kind == .array_literal && source.typ == 0)
		|| (source.kind == .array_init && source.typ_text().starts_with('[]'))
}

enum ArrayAliasDecl {
	none
	named
	parameter
	direct_cast
	initializer
}

// For indexing the C backend uses the underlying array type
// of a direct cast, but keeps the alias of a named initializer.
fn (g &Generator) array_alias_declaration(rhs &flat.Node, value Value) ArrayAliasDecl {
	if value.typ != .array || value.alias_name == '' || !g.fresh_array_constructor(rhs) {
		return .none
	}
	if (!g.overloads['[]='] && !g.overloads['[]']) || value.element_type == .opaque || g.current_generics.len > 0
		|| !g.direct_array_alias(rhs, value.alias_name) || g.inline_exit.active
		|| g.current_node == flat.empty_node || g.a.node(g.current_node).generic_params().len > 0 {
		return .named
	}
	if rhs.kind == .struct_init { return .initializer }
	source := g.a.child_node(rhs, 0)
	if (source.kind == .array_literal && !g.a.children_of(source).any(g.is_spread(it)))
		|| (source.kind == .array_init && source.typ_text() == value.type_name) {
		return .direct_cast
	}
	return .named
}

// The C backend can lower a qualified or chained Alias{} to a zero header
// without an element size. Only a direct local alias supplies a storage type.
fn (g &Generator) direct_array_alias(node &flat.Node, alias string) bool {
	file, _ := g.node_source(node)
	return !node.value_text().contains('.') && g.aliases[alias].starts_with('[]')
		&& alias == qualified_function(g.modules[file], node.value_text())
}

// Keep the declared alias for method lookup, as for an array parameter.
fn (g &Generator) array_alias_shape(node &flat.Node) ?Value {
	if g.in_contract || g.constant_stack.len > 0 || g.aliases.len == 0 { return none }
	alias := g.alias_key(node, node.value_text())
	if alias == '' || !g.fresh_array_constructor(node) || g.unambiguous_array_type(alias) == '' {
		return none
	}
	if node.kind == .struct_init && !g.direct_array_alias(node, alias) { return none }
	name, id := g.alias_resolution(node, node.value_text())?
	if !name.starts_with('[]') { return none }
	context := g.a.node(id)
	file, _ := g.node_source(context)
	type_name := g.type_name_at(file, name)
	element := if name == '[]string' {
		Scalar.opaque
	} else if name[2..] in builtin_type_names {
		g.scalar(context, name[2..]) or { return none }
	} else if node.kind == .struct_init && node.children_count == 0
		&& g.empty_interface_type(element_type_name(type_name)) != '' {
		Scalar.opaque
	} else {
		return none
	}
	// An unexpanded alias can produce a zero header with no element size.
	unexpanded := node.kind == .struct_init && g.callconv_aliases[alias]
	return Value{
		typ:          .array
		type_name:    type_name
		alias_name:   alias
		element_type: if unexpanded { Scalar.opaque } else { element }
		fixed_length: -1
	}
}

// A method on an array alias can return a value even for an empty array.
fn (g &Generator) builtin_array_pop(array Value, method string) bool {
	if array.fixed_length >= 0 { return false }
	if array.alias_name != '' && (array.alias_name !in g.alias_nodes
		|| g.unambiguous_array_type(array.alias_name) == '' || g.alias_method(array.alias_name, method) != ''
		|| element_type_name(array.type_name) !in builtin_type_names) {
		return false
	}
	if !g.array_overrides_method(method) { return true }
	target := g.array_method_target(element_type_name(array.type_name), method) or { return false }
	return target == ''
}

// A plain array assignment can copy the header without marking the
// allocation. Require a real slice that is live on this path.
fn (g &Generator) has_live_slice(term string, state State) bool {
	buffer := g.array_buffers[term] or { return false }
	for _, binding in state.bindings {
		other := binding.value
		if other.typ != .array || g.array_buffers[other.term] != buffer { continue }
		view := g.array_tail(other.term) or { continue }
		if view.is_slice { return true }
	}
	return false
}

fn (g &Generator) local_pop_type(owner &flat.Node, array Value, state State) ?Scalar {
	// Both pops shorten only the receiver's header, even when its buffer
	// is unknown. Two mutable parameters can name the same header.
	if g.aliases_memory && owner.value in g.entry_bindings { return none }
	binding := state.bindings[owner.value] or { return none }
	if owner.kind != .ident || owner.children_count != 0 || g.smart_cast_roots[owner.value]
		|| !binding.is_mut || g.escaped_headers[owner.value] {
		return none
	}
	if array.element_type != .opaque { return array.element_type }
	element := element_type_name(array.type_name)
	if element == 'string' { return .text }
	// A fresh numeric alias can retain the literal's storage width. The
	// built-in pop still returns the declared type and shortens the header.
	if binding.array_alias_decl != .named { return none }
	typ := g.scalar(owner, element) or { return none }
	if typ.is_integer() || typ.is_float() { return typ }
	return none
}

fn (g &Generator) is_local_array_pop(node &flat.Node, state State) bool {
	if node.kind != .call || node.children_count != 1 || node.is_mut { return false }
	id := g.a.child(node, 0)
	callee := g.a.node(id)
	if callee.kind != .selector || callee.value != 'pop' || callee.children_count != 1
		|| int(id) in g.method_targets || g.conditional_functions.keys().any(it.ends_with('.pop')) {
		return false
	}
	owner := g.a.node(g.unparenthesized(g.a.child(callee, 0)))
	array := (state.bindings[owner.value] or { return false }).value
	return array.typ == .array && g.builtin_array_pop(array, 'pop')
		&& (array.element_type != .opaque || element_type_name(array.type_name) == 'string')
		&& g.local_pop_type(owner, array, state) != none
}

// A direct pop advances the memory epoch once for the call and once for
// the statement. Carry only the fresh remainder created by this call.
fn (mut g Generator) keep_byte_pop_tail(node &flat.Node, before int, state State) {
	call := match node.kind {
		.decl_assign, .assign {
			if node.children_count != 2 || g.a.child_node(node, 0).kind != .ident { return }
			g.a.child_node(node, 1)
		}
		.expr_stmt {
			if node.children_count != 1 { return }
			g.a.child_node(node, 0)
		}
		.call { node }
		else { return }
	}
	if call.kind != .call || call.children_count != 1 { return }
	callee := g.a.child_node(call, 0)
	if callee.kind != .selector || callee.value !in ['pop', 'pop_left'] || callee.children_count != 1 {
		return
	}
	owner := g.a.node(g.unparenthesized(g.a.child(callee, 0)))
	if owner.kind != .ident { return }
	array := (state.bindings[owner.value] or { return }).value
	if literal := g.snapshots['byte-tail|${before}|${array.term}'] {
		g.snapshots[g.byte_pop_key(array.term)] = literal
	}
}

fn (g &Generator) byte_pop_literal(name string, array Value, result_type Scalar) ?Value {
	if result_type != .unsigned8 || array.element_type != .opaque || g.escaped[name]
		|| g.escaped_terms[array.term] {
		return none
	}
	literal := g.snapshots[g.byte_pop_key(array.term)] or { return none }
	if literal.length != array.length { return none }
	return literal
}

// Read the removed element before shortening the array. The old last
// index is the new length, while the first element is always at zero.
fn (mut g Generator) pop_element(node &flat.Node, name string, array Value, result_type Scalar, from_left bool, mut state State) Value {
	count := constant_length(array.length)
	length := if count > 0 {
		'(_ bv${count - 1} ${g.word_bits})'
	} else {
		g.define('(bvsub ${array.length} (_ bv1 ${g.word_bits}))', .integer).term
	}
	index := if from_left { g.zero_term(.integer) } else { length }
	literal := g.byte_pop_literal(name, array, result_type) or { Value{} }
	item := if literal.term != '' {
		// The head counts elements removed from the left of the original literal.
		position := if literal.head == '' { index } else { '(bvadd ${literal.head} ${index})' }
		g.define(g.resize(literal.element_at(position), .integer, .unsigned8), .unsigned8)
	} else if array.element_type == .opaque && result_type != .text {
		g.fresh_scalar(g.source_text(node), result_type)
	} else {
		g.read_element(node, array, index)
	}
	term := if from_left {
		// pop_left advances the data pointer by one element. Relate each
		// later read of the tail to its old position in the same buffer.
		tail := g.fresh_array(array.element_type)
		if g.escaped_terms[array.term] { g.escaped_terms[tail] = true }
		g.inherit_array_buffer(tail, array.term)
		origin := g.array_tail(array.term) or { ArrayCopy{} }
		g.record_slice(tail, array.term, '(_ bv1 ${g.word_bits})', length, origin.is_slice)
		// Both length and capacity decrease by one.
		if spare := g.array_spare[array.term] { g.array_spare[tail] = spare }
		tail
	} else if literal.term != '' && count > 1 {
		// A different header on another path may still have the original length.
		g.fresh_array(.opaque)
	} else if g.shares_locals && array.element_type != .opaque
		&& (g.escaped[name] || g.escaped_terms[array.term]) {
		// The remaining prefix has the same elements whether pop detaches
		// or keeps the buffer. Keep it distinct from the old header.
		known := array.term in g.array_buffers || g.known_array_choice(array) != none
		detached := known && (!g.aliases_memory || !g.escaped_terms[array.term]
			|| g.has_live_slice(array.term, state))
		g.copied_array_term(array, detached)
	} else {
		// The same term now has a different length.
		g.array_spare.delete(array.term)
		array.term
	}
	if literal.term != '' && count > 1 {
		head := if from_left {
			offset := if literal.head == '' { 0 } else { constant_length(literal.head) }
			'(_ bv${offset + 1} ${g.word_bits})'
		} else {
			literal.head
		}
		g.snapshots['byte-tail|${g.memory_epoch}|${term}'] = Value{ ...literal, head: head, length: length }
	}
	state.bindings[name] = Binding{
		...state.bindings[name]
		value: Value{ ...array, term: term, length: length }
	}
	return item
}

// Reassignment keeps the destination's element type. An array of sums or
// interfaces can accept a matrix without becoming an array of rows.
fn (target Value) reassigned_array(value Value) Value {
	return Value{
		...value
		element_bounds: target.element_bounds
		type_name:      target.type_name
		alias_name:     target.alias_name
		inferred_rows:  target.inferred_rows
	}
}

// A list assigned to an existing array of sums or interfaces takes its
// element type from the destination. This applies to each parallel RHS too.
fn (mut g Generator) array_assignment_value(id flat.NodeId, target Value, mut state State) !Value {
	if target.fixed_length < 0 && target.element_type == .opaque && target.alias_name == '' {
		source := g.a.node(g.unparenthesized(id))
		element := element_type_name(target.type_name)
		if source.kind == .array_literal && source.typ == 0 && !source.is_mut
			&& element !in g.aliases && (g.boxed_types[element] or { flat.empty_node }) != flat.empty_node {
			return g.boxed_array_literal(source, mut state)
		}
		if source.kind in [.ident, .array_init] && element !in g.aliases
			&& g.empty_interface_element(target) != '' {
			// Assignment converts each scalar to an interface element.
			value := g.expression(id, mut state)!
			if value.typ == .array && value.fixed_length < 0 && value.alias_name == ''
				&& (value.element_type.is_scalar() || value.element_type.is_float()) {
				return g.adopt_shape(source, value, .array, '', .opaque, -1, target.type_name, state)
			}
			return value
		}
	}
	return g.expression(id, mut state)
}

// The payloads can have different scalar types. Evaluate each once and
// retain the length of the new array, without modeling its elements.
fn (mut g Generator) boxed_array_literal(source &flat.Node, mut state State) !Value {
	children := g.a.children_of(source)
	if !children.any(g.is_spread(it)) {
		return g.unmodeled_array_literal_from(source, false, children, false, mut state)
	}
	// V copies each spread before evaluating the next element. A direct
	// pop can therefore shorten the source of a later spread only.
	if g.declares_checked_types() || !children.all(g.stable_field_spread(it, state)
		|| g.is_local_array_pop(g.a.node(g.unparenthesized(it)), state)) {
		return g.spread_literal(source, false, '', mut state)
	}
	mut parts := []string{}
	if !g.local_spread_lengths(source, 0, mut parts, mut state)! {
		return Value{ typ: .opaque }
	}
	minimum, _ := g.literal_array_length(source, '', 0) or { return Value{ typ: .opaque } }
	mut length := '(_ bv${minimum} ${g.word_bits})'
	for i, part in parts {
		length = if i == 0 && minimum == 0 {
			part
		} else {
			g.grown_length(source, length, part, false, mut state)
		}
	}
	g.uses_arrays = true
	return Value{
		typ:          .array
		element_type: .opaque
		term:         g.fresh_array(.opaque)
		length:       length
		fixed_length: -1
	}
}

// A dynamic array can have rows even when a literal leaves their type unknown.
fn (g &Generator) is_dynamic_row_array(array Value) bool {
	if array.typ != .array || array.fixed_length >= 0 || array.alias_name != ''
		|| array.element_type != .opaque {
		return false
	}
	if array.inferred_rows { return true }
	return container_text(array.type_name).starts_with('[]')
		&& g.is_row_type(element_type_name(array.type_name))
}

// The C backend saves the index before the right-hand call for these
// built-in stores. Fixed arrays can evaluate the call first.
fn (g &Generator) saves_store_index(array Value, op flat.Op) bool {
	if array.fixed_length >= 0 || array.alias_name != '' { return false }
	if array.element_type == .opaque {
		// The outer array determines the evaluation order, even for fixed-size rows.
		name := container_text(array.type_name)
		if name == '[]string' { return op in [.assign, .plus_assign] }
		if op != .assign { return false }
		return g.is_dynamic_row_array(array)
			|| (name.starts_with('[]') && g.is_struct_array_element(element_type_name(array.type_name)))
	}
	if op == .assign { return true }
	if array.element_type.is_float() {
		return op in [.plus_assign, .minus_assign, .mul_assign, .div_assign]
	}
	return array.element_type.is_integer() && infix_operator(op) != .none
}

// settle_target checks the index of `p[10 / x] = f(mut x)`, which can be evaluated on
// either side of the call. `indexed` is what its first check established.
fn (mut g Generator) settle_target(id flat.NodeId, goals OperandGoals, indexed string, active bool, split bool, mark OrderMark, mut state State) ! {
	written := g.order_effects(mark, g.written_value)
	changed := active && (written.memory || written.changed.len > 0)
		&& g.reads_changed(id, written, state)
	if changed && g.checked_operand(id, goals, written, state)
		&& !g.recheck_operand(id, goals, state) {
		g.order_goal(g.a.node(id), state)!
	}
	if split && !changed { state.path = g.path_and(indexed, state.path) }
}

// For stores without a known evaluation order, check both possible
// index values when the right side changes an operand of the index.
fn (mut g Generator) settle_index(element flat.NodeId, index string, goals OperandGoals, effects OrderEffects, length string, mut state State) !string {
	id := g.a.child(g.a.node(element), 1)
	if (effects.changed.len == 0 && !effects.memory) || !g.reads_changed(id, effects, state) {
		return index
	}
	// The bounds are a goal of the element, so the whole element is checked again.
	if g.can_change(id) || !g.recheck_operand(element, goals, state) {
		g.order_goal(g.a.node(id), state)!
	}
	other := g.fresh_scalar(g.source_text(g.a.node(id)), .integer)
	state.path = g.path_and(state.path, '(bvult ${other.term} ${length})')
	return other.term
}

// Indexed writes to a local map go to the map model; all others are array writes.
fn (g &Generator) assigns_map_element(node &flat.Node, state State) bool {
	if node.children_count != 2 { return false }
	lhs := g.a.child_node(node, 0)
	if lhs.kind != .index || lhs.children_count != 2 { return false }
	owner := g.a.child_node(lhs, 0)
	if owner.kind != .ident { return false }
	binding := state.bindings[owner.value] or { return false }
	return binding.value.typ == .dictionary
}

fn (g &Generator) plain_store_value(rhs &flat.Node, state State) bool {
	if rhs.kind == .paren && rhs.children_count == 1 && rhs.value == '' {
		return g.plain_store_value(g.a.child_node(rhs, 0), state)
	}
	if rhs.kind in [.selector, .index, .call] {
		return g.array_field_scalar_type(rhs, state, false) != none
	}
	if rhs.children_count != 0 { return false }
	if rhs.kind == .ident {
		local := state.bindings[rhs.value] or { return false }
		return local.value.typ.is_scalar()
	}
	return rhs.kind in [.int_literal, .float_literal, .bool_literal, .char_literal]
}

// Keep the refreshed bindings from unmodeled_write. Only carry their
// lengths into the epoch that translate_statement starts after the store.
fn (g &Generator) keep_lengths_after_store(before int, start OrderMark, mut state State) {
	for name, old in start.bindings {
		if !old.is_mut || old.array_lengths.len == 0 || old.array_epoch != before
			|| g.escaped[name] || g.escaped_headers[name] {
			continue
		}
		current := state.bindings[name] or { continue }
		state.bindings[name] = Binding{
			...current
			array_lengths: old.array_lengths
			array_epoch:   g.memory_epoch + 1
		}
	}
}

// A call on the right can replace the destination even though the
// index has already been evaluated. Only keep a length valid on entry.
fn (g &Generator) keep_store_target_length(lhs &flat.Node, call &flat.Node, before int, mut state State) bool {
	if g.unsafe_depth > 0 || g.shares_locals { return false }
	root := g.cache_root(g.a.child(lhs, 0)) or { return false }
	if root !in g.mutable_array_roots || root in g.entry_bindings { return false }
	binding := state.bindings[root] or { return false }
	if !binding.is_mut || binding.array_epoch != before { return false }
	g.keep_lengths_across_call(call, before, g.memory_epoch + 1, mut state)
	return state.bindings[root].array_epoch == g.memory_epoch + 1
}

// Only used for a direct call with simple arguments. A local copy may
// share elements with a mutable argument while keeping its own lengths.
fn (g &Generator) call_preserves_local_record(call &flat.Node, root string, state State) bool {
	if root in g.entry_bindings || g.escaped[root] || g.escaped_headers[root] { return false }
	binding := state.bindings[root] or { return false }
	target := g.a.child_node(call, 0).value
	return g.call_preserves_record(target, g.a.children_of(call)[1..], root, binding.value)
}

// A direct cast of a literal uses built-in indexing for reads and writes.
// An inferred array literal can retain only the scalar width of a local
// element alias. In that case an overload on []Alias may still apply.
fn (g &Generator) array_index_method(binding Binding, method string) string {
	if !g.overloads[method] { return '' }
	array := binding.value
	if array.alias_name != '' && binding.array_alias_decl != .direct_cast {
		target := g.alias_method(array.alias_name, method)
		if target != '' { return target }
	}
	mut target := ''
	for name, signature in g.signatures {
		if !name.ends_with('.${method}') || signature.parameters.len == 0 { continue }
		receiver := signature.parameters[0].typ.trim_left('&')
		if !receiver.starts_with('[') || receiver.starts_with('[]') != (array.fixed_length < 0) {
			continue
		}
		if signature.decl != flat.empty_node && array.element_type != .opaque {
			element := g.scalar(g.a.node(signature.decl), element_type_name(receiver)) or { Scalar.opaque }
			if element != .opaque && element != array.element_type { continue }
		}
		if target != '' { return unresolved_type }
		target = name
	}
	return target
}

// Only these declarations keep a direct alias for operator dispatch.
// A possible match by element width alone still needs a storage check.
fn (g &Generator) direct_array_index_method(binding Binding, target string) bool {
	return binding.array_alias_decl in [.initializer, .parameter]
		&& target.all_before_last('.') == binding.value.alias_name
		&& g.direct_array_type(binding.value.alias_name)
		&& !g.hidden_functions[target] && !g.conditional_functions[target]
}

// A known empty setter evaluates its operands but leaves the receiver and
// any shared slices intact. Indexed reads still dispatch to a custom getter.
fn (g &Generator) empty_array_setter(target string, binding Binding) bool {
	if target in g.abstract_targets || g.inline_exit.active || g.in_induction {
		return false
	}
	f := g.functions[target] or { return false }
	if f.node != g.signatures[target].decl || f.parameters.len != 3 || f.body.len != 0
		|| f.result_type != .void || f.template_name != '' || f.generic_names.len != 0 {
		return false
	}
	parent := g.a.parent(f.node)
	receiver := f.parameters[0]
	return parent != flat.empty_node && g.a.node(parent).kind == .file
		&& g.a.node(f.node).children_count == 3 && g.a.node(receiver.node).op == .dot
		&& receiver.is_mut && receiver.alias_name == binding.value.alias_name
		&& f.parameters[1].typ == .integer && f.parameters[2].typ == binding.value.element_type
}

// The C backend saves the key in its own statement before these operands.
// Lowering can move other expressions, such as a value branch, ahead of it.
fn (g &Generator) follows_saved_index(id flat.NodeId, state State) bool {
	if g.is_plain_array_index(id, state) { return true }
	rhs := g.a.node(g.unparenthesized(id))
	if rhs.kind == .index && rhs.value == '' && rhs.op == .none && rhs.children_count == 2 {
		owner := g.a.child_node(rhs, 0)
		if owner.kind != .ident || owner.children_count != 0 { return false }
		binding := state.bindings[owner.value] or { return false }
		return binding.value.typ == .array && binding.value.element_type == .integer
			&& g.array_index_method(binding, '[]') == ''
			&& g.is_plain_array_index(g.a.child(rhs, 1), state)
	}
	if rhs.kind != .call || rhs.children_count != 1 { return false }
	if g.is_local_array_pop(rhs, state) { return true }
	method := g.a.child_node(rhs, 0)
	if method.kind != .selector || method.children_count != 1
		|| method.value !in ['first', 'last'] {
		return false
	}
	owner := g.a.child_node(method, 0)
	if owner.kind != .ident || owner.children_count != 0 { return false }
	binding := state.bindings[owner.value] or { return false }
	return binding.value.typ == .array && binding.value.element_type == .integer
		&& g.abstract_method_target(binding.value, method.value) == 'array.${method.value}'
}

// The backend saves the key once for both calls in a[key] += rhs. Check
// the operation on the getter's result even when the setter ignores it.
fn (mut g Generator) compound_array_setter(node &flat.Node, owner string, binding Binding, setter Signature, mut state State) ! {
	getter := g.array_index_method(binding, '[]')
	if getter == '' || !g.direct_array_index_method(binding, getter)
		|| binding.value.element_type != .integer || setter.decl == flat.empty_node
		|| setter.parameters.len != 3 || !setter.parameters[0].is_mut
		|| setter.parameters[1].typ != 'int' || setter.parameters[1].is_mut
		|| setter.parameters[2].typ != 'int' || setter.parameters[2].is_mut {
		return g.failure(node, 'unsupported compound array assignment')
	}
	signature := g.array_getter_signature(node, getter)!
	if signature.result != 'int' {
		return g.failure(node, 'call to `${getter}` cannot be abstracted')
	}
	key_id := g.a.child(g.a.child_node(node, 0), 1)
	rhs_id := g.a.child(node, 1)
	active := (g.can_change(key_id) || g.can_change(rhs_id)) && !g.follows_saved_index(rhs_id, state)
	mut marks := [g.order_mark(active, state)]
	key := g.position(key_id, mut state)!
	if key.typ != .integer { return g.failure(node, 'expected an int key') }
	after_key := state.bindings[owner]
	mut previous := g.simple_array_method(getter, '[]', after_key, key) or {
		return g.failure(node, 'call to `${getter}` cannot be abstracted')
	}
	if active {
		marks << g.order_mark(true, state)
		restart_operand(marks, mut state)
	}
	rhs := g.expression(rhs_id, mut state)!
	if rhs.typ != .integer { return g.failure(node, 'expected an int operand') }
	if active {
		marks << g.order_mark(true, state)
		g.join_operands([key_id, rhs_id], marks, mut state)
		g.check_operand_order([key_id, rhs_id], marks, state)!
	}
	// C can read the receiver's length on either side of a call in rhs.
	current := state.bindings[owner]
	if current.value.length != after_key.value.length {
		after := g.simple_array_method(getter, '[]', current, key) or {
			return g.failure(node, 'call to `${getter}` cannot be abstracted')
		}
		if previous.term != after.term {
			first := g.fresh_scalar('getter before right operand', .boolean)
			previous = g.define('(ite ${first.term} ${previous.term} ${after.term})', .integer)
		}
	}
	g.assignment_result(node, previous, rhs, mut state)!
}

fn (mut g Generator) array_setter_effect(node &flat.Node, owner string, mut state State) ! {
	g.check_local_effect(node)!
	g.escape_local(owner, state)
	g.escaped_headers[owner] = true
	g.unseen_effect(node, true, mut state)!
}

struct ArrayStore {
mut:
	ignored bool
	shared  []SharedArrayStore
}

// Only the checked scalar store helpers sequence the old element read,
// arithmetic and write in this order. Other operators have their own lowering.
fn (g &Generator) is_ordered_pop_store(node &flat.Node, lhs &flat.Node, array Value, state State) bool {
	if g.unsafe_depth != 0 || g.shares_locals || array.fixed_length >= 0
		|| array.element_type != .integer || array.element_bounds != '' || array.alias_name != ''
		|| node.op !in [.assign, .plus_assign, .minus_assign, .mul_assign] {
		return false
	}
	index := g.a.child(lhs, 1)
	rhs := g.a.child(node, 1)
	if g.is_local_array_pop(g.a.node(g.unparenthesized(index)), state) {
		return g.follows_saved_index(rhs, state)
	}
	return g.is_local_array_pop(g.a.node(g.unparenthesized(rhs)), state)
		&& g.is_plain_array_index(index, state)
}

// The index can pop an element itself. A compound store reads the old
// element now, but a plain store checks bounds only after evaluating the RHS.
fn (mut g Generator) write_pop_element(node &flat.Node, lhs &flat.Node, owner &flat.Node, mut state State) ! {
	key := g.expression(g.a.child(lhs, 1), mut state)!
	before := g.mutable_array(owner, state)!
	mut index := ''
	value := if node.op == .assign {
		rhs := g.expression(g.a.child(node, 1), mut state)!
		g.stored_value(g.coerce(node, rhs, before.element_type, false)!)
	} else {
		index = g.check_index_value(lhs, key, before.length, true, mut state)!
		old := g.read_element(lhs, before, index)
		rhs := g.expression(g.a.child(node, 1), mut state)!
		g.assignment_result(node, old, rhs, mut state)!
	}
	current := g.mutable_array(owner, state)!
	if current.length != before.length {
		index = g.check_index_value(node, key, current.length, true, mut state)!
	} else if node.op == .assign {
		index = g.check_index_value(lhs, key, current.length, true, mut state)!
	}
	g.store_element(owner.value, current, index, value.term, current.length, mut state)
}

fn (mut g Generator) write_element(node &flat.Node, mut state State, mut store ArrayStore) ! {
	if node.children_count != 2 || node.value != '' {
		return g.failure(node, 'unsupported indexed assignment')
	}
	lhs := g.a.child_node(node, 0)
	if lhs.kind != .index || lhs.children_count != 2 || lhs.op != .none || lhs.value != '' {
		return g.failure(lhs, 'expected a single array index')
	}
	owner := g.a.child_node(lhs, 0)
	if unmodeled := g.opaque_operand(g.a.child(lhs, 0), state) {
		// `s.items[i] = v` of an unmodeled array or map. An array write panics
		// out of bounds, so the index is checked against the snapshot length.
		if g.mentions_range('', element_type_name(unmodeled.type_name))
			|| g.mentions_range('', map_value_type_name(unmodeled.type_name)) {
			return g.failure(node, 'writes to unmodeled range-typed elements are unsupported')
		}
		if node.op != .assign {
			g.unmodeled_update(node, mut state)!
			return
		}
		before := state.path
		split := g.can_change(g.a.child(lhs, 1))
		start := g.order_mark(true, state)
		mut chosen := start
		match container_kind(unmodeled.type_name) {
			'map' {
				g.forget_value(g.a.child(lhs, 1), mut state)!
				chosen = g.order_mark(true, state)
			}
			'array' {
				snapshot := g.snapshot(g.a.child(lhs, 0), state) or {
					Value{
						...unmodeled
						length: g.unmodeled_length(lhs, unmodeled, state)!
					}
				}
				rhs_id := g.a.child(node, 1)
				epoch := g.memory_epoch
				rhs := g.a.node(rhs_id)
				// Classify the target before a call on the right can invalidate
				// a field length used to compute the index.
				plain_target := g.unsafe_depth == 0 && !g.shares_locals
					&& g.array_field_scalar_type(lhs, state, true) != none
				plain := plain_target && g.plain_store_value(rhs, state)
				mut index := g.checked_index(lhs, snapshot, mut state)!
				after_index := g.memory_epoch
				active := g.can_change(rhs_id)
				mark := g.order_mark(active, state)
				indexed := state.path
				if split { state.path = before }
				g.unmodeled_write(node, mut state)!
				call := g.array_field_index_call(rhs, state) or { rhs }
				stable := plain_target && call.kind == .call
					&& g.keep_store_target_length(lhs, call, epoch, mut state)
				if plain && g.memory_epoch == epoch + 1 {
					g.keep_lengths_after_store(epoch, start, mut state)
				} else if split && g.memory_epoch == after_index + 1 && g.plain_store_value(rhs, state) {
					// In dst.ids[f(mut src)] = x, only the index can resize an array.
					if index_call := g.array_field_index_call(lhs, state) {
						g.keep_lengths_across_call(index_call, epoch, g.memory_epoch + 1, mut state)
					}
				}
				if split { state.path = g.path_and(indexed, state.path) }
				effects := g.order_effects(mark, g.written_value)
				if active && (effects.memory || effects.changed.len > 0) {
					index_id := g.a.child(lhs, 1)
					// The C backend saves a scalar store's index before evaluating
					// the right side. Keep the saved index for this direct call.
					if !stable && g.reads_changed(index_id, effects, state) {
						index = g.fresh_scalar(g.source_text(g.a.node(index_id)), .integer).term
					}
					// V checks the bounds after the call, which can shrink the array.
					length := if stable {
						snapshot.length
					} else {
						g.fresh_length('${g.source_text(g.a.node(g.a.child(lhs, 0)))}.len after the call')
					}
					bounds := '(bvult ${index} ${length})'
					g.safety(node, 'element index is in bounds after the call', bounds, mut state)
				}
				return
			}
			else {
				if !unmodeled.pointer {
					// An array or a map of a type that is not known here.
					if g.declares_checked_types() {
						return g.failure(node, 'unsupported indexed write to an unmodeled value')
					}
					g.unknown_index(lhs, mut state)!
					chosen = g.order_mark(true, state)
				} else {
					// `p[i] = v` writes raw memory in `unsafe` code; V does not check
					// the index.
					index := g.expression(g.a.child(lhs, 1), mut state)!
					if !index.typ.is_integer() && (index.typ != .opaque || index.pointer) {
						return g.failure(node, 'an element index must be an integer')
					}
					chosen = g.order_mark(true, state)
				}
			}
		}
		active := g.can_change(g.a.child(node, 1))
		mark := g.order_mark(active, state)
		indexed := state.path
		if split { state.path = before }
		g.unmodeled_write(node, mut state)!
		g.settle_target(g.a.child(lhs, 1), OperandGoals{start, start, chosen}, indexed, active, split, mark, mut
			state)!
		return
	}
	if owner.kind == .selector && owner.children_count == 1 && owner.value in ['str', 'data']
		&& node.op == .assign && g.a.child_node(owner, 0).kind == .ident {
		if buffer := state.bindings[g.a.child_node(owner, 0).value] {
			if buffer.value.typ == .text || (buffer.value.typ == .array && owner.value == 'data') {
				// `s.str[i] = b` writes raw memory in `unsafe` code, without a check.
				g.forget_element_write(node, mut state)!
				g.check_local_effect(node)!
				g.escape_local(g.a.child_node(owner, 0).value, state)
				g.unseen_effect(node, true, mut state)!
				return
			}
		}
	}
	if g.is_unknown_place(g.a.child(node, 0), state) {
		g.write_place(node, mut state)!
		return
	}
	if owner.kind == .ident && owner.children_count == 0 && !g.in_contract {
		if binding := state.bindings[owner.value] {
			if binding.value.typ == .reference && !g.declares_checked_types() {
				// `p[i] = v` writes raw memory in `unsafe` code, without a check.
				g.forget_element_write(node, mut state)!
				g.check_local_effect(node)!
				g.escape_value(binding.value, state)
				g.unseen_effect(node, true, mut state)!
				return
			}
		}
	}
	if owner.kind in [.index, .selector] && !g.declares_checked_types() {
		// `s.rows[i][j] = v`, or `m.cells[i] = v` of a union
		root := g.address_root(g.a.child(lhs, 0)) or { '' }
		kind := state.bindings[root].value.typ
		if kind == .opaque || (kind in [.record, .array] && (owner.kind == .index
			|| (owner.children_count == 1 && g.has_index(g.a.child(owner, 0))))) {
			g.expose_place(lhs, g.a.child(node, 0), state)!
			g.write_place(node, mut state)!
			return
		}
	}
	if owner.kind == .selector && owner.children_count == 1 {
		g.write_field_element(node, lhs, owner, mut state)!
		return
	}
	mut array := g.mutable_array(owner, state)!
	binding := state.bindings[owner.value]
	setter := g.array_index_method(binding, '[]=')
	if setter != '' {
		signature := g.signatures[setter] or { return g.failure(node, 'ambiguous array index setter') }
		if signature.ambiguous || signature.has_requires || g.takes_checked_type(signature) {
			return g.failure(node, 'call to `${setter}` cannot be abstracted')
		}
		if g.direct_array_index_method(binding, setter) && (node.op == .assign || g.overloads['[]']) {
			// An overload takes a key without a built-in storage bound.
			if node.op == .assign {
				g.forget_element_write(node, mut state)!
			} else {
				g.compound_array_setter(node, owner.value, binding, signature, mut state)!
			}
			if g.empty_array_setter(setter, binding) {
				store.ignored = true
				return
			}
			g.array_setter_effect(node, owner.value, mut state)!
			return
		}
		if node.op != .assign && (array.element_type == .opaque || g.is_method_name('[]')) {
			return g.failure(node, 'call to `${setter}` cannot be abstracted')
		}
	} else if g.is_ordered_pop_store(node, lhs, array, state) {
		g.write_pop_element(node, lhs, owner, mut state)!
		return
	}
	// If dispatch is uncertain, check the possible built-in store without
	// using its bounds to prove anything on the setter path.
	may_call_setter := setter != '' && node.op == .assign
	before := state.path
	rhs_id := g.a.child(node, 1)
	active := g.can_change(rhs_id)
	split := g.can_change(g.a.child(lhs, 1))
	saved_index := active && !split && g.saves_store_index(array, node.op)
		&& g.simple_array_call(g.a.node(rhs_id), state) != none
		&& !g.array_overrides_method('[]=')
	begin := g.order_mark(active && !saved_index, state)
	mut index := g.index_with_bounds(lhs, array, !may_call_setter, mut state)!
	indexed := state.path
	// The right side can also run before a call in the index.
	if split { state.path = before }
	// A call in the index can write elements.
	array = g.mutable_array(owner, state)!
	mark := g.order_mark(active, state)
	rhs := g.expression(rhs_id, mut state)!
	if split { state.path = g.path_and(indexed, state.path) }
	if active {
		effects := g.effects_since(mark, state)
		if may_call_setter {
			g.check_order(g.a.child(lhs, 1), effects, state)!
		} else if !saved_index {
			index = g.settle_index(g.a.child(node, 0), index, OperandGoals{begin, begin, mark}, effects, array.length, mut
				state)!
		}
		if effects.changed[owner.value] {
			// `a[i] += f(mut a)` can read the element on either side of the call.
			if node.op != .assign { g.check_order(g.a.child(lhs, 0), effects, state)! }
			// V stores after the call, and checks the bounds then.
			previous := array.length
			array = g.mutable_array(owner, state)!
			if array.length != previous {
				bounds := '(bvult ${index} ${array.length})'
				g.safety(node, 'element index is in bounds after the call', bounds, mut state)
				if !may_call_setter { state.path = g.path_and(state.path, bounds) }
			}
		}
	}
	if setter != '' {
		if node.op != .assign {
			g.assignment_result(node, g.read_element(lhs, array, index), rhs, mut state)!
		}
		g.escape_value(rhs, state)
		g.array_setter_effect(node, owner.value, mut state)!
		return
	}
	if array.element_type == .opaque {
		if node.op != .assign {
			if g.declares_checked_types() || rhs.typ in [.dictionary, .channel, .worker, .void] {
				return g.failure(node, 'compound assignment to an unmodeled element')
			}
			// The operator can be an overload, and the type of the element is not known.
			g.escape_value(rhs, state)
			g.unseen_effect(node, true, mut state)!
			g.open_goal(node, 'the result fits its type', '${g.source_text(node)} fits', mut state)
			array = g.mutable_array(owner, state)!
			g.escaped[owner.value] = true
			g.store_element(owner.value, array, index, '', array.length, mut state)
			return
		}
		if rhs.typ in [.dictionary, .channel, .worker] {
			return g.failure(node, 'a map or handle cannot become an unmodeled value')
		}
		// The element is `x` itself: `a[0][1] = 6` writes to `x` after `a[0] = x`.
		g.escape_value(rhs, state)
		g.escaped[owner.value] = true
		g.store_element(owner.value, array, index, '', array.length, mut state)
		return
	}
	value := if node.op == .assign {
		g.stored_value(g.coerce(node, rhs, array.element_type, false)!)
	} else {
		old := g.read_element(lhs, array, index)
		g.assignment_result(node, old, rhs, mut state)!
	}
	g.store_element(owner.value, array, index, value.term, array.length, mut state)
	if g.aliases_memory && g.array_copies.len > 0 && g.is_scalar_write(node, state)
		&& !g.escaped_header(owner.value) {
		g.save_shared_store(owner.value, array, index, value.term, mut state, mut store.shared)
	}
}

struct SharedArrayStore {
	name string
	term string
}

// A mutable view can be taken after the first pop_left. Its source
// then starts partway through the same allocation as the current tail.
fn (g &Generator) shared_store_view(term string) ?ArrayCopy {
	view := g.array_tail(term)?
	if parent := g.array_tail(view.source) {
		return ArrayCopy{
			...view
			source: parent.source
			start:  '(bvadd ${parent.start} ${view.start})'
		}
	}
	return view
}

// A direct store through a live slice also writes the owner's cell at
// the captured offset. Preserve only the owner and views still tied to
// that exact source. A clone can have the same origin but a different buffer.
fn (mut g Generator) save_shared_store(name string, array Value, index string, value string, mut state State, mut shared []SharedArrayStore) {
	buffer := g.array_buffers[array.term] or { return }
	if array.fixed_length >= 0 { return }
	mut owner := name
	mut source := array.term
	mut updated := state.bindings[name].value.term
	if view := g.shared_store_view(array.term) {
		source = view.source
		owner = ''
		for key, binding in state.bindings {
			if binding.value.term != source || binding.value.typ != .array { continue }
			// Do not choose between several names for the same source.
			if owner != '' || binding.value.element_type != array.element_type || g.escaped_header(key) {
				return
			}
			owner = key
		}
		position := '(bvadd ${view.start} ${index})'
		if owner != '' {
			root := state.bindings[owner].value
			g.store_element(owner, root, position, value, root.length, mut state)
			updated = state.bindings[owner].value.term
		} else {
			// After pop_left every live name may be a slice. Update the
			// original buffer once and keep each slice's own bounds.
			updated = g.array_term(array.element_type, '(store ${source} ${position} ${value})')
			g.escaped_terms[updated] = true
			g.inherit_array_buffer(updated, source)
			if origin := g.array_copies[source] { g.array_copies[updated] = origin }
		}
	}
	for key, binding in state.bindings {
		if key == owner || binding.value.typ != .array || binding.value.element_type != array.element_type
			|| g.escaped_header(key) {
			continue
		}
		term := if key == name { array.term } else { binding.value.term }
		// A pop can leave the old views on a different allocation. A
		// direct scalar write cannot change that allocation's contents.
		other := g.array_buffers[term] or { continue }
		if other != buffer {
			shared << SharedArrayStore{key, term}
			continue
		}
		// The written tail can be private after pop followed by pop_left.
		if key != name && !g.escaped_terms[term] { continue }
		view := g.shared_store_view(term) or { continue }
		if view.source != source { continue }
		fresh := g.fresh_array(array.element_type)
		if g.escaped_terms[term] { g.escaped_terms[fresh] = true }
		g.inherit_array_buffer(fresh, updated)
		g.record_slice(fresh, updated, view.start, binding.value.length, view.is_slice)
		shared << SharedArrayStore{key, fresh}
	}
	if owner != '' && shared.len > 0 { shared << SharedArrayStore{owner, updated} }
}

fn is_append(node &flat.Node) bool {
	return node.kind == .infix && node.op == .left_shift && node.children_count == 2
}

// Mirror stores in the original buffer for slices saved before pop_left.
// Only writes known to fit can keep the tail attached to this buffer.
fn (mut g Generator) store_in_tail(array Value, updated string, index string, length string, count int) {
	if !g.shares_locals || g.aliases_memory { return }
	tail := g.array_tail(array.term) or { return }
	if tail.length != array.length { return }
	mut stored := tail.source
	for i in 0 .. count {
		key := if i == 0 { index } else { '(bvadd ${index} (_ bv${i} ${g.word_bits}))' }
		stored = '(store ${stored} (bvadd ${tail.start} ${key}) (select ${updated} ${key}))'
	}
	root := g.array_term(array.element_type, stored)
	g.inherit_array_buffer(root, tail.source)
	if origin := g.array_copies[tail.source] { g.array_copies[root] = origin }
	g.record_slice(updated, root, tail.start, length, tail.is_slice)
}

// Growth moves the owner to a fresh buffer. An append within the known
// capacity keeps the old buffer and consumes some of its remaining slots.
fn (mut g Generator) record_append(node &flat.Node, array Value, term string, count int, state State) {
	spare := g.array_spare[array.term] or { return }
	owner := g.a.child_node(node, 0).value
	rhs := g.a.child(node, 1)
	if count < 0 || array.term !in g.array_buffers || g.escaped_terms[array.term]
		|| g.aliases_memory || g.unsafe_depth > 0 || g.escaped_header(owner)
		|| !g.is_stable_operand(rhs, state) || (g.has_index(rhs) && g.is_method_name('[]')) {
		return
	}
	if count > spare {
		g.array_buffers[term] = term
	} else {
		g.array_spare[term] = spare - count
		if g.escaped[owner] {
			g.store_in_tail(array, term, array.length, state.bindings[owner].value.length, count)
		}
	}
}

fn (mut g Generator) append_element(node &flat.Node, mut state State) ! {
	owner := g.a.child_node(node, 0)
	if unmodeled := g.opaque_operand(g.a.child(node, 0), state) {
		if owner.kind == .selector { g.check_unmodeled_target(node)! }
		// V checks the range of an appended value, which has no goal here.
		if g.mentions_range('', element_type_name(unmodeled.type_name)) {
			return g.failure(node, 'appending to an unmodeled array of a range type is unsupported')
		}
		// Appending to an unmodeled array, such as a field `s.items`, writes
		// unmodeled memory, which can be an escaped local or the caller's
		// array behind a pointer. The appended value is no longer modeled.
		g.forget_value(g.a.child(node, 1), mut state)!
		// A field of a modeled local struct, as `c.subs << x`, is memory of its
		// own; any other unmodeled array can be reached through pointers.
		owner_node := g.a.node(g.a.child(node, 0))
		in_record := owner_node.kind == .selector && owner_node.children_count == 1
			&& g.record_path(g.a.child(owner_node, 0), state) != none
		if !in_record {
			g.check_local_effect(node)!
			g.unseen_effect(node, true, mut state)!
		}
		return
	}
	if owner.kind != .ident || owner.children_count != 0 || owner.value !in state.bindings {
		g.append_place(node, mut state)!
		return
	}
	destination := g.mutable_array(owner, state)!
	if destination.fixed_length >= 0 {
		return g.failure(node, 'cannot append to a fixed array')
	}
	rhs_id := g.a.child(node, 1)
	opaque_elements := destination.element_type == .opaque
	source := g.a.node(if opaque_elements { g.unparenthesized(rhs_id) } else { rhs_id })
	// A bare literal gets its element type from []Entry, but an array
	// alias can leave the literal to infer its own element type.
	interface_element := if destination.alias_name == '' || source.kind in [.ident, .array_init,
		.struct_init, .cast_expr] {
		g.empty_interface_element(destination)
	} else {
		''
	}
	rhs := if interface_element != '' && source.kind == .array_literal && source.typ == 0
		&& !source.is_mut {
		g.boxed_array_literal(source, mut state)!
	} else if interface_element != '' && g.is_spread(rhs_id) {
		g.forgotten_value(g.a.child(source, 0), mut state)!
	} else if destination.element_type.is_float() && destination.alias_name == ''
		&& source.kind == .array_literal && source.typ == 0 && !source.is_mut
		&& source.children_count > 0 && g.a.children_of(source).all(g.signed_literal_kind(it) in [
		.int_literal,
		.float_literal,
	]) {
		// Only an immediate list takes the destination width. Parentheses around
		// the whole list can leave it with its own inferred storage width.
		g.array_literal_as(source, false, '', destination.element_type, true, mut state)!
	} else if unmodeled := g.opaque_operand(rhs_id, state) {
		g.snapshot(rhs_id, state) or { unmodeled }
	} else if opaque_elements {
		// Any value can be appended to an array of opaque elements; V's checker
		// has validated its type. An appended array shares its buffer.
		g.forgotten_value(rhs_id, mut state)!
	} else {
		g.expression(rhs_id, mut state)!
	}
	// V evaluates the value first: `a << f(mut a)` appends to the new `a`.
	array := g.mutable_array(owner, state)!
	declared_alias := array.alias_name != '' && state.bindings[owner.value].array_alias_decl != .none
	mut count := g.pushed_count(node, source, array, rhs, interface_element, declared_alias)!
	if count != '' {
		// push_many skips a nil source even when its header has a positive length.
		if rhs.nil_data_when != 'false' {
			missing := g.fresh_scalar('${g.source_text(node)} source data is nil', .boolean)
			skip := g.path_and(rhs.nil_data_when, missing.term)
			count = g.merge_term(skip, g.zero_term(.integer), count, .integer)
		}
		// `a << b` appends every element of `b`. The exact length is kept; the
		// contents are too when the number of new elements is a small constant.
		if array.element_bounds != '' {
			g.check_range_elements(node, array.element_bounds, rhs, 'appended', array.element_bounds, mut state)
		}
		length := g.grown_length(node, array.length, count, false, mut state)
		known := if rhs.typ == .array && !opaque_elements { constant_length(count) } else { -1 }
		term := if known >= 0 {
			mut stored := array.term
			for index in 0 .. known {
				position := '(_ bv${index} ${g.word_bits})'
				g.constrain_copied_element(rhs.term, position)
				stored = '(store ${stored} (bvadd ${array.length} ${position}) (select ${rhs.term} ${position}))'
			}
			g.array_term(array.element_type, stored)
		} else {
			g.fresh_array(array.element_type)
		}
		if g.escaped_terms[array.term] { g.escaped_terms[term] = true }
		g.inherit_array_buffer(term, array.term)
		if known >= 0 {
			if array.element_type.is_scalar() || array.element_type.is_float() {
				for index in 0 .. known {
					g.record_array_cell(term, '(bvadd ${array.length} (_ bv${index} ${g.word_bits}))')
				}
			}
			if origin := g.array_copies[array.term] { g.array_copies[term] = origin }
		}
		state.bindings[owner.value] = Binding{
			...state.bindings[owner.value]
			value: Value{ ...array, term: term, length: length }
		}
		g.record_append(node, array, term, known, state)
		return
	}
	value := if opaque_elements {
		Value{
			typ: .opaque
		}
	} else {
		g.stored_value(g.coerce(node, rhs, array.element_type, false)!)
	}
	if array.element_bounds != '' {
		g.safety(node, 'appended value in ${array.element_bounds} range', g.integer_bounds_condition(array.element_bounds, value.term), mut state)
	}
	length := g.grown_length(node, array.length, '(_ bv1 ${g.word_bits})', false, mut state)
	g.store_element(owner.value, array, array.length, value.term, length, mut state)
	g.record_append(node, array, state.bindings[owner.value].value.term, 1, state)
}

// The most elements an append copies one by one.
const max_copied_elements = 16

// constant_length returns the value of a small literal length, or -1.
fn constant_length(term string) int {
	if !term.starts_with('(_ bv') { return -1 }
	digits := term['(_ bv'.len..].all_before(' ')
	if digits.len == 0 || digits.len > 3 || !digits.bytes().all(it.is_digit()) { return -1 }
	return if digits.int() <= max_copied_elements { digits.int() } else { -1 }
}

// Resolve an array or element alias in its declaring file. A conditional declaration
// can change the type at any step of the chain.
fn (g &Generator) unambiguous_array_type(name string) string {
	mut key := name
	for _ in 0 .. 8 {
		if key !in g.aliases { return key }
		if key in g.boxed_types { return '' }
		key = g.qualified_alias(key)
	}
	return if key in g.aliases { '' } else { key }
}

// Resolve only a direct array alias. A chain can change how the backend
// identifies an array when choosing between one element and a bulk append.
fn (g &Generator) direct_array_type(alias string) bool {
	return g.aliases[alias].starts_with('[]') && g.unambiguous_array_type(alias) != ''
}

fn (g &Generator) empty_interface_element(array Value) string {
	if array.element_type != .opaque || (array.alias_name != '' && !g.direct_array_type(array.alias_name))
		|| g.current_generics.len > 0
		|| g.current_node == flat.empty_node || g.inline_exit.active {
		return ''
	}
	if g.a.node(g.current_node).generic_params().len > 0 { return '' }
	return g.empty_interface_type(element_type_name(array.type_name))
}

fn (g &Generator) empty_interface_type(item string) string {
	element := g.unambiguous_array_type(item)
	id := g.boxed_types[element] or { return '' }
	if id == flat.empty_node || g.a.node(id).kind != .interface_decl || element in g.aliases {
		return ''
	}
	return element
}

// pushed_count returns the number of elements `array << value` appends, as a
// term, when `value` is an array of elements, or '' when it is one element.
// V decides by the types; a type that is not known well enough is rejected.
fn (mut g Generator) pushed_count(node &flat.Node, source &flat.Node, array Value, value Value, interface_element string, declared_alias bool) !string {
	message := 'the appended value can be one element or an array of elements'
	if value.typ == .void { return g.failure(node, 'cannot append a void expression') }
	if interface_element != '' {
		if g.is_spread(g.a.child(node, 1)) {
			if value.typ == .array { return value.length }
			// A spread can dereference an array pointer of unknown length.
			if value.typ in [.opaque, .reference] || value.pointer {
				return g.fresh_length('${g.source_text(node)} count')
			}
		}
		if value.typ == .array && value.fixed_length < 0 {
			if source.kind == .array_literal { return value.length }
			if source.kind in [.array_init, .ident]
				|| (value.alias_name != '' && g.fresh_array_constructor(source)) {
				item := element_type_name(value.type_name)
				if (value.alias_name == '' || g.direct_array_type(value.alias_name))
					&& g.unambiguous_array_type(item) == interface_element {
					return value.length
				}
				// The backend can compare C types using a same-named alias
				// from another module. Otherwise a scalar array is one value.
				if (value.alias_name == '' || item in builtin_type_names)
					&& interface_element.all_after_last('.') !in g.alias_short_names
					&& (value.element_type.is_scalar() || value.element_type.is_float()
						|| item == 'string' || container_text(item).starts_with('[]') || value.inferred_rows) {
					return ''
				}
			}
		}
	}
	if array.element_type != .opaque {
		if value.typ == .array {
			if array.element_bounds != '' && (value.element_type != array.element_type
				|| value.fixed_length >= 0) {
				return g.failure(node, message)
			}
			if value.fixed_length >= 0 { return '(_ bv${value.fixed_length} ${g.word_bits})' }
			if value.element_type != array.element_type {
				return g.fresh_length('${g.source_text(node)} count')
			}
			return value.length
		}
		if value.typ == .opaque {
			if array.element_bounds == '' && container_text(value.type_name).starts_with('[]') {
				return g.fresh_length('${g.source_text(node)} count')
			}
			if array.element_bounds != '' || value.pointer { return g.failure(node, message) }
			return g.fresh_length('${g.source_text(node)} count')
		}
		return ''
	}
	element := element_type_name(array.type_name)
	// One element, or every element of a value that holds any number of them.
	count := if value.typ == .array && value.fixed_length < 0 {
		value.length
	} else {
		g.fresh_length('${g.source_text(node)} count')
	}
	if value.typ == .array {
		if value.fixed_length < 0 && g.is_plain_element(element) { return value.length }
		if value.fixed_length < 0 && declared_alias && source.kind == .array_literal {
			if single := g.alias_boxes_literal(array, source) {
				return if single { '' } else { value.length }
			}
		}
		if value.fixed_length < 0 && array.alias_name == '' && element != '' {
			if single := g.sum_array_variant(element, g.a.child_node(node, 1)) {
				return if single { '' } else { value.length }
			}
		}
		nested := container_text(element)
		if value.fixed_length < 0 && value.type_name != '' {
			if nested != '' && !has_unknown_name(nested) && container_text(value.type_name) == nested {
				return ''
			}
			if nested != '' && container_text(value.type_name) == '[]${nested}' {
				return value.length
			}
			if element != '' && !has_unknown_name(element)
				&& element_type_name(value.type_name) == element {
				return g.one_or_all(node, value.length)
			}
		}
		// A scalar array is one row, even when a literal left its type unnamed.
		if value.fixed_length < 0 && value.element_type != .opaque
			&& ((array.type_name == '' && array.inferred_rows)
				|| (nested.starts_with('[]') && nested[2..] in builtin_type_names)) {
			return ''
		}
		return g.one_or_all(node, count)
	}
	if value.typ != .opaque { return '' }
	pushed := array_type_name(value.type_name)
	if value.pointer || is_pointer_type(pushed) || pushed in ['IError', 'voidptr'] { return '' }
	if container_text(pushed).starts_with('[]') {
		if g.is_plain_element(element) { return g.fresh_length('${g.source_text(node)} count') }
		nested := container_text(element)
		if nested != '' && !has_unknown_name(pushed) {
			if container_text(pushed) == nested { return '' }
			if container_text(pushed) == '[]${nested}' {
				return g.fresh_length('${g.source_text(node)} count')
			}
		}
		if element != '' && !has_unknown_name(element) && element_type_name(pushed) == element {
			return g.one_or_all(node, g.fresh_length('${g.source_text(node)} count'))
		}
		return g.one_or_all(node, count)
	}
	if container_kind(pushed) == 'map' { return '' }
	base := pushed.all_before('[')
	if base in g.struct_nodes || base in g.enums || base in g.interfaces { return '' }
	// The same named type is one element, whatever it stands for.
	if pushed != '' && pushed == element && !has_unknown_name(pushed) { return '' }
	return g.one_or_all(node, count)
}

// A direct alias of []Entry boxes [true, false] as one []bool. Explicit
// Entry casts instead give the literal the destination's element type.
fn (g &Generator) alias_boxes_literal(array Value, source &flat.Node) ?bool {
	if source.typ != 0 || source.is_mut { return none }
	element := g.empty_interface_element(array)
	// An element alias or a colliding short name can change the backend's
	// element type comparison.
	if element == '' || element != element_type_name(array.type_name)
		|| element.all_after_last('.') in g.alias_short_names {
		return none
	}
	match g.literal_element_kind(source) {
		.bool_literal, .int_literal, .float_literal, .string_literal { return true }
		.cast_expr {
			for id in g.a.children_of(source) {
				cast := g.a.node(id)
				if g.type_key_at(cast, cast.value_text()) != element { return none }
			}
			return false
		}
		else { return none }
	}
}

// Prefixed strings carry their own type marker during append lowering.
fn (g &Generator) literal_element_kind(rhs &flat.Node) flat.NodeKind {
	if rhs.children_count == 0 { return .empty }
	kind := g.a.child_node(rhs, 0).kind
	for id in g.a.children_of(rhs) {
		child := g.a.node(id)
		if child.kind != kind || child.typ != 0 { return .empty }
	}
	return kind
}

// A matching array variant takes precedence over converting each literal element
// to the sum. Only use source types that the literal establishes directly.
fn (g &Generator) sum_array_variant(element string, rhs &flat.Node) ?bool {
	id := g.boxed_types[element] or { return none }
	if id == flat.empty_node || element in g.aliases { return none }
	sum := g.a.node(id)
	if sum.kind != .type_decl || sum.generic_params().len > 0 { return none }
	mut scalar := ''
	if rhs.kind == .array_init {
		scalar = rhs.value_text()
	} else if rhs.kind == .array_literal {
		scalar = match g.literal_element_kind(rhs) {
			.bool_literal { 'bool' }
			.int_literal { 'int' }
			.string_literal { 'string' }
			else { return none }
		}
	}
	// A typed array of the sum itself supplies every element, provided
	// none of the variants below can itself name that array.
	same_sum := rhs.kind == .array_init && g.type_key_at(rhs, scalar) == element
	if !same_sum && scalar !in builtin_type_names { return none }
	array := '[]${scalar}'
	mut single := false
	mut batch := false
	for child in g.a.children_of(sum) {
		variant := g.a.node(child).value_text()
		// Aliases and recursive variants can change which form the compiler uses.
		if variant.trim_string_left('[]') !in builtin_type_names { return none }
		if variant == array { single = true }
		if variant == scalar { batch = true }
	}
	if single { return true }
	if batch || same_sum { return false }
	return none
}

// one_or_all is the number of elements that `[]T << []T` appends when `T` can
// be any type: every element, or one when `T` is a sum type that holds `[]T`.
fn (mut g Generator) one_or_all(node &flat.Node, length string) string {
	one := g.fresh_scalar('${g.source_text(node)} appends one element', .boolean).term
	return g.define('(ite ${one} (_ bv1 ${g.word_bits}) ${length})', .integer).term
}

// array_type_name spells the type of a variadic parameter, `...T`, as `[]T`.
fn array_type_name(type_name string) string {
	return if type_name.contains('....') {
		type_name.replace_once('....', '.[]')
	} else {
		type_name.replace_once('...', '[]')
	}
}

// is_plain_element reports whether an element type is known not to be or hold
// an array itself, so that appending an array to `[]element` appends its
// elements. An alias or a sum type can name an array.
fn (g &Generator) is_plain_element(element string) bool {
	if element == '' || element.contains(unresolved_type) { return false }
	if element == 'string' || element in builtin_type_names || is_pointer_type(element) {
		return true
	}
	base := element.all_before('[')
	return base != '' && base !in g.aliases && base !in g.interfaces
		&& (base in g.struct_nodes || base in g.enums)
}

fn (mut g Generator) store_element(name string, array Value, index string, term string, length string, mut state State) {
	if array.element_type == .opaque {
		// Opaque contents are not modeled; only the length changes.
		state.bindings[name] = Binding{
			...state.bindings[name]
			value: Value{ ...array, length: length }
		}
		return
	}
	updated := g.array_term(array.element_type, '(store ${array.term} ${index} ${term})')
	if array.element_type.is_scalar() || array.element_type.is_float() {
		g.record_array_cell(updated, index)
	}
	// The array still shares the buffer it shared before.
	if g.escaped_terms[array.term] { g.escaped_terms[updated] = true }
	g.inherit_array_buffer(updated, array.term)
	if origin := g.array_copies[array.term] {
		g.array_copies[updated] = origin
		if length == array.length && g.escaped[name] {
			g.store_in_tail(array, updated, index, length, 1)
		}
	}
	if length == array.length {
		if spare := g.array_spare[array.term] { g.array_spare[updated] = spare }
		if choice := g.known_array_choice(array) {
			g.array_choices[updated] = ArrayChoice{
				...choice
				left:  g.store_in_branch(array.element_type, choice.condition, updated, choice.left)
				right: g.store_in_branch(array.element_type, negate(choice.condition), updated, choice.right)
			}
		}
	}
	state.bindings[name] = Binding{
		...state.bindings[name]
		value: Value{ ...array, term: updated, length: length }
	}
}

fn (mut g Generator) grown_length(node &flat.Node, left string, right string, text bool, mut state State) string {
	// Both lengths are nonnegative signed ints. Their sum fits in an unsigned
	// word. The string allocator also needs one byte for its trailing zero.
	// Preserve small exact lengths so searches can still inspect every cell
	// after an append and a subsequent write.
	a := if text { -1 } else { constant_length(left) }
	b := if a < 0 { -1 } else { constant_length(right) }
	length := if b >= 0 && a + b <= max_copied_elements {
		'(_ bv${a + b} ${g.word_bits})'
	} else {
		g.define('(bvadd ${left} ${right})', .integer).term
	}
	limit := g.maximum(.integer) - if text { u64(1) } else { u64(0) }
	g.safety(node, 'sequence length is in range', '(bvule ${length} (_ bv${limit} ${g.word_bits}))', mut state)
	return length
}

fn (g &Generator) sequence_bound(value Value) int {
	if value.fixed_length >= 0 { return value.fixed_length }
	return g.sequence_bounds[value.length] or { constant_length(value.length) }
}

// Use an offset only when the entire tail still refers to that source.
fn (g &Generator) array_origin(value Value) (string, string) {
	if origin := g.array_tail(value.term) {
		if origin.length == value.length {
			return origin.source, origin.start
		}
	}
	return value.term, g.zero_term(.integer)
}

fn (mut g Generator) merge_sequence(node &flat.Node, condition string, left Value, right Value) !Value {
	length := if left.length == right.length {
		left.length
	} else {
		selected := g.define('(ite ${condition} ${left.length} ${right.length})', .integer).term
		a := g.sequence_bound(left)
		b := g.sequence_bound(right)
		if a >= 0 && b >= 0 { g.sequence_bounds[selected] = if a > b { a } else { b } }
		selected
	}
	if left.typ == .text && left.text_parts + right.text_parts + 1 > max_text_parts {
		return g.text_of_length(length)
	}
	if left.typ == .text {
		body := '(ite ${condition} ${left.element_at('i')} ${right.element_at('i')})'
		known := if left.fixed_length == right.fixed_length { left.fixed_length } else { -1 }
		return g.text_value(node, body, length, known, left.text_parts + right.text_parts + 1)
	}
	term := g.array_term(left.element_type, '(ite ${condition} ${left.term} ${right.term})')
	if g.escaped_terms[left.term] || g.escaped_terms[right.term] { g.escaped_terms[term] = true }
	if buffer := g.array_buffers[left.term] {
		if buffer == g.array_buffers[right.term] { g.array_buffers[term] = buffer }
	}
	// Conditional writes can still refer to the same original copy.
	if origin := g.array_copies[left.term] {
		other := g.array_copies[right.term] or { ArrayCopy{} }
		if origin.base == other.base { g.array_copies[term] = origin }
	}
	// After a conditional pop_left, use the same branch for the length
	// and the start of the remaining elements in the same buffer.
	if term in g.array_buffers && term !in g.array_copies && !g.escaped_terms[term]
		&& (left.term in g.array_copies || right.term in g.array_copies) {
		a, start_a := g.array_origin(left)
		b, start_b := g.array_origin(right)
		if a == b {
			start := g.merge_term(condition, start_a, start_b, .integer)
			g.record_slice(term, a, start, length, false)
		}
	}
	// A slice can use an inferred row shape only when both branches
	// have rows. Keep the declared type used to check appends.
	mut inferred_rows := left.inferred_rows
	if left.fixed_length >= 0 && inferred_rows && !right.inferred_rows {
		inferred_rows = g.is_row_type(element_type_name(right.type_name))
	}
	return Value{
		...left
		term:          term
		length:        length
		inferred_rows: inferred_rows
		nil_data_when: g.merge_term(condition, left.nil_data_when, right.nil_data_when, .boolean)
	}
}

fn (mut g Generator) loop_sequence(name string, value Value, resized bool, mut state State) Value {
	g.uses_arrays = true
	mut length := value.length
	if length == '' && value.fixed_length >= 0 {
		length = '(_ bv${value.fixed_length} ${g.word_bits})'
	}
	if resized && (value.typ == .text || value.fixed_length < 0) {
		length = g.fresh_scalar('loop ${name}.len', .integer).term
		state.path = g.path_and(state.path, '(bvsge ${length} (_ bv0 ${g.word_bits}))')
	}
	return Value{
		typ:            value.typ
		element_type:   value.element_type
		element_bounds: value.element_bounds
		term:           g.fresh_array(value.element_type)
		length:         length
		fixed_length:   if value.typ == .text { -1 } else { value.fixed_length }
		// The element type of an array of unmodeled elements stays known.
		type_name:      value.type_name
		inferred_rows:  value.inferred_rows
		nil_data_when:  value.nil_data_when
		// So do the methods of an alias such as `strings.Builder`.
		alias_name:     value.alias_name
	}
}

// write_field_element translates `s.items[i] = v` for a fixed array field of a
// mutable local struct, with the same bounds obligation as a local array.
fn (mut g Generator) write_field_element(node &flat.Node, lhs &flat.Node, owner &flat.Node, mut state State) ! {
	name := g.field_owner(node, owner, state)!
	_, current := g.mutable_field(owner, name, state)!
	if current.typ != .array { return g.failure(owner, 'expected an array field') }
	before := state.path
	begin := g.order_mark(g.can_change(g.a.child(node, 1)), state)
	mut index := g.checked_index(lhs, current, mut state)!
	indexed := state.path
	split := g.can_change(g.a.child(lhs, 1))
	if split { state.path = before }
	rhs_id := g.a.child(node, 1)
	active := g.can_change(rhs_id)
	mark := g.order_mark(active, state)
	rhs := g.expression(rhs_id, mut state)!
	if split { state.path = g.path_and(indexed, state.path) }
	if active {
		effects := g.effects_since(mark, state)
		index = g.settle_index(g.a.child(node, 0), index, OperandGoals{begin, begin, mark}, effects, current.length, mut
			state)!
		if node.op != .assign { g.check_order(g.a.child(lhs, 0), effects, state)! }
	}
	value := if node.op == .assign {
		g.stored_value(g.coerce(node, rhs, current.element_type, false)!)
	} else {
		old := g.read_element(lhs, current, index)
		g.assignment_result(node, old, rhs, mut state)!
	}
	// The right side may have changed the record; store into its latest value.
	record, _ := g.mutable_field(owner, name, state)!
	array := g.field_value(owner, record)!
	updated := g.array_term(array.element_type, '(store ${array.term} ${index} ${value.term})')
	g.store_field(name, record, owner.value, updated, mut state)
}

// zero_term is the zero value of a scalar element: false, 0 or +0.0.
fn (g &Generator) zero_term(element Scalar) string {
	if element == .boolean { return 'false' }
	if element.is_float() {
		return '((_ to_fp ${element.fp_format()}) (_ bv0 ${g.width(element)}))'
	}
	return '(_ bv0 ${g.width(element)})'
}

// forget_element_write checks the operands of a raw memory write or a setter
// call in either order. Neither operation implies a built-in storage bound.
fn (mut g Generator) forget_element_write(node &flat.Node, mut state State) ! {
	index_id := g.a.child(g.a.child_node(node, 0), 1)
	value_id := g.a.child(node, 1)
	active := g.can_change(index_id) || g.can_change(value_id)
	mut marks := [g.order_mark(active, state)]
	index := g.position(index_id, mut state)!
	if !index.typ.is_integer() && (index.typ != .opaque || index.pointer) {
		return g.failure(node, 'an element index must be an integer')
	}
	if active {
		marks << g.order_mark(true, state)
		restart_operand(marks, mut state)
	}
	g.forget_value(value_id, mut state)!
	if active {
		marks << g.order_mark(true, state)
		g.join_operands([index_id, value_id], marks, mut state)
		g.check_operand_goals([index_id, value_id], marks, state)!
	}
}
