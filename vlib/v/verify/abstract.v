module verify

import v.flat

// SignatureParameter is one declared parameter of a callee, including its receiver.
struct SignatureParameter {
	name   string
	typ    string
	is_mut bool
}

// Signature is the declared interface of a function, independent of whether its
// body can be verified. It lets a caller treat the function as an abstract call.
struct Signature {
	// The declaration in the verified program, if any; result types resolve
	// in its module. Signature-only sources only resolve builtin scalars.
	decl        flat.NodeId = flat.empty_node
	parameters  []SignatureParameter
	result      string
	ambiguous   bool
	module_name string
	// A matching declaration in user code must not inherit builtin effects.
	builtin_print bool
	// Declarations of one C function that disagree on the result type leave
	// the result opaque.
	result_unknown bool
	// A generic result spelled as a bare type parameter `T`, with the index
	// of the first parameter declared as exactly `T`; V infers `T` from it.
	result_from int = -1
	// The declaration has a `requires` clause, which an abstract call would
	// leave unchecked.
	has_requires bool
}

// merge_signature combines two declarations of one function. Parameter names
// do not matter. A C function can be declared with different V types, for
// example in `$if` branches; its parameters are `mut` if any declaration says
// so, and a disagreeing result is opaque. Other functions must agree.
fn merge_signature(name string, previous Signature, current Signature) Signature {
	if previous.ambiguous || current.ambiguous
		|| previous.parameters.len != current.parameters.len {
		return Signature{
			ambiguous:    true
			has_requires: previous.has_requires || current.has_requires
		}
	}
	is_c := name.starts_with('C.')
	mut parameters := []SignatureParameter{}
	for i, parameter in previous.parameters {
		other := current.parameters[i]
		if !is_c && (parameter.typ != other.typ || parameter.is_mut != other.is_mut) {
			return Signature{ ambiguous: true }
		}
		parameters << SignatureParameter{
			...parameter
			is_mut: parameter.is_mut || other.is_mut
		}
	}
	if previous.result != current.result && !is_c {
		return Signature{ ambiguous: true }
	}
	return Signature{
		...previous
		builtin_print:  previous.builtin_print && current.builtin_print
		has_requires:   previous.has_requires || current.has_requires
		parameters:     parameters
		result_unknown: previous.result_unknown || current.result_unknown
			|| previous.result != current.result
	}
}

// type_key names a declared type for method lookups, as signatures do:
// `Foo` in module `m` is `m.Foo`; builtin and qualified names stay as written.
fn type_key(module_name string, text string) string {
	name := text.trim_left('&')
	// `Box[beta.Foo]` is still the local `Box`; only the base name decides.
	// Arrays and maps keep the module, which names their element types
	// without one, as in `mod.[]Node`.
	base := if name.starts_with('[') || name.starts_with('map[') {
		''
	} else {
		name.all_before('[')
	}
	if name == '' || base.contains('.') || base.starts_with(unresolved_type) || module_name in ['',
		'main', 'builtin'] {
		return name
	}
	return '${module_name}.${name}'
}

// collect_signatures records the signatures of all functions in `a`. Signature
// files are keyed by their unqualified names, like builtin functions and
// methods (`string.starts_with`). `fn C.name` prototypes are keyed as `C.name`.
// A name with two different declarations is ambiguous and never abstracted.
fn collect_signatures(a &flat.FlatAst, modules map[string]string, unqualified bool, mut signatures map[string]Signature) {
	for raw in a.file_node_ids {
		file_node := a.node(flat.NodeId(raw))
		module_name := modules[file_node.value]
		mut ids := []flat.NodeId{}
		for child in a.children_of(file_node) {
			node := a.node(child)
			if node.kind in [.fn_decl, .c_fn_decl] {
				ids << child
			} else if node.kind == .comptime_if {
				collect_conditional_functions(a, child, mut ids)
			} else if node.kind == .interface_decl && node.generic_params().len == 0 {
				collect_interface_signatures(a, node, module_name, unqualified, mut signatures)
			}
		}
		for id in ids {
			node := a.node(id)
			mut name := node.value
			if node.kind == .c_fn_decl {
				if !name.starts_with('C:') { continue }
				name = 'C.${name.all_after('C:')}'
			} else if !unqualified || module_name != 'builtin' {
				name = qualified_function(module_name, name)
			}
			mut signature := function_signature(a, node) or { Signature{ ambiguous: true } }
			signature = Signature{
				...signature
				module_name:   module_name
				decl:          if unqualified { flat.empty_node } else { id }
				builtin_print: unqualified && module_name == 'builtin'
					&& name in ['print', 'println', 'eprint', 'eprintln']
					&& signature.parameters.len == 1 && !signature.parameters[0].is_mut
					&& signature.parameters[0].typ == 'string' && signature.result in ['', 'void']
			}
			if previous := signatures[name] {
				signatures[name] = merge_signature(name, previous, signature)
				continue
			}
			signatures[name] = signature
			// `List[T].push` is also found as `List.push` from a value whose
			// type arguments differ.
			if name.contains('[') && name.contains('].') {
				plain := name.all_before('[') + '.' + name.all_after_last('].')
				if plain != name {
					if previous := signatures[plain] {
						signatures[plain] = merge_signature(plain, previous, signature)
					} else {
						signatures[plain] = signature
					}
				}
			}
		}
	}
}

// collect_interface_signatures records each interface method as a method of
// the interface type, such as `rand.PRNG.u32`. Any implementation can run, so
// calls to it are abstract.
fn collect_interface_signatures(a &flat.FlatAst, node &flat.Node, module_name string, unqualified bool, mut signatures map[string]Signature) {
	interface_name := if unqualified && module_name == 'builtin' {
		node.value
	} else {
		qualified_function(module_name, node.value)
	}
	for id in a.children_of(node) {
		member := a.node(id)
		if member.kind != .interface_field || member.op != .dot { continue }
		name := '${interface_name}.${member.value}'
		mut signature := function_signature(a, member) or { Signature{ ambiguous: true } }
		mut parameters := [SignatureParameter{
			name:   'it'
			typ:    node.value
			is_mut: member.is_mut
		}]
		parameters << signature.parameters
		signature = Signature{
			...signature
			parameters:   parameters
			has_requires: signature.has_requires || node.flags & flat.node_flag_spec_interface != 0
			module_name:  module_name
			decl:         if unqualified { flat.empty_node } else { id }
		}
		if previous := signatures[name] {
			signatures[name] = merge_signature(name, previous, signature)
			continue
		}
		signatures[name] = signature
	}
}

fn function_signature(a &flat.FlatAst, node &flat.Node) ?Signature {
	// Type parameters of a generic function name no type: every type that
	// mentions one is unmodeled at an abstract call.
	generics := declared_generics(a, node)
	mut parameters := []SignatureParameter{}
	for child_id in a.children_of(node) {
		child := a.node(child_id)
		if child.kind != .param { continue }
		// `mut p &T` passes the address of a pointer.
		is_mut_pointer := child.op == .amp && child.is_mut
		if (child.op !in [.none, .dot] && !is_mut_pointer) || child.children_count != 0 {
			return none
		}
		typ := if generics.len > 0 {
			replace_type_names(child.typ_text(), generics, unresolved_type)
		} else {
			child.typ_text()
		}
		parameters << SignatureParameter{
			name:   child.value
			typ:    if child.is_mut && !is_mut_pointer && typ.starts_with('&') {
				typ[1..]
			} else {
				typ
			}
			is_mut: child.is_mut
		}
	}
	// V infers a type parameter from the first argument whose type mentions
	// it, also a receiver such as `Box[T]` or an array `[]T`.
	mut result_from := -1
	if node.typ_text() in generics {
		mut index := 0
		for child_id in a.children_of(node) {
			child := a.node(child_id)
			if child.kind != .param { continue }
			if child.typ_text() == node.typ_text() && !child.is_mut {
				result_from = index
				break
			}
			if type_names(child.typ_text()).any(it in generics) { break }
			index++
		}
	}
	return Signature{
		has_requires: a.children_of(node).any(a.node(it).kind == .fn_contract
			&& a.node(it).value == 'requires')
		parameters:   parameters
		result_from:  result_from
		result:       if generics.len > 0 {
			replace_type_names(node.typ_text(), generics, unresolved_type)
		} else {
			node.typ_text()
		}
	}
}

// check_array_result_sharing reports whether a call's dynamic array result can
// share storage with a mutable local array argument. A later write to the local
// then gives the result fresh contents; the result itself cannot be written,
// since V code can only bind it to an immutable name here.
fn (mut g Generator) check_array_result_sharing(node &flat.Node, argument_ids []flat.NodeId, state State) !bool {
	mut shares := false
	for id in argument_ids {
		argument := g.a.node(id)
		// `a`, `&a[0]` or `s.items` can point into a mutable local.
		operand := if argument.kind == .prefix && argument.op == .amp && argument.children_count == 1 {
			g.a.child(argument, 0)
		} else {
			id
		}
		root := g.address_root(operand) or { continue }
		binding := state.bindings[root] or { continue }
		if !binding.is_mut {
			// The result can be this array: a struct field that takes the result
			// can write the elements.
			if binding.value.typ == .array {
				g.escaped[root] = true
				shares = true
			}
			continue
		}
		if (binding.value.typ == .array && binding.value.fixed_length < 0)
			|| (binding.value.typ == .record && operand != id) {
			g.share_local(node, root)!
			// Unseen code that receives the result can write the local through it.
			g.escaped[root] = true
			shares = true
		}
	}
	return shares
}

// holds_buffer reports whether a value is, or has a field that is, a dynamic
// array or a string, whose bytes can belong to another local.
fn (g &Generator) holds_buffer(value Value) bool {
	return match value.typ {
		.text { true }
		.array { value.fixed_length < 0 }
		.record { g.record_leaves(value.record_name, '', 0).any(it.field.typ == .text) }
		else { false }
	}
}

// share_local records that a call result can share memory with a local that
// the function can write directly.
fn (mut g Generator) share_local(node &flat.Node, name string) ! {
	if g.in_induction || g.in_contract || g.constant_stack.len > 0 {
		return g.failure(node, 'an array or string result can share storage with the mutable `${name}`')
	}
	g.shares_locals = true
}

// Only a local header has a unique name. Two mut parameters can refer
// to the same array, even when their names differ.
fn (g &Generator) is_local_scalar_array(owner &flat.Node, state State) bool {
	if owner.kind != .ident || owner.children_count != 0 || owner.value in g.entry_bindings
		|| g.smart_cast_roots[owner.value] || g.inline_exit.active || g.in_induction {
		return false
	}
	binding := state.bindings[owner.value] or { return false }
	array := binding.value
	return binding.is_mut && array.typ == .array && array.fixed_length < 0 && !array.pointer
		&& array.element_type != .opaque
}

// A stable header write either leaves the length alone or has already
// recorded its new value in set_length or append_element.
fn (g &Generator) array_header_owner(node &flat.Node, state State) string {
	field := if node.kind == .selector_assign && node.children_count == 2 {
		lhs := g.a.child_node(node, 0)
		if lhs.value != 'len' && (node.op != .assign || lhs.value !in ['offset', 'flags', 'cap']) {
			return ''
		}
		if !g.is_stable_operand(g.a.child(node, 1), state) { return '' }
		lhs
	} else if node.kind == .expr_stmt && node.children_count == 1 {
		expr := g.a.child_node(node, 0)
		if is_append(expr) {
			owner := g.a.child_node(expr, 0)
			rhs := g.a.child(expr, 1)
			if !g.is_local_scalar_array(owner, state) || !g.is_stable_operand(rhs, state)
				|| (g.has_index(rhs) && g.is_method_name('[]')) {
				return ''
			}
			return owner.value
		}
		if expr.kind != .postfix || expr.op !in [.inc, .dec] || expr.children_count != 1 {
			return ''
		}
		lhs := g.a.child_node(expr, 0)
		if lhs.value != 'len' { return '' }
		lhs
	} else {
		return ''
	}
	if field.kind != .selector || field.children_count != 1 { return '' }
	owner := g.a.child_node(field, 0)
	return if g.is_local_scalar_array(owner, state) { owner.value } else { '' }
}

// writes_local_memory reports whether a statement itself writes a local that
// another value can share memory with.
fn (g &Generator) writes_local_memory(node &flat.Node, state State) bool {
	mut targets := []flat.NodeId{}
	match node.kind {
		.index_assign, .asm_stmt { return true }
		.selector_assign {
			owner := g.array_header_owner(node, state)
			return owner == '' || g.a.child_node(node, 0).value == 'len' || g.escaped_header(owner)
		}
		.assign, .decl_assign {
			for index, child in g.a.children_of(node) {
				if index % 2 == 0 || node.value != '' { targets << child }
			}
		}
		.expr_stmt {
			if node.children_count != 1 { return false }
			expr := g.a.child_node(node, 0)
			if is_append(expr) { return true }
			if expr.kind != .postfix || expr.children_count != 1 { return false }
			targets << g.a.child(expr, 0)
		}
		else {
			return false
		}
	}
	for target in targets {
		root := g.address_root(target) or { return true }
		if g.a.node(target).kind != .ident { return true }
		binding := state.bindings[root] or { continue }
		if node.kind != .decl_assign && (binding.value.typ in [.record, .reference]
			|| g.escaped[root]) {
			return true
		}
	}
	return false
}

// is_shared_view reports whether a local can be a view of memory that the
// function writes directly. V code only binds a call result that is a dynamic
// array to an immutable name; a mutable array local owns its buffer.
fn (g &Generator) is_shared_view(binding Binding) bool {
	return g.shares_locals && !binding.is_mut && binding.value.typ == .array
		&& binding.value.fixed_length < 0
}

// A local reassignment replaces the header without writing the old buffer.
// Require a new allocation and side-effect-free operands, including any
// bounds in the receiver of a built-in clone.
fn (g &Generator) replacement_array_term(node &flat.Node, state State) string {
	if node.op != .assign || node.children_count != 2 || node.value != '' || g.inline_exit.active {
		return ''
	}
	target := g.a.child_node(node, 0)
	if target.kind != .ident || target.children_count != 0 || g.escaped_header(target.value)
		|| g.smart_cast_roots[target.value] {
		return ''
	}
	binding := state.bindings[target.value] or { return '' }
	array := binding.value
	if !binding.is_mut || array.typ != .array || array.fixed_length >= 0 || array.element_type == .opaque
		|| array.term == '' || g.array_buffers[array.term] != array.term || g.escaped_terms[array.term] {
		return ''
	}
	id := g.unwrap_value(g.a.child(node, 1))
	if g.has_index(id) && g.is_method_name('[]') { return '' }
	source := g.a.node(id)
	if source.kind == .array_literal && g.scalar_spread_source(node, state) != none {
		return array.term
	}
	if source.kind == .array_literal && g.a.children_of(source).all(!g.a.node(it).is_mut
		&& !g.is_spread(it) && g.is_stable_operand(it, state)) {
		return array.term
	}
	if source.kind == .array_init && g.stable_field_array(source, state) { return array.term }
	if !g.is_array_copy_call(source) { return '' }
	callee_id := g.a.child(source, 0)
	callee := g.a.node(callee_id)
	if callee.value != 'clone' || int(callee_id) in g.method_targets
		|| g.conditional_functions.keys().any(it.ends_with('.clone')) {
		return ''
	}
	receiver := g.a.child(callee, 0)
	if !g.is_stable_operand(receiver, state)
		|| (g.array_copy_override(g.a.node(receiver), 'clone', state) or { unresolved_type }) != '' {
		return ''
	}
	return array.term
}

// Identify the array after a local replacement, scalar store or append.
fn (g &Generator) written_array_term(node &flat.Node, state State) string {
	if g.aliases_memory || g.array_buffers.len == 0
		|| (g.unsafe_depth > 0 && node.kind != .index_assign) {
		return ''
	}
	if node.kind == .assign { return g.replacement_array_term(node, state) }
	if node.kind == .expr_stmt && node.children_count == 1 {
		expr := g.a.child_node(node, 0)
		if !is_append(expr) || !g.is_stable_operand(g.a.child(expr, 1), state) { return '' }
	} else if !g.is_scalar_write(node, state) {
		return ''
	}
	target := g.a.child_node(node, 0)
	owner := g.a.child_node(target, 0)
	if owner.kind != .ident || owner.children_count != 0 { return '' }
	binding := state.bindings[owner.value] or { return '' }
	if !binding.is_mut || binding.value.typ != .array || binding.value.element_type == .opaque {
		return ''
	}
	return binding.value.term
}

// Calls and loop effects can reach any shared buffer.
fn (mut g Generator) refresh_shared(node &flat.Node, mut state State) ! {
	g.refresh_after_write(node, '', '', mut state)!
}

// Give fresh contents to strings and arrays that can share the written
// memory. Lengths are copies, which the write cannot change.
fn (mut g Generator) refresh_after_write(node &flat.Node, previous string, updated string, mut state State) ! {
	if g.aliases_memory && !g.refreshes_memory {
		g.refreshes_memory = true
		g.writes_scalar = g.is_scalar_write(node, state)
		defer {
			g.refreshes_memory = false
			g.writes_scalar = false
		}
		g.unseen_effect(node, true, mut state)!
		return
	}
	// An invariant loop refreshes the shared values at its head too.
	if !g.in_induction || g.in_contract || g.constant_stack.len > 0 {
		g.check_local_effect(node)!
	}
	// `s.name = x` sets the field itself, whose bytes are those of `x`.
	mut assigned := ''
	mut assigned_root := ''
	if node.kind == .selector_assign && node.children_count > 0 {
		assigned = g.field_key(g.a.child(node, 0)) or { '' }
		assigned_root = g.address_root(g.a.child(node, 0)) or { '' }
	}
	for name, binding in state.bindings.clone() {
		value := binding.value
		if value.typ == .text || (value.typ == .array && g.escaped_terms[value.term])
			|| g.is_shared_view(binding) {
			before, after := g.array_write_for_view(value.term, previous, updated)
			written := g.array_buffers[after]
			if g.view_is_disjoint(value.term, written) { continue }
			// The caller's original array cannot share an allocation made
			// in this function, even if the parameters alias one another.
			if written != '' && value.typ == .array && !binding.is_mut {
				if entry := g.entry_bindings[name] {
					if entry.value.term == value.term { continue }
				}
			}
			fresh := g.loop_sequence('${name} after write', value, false, mut state)
			if g.escaped_terms[value.term] { g.escaped_terms[fresh.term] = true }
			// A matching buffer alone is insufficient: an append can detach
			// the owner. Only a direct store into the exact source of a
			// live slice transfers its captured offset to the new contents.
			if before != '' && !g.escaped_terms[updated] && g.is_shared_view(binding)
				&& ((written != '' && g.array_buffers[value.term] == written)
					|| (before in g.array_choices && after in g.array_choices)) {
				if source, start := g.updated_view(value.term, before, after) {
					g.inherit_array_buffer(fresh.term, source)
					g.record_slice(fresh.term, source, start, value.length, g.array_copies[value.term].is_slice)
				}
			}
			state.bindings[name] = Binding{
				...binding
				value: Value{
					...value
					term:         fresh.term
					fixed_length: value.fixed_length
				}
			}
		} else if value.typ == .record {
			mut fields := value.fields.clone()
			for leaf in g.record_leaves(value.record_name, '', 0) {
				if leaf.field.typ != .text || (name == assigned_root && leaf.key == assigned) {
					continue
				}
				fields[leaf.key] = g.fresh_array(.unsigned8)
			}
			state.bindings[name] = Binding{
				...binding
				value: Value{
					...value
					fields: fields
				}
			}
		}
	}
}

// share_result records that an array or string result of a call can share
// memory with its arguments or with escaped locals. Later unseen calls give it
// fresh values, and so do direct writes to a mutable escaped local.
fn (mut g Generator) share_result(node &flat.Node, result Value, state State) ! {
	// Elements of an unmodeled type, as in `[]string`, read as fresh values,
	// and the length is a copy, so sharing their buffer changes no proof.
	if result.typ == .array && result.element_type == .opaque {
		if result.term != '' { g.escaped_terms[result.term] = true }
		return
	}
	// A `mut` parameter names the caller's memory, which the callee can reach.
	mut parameters := map[string]bool{}
	for parameter in g.functions[g.function_name].parameters {
		if parameter.is_mut { parameters[parameter.name] = true }
	}
	for name, binding in state.bindings {
		if (g.escaped[name] || parameters[name]) && binding.is_mut
			&& binding.value.typ in [.array, .record] {
			g.share_local(node, name)!
		}
	}
	if result.term != '' { g.escaped_terms[result.term] = true }
}

fn (g &Generator) can_abstract(name string) bool {
	signature := g.signatures[name] or { return false }
	// Neither a precondition nor the range check that V makes for an argument
	// would be proved.
	if signature.has_requires
		|| signature.parameters.any(g.checked_type(signature.module_name, it.typ, false)) {
		return false
	}
	return !signature.ambiguous && name !in g.override_groups
}

// group_signature returns the signature that the declarations of `name` for several
// targets share, if a call can use it alone.
fn (g &Generator) group_signature(name string) ?Signature {
	signature := g.signatures[name] or { return none }
	if signature.ambiguous || signature.has_requires
		|| signature.parameters.any(g.checked_type(signature.module_name, it.typ, false)) {
		return none
	}
	return signature
}

// resolved_type_text follows aliases, as `type ConnRef = &Conn`, to the type
// they name.
fn (g &Generator) resolved_type_text(module_name string, text string) string {
	mut current := text
	mut current_module := module_name
	for _ in 0 .. 8 {
		if current.starts_with('&') { return current }
		key := g.type_name_in(current_module, current)
		target := g.aliases[key] or { return current }
		alias_file, _ := g.node_source(g.a.node(g.alias_nodes[key]))
		current_module = g.modules[alias_file]
		current = target
	}
	return current
}

// implicit_address reports whether V passes the address of a local, or of
// a place inside one, to the reference parameter without an explicit `&`.
fn (g &Generator) implicit_address(parameter SignatureParameter, module_name string, id flat.NodeId, state State) bool {
	if parameter.is_mut || !g.resolved_type_text(module_name, parameter.typ).starts_with('&') {
		return false
	}
	argument := g.a.node(id)
	if argument.kind !in [.ident, .selector, .index, .paren] { return false }
	root := g.address_root(id) or { return false }
	binding := state.bindings[root] or { return false }
	// A reference local is passed as the pointer it holds.
	return !(argument.kind == .ident && binding.value.typ == .reference)
}

// AbstractArgument is an argument expression of an abstract call with the
// parameter that receives it.
struct AbstractArgument {
	parameter SignatureParameter
	id        flat.NodeId
	// The enum that an enum shorthand such as `.left` names.
	enum_name string
}

// abstract_arguments matches the arguments of a call to the declared
// parameters. Extra arguments go to a trailing variadic parameter, and named
// arguments `f(x, n: 1)` are fields of the trailing `@[params]` struct. An
// omitted trailing parameter only runs field defaults, which are not
// modeled code the abstract call already allows for.
fn (g &Generator) abstract_arguments(node &flat.Node, name string, signature Signature, argument_ids []flat.NodeId) ![]AbstractArgument {
	mut positional := []flat.NodeId{}
	mut named := []flat.NodeId{}
	for id in argument_ids {
		argument := g.a.node(id)
		if argument.kind == .field_init {
			if argument.children_count != 1 {
				return g.failure(argument, 'unsupported named argument')
			}
			named << id
		} else if named.len > 0 {
			return g.failure(argument, 'a positional argument cannot follow named arguments')
		} else {
			positional << id
		}
	}
	parameters := signature.parameters
	mut matched := []AbstractArgument{}
	for index, parameter in parameters {
		last := index == parameters.len - 1
		if last && parameter.typ.starts_with('...') {
			if parameter.is_mut {
				return g.failure(node, 'call to `${name}` cannot be abstracted')
			}
			element := SignatureParameter{
				...parameter
				typ: parameter.typ[3..]
			}
			for id in positional[index..] {
				spread := g.a.node(id)
				if spread.kind == .prefix && spread.value == '...' {
					// `f(...values)` passes the array itself.
					if spread.children_count != 1 {
						return g.failure(spread, 'unsupported spread argument')
					}
					matched << AbstractArgument{
						parameter: SignatureParameter{
							...parameter
							typ: '[]' + element.typ
						}
						id:        g.a.child(spread, 0)
					}
					continue
				}
				matched << AbstractArgument{
					parameter: element
					id:        id
					enum_name: g.type_name_in(signature.module_name, element.typ)
				}
			}
			// `f(x, key: 1)`: the named arguments are the fields of one more element.
			struct_name := g.type_name_in(signature.module_name, element.typ)
			for id in named {
				field := g.a.node(id)
				matched << AbstractArgument{
					parameter: SignatureParameter{
						name: field.value
					}
					id:        g.a.child(field, 0)
					enum_name: g.field_enum_name(struct_name, field.value)
				}
			}
			return matched
		}
		if index < positional.len {
			matched << AbstractArgument{
				parameter: parameter
				id:        positional[index]
				enum_name: g.type_name_in(signature.module_name, parameter.typ)
			}
			continue
		}
		if parameter.is_mut || (named.len > 0 && !last) {
			return g.failure(node, 'call to `${name}` cannot be abstracted')
		}
		struct_name := g.type_name_in(signature.module_name, parameter.typ)
		for id in named {
			field := g.a.node(id)
			matched << AbstractArgument{
				parameter: SignatureParameter{
					name: field.value
				}
				id:        g.a.child(field, 0)
				enum_name: g.field_enum_name(struct_name, field.value)
			}
		}
		named = []
	}
	if positional.len > parameters.len || named.len > 0 {
		return g.failure(node, 'call to `${name}` cannot be abstracted')
	}
	return matched
}

// field_enum_name returns the enum type of a struct field, if it has one.
fn (g &Generator) field_enum_name(struct_name string, field_name string) string {
	if fields := g.structs[struct_name] {
		return fields[field_name] or { return '' }.enum_name
	}
	id := g.struct_nodes[struct_name] or { return '' }
	file, _ := g.node_source(g.a.node(id))
	for field_id in g.a.children_of(g.a.node(id)) {
		field := g.a.node(field_id)
		if field.kind == .field_decl && field.value == field_name {
			enum_name := g.type_name_in(g.modules[file], field.typ_text())
			return if enum_name in g.enums { enum_name } else { '' }
		}
	}
	return ''
}

// abstract_call translates a call to a function whose body is not verified.
// Arguments are evaluated with their own obligations. The result is a fresh
// value of the declared result type, and every variable that the callee can
// change through a `mut` parameter or receiver gets a fresh value. The callee
// cannot change other modeled state: immutable V parameters cannot be written,
// and handles and references, which could reach shared state, are rejected.
// A callee that panics or does not return only removes paths.
fn (mut g Generator) abstract_call(node &flat.Node, name string, argument_ids []flat.NodeId, mut state State) !Value {
	signature := g.signatures[name] or { return g.failure(node, 'unknown function `${name}`') }
	return g.abstract_call_with(node, name, signature, argument_ids, mut state)
}

fn (mut g Generator) abstract_call_with(node &flat.Node, name string, signature Signature, argument_ids []flat.NodeId, mut state State) !Value {
	if signature.ambiguous {
		return g.failure(node, 'call to `${name}` cannot be abstracted')
	}
	matched := g.abstract_arguments(node, name, signature, argument_ids)!
	// `a, b := f()` of a function with several results. Calls in the
	// arguments are not destructured.
	wanted := g.abstract_outputs_wanted
	g.abstract_outputs_wanted = false
	declared := if wanted { signature.result.trim_left('?!') } else { signature.result }
	results := if wanted && declared.starts_with('(') && declared.ends_with(')') {
		split_type_arguments(declared[1..declared.len - 1])
	} else {
		[signature.result]
	}
	if wanted && results.len < 2 {
		return g.failure(node, 'call to `${name}` does not return several results')
	}
	// `?[]int` and `!string` payloads share storage like plain results.
	shared_result := !copies_receiver(name, signature)
		&& results.any(it.trim_left('?!').starts_with('[]') || it.trim_left('?!') == 'string')
	shares_argument := shared_result
		&& g.check_array_result_sharing(node, matched.map(g.unwrap_value(it.id)), state)!
	g.current_calls_unseen = true
	// What is known about the memory behind the arguments holds after such a call.
	only_reads := g.reads_arguments(name, signature)
	defer {
		if !only_reads { g.memory_write() }
	}
	mut changed := []string{}
	// Writes through an element address or a shared array buffer keep the
	// array's length; `&a` exposes the array header itself.
	mut keep_length := map[string]bool{}
	// An opaque argument can point into any memory the caller has exposed.
	// A receiver evaluated by the caller that can carry a pointer.
	mut receives_opaque := g.receiver_carries_pointers
	g.receiver_carries_pointers = false
	mut writes_references := false
	mut changed_fields := []ChangedField{}
	// Locals that later unseen calls can write, once this call has run.
	mut escape_after := []string{}
	// Explicit type arguments, as in `max[int](x, 1000)`, decide `T`.
	explicit := node.kind == .call && node.children_count > 0
		&& g.a.child_node(node, 0).kind == .index
	// The scalar value of the argument a generic result's type is inferred
	// from. An untyped literal can take its type from another argument.
	mut inferred := Value{}
	mut has_inferred := false
	operands := matched.map(it.id)
	active := operands.len > 1 && operands.any(g.can_change(it))
	mut marks := [g.order_mark(active, state)]
	for index, pair in matched {
		if active && index > 0 {
			marks << g.order_mark(true, state)
			restart_operand(marks, mut state)
		}
		parameter := pair.parameter
		argument_id := g.unwrap_value(pair.id)
		argument := g.a.node(argument_id)
		g.forward_arrays(argument_id, state)!
		// An opaque value or field is not modeled itself, but it can alias
		// modeled memory, as `a.data` does for an array `a`.
		if _ := g.forwarded_opaque(argument_id, state) {
			receives_opaque = true
			continue
		}
		// V passes the address of a struct value to a `&T` parameter or
		// receiver, as in `c.add()` for `fn (c &Counter) add()`.
		implicit := g.implicit_address(parameter, signature.module_name, argument_id, state)
		is_address := argument.kind == .prefix && argument.op == .amp && argument.children_count == 1
		// Unseen code can assume a struct's invariant or break it. By value the
		// invariant is checked below; a reference is not modeled that closely.
		if record := g.record_path(if is_address { g.a.child(argument, 0) } else { argument_id },
			state)
		{
			is_reference := argument.kind == .ident
				&& state.bindings[argument.value].value.typ == .reference
			if (parameter.is_mut || is_address || implicit || is_reference)
				&& g.has_invariant(record.record_name) {
				return g.failure(argument, 'abstract calls cannot receive a reference to a struct with an invariant')
			}
		}
		if implicit || (argument.kind == .prefix && argument.op == .amp
			&& argument.children_count == 1) {
			// `&x`, `&x.f` or `&x.items[i]`: the operand is checked like a read,
			// and the local it points into gets a fresh value after the call.
			operand_id := if implicit { argument_id } else { g.a.child(argument, 0) }
			if g.a.node(operand_id).kind in [.struct_init, .assoc] {
				// A new object, which only the callee keeps.
				g.forget_value(operand_id, mut state)!
				receives_opaque = true
				continue
			}
			if g.is_global_address(operand_id, state) {
				// Every read of a global gives a fresh value, so a write through
				// the pointer changes nothing that the proof knows.
				receives_opaque = true
				continue
			}
			if g.is_outside_address(operand_id, state) {
				g.outside_address(argument, operand_id, mut state)!
				receives_opaque = true
				continue
			}
			mut root := g.address_root(operand_id) or {
				return g.failure(argument, 'an address argument must point into a local variable')
			}
			mut binding := state.bindings[root] or {
				return g.failure(argument, 'an address argument must point into a local variable')
			}
			if binding.value.typ == .reference && g.a.node(operand_id).kind == .selector {
				// `&r.x` points into the object behind the reference `r`.
				root = binding.value.target
				binding = state.bindings[root] or {
					return g.failure(argument, 'reference target is out of scope')
				}
				if binding.value.typ != .record || g.has_invariant(binding.value.record_name) {
					return g.failure(argument, 'abstract calls cannot receive this reference')
				}
				writes_references = true
			}
			if binding.value.typ == .reference && !g.declares_checked_types() {
				// `&r.items[i]` points into memory behind the reference `r`.
				g.forget_value(operand_id, mut state)!
				g.escape_value(binding.value, state)
				receives_opaque = true
				writes_references = true
				continue
			}
			if binding.value.typ in [.reference, .channel, .worker, .dictionary] {
				return g.failure(argument, 'abstract calls cannot receive maps, handles or references')
			}
			if binding.value.typ == .opaque {
				receives_opaque = true
				continue
			}
			operand := g.a.node(operand_id)
			if operand.kind != .ident {
				g.expression(operand_id, mut state)!
			}
			if only_reads { continue }
			// The body is not seen, and any callee can pass the pointer on to C
			// code that writes through it, whatever V's mutability says. The
			// pointer can also be kept and used by a later call.
			g.check_local_effect(node)!
			g.escaped[root] = true
			if root !in changed { changed << root }
			if operand.kind == .index {
				keep_length[root] = true
			} else {
				g.escaped_headers[root] = true
			}
			continue
		}
		if argument.kind == .ident && argument.children_count == 0 {
			if binding := state.bindings[argument.value] {
				if binding.value.typ == .opaque {
					receives_opaque = true
					continue
				}
				if binding.value.typ == .reference {
					// The callee, or C code it calls, can write the local behind a
					// reference, even through an immutable parameter.
					target := binding.value.target
					if target !in state.bindings {
						return g.failure(argument, 'reference target is out of scope')
					}
					if only_reads { continue }
					g.check_local_effect(node)!
					pointer_type := g.aliases[parameter.typ] or { parameter.typ }
					// The type of a function value does not tell `mut r &T` from `mut r T`.
					if (parameter.is_mut && pointer_type.starts_with('&'))
						|| (argument.is_mut && name.starts_with('fn value ')) {
						g.release_reference(argument, mut state)!
						receives_opaque = true
						writes_references = true
						continue
					}
					if target !in changed { changed << target }
					writes_references = true
					continue
				}
				if binding.value.typ == .dictionary {
					// V lets a callee store an immutable map in a `mut` field and
					// write through it; local maps cannot be refreshed yet.
					return g.failure(argument, 'abstract calls cannot receive local maps')
				}
				if parameter.is_mut && binding.value.typ == .text && binding.is_mut && !g.in_contract {
					// The callee can replace the string, now or later.
					g.mut_place(argument, argument_id, signature, mut state)!
					receives_opaque = true
					continue
				}
				if parameter.is_mut {
					if binding.value.typ !in [.record, .array] && !binding.value.typ.is_scalar()
						&& !binding.value.typ.is_float() {
						return g.failure(argument, 'a mut argument of an abstract call must be a mutable local struct, array or scalar')
					}
					g.check_local_effect(node)!
					changed << argument.value
					if !binding.is_mut && binding.value.typ == .array {
						// `unsafe { items.free() }` of an immutable array, which others can share.
						for other, shared in state.bindings {
							if shared.value.typ == .array && shared.value.term == binding.value.term
								&& other !in changed {
								changed << other
								escape_after << other
							}
						}
					}
					// The callee can keep a pointer into a `mut` argument, such as
					// `&b[0]`, and a later unseen call can write through it.
					escape_after << argument.value
					if g.carries_pointers(binding.value) { receives_opaque = true }
					continue
				}
				if binding.value.typ == .text && !only_reads && !trusts_strings(name, signature) {
					// Unseen code can write a string's bytes through `unsafe` or C;
					// `builtin` is trusted not to. The length stays.
					g.check_local_effect(node)!
					g.escaped[argument.value] = true
					if argument.value !in changed { changed << argument.value }
					keep_length[argument.value] = true
					continue
				}
				if binding.value.typ == .array && binding.value.fixed_length < 0 && !only_reads {
					// The callee shares the buffer and V lets it write elements
					// through a `mut` field it stores the array in.
					g.check_local_effect(node)!
					g.escaped[argument.value] = true
					if argument.value !in changed { changed << argument.value }
					keep_length[argument.value] = true
					// Unmodeled elements, such as inner arrays, can point into
					// other locals.
					if g.carries_pointers(binding.value) { receives_opaque = true }
					continue
				}
			}
		}
		if parameter.is_mut && argument.kind == .selector {
			// A struct field of a mutable local struct, such as `mut s.timer`:
			// the field gets a fresh value after the call.
			root := g.address_root(argument_id) or { '' }
			binding := state.bindings[root] or { Binding{} }
			field := g.record_path(argument_id, state) or { Value{} }
			key := g.field_key(argument_id) or { '' }
			if field.typ != .record || binding.value.typ != .record || !binding.is_mut || key == '' {
				g.mut_place(argument, argument_id, signature, mut state)!
				receives_opaque = true
				continue
			}
			g.check_local_effect(node)!
			escape_after << root
			changed_fields << ChangedField{
				root:   root
				key:    key
				record: field.record_name
			}
			if g.carries_pointers(field) { receives_opaque = true }
			continue
		}
		if parameter.is_mut && !(argument.kind == .ident && argument.children_count == 0
			&& argument.value in state.bindings) {
			g.mut_place(argument, argument_id, signature, mut state)!
			receives_opaque = true
			continue
		}
		if parameter.is_mut {
			return g.failure(argument, 'a mut argument of an abstract call must be a local variable')
		}
		// An enum shorthand such as `.not_found` takes the parameter's enum.
		enum_name := pair.enum_name
		// `sizeof` runs nothing, and the callee's result does not use its value.
		if argument.kind == .sizeof_expr { continue }
		// An enum member of an enum the proof does not model is a constant
		// the callee receives; it has no effects.
		if argument.kind == .enum_val && enum_name !in g.enums { continue }
		value := if enum_name in g.enums {
			g.expecting_enum(argument_id, enum_name, mut state)!
		} else {
			g.expression(argument_id, mut state)!
		}
		if index == signature.result_from && index < argument_ids.len && !explicit
			&& pair.id == argument_ids[index] && !value.is_literal
			&& (value.typ.is_integer() || value.typ.is_float() || value.typ == .boolean) {
			inferred = value
			has_inferred = true
		}
		if value.typ == .record {
			g.record_invariant(argument, value, mut state, false)!
		}
		if value.typ in [.channel, .worker] {
			return g.failure(argument, 'abstract calls cannot receive channel or thread handles')
		}
		if value.typ == .dictionary {
			return g.failure(argument, 'abstract calls cannot receive local maps')
		}
		// A struct with unmodeled fields, or an array of unmodeled elements, can
		// carry a pointer that an earlier call kept.
		if g.carries_pointers(value) { receives_opaque = true }
	}
	if active {
		// The result does not use the values, but an argument such as `a[i]` has
		// checks that must hold whichever argument C evaluates first.
		marks << g.order_mark(true, state)
		g.join_operands(operands, marks, mut state)
		g.check_operand_goals(operands, marks, state)!
	}
	if results.len > 1 {
		mut outputs := []Value{}
		for typ in results {
			output := if signature.result_unknown {
				Value{
					typ: .opaque
				}
			} else {
				g.abstract_value(node, name, typ, mut state)!
			}
			if shared_result && (shares_argument || receives_opaque || writes_references || changed.len > 0
				|| changed_fields.len > 0) {
				g.share_result(node, output, state)!
			}
			if output.typ == .record && g.holds_buffer(output) {
				g.check_array_result_sharing(node, matched.map(g.unwrap_value(it.id)), state)!
				g.share_result(node, output, state)!
			}
			outputs << output
		}
		g.abstract_outputs = outputs
		if declared != signature.result {
			g.abstract_present = g.fresh_scalar('${name} succeeded', .boolean).term
		}
	}
	result := if results.len > 1 {
		Value{
			typ: .void
		}
	} else if signature.result_unknown || (signature.result == 'voidptr'
		&& name in ['array.first', 'array.last', 'array.pop', 'array.pop_left']) {
		// The signature of `a.pop()` does not name the type of the element.
		Value{ typ: .opaque }
	} else if has_inferred {
		// `abs(x)` for `fn abs[T](a T) T` returns a fresh value of `x`'s type.
		Value{
			...g.fresh_scalar('${name} result', inferred.typ)
			type_name: inferred.type_name
			enum_name: inferred.enum_name
		}
	} else {
		g.abstract_value(node, name, signature.result, mut state)!
	}
	if results.len == 1 && shared_result && (shares_argument || receives_opaque || writes_references
		|| changed.len > 0 || changed_fields.len > 0) {
		g.share_result(node, result, state)!
	}
	if result.typ == .record && g.holds_buffer(result) {
		g.check_array_result_sharing(node, matched.map(g.unwrap_value(it.id)), state)!
		g.share_result(node, result, state)!
	}
	// Any array result can be a view of memory that is written later.
	if result.typ == .array && result.term != '' { g.escaped_terms[result.term] = true }
	for output in g.abstract_outputs {
		if output.typ == .array && output.term != '' { g.escaped_terms[output.term] = true }
	}
	if only_reads { return result }
	// Only the call's own effects trust `builtin`; its arguments were done.
	saved_builtin := g.unseen_builtin
	g.unseen_builtin = trusts_strings(name, signature)
		|| (signature.builtin_print && !g.hidden_functions[name] && name !in g.file_selections[g.file]
			&& argument_ids.len == 1 && g.is_array_length_argument(argument_ids[0], state))
	g.havoc_written(node, changed, keep_length, receives_opaque, writes_references, mut state) or {
		g.unseen_builtin = saved_builtin
		return err
	}
	g.unseen_builtin = saved_builtin
	for field in changed_fields {
		g.havoc_field(field, mut state)
	}
	for local in escape_after {
		g.escaped[local] = true
	}
	g.share_targets(node, name, signature.decl != flat.empty_node || trusts_strings(name, signature),
		escape_after, matched.len > 1, state)!
	return result
}

// mut_place translates a `mut` argument that is no local, such as
// `mut b.buf[n..]`, `mut a[i]` or `mut []u8{len: 9}`.
fn (mut g Generator) mut_place(argument &flat.Node, id flat.NodeId, signature Signature, mut state State) ! {
	// The callee could rely on a range or an invariant, or break it.
	if g.takes_checked_type(signature) {
		return g.failure(argument, 'a mut argument of a checked type must be a local variable')
	}
	if argument.kind !in [.index, .selector, .array_init, .array_literal, .struct_init, .prefix,
		.ident, .call, .or_expr] {
		return g.failure(argument, 'a mut argument of an abstract call must be a local variable')
	}
	saved := g.mut_place_id
	g.mut_place_id = int(id)
	defer { g.mut_place_id = saved }
	g.forget_value(id, mut state)!
	g.expose_place(argument, id, state)!
}

// ChangedField is a struct field of a local that a call receives as `mut`.
struct ChangedField {
	root   string
	key    string
	record string
}

// havoc_field gives the leaves of one struct field of a local fresh values.
fn (mut g Generator) havoc_field(field ChangedField, mut state State) {
	binding := state.bindings[field.root] or { return }
	if binding.value.typ != .record { return }
	fresh := g.symbolic_record(field.record, '${field.root}.${field.key} after call')
	mut fields := binding.value.fields.clone()
	for key, term in fresh.fields {
		fields['${field.key}.${key}'] = term
	}
	state.bindings[field.root] = Binding{
		...binding
		value: Value{
			...binding.value
			fields: fields
		}
	}
}

// field_key returns the leaf key prefix of a selector chain such as `s.a.b`,
// here `a.b`, below its root local.
fn (g &Generator) field_key(id flat.NodeId) ?string {
	node := g.a.node(id)
	if node.kind != .selector || node.children_count != 1 { return none }
	owner := g.a.child_node(node, 0)
	if owner.kind == .ident && owner.children_count == 0 { return node.value }
	prefix := g.field_key(g.a.child(node, 0))?
	return '${prefix}.${node.value}'
}

// address_root names the local variable that an address operand such as
// `x`, `x.f` or `x.items[i]` points into.
fn (g &Generator) address_root(id flat.NodeId) ?string {
	node := g.a.node(id)
	return match node.kind {
		.ident {
			if node.children_count == 0 { node.value } else { none }
		}
		.paren, .selector {
			if node.children_count == 1 || is_dynamic_field(node) {
				g.address_root(g.a.child(node, 0))
			} else {
				none
			}
		}
		.index {
			if node.children_count == 2 { g.address_root(g.a.child(node, 0)) } else { none }
		}
		else {
			none
		}
	}
}

// abstract_value returns a fresh value of the declared type `typ`.
fn (mut g Generator) abstract_value(node &flat.Node, name string, typ string, mut state State) !Value {
	signature := g.signatures[name] or { Signature{} }
	if signature.decl == flat.empty_node {
		return g.builtin_abstract_value(node, name, typ, mut state)
	}
	return g.abstract_value_in(node, g.a.node(signature.decl), name, typ, mut state)
}

// builtin_abstract_value gives a fresh value for a result declared in a
// signature-only source, such as builtin. Only builtin scalar, string and
// array types are resolved; names of other types would resolve in the
// caller's module, so their results are opaque.
fn (mut g Generator) builtin_abstract_value(node &flat.Node, name string, typ string, mut state State) !Value {
	core := typ.trim_left('?!')
	element := if core.starts_with('[]') { core[2..] } else { core }
	if element in builtin_type_names || core in ['', 'void'] {
		return g.abstract_value_in(node, node, name, typ, mut state)
	}
	if typ.starts_with('?') || typ.starts_with('!') {
		present := g.fresh_scalar('result of ${name} succeeded', .boolean)
		return Value{
			typ:       .opaque
			type_name: g.type_name_in(g.signatures[name].module_name, core)
			pointer:   is_pointer_type(core)
			pointee:   scalar_pointee(core)
			present:   present.term
		}
	}
	return Value{
		typ:       .opaque
		type_name: g.type_name_in(g.signatures[name].module_name, typ)
		pointer:   is_pointer_type(typ)
		pointee:   scalar_pointee(typ)
	}
}

// alias_method finds `method` on an alias or on an alias it names, as `A.sort`
// for a value of `type B = A`. V resolves methods along the chain.
fn (g &Generator) alias_method(alias string, method string) string {
	mut key := alias
	for _ in 0 .. 8 {
		if '${key}.${method}' in g.signatures { return '${key}.${method}' }
		node := g.alias_nodes[key] or { return '' }
		next := g.alias_key(g.a.node(node), g.aliases[key])
		if next == '' { return '' }
		key = next
	}
	return ''
}

// A method on an array alias can override even a mutating builtin without
// touching the receiver. Only use a single unconditional return that needs
// no calls or assumptions about the elements. A getter's key is already evaluated.
fn (g &Generator) simple_array_method(target string, method string, binding Binding, key Value) ?Value {
	array := binding.value
	if binding.array_alias_decl == .none || array.typ != .array || array.fixed_length >= 0
		|| array.alias_name == '' || g.inline_exit.active || g.in_induction
		|| g.unambiguous_array_type(array.alias_name) == ''
		|| g.alias_method(array.alias_name, method) != target || target in g.abstract_targets
		|| g.hidden_functions[target] || g.conditional_functions[target] {
		return none
	}
	function := g.functions[target] or { return none }
	count := if method == '[]' { 2 } else { 1 }
	if function.node != g.signatures[target].decl || function.parameters.len != count
		|| function.body.len != 1 || function.generic_names.len != 0 || function.template_name != '' {
		return none
	}
	decl := g.a.node(function.node)
	parent := g.a.parent(function.node)
	if parent == flat.empty_node || g.a.node(parent).kind != .file || decl.children_count != count + 1 {
		return none
	}
	param := function.parameters[0]
	receiver := g.a.node(param.node)
	if receiver.op != .dot || param.typ != .array || param.alias_name != target.all_before_last('.')
		|| (param.is_mut && !binding.is_mut) {
		return none
	}
	ret := g.a.node(function.body[0])
	if ret.kind != .return_stmt || ret.children_count != 1 { return none }
	expr := g.a.child_node(ret, 0)
	if decl.typ_text() == 'bool' && expr.kind == .bool_literal && expr.value in ['true', 'false'] {
		return Value{ typ: .boolean, term: expr.value }
	}
	if decl.typ_text() != 'int' { return none }
	if method == '[]' && expr.kind == .ident && expr.children_count == 0
		&& expr.value != '_' && expr.value == function.parameters[1].name
		&& key.typ == .integer && g.actual_type(key) == .integer {
		return g.stored_value(key)
	}
	if expr.kind == .selector && expr.value == 'len' && expr.children_count == 1 {
		owner := g.a.child_node(expr, 0)
		if owner.kind == .ident && owner.children_count == 0 && receiver.value != '_'
			&& owner.value == receiver.value && array.length != '' {
			return Value{ typ: .integer, term: array.length }
		}
		return none
	}
	negative := expr.kind == .prefix && expr.op == .minus && expr.children_count == 1
	literal := if negative { g.a.child_node(expr, 0) } else { expr }
	if literal.kind != .int_literal { return none }
	return g.stored_value(g.integer_literal(literal, negative) or { return none })
}

// range_alias reports whether an alias, or an alias it names, has an integer
// range such as `int in 0..10`.
fn (g &Generator) range_alias(alias string) bool {
	mut key := alias
	for _ in 0 .. 8 {
		node := g.alias_nodes[key] or { return false }
		if g.a.node(node).integer_range() != '' { return true }
		next := g.alias_key(g.a.node(node), g.aliases[key])
		if next == '' { return false }
		key = next
	}
	return true
}

// builtin_elements reports whether an array type such as `[]int` or `[4]u8`
// has elements of a builtin scalar type, which has no user `str` method.
fn builtin_elements(type_name string) bool {
	text := container_text(type_name)
	if !text.starts_with('[') { return false }
	element := text.all_after(']')
	return element in builtin_type_names && element != 'string'
}

const builtin_type_names = ['bool', 'int', 'i8', 'i16', 'i32', 'i64', 'u8', 'u16', 'u32', 'u64',
	'uint', 'usize', 'isize', 'f32', 'f64', 'rune', 'string', 'byte']

// abstract_value_in gives a fresh value of `typ`, resolved at `context`.
fn (mut g Generator) abstract_value_in(node &flat.Node, context &flat.Node, name string, typ string, mut state State) !Value {
	line, column := source_position(g.source, node.pos.offset)
	label := 'result of ${name} at ${line}:${column}'
	if typ in ['', 'void'] { return Value{ typ: .void } }
	if typ.starts_with('?') || typ.starts_with('!') {
		mut payload := g.abstract_value_in(node, context, name, typ[1..], mut state)!
		if payload.typ !in [.void, .boolean, .text, .array, .opaque] && !payload.typ.is_integer()
			&& !payload.typ.is_float() {
			// Handlers join payloads with a conditional; keep other payloads
			// opaque, of their declared type, so their methods resolve.
			inner := typ[1..]
			payload = Value{
				typ:       .opaque
				type_name: g.type_name_in(g.signatures[name].module_name, inner)
				pointer:   is_pointer_type(inner)
				pointee:   scalar_pointee(inner)
			}
		}
		present := g.fresh_scalar('${label} succeeded', .boolean)
		return Value{ ...payload, present: present.term }
	}
	if typ.starts_with('(') {
		if g.in_contract || g.constant_stack.len > 0 {
			return g.failure(node, 'abstract calls with multiple results are unsupported')
		}
		// V accepts the results only where all of them are forwarded.
		return Value{ typ: .opaque }
	}
	if typ == 'string' {
		value := g.loop_sequence(label, Value{ typ: .text, element_type: .unsigned8 }, true, mut
			state)
		return value
	}
	if record := g.record_name_for(context, typ) {
		return g.symbolic_record(record, label)
	}
	if typ.starts_with('[]') {
		mut element := g.scalar(context, typ[2..]) or { Scalar.opaque }
		if !element.is_integer() && element != .boolean && !element.is_float() {
			element = .opaque
		}
		// The declared type gives unmodeled elements, such as the strings of
		// `s.split(',')`, their type.
		return g.loop_sequence(label, Value{
			typ:          .array
			element_type: element
			fixed_length: -1
			type_name:    g.type_name_in(g.signatures[name].module_name, typ)
		}, true, mut state)
	}
	if typ.starts_with('[') || typ.starts_with('map[') || typ.starts_with('?') {
		return Value{ typ: .opaque }
	}
	opaque := Value{
		typ:       .opaque
		type_name: g.type_name_in(g.signatures[name].module_name, typ)
		pointer:   is_pointer_type(typ)
		pointee:   scalar_pointee(typ)
	}
	scalar := g.scalar(context, typ) or { return opaque }
	if scalar.is_integer() || scalar == .boolean || scalar.is_float() {
		// An alias such as `time.Duration` keeps its name for its methods.
		return Value{
			...g.fresh_scalar(label, scalar)
			alias_name: g.alias_key(context, typ)
		}
	}
	return opaque
}

fn (g &Generator) record_name_for(node &flat.Node, typ string) ?string {
	record := g.record_type(node, typ)
	if record == '' || record in g.interfaces { return none }
	return record
}

// abstract_method_target names the builtin method for a receiver whose type
// the call graph pass could not resolve, such as `s.starts_with` on a string.
fn (g &Generator) abstract_method_target(receiver Value, method string) string {
	if receiver.enum_name != '' && '${receiver.enum_name}.${method}' in g.signatures {
		return '${receiver.enum_name}.${method}'
	}
	// A generic struct value, such as `List[int]`, uses `List.method`. A
	// method called through a reference, as `p.mu.lock()` on `&sync.Mutex`,
	// is the struct's method.
	if receiver.typ == .opaque && receiver.type_name.trim_left('&').contains('[')
		&& '${receiver.type_name.trim_left('&').all_before('[')}.${method}' in g.signatures {
		return '${receiver.type_name.trim_left('&').all_before('[')}.${method}'
	}
	if receiver.alias_name != '' {
		target := g.alias_method(receiver.alias_name, method)
		if target != '' { return target }
	}
	hidden := if receiver.typ == .array { '' } else { g.hidden_method(receiver, method) }
	if hidden != '' {
		// `str` returns a string of any type; other methods can differ.
		return if method == 'str' { hidden } else { '' }
	}
	if receiver.typ != .opaque && receiver.type_name != ''
		&& '${receiver.type_name}.${method}' in g.signatures {
		return '${receiver.type_name}.${method}'
	}
	// A local array such as `mut buf := []u8{}` has no declared type name; a
	// method of `[]u8` or `[]rune` is found by its element type.
	if receiver.typ == .array && receiver.fixed_length < 0 && receiver.alias_name == '' {
		mut elements := [receiver.element_type.name()]
		if receiver.element_type == .unsigned { elements << 'rune' }
		for element in elements {
			if receiver.element_type != .opaque && '[]${element}.${method}' in g.signatures {
				return '[]${element}.${method}'
			}
		}
	}
	// `[]string` in module `m` is `m.[]string`; its methods are builtin's.
	if receiver.typ == .array && receiver.fixed_length < 0 && receiver.alias_name == '' {
		text := container_text(receiver.type_name)
		if text.starts_with('[]') && text[2..] in builtin_type_names
			&& '${text}.${method}' in g.signatures {
			return '${text}.${method}'
		}
	}
	type_name := match receiver.typ {
		.text { 'string' }
		.array { 'array' }
		.record { receiver.record_name }
		.opaque {
			// Builtin methods of unmodeled arrays, maps and strings.
			name := receiver.type_name.trim_left('&')
			kind := container_kind(name)
			text := container_text(name)
			if kind == '' || '${name}.${method}' in g.signatures {
				name
			} else if '${text}.${method}' in g.signatures {
				text
			} else {
				kind
			}
		}
		else {
			if receiver.typ == .unsigned && '${receiver.typ.name()}.${method}' !in g.signatures
				&& 'rune.${method}' in g.signatures {
				// A `rune` is a `u32`; V only accepts the call on a rune.
				'rune'
			} else if receiver.typ.is_integer() || receiver.typ.is_float() || receiver.typ == .boolean {
				receiver.typ.name()
			} else {
				''
			}
		}
	}
	return if type_name == '' { '' } else { '${type_name}.${method}' }
}

// An alias of []T can have its own methods without changing those of a
// field declared as []T. A method on []Entry applies only to that element type.
fn (g &Generator) builtin_field_endpoint(method string, type_name string) bool {
	if method !in ['first', 'last'] || !container_text(type_name).starts_with('[]') {
		return false
	}
	if !g.array_overrides_method(method) { return true }
	target := g.array_method_target(element_type_name(type_name), method) or { return false }
	return target == ''
}

// Reading a scalar from a local's array field cannot change another field.
// Keep the snapshot across the call and a simple local declaration or discard.
fn (g &Generator) reads_field_endpoint(node &flat.Node, state State) bool {
	if node.kind in [.assign, .decl_assign] && node.children_count == 2 {
		lhs := g.a.child_node(node, 0)
		if lhs.kind != .ident || (node.kind == .assign && lhs.value != '_')
			|| g.snapshot_roots[lhs.value] || g.escaped[lhs.value] {
			return false
		}
		call := g.a.child_node(node, 1)
		return call.kind == .call && g.reads_field_endpoint(call, state)
	}
	return g.scalar_field_endpoint_type(node, state) != none
}

// Only built-in first and last on a plain local field path copy a scalar
// without calling user code. An override can change the receiver.
fn (g &Generator) scalar_field_endpoint_type(node &flat.Node, state State) ?string {
	if node.kind != .call || node.children_count != 1 { return none }
	id := g.a.child(node, 0)
	callee := g.a.node(id)
	if callee.kind != .selector || callee.children_count != 1 || int(id) in g.method_targets
		|| callee.value !in ['first', 'last']
		|| g.conditional_functions.keys().any(it.ends_with('.${callee.value}')) {
		return none
	}
	receiver := g.a.child(callee, 0)
	if g.field_key(receiver) == none { return none }
	root := g.cache_root(receiver) or { return none }
	if root !in state.bindings || g.smart_cast_roots[root] { return none }
	field := g.opaque_operand(receiver, state) or { return none }
	text := container_text(field.type_name)
	if !text.starts_with('[]') || text[2..] !in snapshot_element_names
		|| !g.builtin_field_endpoint(callee.value, field.type_name) {
		return none
	}
	return text[2..]
}

// abstract_method_call resolves `receiver.method(...)` by the receiver's type and
// translates it as an abstract call.
fn (mut g Generator) abstract_method_call(node &flat.Node, callee &flat.Node, local string, method string, restricted bool, named bool, mut state State) !Value {
	outer := g.receiver_path
	g.receiver_path = ''
	defer { g.receiver_path = outer }
	value := g.receiver_method_call(node, callee, local, method, restricted, named, mut state)!
	if g.receiver_path != '' { state.path = g.path_and(g.receiver_path, state.path) }
	return value
}

fn (mut g Generator) receiver_method_call(node &flat.Node, callee &flat.Node, local string, method string, restricted bool, named bool, mut state State) !Value {
	if restricted || callee.children_count != 1 {
		return g.failure(node, 'unsupported method receiver')
	}
	start := g.order_mark(true, state)
	receiver_id := g.unwrap_value(g.a.child(callee, 0))
	receiver := g.a.node(receiver_id)
	g.forward_arrays(receiver_id, state)!
	if root := g.address_root(receiver_id) {
		if g.smart_cast_roots[root] {
			return g.failure(node, 'methods of a value checked with `is` are unsupported')
		}
	}
	if receiver.kind == .ident && receiver.value in g.current_generics && !named && !g.in_contract
		&& receiver.value !in state.bindings && !g.declares_checked_types() {
		// `T.type_name()` of a type parameter
		return g.unknown_call(node, mut state)
	}
	if receiver.kind == .ident && receiver.children_count == 0 && !named
		&& receiver.value !in state.bindings && !g.in_contract
		&& receiver.value in g.file_imports[g.node_source_file(receiver)]
		&& g.global_kind(receiver, receiver.value) == '' && !g.declares_checked_types() {
		// `m.new_table[int]()` of an imported module
		name := '${g.file_imports[g.node_source_file(receiver)][receiver.value]}.${method}'
		if signature := g.signatures[name] {
			if signature.has_requires || g.takes_checked_type(signature)
				|| g.conditional_functions[name] {
				return g.failure(node, 'unsupported method receiver')
			}
		}
		return g.unknown_call(node, mut state)
	}
	copy_target := if method in ['clone', 'reverse'] && !named && node.children_count == 1 {
		g.array_copy_override(receiver, method, state) or { unresolved_type }
	} else {
		''
	}
	capture := method == 'reverse' && copy_target == '' && local != '' && !receiver.is_mut
	// Peek at a local receiver so a `mut` receiver is not evaluated twice.
	mut peeked := true
	mut field_endpoint := false
	mut value := if opaque := g.opaque_operand(receiver_id, state) {
		// Built-in reverse copies the field's current length. First and
		// last need the same snapshot to check that the field is nonempty.
		field_call := receiver.kind == .selector && !named && node.children_count == 1
		field_endpoint = field_call && g.builtin_field_endpoint(method, opaque.type_name)
		if field_endpoint || (field_call && method == 'reverse' && copy_target == '') {
			g.snapshot(receiver_id, state) or { opaque }
		} else {
			opaque
		}
	} else if receiver.kind == .ident && receiver.children_count == 0
		&& receiver.value in state.bindings {
		state.bindings[receiver.value].value
	} else if record := g.record_path(receiver_id, state) {
		// A struct field such as `b.timer`, which reads nothing itself.
		record
	} else {
		peeked = false
		// `needs(n).add(10 / n)` can evaluate the argument first.
		active := node.children_count > 1 && g.can_change(receiver_id)
		before := g.order_mark(active, state)
		evaluated := if capture {
			g.array_copy_receiver(receiver_id, local, mut state)!
		} else if copy_target != '' && copy_target != unresolved_type
			&& g.is_spread_receiver(receiver) {
			// A spread needs a temporary owner to retain its array shape.
			// The custom method determines the result independently.
			g.array_copy_receiver(receiver_id, '@receiver', mut state)!
		} else {
			g.expression(receiver_id, mut state)!
		}
		if active {
			effects := g.effects_since(before, state)
			for argument in g.a.children_of(node)[1..] {
				if g.can_panic(argument) && !g.recheck_before(argument, before, effects, state) {
					g.check_order(argument, effects, state)!
				}
			}
			g.receiver_path = state.path
			state.path = before.path
		}
		evaluated
	}
	// A field on a call result or struct literal has no local snapshot.
	// Resolve the method from the evaluated field before checking its length.
	if !peeked && receiver.kind == .selector && value.typ == .opaque && !named
		&& node.children_count == 1 && g.builtin_field_endpoint(method, value.type_name) {
		field_endpoint = true
		length := g.temporary_array_field_length(receiver_id, state) or { '' }
		value = g.array_field_snapshot(receiver, value.type_name, length) or { value }
	}
	if receiver.kind == .cast_expr && value.alias_name == '' && value.enum_name == ''
		&& (value.typ.is_scalar() || value.typ.is_float()) {
		// `time.Duration(n).seconds()` calls the method of the alias.
		value = Value{ ...value, alias_name: g.alias_key(receiver, receiver.value_text()) }
	}
	if value.enum_name != '' && method in ['has', 'all'] && node.children_count == 2
		&& '${value.enum_name}.${method}' !in g.signatures {
		// `@[flag]` enums: `e.has(f)` is `e & f != 0` and `e.all(f)` is
		// `e & f == f`. V only offers them on flag enums.
		flag := g.expecting_enum(g.a.children_of(node)[1], value.enum_name, mut state)!
		if flag.typ != value.typ { return g.failure(node, 'expected a flag of the same enum') }
		masked := '(bvand ${value.term} ${flag.term})'
		zero := '(_ bv0 ${g.width(value.typ)})'
		return g.define(if method == 'has' {
			'(not (= ${masked} ${zero}))'
		} else {
			'(= ${masked} ${flag.term})'
		}, .boolean)
	}
	if value.enum_name != '' && method in ['set', 'clear', 'toggle'] && node.children_count == 2
		&& '${value.enum_name}.${method}' !in g.signatures && value.typ.is_integer() {
		return g.flag_method(node, receiver_id, value, method, mut state)
	}
	if value.type_name in [array_flags_type, 'ArrayFlags'] && value.typ == .opaque
		&& method in ['has', 'all', 'is_empty', 'set', 'clear', 'toggle']
		&& !g.a.children_of(node)[1..].any(g.can_change(it) || g.can_panic(it)) {
		if method in ['has', 'all', 'is_empty'] {
			return g.fresh_scalar(g.source_text(node), .boolean)
		}
		// Clearing .managed can prevent pop from detaching the buffer.
		if root := g.address_root(receiver_id) {
			g.forget_array_buffer(state.bindings[root].value.term)
		} else {
			g.array_buffers.clear()
			g.array_choices.clear()
		}
		return Value{ typ: .void }
	}
	if method in ['filter', 'any', 'all', 'count', 'map'] && node.children_count == 2
		&& value.alias_name == '' && (value.typ == .array
		|| (value.typ == .opaque && container_kind(value.type_name) == 'array')
		|| (value.typ == .opaque && container_kind(value.type_name) == '' && !value.pointer
			&& !g.is_method_name(method) && g.mentions_ident(g.a.child(node, 1), 'it'))) {
		return g.element_predicate_call(node, value, method, mut state)
	}
	if method in ['keys', 'values'] && node.children_count == 1 && !named && value.typ == .opaque
		&& container_kind(value.type_name) == 'map' && !g.alias_defines_method(method) {
		// A new array of the keys or the values. V implements both without calls.
		element := if method == 'keys' {
			map_key_type_name(value.type_name)
		} else {
			map_value_type_name(value.type_name)
		}
		if element != '' { return Value{ typ: .opaque, type_name: '[]${element}' } }
	}
	mut target := g.abstract_method_target(value, method)
	if copy_target != '' && value.typ == .array && (value.alias_name == ''
		|| g.alias_method(value.alias_name, method) == '') {
		if copy_target == unresolved_type {
			return g.unknown_method_call(node, receiver_id, value, method, start, mut state)
		}
		target = copy_target
	}
	if !named && node.children_count == 1 && value.typ == .unsigned8 && value.alias_name == ''
		&& target == 'u8.${method}' && g.signatures[target].module_name == 'builtin' {
		if ranges := byte_class_ranges[method] {
			return g.define(byte_in_ranges(g.stored_value(value).term, ranges), .boolean)
		}
	}
	array_call := !named && node.children_count == 1 && value.typ == .array
	endpoint := array_call && target in ['array.first', 'array.last']
	pop := array_call && target in ['array.pop', 'array.pop_left'] && g.builtin_array_pop(value, method)
	if endpoint || pop {
		nonempty := '(bvugt ${value.length} ${g.zero_term(.integer)})'
		g.safety(node, 'array is not empty', nonempty, mut state)
		state.path = g.path_and(state.path, nonempty)
	}
	if pop {
		if result_type := g.local_pop_type(receiver, value, state) {
			g.check_local_effect(node)!
			return g.pop_element(node, receiver.value, value, result_type, method == 'pop_left', mut state)
		}
		if g.escaped_headers[receiver.value] && g.is_local_scalar_array(receiver, state) {
			// A pointer can observe the pop. Refresh shared memory as for an
			// abstract call, but a built-in pop still removes exactly one item.
			g.expose_place(callee, receiver_id, state)!
			g.unseen_effect(node, true, mut state)!
			refreshed := state.bindings[receiver.value].value
			return g.pop_element(node, receiver.value, Value{ ...refreshed, length: value.length },
				value.element_type, method == 'pop_left', mut state)
		}
	}
	if endpoint {
		index := if method == 'first' {
			g.zero_term(.integer)
		} else {
			'(bvsub ${value.length} (_ bv1 ${g.word_bits}))'
		}
		if records := g.local_records(receiver, state) {
			if !g.array_overrides_method(method) {
				if records.start != '' { return g.indexed_record(records, index) }
				return if method == 'first' { records.items[0] } else { records.items.last() }
			}
		}
		// Keep the abstract call for elements whose copy can run user code.
		if value.element_type != .opaque || element_type_name(value.type_name) == 'string' {
			return g.read_element(node, value, index)
		}
		// Without builtin signatures the element copy can still have effects,
		// but first and last do not receive the address of the array header.
		if target !in g.signatures && g.receiver_owner(element_type_name(value.type_name), '') in g.structs
			&& (field_endpoint || (!g.array_overrides_method(method) && !g.alias_defines_method(method))) {
			if field_endpoint && !g.in_contract && !g.declares_checked_types() {
				// Copying an element can affect shared data, but does not
				// pass the enclosing record to an unknown method.
				g.escape_value(value, state)
				g.unseen_effect(node, true, mut state)!
				return g.read_element(node, value, index)
			}
			return g.unknown_method_call(node, receiver_id, value, method, start, mut state)
		}
	}
	if method == 'str' && node.children_count == 1 && value.typ == .array
		&& value.alias_name == '' && builtin_elements(value.type_name)
		&& g.hidden_method(value, 'str') == '' {
		// The generated `str` of an array of builtin scalars runs no V code.
		return g.fresh_text(g.source_text(node))
	}
	if value.typ == .array && copy_target == ''
		&& (value.alias_name == '' || g.alias_method(value.alias_name, method) == '')
		&& method in ['sort', 'sort_with_compare', 'reverse_in_place', 'sorted', 'sorted_with_compare',
			'reverse'] {
		if capture && value.fixed_length < 0 && value.element_type == .opaque && value.alias_name == '' {
			records := if peeked {
				g.local_records(receiver, state) or { RecordArray{} }
			} else {
				g.record_arrays['${local} ${value.term}'] or { RecordArray{} }
			}
			if records.items.len > 0 {
				// V clones the typed array before reversing it in place.
				term := g.fresh_array(.opaque)
				g.record_arrays['${local} ${term}'] = records.reversed(g.word_bits)
				return Value{ ...value, term: term }
			}
		}
		return g.array_order_method(node, receiver, value, method, mut state)
	}
	if value.typ == .opaque && !named && container_kind(value.type_name) == 'array'
		&& target !in g.signatures && method in ['sort', 'sort_with_compare', 'reverse_in_place',
		'sorted', 'sorted_with_compare', 'reverse'] {
		return g.unmodeled_order_method(node, value, method, mut state)
	}
	if value.alias_name == '' && node.children_count == 2 && method in ['contains', 'index',
		'last_index']
		&& target !in g.signatures {
		if has_builtin_elements(value) {
			return g.array_search_call(node, receiver_id, value, method, mut state)
		}
		if items := g.searchable_records(receiver, g.a.child(node, 1), state) {
			if !g.array_overrides_method(method) {
				return g.search_records(node, items, g.a.child(node, 1), method, mut state)
			}
		}
	}
	if target !in g.signatures {
		// `s.callback(x)` calls the function that a field holds.
		holder := if value.typ == .reference {
			state.bindings[value.target].value
		} else {
			value
		}
		if field := g.function_field(holder, method) {
			return g.function_value_call(node, field, false, mut state)
		}
	}
	if target !in g.signatures && value.typ in [.opaque, .reference]
		&& (!named || g.named_wanted > 0) {
		if named {
			return g.unknown_method_results(node, receiver_id, value, method, start, mut state)
		}
		return g.unknown_method_call(node, receiver_id, value, method, start, mut state)
	}
	if target == '' || !g.can_abstract(target) {
		if (named && g.named_wanted == 0) || value.typ in [.dictionary, .channel, .worker, .void]
			|| value.interface_name != '' && g.has_invariant(value.record_name) {
			return g.failure(callee, 'unsupported method receiver')
		}
		// One of several declarations, or a method of a type that is not loaded.
		g.expose_place(callee, receiver_id, state)!
		if named {
			return g.unknown_method_results(node, receiver_id, value, method, start, mut state)
		}
		return g.unknown_method_call(node, receiver_id, value, method, start, mut state)
	}
	// The method that runs can be a checked one, whose proof assumes the
	// ranges and invariants of its parameters.
	if (g.is_interface_method(target)
		&& g.has_checked_function(g.signatures[target].parameters.len))
		|| (target in g.functions && g.functions[target].requires.len > 0)
		|| (target in g.functions || g.is_interface_method(target))
			&& g.takes_checked_type(g.signatures[target]) {
		return g.failure(callee, 'methods with preconditions, range or invariant parameters are unsupported here')
	}
	// V checks a range-typed receiver, as `type Small = int in 0..10`, when
	// the method is entered; an abstract call would not.
	if value.alias_name != '' && g.range_alias(value.alias_name) {
		return g.failure(callee, 'methods of range-typed aliases are unsupported here')
	}
	if array_call && peeked && value.alias_name != '' && receiver.kind == .ident
		&& receiver.children_count == 0 {
		if result := g.simple_array_method(target, method, state.bindings[receiver.value], Value{}) {
			return result
		}
	}
	facts := if named { TextCall{} } else { g.text_call(node, target, value, state) }
	mut argument_ids := [receiver_id]
	argument_ids << g.a.children_of(node)[1..]
	if named {
		g.abstract_outputs_wanted = true
		g.abstract_outputs = []
	}
	defer {
		if named { g.abstract_outputs_wanted = false }
	}
	if peeked {
		if copy_target != '' && copy_target == target && value.type_name == '' {
			// The call can change every element, but subsequent calls still
			// dispatch on the same array type after the snapshot is gone.
			signature := g.signatures[target]
			typ := signature.parameters[0].typ.trim_left('&')
			binding := state.bindings[receiver.value]
			state.bindings[receiver.value] = Binding{
				...binding
				value: Value{ ...value, type_name: g.type_name_in(signature.module_name, typ) }
			}
		}
		result := g.abstract_call(node, target, argument_ids, mut state)!
		g.assume_text_result(facts, result, mut state)
		return result
	}
	// The receiver was evaluated above; pass the remaining arguments only.
	signature := g.signatures[target]
	// A `__global` of an unmodeled type, as `default_rng.u32()` on a
	// `&PRNG`, is read afresh at every use, so writes to it change nothing the
	// proof models; it can point to any memory the caller exposed.
	unmodeled_global := receiver.kind == .ident && receiver.children_count == 0
		&& receiver.value !in state.bindings && g.global_kind(receiver, receiver.value) == 'opaque'
	if signature.parameters.len == 0 {
		return g.failure(callee, 'unsupported method receiver')
	}
	by_address := signature.parameters[0].is_mut || signature.parameters[0].typ.starts_with('&')
	if by_address && !unmodeled_global {
		// `a[i].add()` passes the address of the element, which C can compute after
		// the arguments ran.
		if argument_ids[1..].any(g.can_change(it)) && g.can_panic(receiver_id) {
			g.order_goal(callee, state)!
		}
		g.expose_place(callee, receiver_id, state)!
	}
	g.receiver_carries_pointers = g.carries_pointers(value) || unmodeled_global || by_address
	result := g.abstract_call_with(node, target, Signature{
		...signature
		parameters:  signature.parameters[1..]
		result_from: signature.result_from - 1
	}, argument_ids[1..], mut state)!
	g.assume_text_result(facts, result, mut state)
	return result
}

// expose_place records that a call receives the address of `id`, such as
// `a[i]`, `s.name` or `b.buf[n..]`: the local that it points into can change
// now and in any later unseen call. The caller evaluates the place.
fn (mut g Generator) expose_place(node &flat.Node, id flat.NodeId, state State) ! {
	mut place := g.unwrap_value(id)
	mut direct := true
	for g.a.node(place).kind in [.index, .selector, .paren] && g.a.node(place).children_count > 0 {
		if g.a.node(place).kind == .index { direct = false }
		place = g.unwrap_value(g.a.child(g.a.node(place), 0))
	}
	root := g.a.node(place)
	// The result of a call, or a new value, is memory of its own; what it shares
	// is recorded for every call result.
	if root.kind != .ident || root.children_count != 0 { return }
	mut name := root.value
	mut binding := state.bindings[name] or {
		// A global is read afresh at every use. A constant is not written.
		if name == 'C' || g.global_kind(root, name) != ''
			|| name in g.module_constants[g.modules[g.node_source_file(root)]]
			|| g.names_import(root) {
			return
		}
		return g.failure(node, 'a call cannot receive the address of `${name}`')
	}
	if binding.value.typ == .reference {
		name = binding.value.target
		binding = state.bindings[name] or { return g.failure(node, 'reference target is out of scope') }
	}
	if binding.value.typ in [.channel, .worker, .dictionary]
		|| (binding.value.record_name != '' && g.record_holds_invariant(binding.value.record_name, 0)) {
		if binding.value.typ == .dictionary { g.map_overflow = true }
		return g.failure(node, 'a call cannot receive an address inside `${name}`')
	}
	g.check_local_effect(node)!
	g.escape_local(name, state)
	g.escaped[name] = true
	if direct { g.escaped_headers[name] = true }
}

// unknown_method_results translates `a, b := x.f()` of an unknown method.
fn (mut g Generator) unknown_method_results(node &flat.Node, receiver_id flat.NodeId, receiver Value, method string, start OrderMark, mut state State) !Value {
	wanted := g.named_wanted
	g.unknown_method_call(node, receiver_id, receiver, method, start, mut state)!
	g.abstract_outputs = []Value{len: wanted, init: Value{ typ: .opaque }}
	g.abstract_present = g.fresh_scalar('the call succeeded', .boolean).term
	return Value{ typ: .void }
}

// unknown_method_call translates a call of a method of a value whose type is not
// known here, as below `x is T` or of an embedded interface. Any method of that name
// can run. Its result has an unknown type.
fn (mut g Generator) unknown_method_call(node &flat.Node, receiver_id flat.NodeId, receiver Value, method string, start OrderMark, mut state State) !Value {
	plain_number := (receiver.typ.is_scalar() || receiver.typ.is_float())
		&& receiver.type_name == '' && receiver.alias_name == '' && receiver.enum_name == ''
		&& g.a.node(g.unwrap_value(receiver_id)).kind == .ident
	if plain_number && g.names_import(g.a.node(g.unwrap_value(receiver_id))) {
		// A number that hides an imported module has no such method. Other numbers can be
		// members of an enum, whose name an unknown call or an array does not keep.
		return g.failure(node, 'unsupported method receiver')
	}
	mut results := map[string]bool{}
	for name, signature in g.signatures {
		if !name.ends_with('.${method}') || is_c_type(name) { continue }
		// The type of the receiver is not known, so neither is the callee.
		if (signature.ambiguous && g.declares_checked_types()) || signature.has_requires
			|| g.takes_checked_type(signature) {
			return g.failure(node, 'unsupported method receiver')
		}
		if signature.ambiguous {
			// Its results differ, so the use of the call tells what it gives.
			for kind in ['value', 'payload'] { results[kind] = true }
			continue
		}
		results[if signature.result in ['', 'void'] {
			'none'
		} else if signature.result == '!' || signature.result == '?' {
			'outcome'
		} else if signature.result[0] in [`!`, `?`] {
			'payload'
		} else {
			'value'
		}] = true
	}
	arguments := g.a.children_of(node)[1..]
	if g.in_contract { return g.failure(node, 'unsupported method receiver') }
	if results.len == 0 {
		// A method that no loaded file declares.
		if plain_number && receiver.typ.is_integer() && method in ['is_empty', 'has', 'all']
			&& !g.declares_checked_types() {
			// Only a flag enum, whose name is not known here, has these methods.
			for argument in arguments {
				if g.a.node(argument).kind != .enum_val { g.forget_value(argument, mut state)! }
			}
			return g.fresh_scalar(g.source_text(node), .boolean)
		}
		if g.declares_checked_types() || plain_number {
			return g.failure(node, 'unsupported method receiver')
		}
		for kind in ['value', 'payload'] { results[kind] = true }
	}
	fails := g.outcome_call == int(g.a.child(node, 0))
	if results.len > 1 {
		// The use of the call tells which of the methods it can be.
		if fails {
			results.delete('none')
			results.delete('value')
			if results.len > 1 {
				results.clear()
				results['payload'] = true
			}
		} else {
			results.clear()
			results['value'] = true
		}
		if results.len == 0 { return g.failure(node, 'unsupported method receiver') }
	}
	g.escape_value(receiver, state)
	if root := g.address_root(receiver_id) { g.escape_local(root, state) }
	mut operands := [receiver_id]
	operands << arguments
	if arguments.len > 0 && operands.any(g.can_change(it)) {
		// C evaluates the receiver and the arguments in any order.
		mut marks := [start, g.order_mark(true, state)]
		for index, argument in arguments {
			restart_operand(marks, mut state)
			g.hand_over(argument, mut state)!
			if g.can_take_address(method, index + 1) {
				g.expose_argument(argument, node, index, state)!
			}
			marks << g.order_mark(true, state)
		}
		g.join_operands(operands, marks, mut state)
		g.check_operand_goals(operands, marks, state)!
	} else {
		for index, argument in arguments {
			g.hand_over(argument, mut state)!
			if g.can_take_address(method, index + 1) {
				g.expose_argument(argument, node, index, state)!
			}
		}
	}
	g.unseen_effect(node, true, mut state)!
	if 'none' in results { return Value{ typ: .void } }
	present := if 'value' in results {
		''
	} else {
		g.fresh_scalar('result of ${method} succeeded', .boolean).term
	}
	return Value{
		typ:     if 'outcome' in results { Scalar.void } else { .opaque }
		present: present
	}
}

// names_import reports whether an identifier is also the name of an imported module.
fn (g &Generator) names_import(node &flat.Node) bool {
	return node.kind == .ident && node.value in g.file_imports[g.node_source_file(node)]
}

// hand_over evaluates an argument that code of an unknown kind receives, as a
// value or as `mut x`.
fn (mut g Generator) hand_over(id flat.NodeId, mut state State) ! {
	node := g.a.node(id)
	if !node.is_mut {
		g.forget_value(id, mut state)!
		return
	}
	if g.declares_checked_types() {
		return g.failure(node, 'a mut argument of an unknown function can have a checked type')
	}
	saved := g.mut_place_id
	g.mut_place_id = int(id)
	defer { g.mut_place_id = saved }
	g.forget_value(id, mut state)!
	g.expose_place(node, id, state)!
	if node.kind == .ident {
		g.share_targets(node, '', false, [node.value], true, state)!
		if state.bindings[node.value].value.typ == .reference {
			g.release_reference(node, mut state)!
		}
	}
}

// expose_argument records that an unknown function can receive the address of an argument
// without `mut` or `&`: V passes `x` as `&x` to a parameter `p &T`, and takes no `mut` at a
// call of a function that an expression gives.
fn (mut g Generator) expose_argument(id flat.NodeId, callee &flat.Node, position int, state State) ! {
	argument := g.a.node(id)
	if argument.is_mut { return }
	if callee.kind == .fn_literal {
		// `spawn fn (i int) { ... }(i)` copies the number.
		if signature := function_signature(g.a, callee) {
			if position < signature.parameters.len && !signature.parameters[position].is_mut
				&& signature.parameters[position].typ in builtin_type_names {
				return
			}
		}
	}
	root := g.address_root(g.unwrap_value(id)) or { return }
	binding := state.bindings[root] or { return }
	if binding.value.typ in [.channel, .worker] { return }
	if callee.kind == .selector && callee.children_count == 1
		&& g.a.child_node(callee, 0).value == 'C' && 'C' !in state.bindings {
		// C receives copies, and a pointer for a fixed array.
		if binding.value.typ != .array || binding.value.fixed_length < 0 { return }
	}
	if callee.kind == .ident && callee.children_count == 0 && callee.value !in state.bindings {
		if signature := g.signatures[callee.value] {
			if !signature.ambiguous && !signature.parameters.any(g.is_address_parameter(it)) {
				return
			}
		}
	}
	g.expose_place(argument, id, state)!
	if g.a.node(g.unwrap_value(id)).kind == .ident && binding.value.typ == .array {
		g.share_targets(argument, '', false, [root], true, state)!
	}
}

// is_address_parameter reports whether V passes the address of an argument without `mut` to
// this parameter. One for a `mut` parameter needs `mut`.
fn (g &Generator) is_address_parameter(parameter SignatureParameter) bool {
	typ := g.aliases[parameter.typ] or { parameter.typ }
	return !parameter.is_mut && typ.trim_left('.?').starts_with('&')
}

// can_take_address reports whether a method of this name can receive the address of its
// parameter at `position`, after the receiver.
fn (g &Generator) can_take_address(method string, position int) bool {
	mut found := false
	for name, signature in g.signatures {
		if !name.ends_with('.${method}') || is_c_type(name) { continue }
		found = true
		if signature.ambiguous || signature.parameters.len <= position
			|| g.is_address_parameter(signature.parameters[position]) {
			return true
		}
	}
	return !found
}

// release_reference ends what is known about the target of the reference `r` that a
// call receives as `mut r`: the callee can make `r` point to another object.
fn (mut g Generator) release_reference(node &flat.Node, mut state State) ! {
	binding := state.bindings[node.value]
	state.bindings[node.value] = Binding{
		...binding
		value: g.pointer_value(binding.value, state) or {
			return g.failure(node, 'a call can assign to the reference `${node.value}`')
		}
	}
}

// is_interface_method reports whether a signature is declared by an interface.
fn (g &Generator) is_interface_method(name string) bool {
	return name.all_before_last('.') in g.interfaces
		|| (g.signatures[name].decl != flat.empty_node
			&& g.a.node(g.signatures[name].decl).kind == .interface_field)
}

fn (g &Generator) is_spread_receiver(receiver &flat.Node) bool {
	if is_plain_slice(receiver) {
		return g.is_spread_receiver(g.a.child_node(receiver, 0))
	}
	if g.is_array_copy_call(receiver) {
		callee := g.a.child_node(receiver, 0)
		return g.is_spread_receiver(g.a.child_node(callee, 0))
	}
	return receiver.kind == .array_literal && g.a.children_of(receiver).any(g.is_spread(it))
}

// Slices and spreads take the element type of their source, including
// fixed arrays. Resolve it without evaluating the receiver or its bounds.
fn (g &Generator) array_copy_element(receiver &flat.Node, allow_fixed bool, state State) ?string {
	if is_plain_slice(receiver) {
		return g.array_copy_element(g.a.child_node(receiver, 0), true, state)
	}
	if receiver.kind == .selector && receiver.children_count == 1 && !receiver.is_mut {
		field := g.forwarded_field(receiver, state) or { return none }
		if !container_text(field.type_name).starts_with('[]') { return none }
		return element_type_name(field.type_name)
	}
	if receiver.kind == .call && receiver.children_count > 0 {
		// Inspect only the declaration. Evaluating arguments here would
		// repeat their effects when translating the receiver.
		callee_id := g.a.child(receiver, 0)
		callee := g.a.node(callee_id)
		if callee.kind == .ident && callee.children_count == 0 && callee.value !in state.bindings {
			return g.array_result_element(callee.value)
		}
		if target := g.method_targets[int(callee_id)] {
			return g.array_result_element(target)
		}
		if !g.is_array_copy_call(receiver) || g.alias_defines_method(callee.value) { return none }
		element := g.array_copy_element(g.a.child_node(callee, 0), false, state) or { return none }
		target := g.array_method_target(element, callee.value) or { return none }
		if target == '' { return element }
		return g.array_result_element(target)
	}
	if allow_fixed && g.is_fixed_literal(receiver) {
		return g.record_literal_element(g.a.child_node(receiver, 0))
	}
	if receiver.kind == .array_init && (allow_fixed || receiver.typ_text().starts_with('[]')) {
		return g.type_key_at(receiver, element_type_name(receiver.typ_text()))
	}
	if receiver.kind == .array_literal && (allow_fixed || receiver.typ == 0) {
		if receiver.typ == 0 && receiver.children_count > 0 {
			first := g.a.child(receiver, 0)
			if g.is_spread(first) {
				return g.array_copy_element(g.a.child_node(g.a.node(first), 0), true, state)
			}
		}
		return g.record_literal_element(receiver)
	}
	if receiver.kind != .ident || receiver.children_count != 0 { return none }
	binding := state.bindings[receiver.value] or { return none }
	array := binding.value
	if array.typ != .array || (!allow_fixed && array.fixed_length >= 0) || array.alias_name != '' {
		return none
	}
	mut element := element_type_name(array.type_name)
	if element == '' {
		records := g.local_records(receiver, state) or { return none }
		layout := records.items[0].record_name
		element = records.element
		if element == '' {
			// A layout alone cannot distinguish different aliases.
			for alias, _ in g.aliases {
				if g.receiver_owner(alias, '') == layout { return none }
			}
			element = layout
		} else if g.receiver_owner(element, '') != layout {
			return none
		}
	}
	return element
}

fn (g &Generator) array_result_element(target string) ?string {
	signature := g.signatures[target] or { return none }
	if signature.decl == flat.empty_node || signature.ambiguous || signature.result_unknown
		|| !signature.result.starts_with('[]') {
		return none
	}
	decl := g.a.node(signature.decl)
	if decl.generic_params().len > 0 { return none }
	return g.type_key_at(decl, signature.result[2..])
}

// Resolve clone and reverse on dynamic arrays of structs. An empty target
// denotes the builtin. An ambiguous declared element type stays unknown.
fn (g &Generator) array_copy_override(receiver &flat.Node, method string, state State) ?string {
	if g.alias_defines_method(method) { return none }
	if !g.array_overrides_method(method) { return '' }
	element := g.array_copy_element(receiver, false, state) or { return none }
	return g.array_method_target(element, method)
}

fn (g &Generator) array_method_target(element string, method string) ?string {
	if method !in ['first', 'last', 'pop', 'pop_left'] || element !in builtin_type_names {
		if !g.is_struct_array_element(element) { return none }
	}
	mut target := ''
	for name, signature in g.signatures {
		if !name.ends_with('.${method}') || signature.parameters.len == 0 { continue }
		typ := signature.parameters[0].typ.trim_left('&')
		if !typ.starts_with('[]') { continue }
		if signature.decl == flat.empty_node || typ.contains(unresolved_type) { return none }
		owner := if typ[2..] in builtin_type_names {
			typ[2..]
		} else {
			g.type_key_at(g.a.node(signature.decl), typ[2..])
		}
		if owner == unresolved_type { return none }
		if owner != element { continue }
		if target != '' { return none }
		target = name
	}
	return target
}

// A user method on []T or [N]T can take precedence over the builtin method.
fn (g &Generator) array_overrides_method(method string) bool {
	for name, signature in g.signatures {
		if name.ends_with('.${method}') && signature.parameters.len > 0
			&& signature.parameters[0].typ.trim_left('&').starts_with('[') {
			return true
		}
	}
	return false
}

// has_builtin_elements reports whether a value is an array of a builtin scalar
// type or of strings.
fn has_builtin_elements(value Value) bool {
	if value.typ == .array && value.element_type != .opaque { return true }
	text := container_text(value.type_name)
	return value.typ in [.array, .opaque] && text.starts_with('[')
		&& text.all_after_first(']') in builtin_type_names
}

// array_search_call translates `a.contains(x)`, `a.index(x)` and
// `a.last_index(x)` for elements of a builtin type, whose comparison runs no
// V code. Keep the index bounds even when equality cannot be modeled.
fn (mut g Generator) array_search_call(node &flat.Node, receiver flat.NodeId, array Value, method string, mut state State) !Value {
	argument := g.a.child(node, 1)
	writes := g.memory_writes
	needle := g.opaque_operand(argument, state) or { g.expression(argument, mut state)! }
	if array.typ == .array && writes == g.memory_writes && !g.can_change(receiver)
		&& !g.search_key_can_change(argument, state) && !g.numbers_overload(.eq) {
		if result := g.array_search(node, g.a.node(receiver), argument, needle, array, method, state) {
			return result
		}
	}
	if method == 'contains' { return g.fresh_scalar(g.source_text(node), .boolean) }
	found := g.fresh_scalar(g.source_text(node), .integer)
	minus_one := '(bvnot (_ bv0 ${g.word_bits}))'
	mut inside := '(bvsge ${found.term} (_ bv0 ${g.word_bits}))'
	if array.typ == .array && array.length != '' {
		inside = '(and ${inside} (bvslt ${found.term} ${array.length}))'
	}
	return g.define('(ite ${inside} ${found.term} ${minus_one})', .integer)
}

// is_method_name reports whether some type of the program declares a method `name`.
fn (g &Generator) is_method_name(name string) bool {
	for key, _ in g.signatures {
		if key.ends_with('.${name}') && !key.starts_with('array.') { return true }
	}
	return false
}

fn (g &Generator) node_source_file(node &flat.Node) string {
	file, _ := g.node_source(node)
	return file
}

// element_function_call translates `a.map(encode)`: the function runs any number of
// times, so it acts like unseen code.
fn (mut g Generator) element_function_call(node &flat.Node, body &flat.Node, array Value, method string, mut state State) !Value {
	if body.kind == .lambda_expr || g.in_contract || g.declares_checked_types() {
		return g.failure(node, 'unsupported method receiver')
	}
	mut result := ''
	if body.kind == .ident && body.value !in state.bindings {
		qualified := qualified_function(g.modules[g.node_source_file(node)], body.value)
		name := if qualified in g.signatures { qualified } else { body.value }
		signature := g.signatures[name] or { return g.failure(node, 'unsupported method receiver') }
		if signature.has_requires || signature.ambiguous || g.takes_checked_type(signature) {
			return g.failure(node, 'unsupported method receiver')
		}
		result = signature.result
	} else {
		g.forget_value(g.a.child(node, 1), mut state)!
	}
	g.escape_value(array, state)
	g.unseen_effect(node, true, mut state)!
	return match method {
		'any', 'all' { g.fresh_scalar(g.source_text(node), .boolean) }
		'count' { g.fresh_scalar(g.source_text(node), .integer) }
		'filter' { Value{ typ: .opaque, type_name: array.type_name } }
		else { Value{ typ: .opaque, type_name: if result == 'string' { '[]string' } else { '' } } }
	}
}

// element_predicate_call translates `a.filter(e)`, `a.any(e)`, `a.all(e)`,
// `a.count(e)` and `a.map(e)` for an expression `e` over `it`. The expression
// is checked once for an arbitrary element of the array's type, which covers
// every element, and its effects apply. The result is unknown: a Boolean, a
// count, or a new array.
fn (mut g Generator) element_predicate_call(node &flat.Node, array Value, method string, mut state State) !Value {
	body_id := g.a.child(node, 1)
	body := g.a.node(body_id)
	// V runs the body once per element, so a body that assigns to a local
	// is not one expression evaluated once.
	if g.assigns_locals(body_id) {
		return g.failure(node, 'a predicate over `it` that assigns is unsupported')
	}
	if body.kind == .lambda_expr && !g.in_contract && g.a.children_of(body).len == 2
		&& g.a.child_node(body, 0).kind == .ident && !g.a.child_node(body, 0).is_mut
		&& g.a.child_node(body, 1).kind != .block {
		// `a.filter(|x| x > 0)` runs its expression like one over `it`.
		return g.element_body_call(node, g.a.child(body, 1), g.a.child_node(body, 0).value, array,
			method, mut state)
	}
	// A function name, as `a.map(encode)`, or a closure is not an `it` body.
	if body.kind in [.fn_literal, .lambda_expr] || (body.kind == .ident && body.children_count == 0
		&& (body.value in g.functions || body.value in g.signatures || body.value in state.bindings
			|| qualified_function(g.modules[g.node_source_file(node)], body.value) in g.signatures)) {
		return g.element_function_call(node, body, array, method, mut state)
	}
	return g.element_body_call(node, body_id, 'it', array, method, mut state)
}

// element_body_call checks the expression `body_id` over the element `name`.
fn (mut g Generator) element_body_call(node &flat.Node, body_id flat.NodeId, name string, array Value, method string, mut state State) !Value {
	if name != 'it' && name != '_' && name in state.bindings {
		return g.failure(node, 'variable `${name}` is already declared')
	}
	element_name := if array.typ == .array && array.element_type != .opaque {
		''
	} else {
		element_type_name(array.type_name)
	}
	element := if array.typ == .array && array.element_type != .opaque {
		g.fresh_scalar('it', array.element_type)
	} else if element_name == 'string' {
		g.fresh_text('it')
	} else if element_name in builtin_type_names && element_name != 'rune' {
		g.fresh_scalar('it', g.scalar(node, element_name)!)
	} else {
		Value{
			typ:       .opaque
			type_name: element_name
			pointer:   is_pointer_type(element_name)
		}
	}
	// An empty array never runs the body, so its effects and facts, as after
	// `return`, only hold where it did run.
	ran := g.fresh_scalar('${g.source_text(node)} has an element', .boolean).term
	result := g.each_element(node, body_id, {
		name: Binding{
			value: element
		}
	}, ran, mut state)!
	if result.typ == .void { return g.failure(node, 'expected a value of every element') }
	if method != 'map' && result.typ != .boolean {
		return g.failure(node, 'expected a Boolean condition over `it`')
	}
	return match method {
		'any', 'all' {
			g.fresh_scalar(g.source_text(node), .boolean)
		}
		'count' {
			g.fresh_scalar(g.source_text(node), .integer)
		}
		'filter' {
			Value{
				typ:       .opaque
				type_name: array.type_name
			}
		}
		else {
			// `a.map(it.name)` is a `[]string` for a string body.
			Value{
				typ:       .opaque
				type_name: if result.typ == .text && result.alias_name == '' {
					'[]string'
				} else {
					''
				}
			}
		}
	}
}

fn (g &Generator) assigns_locals(id flat.NodeId) bool {
	if int(id) < 0 || int(id) >= g.a.nodes.len { return false }
	node := g.a.node(id)
	if node.kind in [.assign, .decl_assign, .selector_assign, .index_assign]
		|| (node.kind == .postfix && node.op in [.inc, .dec]) || is_append(node) {
		return true
	}
	for child in g.a.children_of(node) {
		if g.assigns_locals(child) { return true }
	}
	return false
}

// forwarded_opaque returns the value of a plain local or parameter of an
// unmodeled type. Copying or returning it reads nothing the proof models.
fn (g &Generator) forwarded_opaque(id flat.NodeId, state State) ?Value {
	if int(id) < 0 || int(id) >= g.a.nodes.len { return none }
	node := g.a.node(id)
	if node.kind == .selector && node.children_count == 1 {
		return g.forwarded_field(node, state)
	}
	if node.kind != .ident || node.children_count != 0 || node.is_mut { return none }
	binding := state.bindings[node.value] or { return none }
	return if binding.value.typ == .opaque { binding.value } else { none }
}

fn (g &Generator) forwarded_field(node &flat.Node, state State) ?Value {
	// `s.field` of an opaque type, read from a local struct or reference,
	// or any field of another unmodeled value that is itself unmodeled.
	owner := g.record_path(g.a.child(node, 0), state) or {
		unmodeled := g.opaque_operand(g.a.child(node, 0), state) or { return none }
		field := g.opaque_field(unmodeled, node.value) or { return none }
		if field.typ != .opaque { return none }
		return Value{
			typ:       .opaque
			type_name: field.type_name
			pointer:   field.pointer
			pointee:   field.pointee
		}
	}
	layout := if owner.interface_name != '' { owner.interface_name } else { owner.record_name }
	field := g.structs[layout][node.value] or { return none }
	if field.typ != .opaque { return none }
	return Value{
		typ:       .opaque
		type_name: if field.type_text == '' {
			''
		} else {
			g.type_name_in(field.module_name, field.type_text)
		}
		pointer:   is_pointer_type(field.type_text)
		pointee:   scalar_pointee(field.type_text)
	}
}

// record_path reads a struct value through locals, references and nested
// struct fields without any effect.
fn (g &Generator) record_path(id flat.NodeId, state State) ?Value {
	node := g.a.node(id)
	if node.kind == .ident && node.children_count == 0 {
		binding := state.bindings[node.value] or { return none }
		value := if binding.value.typ == .reference {
			state.bindings[binding.value.target] or { return none }.value
		} else {
			binding.value
		}
		return if value.typ == .record { value } else { none }
	}
	if node.kind == .selector && node.children_count == 1 {
		owner := g.record_path(g.a.child(node, 0), state) or { return none }
		field := g.structs[owner.record_name][node.value] or { return none }
		if field.typ != .record { return none }
		return g.sub_record(owner, node.value, field.record_name)
	}
	return none
}

// If the declared receiver is lost, an alias can supply a different
// overload, including one that takes the addresses of its operands.
fn (g &Generator) has_aliased_operator(layout string, symbol string) bool {
	if !g.overloads[symbol] { return false }
	for alias, _ in g.aliases {
		if '${alias}.${symbol}' in g.signatures && g.receiver_owner(alias, '') == layout {
			return true
		}
	}
	return false
}

fn (g &Generator) can_inline_operator(name string, op flat.Op, left Value) bool {
	if g.in_contract || g.constant_stack.len > 0 || g.inline_steps_left == 0
		|| name in g.abstract_targets || g.conditional_functions[name]
		|| g.callee_writes_shared(name) || g.callee_summary(g.calls_unseen, name)
		|| g.callee_summary(g.escapes, name) || g.carries_pointers(left) {
		return false
	}
	function := g.functions[name] or { return false }
	if function.parameters.len != 2 || function.parameters.any(it.typ != .record
		|| it.is_mut || it.record_name != left.record_name) || function.return_mode != ''
		|| function.generic_names.len > 0 || function.requires.len + function.ensures.len > 0 {
		return false
	}
	if op in [.eq, .ne, .lt, .le, .gt, .ge] { return function.result_type == .boolean }
	return function.result_record == left.record_name
}

// Expand a checked value overload using the evaluated operands. Re-evaluating
// either expression could repeat a call or a safety check.
fn (mut g Generator) inline_operator(function Function, op flat.Op, left Value, right Value, mut state State) !Value {
	// V implements a > b as b < a and a <= b as !(b < a).
	reverse := op in [.gt, .le]
	mut local := State{ path: state.path }
	local.bindings[function.parameters[0].name] = Binding{ value: if reverse { right } else { left } }
	local.bindings[function.parameters[1].name] = Binding{ value: if reverse { left } else { right } }
	saved_scope := g.read_scope
	g.next_symbol++
	g.read_scope = g.next_symbol.str()
	defer { g.read_scope = saved_scope }
	result := g.inline_result(function, mut local)!
	state.path = local.path
	if op in [.ne, .le, .ge] {
		return g.define(negate(result.term), .boolean)
	}
	return result
}

// operator_overload resolves direct calls by the declared type and uses an
// abstract result when the body or its effects cannot be modeled.
fn (mut g Generator) operator_overload(node &flat.Node, op flat.Op, left Value, right Value, mut state State) !Value {
	symbol := operator_symbol(op)
	if symbol == '' { return g.failure(node, 'unsupported struct operator `${op}`') }
	direct := if node.kind == .in_expr && op == .eq {
		// Literal membership resolves equality on the underlying struct,
		// even when the declared alias supplies its own operator.
		'${left.record_name}.=='
	} else if left.typ == .record && right.typ == .record && ((node.kind == .infix && node.op == op)
		|| (node.kind == .assign && infix_operator(node.op) == op)) {
		g.operator_targets[node.children_start]
	} else {
		''
	}
	if direct == '' && left.typ == .record && g.has_aliased_operator(left.record_name, symbol) {
		if g.in_contract || g.constant_stack.len > 0 || g.declares_checked_types() {
			return g.failure(node, 'unresolved struct operator `${symbol}`')
		}
		g.escape_operand_roots(node, state)
		g.unseen_effect(node, true, mut state)!
		if op in [.eq, .ne, .lt, .le, .gt, .ge] {
			return g.fresh_scalar(g.source_text(node), .boolean)
		}
		return Value{ typ: .opaque }
	}
	name := if direct != '' { direct } else { '${left.record_name}.${symbol}' }
	signature := g.signatures[name] or {
		if op in [.eq, .ne] && left.typ == .record && right.typ == .record {
			if fields := g.comparison_fields(left.record_name, '', 0) {
				if g.can_compare_fields(fields, 1) {
					return g.compare_fields(node, op, left, right, fields, mut state)
				}
			}
		}
		if op in [.eq, .ne] && !g.in_contract && g.constant_stack.len == 0 {
			// V compares the fields, which can run their overloads.
			g.escape_operand_roots(node, state)
			g.unseen_effect(node, true, mut state)!
			return g.fresh_scalar(g.source_text(node), .boolean)
		}
		return g.failure(node, 'struct operator `${symbol}` has no overload')
	}
	if signature.ambiguous || signature.parameters.len != 2 || signature.has_requires
		|| g.takes_checked_type(signature) {
		return g.failure(node, 'struct operator `${symbol}` cannot be abstracted')
	}
	if direct != '' && g.can_inline_operator(name, op, left)
		&& (node.kind != .assign || !g.can_change(g.a.child(node, 1))) {
		return g.inline_operator(g.functions[name], op, left, right, mut state)
	}
	result := g.abstract_value(node, name, signature.result, mut state)!
	// An overload with `&` receivers gets the addresses of its operands.
	if signature.parameters.any(it.typ.starts_with('&')) {
		g.escape_operand_roots(node, state)
	}
	// The overload is user code, like any abstract call.
	g.unseen_effect(node, g.carries_pointers(left), mut state)!
	return result
}

// escape_operand_roots marks the locals that the operands of a binary
// expression live in as escaped, as when an operator overload receives their
// addresses.
fn (mut g Generator) escape_operand_roots(node &flat.Node, state State) {
	for operand in g.a.children_of(node) {
		root := g.address_root(operand) or { continue }
		binding := state.bindings[root] or { continue }
		target := if binding.value.typ == .reference { binding.value.target } else { root }
		g.escaped[target] = true
	}
}

// is_scalar_write reports whether a statement only writes an element of a local
// array of scalars, as `a[i] = x`, which changes no array header.
fn (g &Generator) is_scalar_write(node &flat.Node, state State) bool {
	if node.kind != .index_assign || node.children_count != 2 { return false }
	target := g.a.child_node(node, 0)
	if target.kind != .index || target.children_count != 2
		|| !g.is_stable_operand(g.a.child(node, 1), state)
		|| !g.is_stable_operand(g.a.child(target, 1), state) {
		return false
	}
	owner := g.a.child_node(target, 0)
	if owner.kind != .ident || owner.children_count != 0 { return false }
	binding := state.bindings[owner.value] or { return false }
	return binding.value.typ == .array && binding.value.element_type != .opaque
		&& g.array_index_method(binding, '[]=') == ''
}

// escaped_header reports whether the address of a whole array local, which
// exposes its length, was passed to an abstract call.
fn (g &Generator) escaped_header(name string) bool {
	if g.writes_scalar { return false }
	// A `mut` array parameter is the caller's array, whose header any code
	// holding a pointer to it can change, as `p << x` does.
	if entry := g.entry_bindings[name] {
		if entry.is_mut && entry.value.typ == .array { return true }
	}
	return g.escaped_headers[name]
}

// havoc_written gives fresh values to the locals a call can write: the ones in
// `changed`, every reference target when one is written, and, after an opaque
// argument, every local exposed to unseen code. Arrays that share a buffer,
// such as `c := b`, keep sharing one fresh value.
fn (mut g Generator) havoc_written(node &flat.Node, written []string, keep_length map[string]bool, receives_opaque bool, writes_references bool, mut state State) ! {
	// `builtin` code that receives no pointers only uses memory of its own.
	if g.unseen_builtin && !receives_opaque && !writes_references && written.len == 0 {
		return
	}
	g.memory_effects++
	mut changed := written.clone()
	mut keep := keep_length.clone()
	// Unseen code can write through a pointer that an earlier call kept, so
	// every escaped local, and every result that shares its memory, is
	// exposed to every unseen call.
	for binding_name, binding in state.bindings {
		if (g.escaped[binding_name] || (binding.value.term != ''
			&& (g.escaped_terms[binding.value.term]
				|| g.is_shared_view(binding)))) && binding_name !in changed {
			g.check_local_effect(node)!
			changed << binding_name
			if binding.value.typ in [.array, .text] && binding.value.fixed_length < 0 {
				keep[binding_name] = !g.escaped_header(binding_name)
			}
		}
	}
	if receives_opaque || writes_references {
		// Every reference target and exposed local may alias what the callee
		// writes: references to one local, `mut` parameters behind opaque
		// pointers, and buffers of array parameters.
		g.check_local_effect(node)!
		for binding_name, binding in state.bindings {
			mut exposed := ''
			if binding.value.typ == .reference {
				exposed = binding.value.target
			} else if receives_opaque && (g.escaped[binding_name]
				|| (binding_name in g.entry_bindings && (binding.value.typ == .array
					|| (binding.is_mut && binding.value.typ == .record)
					|| binding.value.interface_name != ''
					|| binding.value.record_name in g.interfaces))) {
				exposed = binding_name
			}
			if exposed != '' && exposed in state.bindings && exposed !in changed {
				changed << exposed
				target := state.bindings[exposed].value
				if target.typ == .array && target.fixed_length < 0 {
					keep[exposed] = !g.escaped_header(exposed)
				}
				// Writes through `s.str` change bytes, never the length.
				if target.typ == .text { keep[exposed] = !g.escaped_header(exposed) }
			}
		}
	}
	if changed.len > 0 || receives_opaque { g.current_writes_shared = true }
	// A caller can have handed out a pointer into memory that a parameter
	// shares with it before this function ran, so unseen code can write
	// parameter arrays, `mut` parameters, interfaces and reference targets
	// even without receiving them.
	for binding_name, binding in state.bindings {
		exposed := if binding.value.typ == .reference {
			binding.value.target
		} else if binding.value.typ == .text && !g.unseen_builtin {
			// A pointer to any string's bytes, as kept from `s.str`, lets
			// unseen code write them; `builtin` is trusted not to.
			binding_name
		} else if binding_name in g.entry_bindings && (binding.value.typ == .array
			|| binding.is_mut || binding.value.interface_name != ''
			|| binding.value.record_name in g.interfaces) {
			binding_name
		} else {
			''
		}
		if exposed == '' || exposed !in state.bindings || exposed in changed { continue }
		g.check_local_effect(node)!
		changed << exposed
		target := state.bindings[exposed].value
		if target.typ in [.array, .text] && target.fixed_length < 0 {
			keep[exposed] = !g.escaped_header(exposed)
		}
	}
	// A string field of a struct local has bytes that unseen code can write
	// like those of a string local; its length stays.
	if !g.unseen_builtin {
		for binding_name, binding in state.bindings {
			if binding_name in changed || binding.value.typ != .record { continue }
			leaves := g.record_leaves(binding.value.record_name, '', 0).filter(it.field.typ == .text)
			if leaves.len == 0 { continue }
			g.check_local_effect(node)!
			mut fields := binding.value.fields.clone()
			for leaf in leaves {
				fields[leaf.key] = g.fresh_array(.unsigned8)
			}
			state.bindings[binding_name] = Binding{
				...binding
				value: Value{
					...binding.value
					fields: fields
				}
			}
		}
	}
	// An exposed header still needs fresh contents. Preserve only the length
	// of the assignment target without changing which aliases share a term.
	header_owner := if g.refreshes_memory { g.array_header_owner(node, state) } else { '' }
	mut done := map[string]bool{}
	for variable in changed {
		if done[variable] { continue }
		previous := state.bindings[variable] or { continue }
		fresh := if (keep[variable] || variable == header_owner) && previous.value.typ in [
			.array,
			.text,
		] {
			g.loop_sequence('${variable} after call', previous.value, false, mut state)
		} else {
			g.havoc_value(variable, previous.value, mut state)
		}
		// Copies share a buffer, but have independent headers. A call
		// that can resize one of them may also detach its buffer.
		mut sharing := [variable]
		if previous.value.typ == .array && previous.value.fixed_length < 0 {
			for other, binding in state.bindings {
				if other != variable && binding.value.typ == .array
					&& binding.value.term == previous.value.term {
					if (!keep[variable] || !keep[other]) && other in changed { continue }
					sharing << other
				}
			}
		}
		for name in sharing {
			before := state.bindings[name]
			// The refreshed value still shares its memory.
			if g.escaped_terms[before.value.term] { g.escaped_terms[fresh.term] = true }
			state.bindings[name] = Binding{
				is_mut:           before.is_mut
				array_alias_decl: before.array_alias_decl
				value:            Value{
					...before.value
					term: fresh.term
				}
			}
			done[name] = true
		}
		state.bindings[variable] = Binding{
			is_mut:           previous.is_mut
			value:            fresh
			array_alias_decl: previous.array_alias_decl
		}
	}
	// The callee can write a local that a string or an array view shares.
	if g.shares_locals { g.refresh_shared(node, mut state)! }
}

// carries_pointers reports whether a value can hold a pointer that the verifier
// does not model, such as an unmodeled struct field or array element.
fn (g &Generator) carries_pointers(value Value) bool {
	return match value.typ {
		.opaque, .reference { true }
		.array { value.element_type == .opaque }
		// An interface value points to the object that implements it.
		.record {
			value.record_name in g.interfaces || value.interface_name != ''
				|| g.record_carries_pointers(value.record_name, 0)
		}
		else { false }
	}
}

fn (g &Generator) record_carries_pointers(record string, depth int) bool {
	if depth > 8 || record !in g.structs { return true }
	for _, field in g.structs[record] {
		if field.typ == .opaque { return true }
		if field.typ == .record && g.record_carries_pointers(field.record_name, depth + 1) {
			return true
		}
	}
	return false
}

// call_effects applies, after a call to a checked function that can write
// memory it shares with its caller, the effects an abstract call would have
// on the caller's arguments. The arguments were already evaluated.
fn (mut g Generator) call_effects(node &flat.Node, argument_ids []flat.NodeId, mut state State) ! {
	mut changed := []string{}
	mut keep_length := map[string]bool{}
	mut receives_opaque := false
	mut writes_references := false
	for id in argument_ids {
		argument := g.a.node(id)
		if _ := g.forwarded_opaque(id, state) {
			receives_opaque = true
			continue
		}
		if argument.kind == .ident && argument.children_count == 0 {
			binding := state.bindings[argument.value] or { continue }
			match binding.value.typ {
				.opaque {
					receives_opaque = true
				}
				.reference {
					if binding.value.target !in changed { changed << binding.value.target }
					writes_references = true
				}
				.array {
					if binding.value.fixed_length < 0 {
						g.escaped[argument.value] = true
						if argument.value !in changed { changed << argument.value }
						keep_length[argument.value] = true
					}
				}
				else {}
			}
			if g.carries_pointers(binding.value) { receives_opaque = true }
			continue
		}
		if argument.kind == .prefix && argument.op == .amp && argument.children_count == 1 {
			root := g.address_root(g.a.child(argument, 0)) or { continue }
			g.escaped[root] = true
			if root !in changed { changed << root }
			if g.a.child_node(argument, 0).kind == .index {
				keep_length[root] = true
			} else {
				g.escaped_headers[root] = true
			}
		}
	}
	g.havoc_written(node, changed, keep_length, receives_opaque, writes_references, mut state)!
}

// array_order_method translates the builtin array methods that reorder the
// elements, which V implements in the compiler: `sort`, `sort_with_compare`
// and `reverse_in_place` give a mutable local array fresh contents of the same
// length, and `sorted` and `reverse` return such a fresh array. A comparison
// that can call code, such as `a.name() < b.name()` or an `<` overload of the
// elements, runs like an abstract call.
fn (mut g Generator) array_order_method(node &flat.Node, receiver &flat.Node, value Value, method string, mut state State) !Value {
	argument_ids := g.a.children_of(node)[1..]
	// A comparator must be a named function: a closure can capture and write
	// locals, and a call could build one with effects.
	for argument in argument_ids {
		if g.contains_closure(argument) || (method.ends_with('with_compare')
			&& g.a.node(argument).kind != .ident) {
			if g.in_contract || g.constant_stack.len > 0 {
				return g.failure(node, 'sorting with a closure or computed comparator is unsupported')
			}
			g.forget_value(argument, mut state)!
			continue
		}
		if method.ends_with('with_compare') && g.a.node(argument).value in state.bindings {
			return g.failure(node, 'sorting with a comparator variable is unsupported')
		}
	}
	if argument_ids.any(g.contains_call(it)) || value.element_type == .opaque
		|| method.ends_with('with_compare') {
		g.unseen_effect(node, value.element_type == .opaque || method.ends_with('with_compare'), mut
			state)!
	}
	if method in ['sorted', 'sorted_with_compare', 'reverse'] {
		return g.loop_sequence('${g.source_text(node)}', value, false, mut state)
	}
	if receiver.kind != .ident || receiver.children_count != 0 {
		return g.failure(node, 'sorting requires a mutable local array')
	}
	binding := state.bindings[receiver.value] or {
		return g.failure(node, 'sorting requires a mutable local array')
	}
	if !binding.is_mut || binding.value.typ != .array || binding.value.fixed_length >= 0 {
		return g.failure(node, 'sorting requires a mutable local array')
	}
	g.check_local_effect(node)!
	g.havoc_written(node, [receiver.value], {
		receiver.value: true
	}, false, false, mut state)!
	return Value{
		typ: .void
	}
}

// contains_closure reports whether an expression contains a function literal.
fn (g &Generator) contains_closure(id flat.NodeId) bool {
	if int(id) < 0 || int(id) >= g.a.nodes.len { return false }
	node := g.a.node(id)
	if node.kind in [.fn_literal, .lambda_expr] { return true }
	return g.a.children_of(node).any(g.contains_closure(it))
}

// trusts_strings reports whether an abstract call is a method of `builtin`,
// such as `string.contains`, which is trusted not to write string bytes.
// Free functions such as `vmemcpy` and C prototypes write raw memory.
fn trusts_strings(name string, signature Signature) bool {
	return signature.module_name == 'builtin' && name.contains('.') && !name.starts_with('C.')
}

// Printing a built-in array length converts a copied int. Other arguments
// can invoke a user-defined str method with access to the caller's memory.
fn (g &Generator) is_array_length_argument(id flat.NodeId, state State) bool {
	arg := g.a.node(id)
	if arg.kind != .selector || arg.value != 'len' || arg.children_count != 1 || arg.is_mut {
		return false
	}
	owner := g.a.child_node(arg, 0)
	if owner.kind != .ident || owner.children_count != 0 { return false }
	binding := state.bindings[owner.value] or { return false }
	return binding.value.typ == .array
}

// copies_receiver reports whether an abstract call is a method of `builtin`
// whose string result is always in a new buffer, which no argument shares.
fn copies_receiver(name string, signature Signature) bool {
	return signature.module_name == 'builtin' && name in ['[]string.join', '[]string.join_lines',
		'[]u8.bytestr', '[]u8.hex', '[]rune.string']
}

// declared_generics lists the type parameters of a function: its own and,
// for a method of a generic struct such as `fn (l List[T]) get() T`, the
// names inside the receiver type's brackets.
fn declared_generics(a &flat.FlatAst, node &flat.Node) []string {
	mut names := node.generic_params().clone()
	for child_id in a.children_of(node) {
		child := a.node(child_id)
		if child.kind != .param || child.op != .dot { continue }
		text := child.typ_text().trim_left('&')
		if !text.contains('[') { break }
		for arg in split_type_arguments(text.all_after('[').all_before_last(']')) {
			for name in type_names(arg) {
				if name !in names { names << name }
			}
		}
		break
	}
	return names
}

// unmodeled_order_method translates `keys.sort()` and similar methods of an unmodeled
// array. The comparison of two elements can run code.
fn (mut g Generator) unmodeled_order_method(node &flat.Node, value Value, method string, mut state State) !Value {
	g.check_local_effect(node)!
	for argument in g.a.children_of(node)[1..] {
		if method.ends_with('_with_compare') {
			g.forget_value(argument, mut state)!
		} else if !g.is_plain_comparison(argument) {
			return g.failure(node, 'unsupported comparison in `${method}`')
		}
	}
	g.unseen_effect(node, true, mut state)!
	return if method in ['sort', 'sort_with_compare', 'reverse_in_place'] {
		Value{ typ: .void }
	} else {
		Value{ ...value, pointer: false, pointee: '' }
	}
}

// is_plain_comparison reports whether an expression such as `a.name < b.name` has
// nothing to check.
fn (g &Generator) is_plain_comparison(id flat.NodeId) bool {
	node := g.a.node(id)
	return match node.kind {
		.ident { true }
		.selector, .paren { node.children_count == 1 && g.is_plain_comparison(g.a.child(node, 0)) }
		.infix {
			node.op in [.lt, .gt, .le, .ge, .eq, .ne, .logical_and, .logical_or]
				&& g.a.children_of(node).all(g.is_plain_comparison(it))
		}
		else { false }
	}
}

// conditional_call translates a call of an `@[if flag ?]` function, which some builds
// leave out with its arguments. Whether this build does is not known.
fn (mut g Generator) conditional_call(node &flat.Node, target string, arguments []flat.NodeId, returns bool, mut state State) !Value {
	if returns || !g.can_abstract(target) || g.signatures[target].result !in ['', 'void'] {
		return g.failure(node, 'unsupported call of a function with an `if` attribute')
	}
	// The arguments of a call that the build leaves out are not evaluated either.
	called := g.fresh_scalar('the build calls ${target}', .boolean).term
	mut yes := State{
		bindings: state.bindings.clone()
		path:     g.path_and(state.path, called)
	}
	result := g.abstract_call(node, target, arguments, mut yes)!
	no := State{
		bindings: state.bindings.clone()
		path:     g.path_and(state.path, negate(called))
	}
	g.merge_states(node, called, yes, no, mut state)!
	return result
}

// operator_symbol names the overload that implements an operator.
fn operator_symbol(op flat.Op) string {
	return match op {
		.plus { '+' }
		.minus { '-' }
		.mul { '*' }
		.div { '/' }
		.mod { '%' }
		.eq, .ne { '==' }
		.lt, .gt, .le, .ge { '<' }
		else { '' }
	}
}
