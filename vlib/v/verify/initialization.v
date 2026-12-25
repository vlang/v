module verify

import v.flat

// InitWalk follows the code that the constant initializers of one module can run.
struct InitWalk {
	module_name string
mut:
	// 1 for a function reached by direct calls only, 2 for the others.
	reached map[int]int
	// A struct literal or an unseen call can run the default of a field.
	uses_defaults bool
	// Code of other modules runs, which can call methods through an interface.
	leaves_module bool
}

// ModuleFunctions indexes the declarations of one module for an InitWalk.
struct ModuleFunctions {
mut:
	functions map[string][]flat.NodeId
	methods   map[string][]flat.NodeId
	constants []flat.NodeId
	defaults  []flat.NodeId
}

// collect_early_functions finds the functions that can run before the constants
// of their own module are initialized. V initializes a constant after those that its
// initializer reads, also through direct calls. It does not see a read behind a
// function value or an interface method, as `items` in
// `const first = apply(last)`, where `last` returns `items[2]`.
fn (mut g Generator) collect_early_functions() {
	for name, signature in g.signatures {
		short := short_function_name(name)
		if signature.module_name !in ['', 'builtin'] && signature.module_name !in g.method_modules[short] {
			g.method_modules[short] << signature.module_name
		}
	}
	mut modules := map[string]ModuleFunctions{}
	mut interface_methods := {
		'msg':  true
		'code': true
	}
	for index, node in g.a.nodes {
		if node.kind !in [.fn_decl, .const_decl, .struct_decl, .global_decl, .interface_decl] {
			continue
		}
		if node.kind == .interface_decl {
			for id in g.a.children_of(node) {
				interface_methods[short_function_name(g.a.node(id).value)] = true
			}
			continue
		}
		file, _ := g.node_source(&node)
		module_name := g.modules[file]
		mut own := modules[module_name] or { ModuleFunctions{} }
		id := flat.NodeId(index)
		if node.kind == .fn_decl {
			name := short_function_name(node.value)
			own.functions[name] << id
			if node.value.contains('.') { own.methods[name] << id }
		} else if node.kind == .const_decl {
			own.constants << id
		} else {
			own.defaults << id
		}
		modules[module_name] = own
	}
	for name, own in modules {
		if own.constants.len == 0 { continue }
		mut walk := InitWalk{ module_name: name }
		for id in own.constants { g.walk_initializer(id, own, interface_methods, false, mut walk) }
		if walk.uses_defaults {
			for id in own.defaults {
				g.walk_initializer(id, own, interface_methods, false, mut walk)
			}
		}
		if walk.leaves_module {
			for method, ids in own.methods {
				if !interface_methods[method] { continue }
				for id in ids { g.walk_function(id, own, interface_methods, true, mut walk) }
			}
		}
		for id, state in walk.reached {
			if state == 2 { g.early_functions[id] = true }
		}
	}
}

fn short_function_name(name string) string {
	return name.all_after_last('.').all_after_last(flat.static_type_method_name_marker)
}

fn (g &Generator) walk_function(id flat.NodeId, own ModuleFunctions, interface_methods map[string]bool, early bool, mut walk InitWalk) {
	state := if early { 2 } else { 1 }
	if walk.reached[int(id)] >= state { return }
	walk.reached[int(id)] = state
	for child in g.a.children_of(g.a.node(id)) {
		g.walk_initializer(child, own, interface_methods, early, mut walk)
	}
}

// walk_initializer visits a node that can run during the initialization. Names are
// compared without their types, which finds more functions than can run.
fn (g &Generator) walk_initializer(id flat.NodeId, own ModuleFunctions, interface_methods map[string]bool, early bool, mut walk InitWalk) {
	if int(id) < 0 || int(id) >= g.a.nodes.len { return }
	node := g.a.node(id)
	mut children := g.a.children_of(node)
	match node.kind {
		.fn_literal, .lambda_expr {
			for child in children {
				g.walk_initializer(child, own, interface_methods, true, mut walk)
			}
			return
		}
		.call {
			if children.len > 0 {
				mut callee := g.a.node(children[0])
				for callee.kind in [.index, .paren] && callee.children_count > 0 {
					callee = g.a.child_node(callee, 0)
				}
				if callee.kind in [.ident, .selector] {
					name := short_function_name(callee.value)
					targets := own.functions[name]
					if g.can_call_back(node, callee, walk.module_name) { walk.leaves_module = true }
					indirect := callee.kind == .selector && interface_methods[name]
					for target in targets {
						g.walk_function(target, own, interface_methods, early || indirect, mut walk)
					}
					if callee.kind == .selector && callee.children_count > 0 {
						g.walk_initializer(g.a.child(callee, 0), own, interface_methods, early, mut
							walk)
					}
					children = children[1..].clone()
				}
			}
		}
		.ident, .selector {
			// A function that is named without a call can run at any time.
			name := short_function_name(node.value)
			for target in own.functions[name] {
				g.walk_function(target, own, interface_methods, true, mut walk)
			}
		}
		.struct_init, .array_init, .map_init {
			walk.uses_defaults = true
		}
		else {}
	}
	for child in children { g.walk_initializer(child, own, interface_methods, early, mut walk) }
}

// can_call_back reports whether a call runs code of another module that receives a
// value, whose methods it can call through an interface. Builtin functions call
// only the methods of errors this way.
fn (g &Generator) can_call_back(call &flat.Node, callee &flat.Node, module_name string) bool {
	if callee.kind != .selector || callee.children_count != 1 { return false }
	mut values := g.a.children_of(call)[1..].clone()
	owner := g.a.child_node(callee, 0)
	file, _ := g.node_source(call)
	if owner.kind != .ident || owner.value !in g.file_imports[file] {
		values << g.a.child(callee, 0)
		if !g.method_modules[callee.value].any(it != module_name) { return false }
	}
	return !values.all(g.is_static_constant(it, map[string]flat.NodeId{}, 0))
}

// is_static_constant reports whether C gives a constant its value without running
// code: a literal, or arithmetic and casts of such constants.
fn (g &Generator) is_static_constant(id flat.NodeId, scope map[string]flat.NodeId, depth int) bool {
	if int(id) < 0 || int(id) >= g.a.nodes.len || depth > 32 { return false }
	node := g.a.node(id)
	return match node.kind {
		.int_literal, .float_literal, .bool_literal, .char_literal, .sizeof_expr {
			true
		}
		.string_literal {
			depth == 0
		}
		.paren, .prefix, .infix, .cast_expr {
			node.children_count > 0
				&& g.a.children_of(node).all(g.is_static_constant(it, scope, depth + 1))
		}
		.ident {
			other := scope[node.value] or {
				return node.value.starts_with('min_') || node.value.starts_with('max_')
			}
			g.is_static_constant(other, scope, depth + 1)
		}
		else {
			false
		}
	}
}

// initialized_value returns the value of a constant, or any value of its type for a
// read that can run before the constant has its value.
fn (mut g Generator) initialized_value(node &flat.Node, name string, value Value, id flat.NodeId, scope map[string]flat.NodeId) !Value {
	if !g.early_functions[int(g.current_node)] || g.is_static_constant(id, scope, 0) {
		return value
	}
	// Nothing is known about the value of an unmodeled constant or of a call.
	if value.typ == .opaque || g.is_called_constant(id) { return value }
	own_file, _ := g.node_source(g.a.node(g.current_node))
	file, _ := g.node_source(g.a.node(id))
	if g.modules[own_file] != g.modules[file] { return value }
	// The initializer of the constant itself was just evaluated.
	outside := g.constant_stack.len == 0
		|| (g.constant_stack.len == 1 && g.constant_stack[0] == int(id).str())
	if !g.in_contract && outside && !g.validating_defer {
		if value.typ.is_integer() || value.typ.is_float() || value.typ == .boolean {
			return Value{
				...g.fresh_scalar(name, value.typ)
				enum_name:  value.enum_name
				alias_name: value.alias_name
			}
		}
		if value.typ == .text { return g.fresh_text(name) }
		if value.typ == .record && value.interface_name == ''
			&& value.record_name !in g.interfaces && !g.has_invariant(value.record_name) {
			return g.symbolic_record(value.record_name, name)
		}
		if value.typ in [.array, .dictionary] { return Value{ typ: .opaque } }
	}
	return g.failure(node, 'this function can read `${name}` before it is initialized')
}

// is_called_constant reports whether `called_constant` gave the value of a constant.
fn (g &Generator) is_called_constant(id flat.NodeId) bool {
	mut call := g.a.node(g.unwrap_value(id))
	if call.kind == .or_expr && call.children_count > 0 {
		call = g.a.node(g.unwrap_value(g.a.child(call, 0)))
	}
	if call.kind != .call || call.children_count == 0 { return false }
	return !scalar_cast_name(g.a.child_node(call, 0).value)
}
