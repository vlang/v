module verify

import v.flat

// The flat parser represents f[T](x) as a call whose target is an index.
// Resolve only a direct reference to a declared template and a builtin type.
fn (g &Generator) generic_target(index &flat.Node) !(string, Scalar) {
	if index.children_count != 2 || index.op != .none || index.value != '' {
		return g.failure(index, 'expected one explicit type argument')
	}
	base := g.a.child_node(index, 0)
	arg := g.a.child_node(index, 1)
	if base.kind != .ident || base.children_count != 0 || g.functions[base.value].template_name == ''
		|| arg.kind != .ident || arg.children_count != 0 {
		return g.failure(index, 'unsupported generic call target')
	}
	typ := g.scalar(arg, arg.value_text())!
	if typ != .boolean && !typ.is_integer() && !typ.is_float() {
		return g.failure(arg, 'generic type argument must be scalar')
	}
	return base.value, typ
}

fn (function Function) specialize(typ Scalar) Function {
	mut params := []Parameter{}
	for param in function.parameters {
		params << if param.typ == .type_parameter { Parameter{ ...param, typ: typ } } else { param }
	}
	return Function{
		...function
		parameters:  params
		result_type: if function.result_type == .type_parameter {
			typ
		} else {
			function.result_type
		}
	}
}

// Only calls from the selected dependency closure request specializations.
// Resolve calls first, since imported files can also contain unused functions.
fn (mut g Generator) collect_generic_types() {
	g.generic_types = map[string][]Scalar{}
	for name in g.order {
		for target, types in g.functions[name].generic_calls {
			for typ in types {
				if typ !in g.generic_types[target] { g.generic_types[target] << typ }
			}
		}
	}
}

// Check the entire input domain of each requested specialization. All checks
// share the declaration's dependency key so one failure blocks its callers.
fn (mut g Generator) function(function Function) ! {
	if function.template_name == '' {
		g.current_writes_shared = false
		g.current_calls_unseen = false
		g.check_body(function)!
		g.writes_shared[function.name] = g.current_writes_shared
		g.calls_unseen[function.name] = g.current_calls_unseen
		g.escapes[function.name] = g.escaped.len > 0 || g.escaped_terms.len > 0
		return
	}
	types := g.generic_types[function.name]
	// A proof for the explicit scalar instantiations says nothing about an
	// inferred call such as `same(math.nan())`, so such templates are checked
	// with the type parameter unmodeled instead.
	if types.len == 0 || g.has_inferred_call(function.name) {
		// Without scalar instantiations, check the body once with the type
		// parameter unmodeled, which covers every instantiation.
		opaque := g.collect_function_mode(function.node, true) or {
			return g.failure(g.a.node(function.node), 'generic function has no explicit scalar instantiations')
		}
		g.function(Function{
			...opaque
			name: function.name
			file: function.file
		})!
		return
	}
	mut writes := false
	mut unseen := false
	mut escapes := false
	for typ in types {
		g.current_writes_shared = false
		g.current_calls_unseen = false
		// The body spells the type parameter, which must not name a type of
		// the same name.
		g.check_body(Function{
			...function.specialize(typ)
			generic_names: [function.template_name]
		})!
		writes = writes || g.current_writes_shared
		unseen = unseen || g.current_calls_unseen
		escapes = escapes || g.escaped.len > 0 || g.escaped_terms.len > 0
	}
	g.writes_shared[function.name] = writes
	g.calls_unseen[function.name] = unseen
	g.escapes[function.name] = escapes
}

// has_inferred_call reports whether the program calls the template `name`
// without an explicit type argument, as `same(x)` or `mod.same(x)`.
fn (mut g Generator) has_inferred_call(name string) bool {
	if g.inferred_calls.len == 0 {
		g.inferred_calls['\0'] = true
		for node in g.a.nodes {
			if node.kind != .call || node.children_count == 0 { continue }
			callee := g.a.node(g.a.children_of(node)[0])
			if callee.kind in [.ident, .selector] { g.inferred_calls[callee.value] = true }
		}
	}
	return g.inferred_calls[name.all_after_last('.')]
}
