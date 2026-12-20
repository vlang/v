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
	if types.len == 0 {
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
		g.check_body(function.specialize(typ))!
		writes = writes || g.current_writes_shared
		unseen = unseen || g.current_calls_unseen
		escapes = escapes || g.escaped.len > 0 || g.escaped_terms.len > 0
	}
	g.writes_shared[function.name] = writes
	g.calls_unseen[function.name] = unseen
	g.escapes[function.name] = escapes
}
