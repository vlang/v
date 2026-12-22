module verify

import v.flat

// callee_id returns what a call names. The method of `x.method[T](y)` is below
// the index that lists the type arguments; such a call only uses the signature
// of the method, whose type parameters are unmodeled.
fn (g &Generator) callee_id(call &flat.Node) flat.NodeId {
	id := g.a.child(call, 0)
	callee := g.a.node(id)
	if callee.kind == .index && callee.children_count >= 2 && callee.op == .none
		&& callee.value == '' && g.a.child_node(callee, 0).kind == .selector {
		return g.a.child(callee, 0)
	}
	return id
}

// The flat parser represents f[T](x) as a call whose target is an index.
// A declared template with a builtin scalar type argument is specialized.
// Any other explicit instantiation of a known function returns `Scalar.void`
// and is translated as an abstract call through its generic signature.
fn (g &Generator) generic_target(index &flat.Node) !(string, Scalar) {
	if index.children_count < 2 || index.op != .none || index.value != '' {
		return g.failure(index, 'expected an explicit type argument')
	}
	base := g.a.child_node(index, 0)
	if base.kind != .ident || base.children_count != 0
		|| (base.value !in g.functions && base.value !in g.signatures) {
		return g.failure(index, 'unsupported generic call target')
	}
	if g.functions[base.value].template_name != '' {
		if typ := g.scalar_type_argument(index) {
			return base.value, typ
		}
	}
	return base.value, Scalar.void
}

// scalar_type_argument returns the single builtin scalar type argument of
// `f[T]`, if it is one.
fn (g &Generator) scalar_type_argument(index &flat.Node) ?Scalar {
	if index.children_count != 2 { return none }
	arg := g.a.child_node(index, 1)
	if arg.kind != .ident || arg.children_count != 0 { return none }
	typ := g.scalar(arg, arg.value_text()) or { return none }
	if typ != .boolean && !typ.is_integer() && !typ.is_float() { return none }
	return typ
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
	if types.len == 0 || g.template_is_opaque(function.name) {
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

// template_is_opaque reports whether a template must be checked with its type
// parameter unmodeled: some use can instantiate a type other than the checked
// scalar specializations, or it is public in a library module verified on its
// own, whose importers are not part of the program.
fn (mut g Generator) template_is_opaque(name string) bool {
	function := g.functions[name] or { return true }
	declared := g.declared_module(function.file)
	if g.a.node(function.node).op == .arrow && declared !in ['', 'main']
		&& declared != g.modules[function.file] {
		return true
	}
	return g.has_inferred_call(name)
}

// declared_module returns the module that a source file declares, which is
// `main` for a module verified on its own. The module clause comes before any
// declaration, after comments and attributes.
fn (g &Generator) declared_module(file string) string {
	for raw_line in (g.sources[file] or { return g.modules[file] }).split_into_lines() {
		line := raw_line.trim_space()
		if line == '' || line.starts_with('//') || line.starts_with('@[') { continue }
		if line.starts_with('module ') { return line.all_after('module ').trim_space() }
		break
	}
	return g.modules[file]
}

// has_inferred_call reports whether the program calls the template `name`
// without an explicit type argument, as `same(x)` or `mod.same(x)`.
fn (mut g Generator) has_inferred_call(name string) bool {
	if g.inferred_calls.len == 0 {
		g.inferred_calls['\0'] = true
		// `same[int]` names a checked specialization; any other use of a
		// template, such as `same(x)`, `same[Point]` or the function value
		// `same` or `same[Point]`, can instantiate another type.
		mut bases := map[int]bool{}
		for node in g.a.nodes {
			if node.kind != .index || node.children_count < 2 { continue }
			base_id := g.a.child(&node, 0)
			bases[int(base_id)] = true
			if _ := g.scalar_type_argument(&node) {
				continue
			}
			g.inferred_calls[g.a.node(base_id).value.all_after_last('.')] = true
		}
		for index, node in g.a.nodes {
			if node.kind in [.ident, .selector] && index !in bases {
				g.inferred_calls[node.value.all_after_last('.')] = true
			}
		}
	}
	return g.inferred_calls[name.all_after_last('.')]
}
