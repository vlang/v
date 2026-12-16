module verify

import v.flat

// Field-only parameters can be checked against an arbitrary implementation.
// A method call additionally needs a statically known concrete receiver.
fn (mut g Generator) collect_interface(node &flat.Node, name string) ! {
	if node.generic_params().len != 0 || node.children_count == 0 || node.typ_text() != '' {
		return g.failure(node, 'expected a nonempty plain interface')
	}
	mut fields := map[string]StructField{}
	mut methods := map[string]Scalar{}
	for id in g.a.children_of(node) {
		member := g.a.node(id)
		if member.kind != .interface_field || member.is_mut || member.children_count != 0
			|| member.generic_params().len != 0 || member.flags != 0 || member.op !in [
			.none,
			.dot,
		]
			|| member.value in fields || member.value in methods {
			return g.failure(member, 'unsupported interface member')
		}
		typ := g.scalar(member, member.typ_text())!
		if !typ.is_integer() && typ != .boolean {
			return g.failure(member, 'expected an integer or Boolean interface member')
		}
		if member.op == .dot {
			methods[member.value] = typ
		} else {
			fields[member.value] = StructField{ typ: typ }
		}
	}
	g.structs[name] = fields
	g.interfaces[name] = methods
}

fn (g &Generator) check_interface(node &flat.Node, value Value, name string) ! {
	if value.typ != .record { return g.failure(node, 'interface requires a record') }
	for key, field in g.structs[name] {
		actual := g.structs[value.record_name][key] or {
			return g.failure(node, 'missing interface field `${key}`')
		}
		if actual.typ != field.typ {
			return g.failure(node, 'incompatible interface field `${key}`')
		}
	}
	for key, result in g.interfaces[name] {
		method := g.functions['${value.record_name}.${key}'] or {
			return g.failure(node, 'missing interface method `${key}`')
		}
		if method.parameters.len != 1 || method.parameters[0].record_name != value.record_name
			|| method.result_type != result {
			return g.failure(node, 'incompatible interface method `${key}`')
		}
	}
}

fn (mut g Generator) interface_cast(node &flat.Node, name string, mut state State) !Value {
	id := g.a.child(node, 0)
	source := g.a.node(id)
	if source.kind != .struct_init && (source.kind != .ident || state.bindings[source.value].is_mut) {
		return g.failure(node, 'expected a literal or immutable concrete receiver')
	}
	value := g.expression(id, mut state)!
	if value.interface_name != '' || value.record_name in g.interfaces {
		return g.failure(node, 'interface conversions require a concrete receiver')
	}
	g.check_interface(node, value, name)!
	return Value{ ...value, interface_name: name }
}
