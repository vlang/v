module verify

import v.flat

// reinterpretation recognizes `*unsafe { &T(&x) }` for a local scalar `x` and
// a scalar `T` of the same width, which reads the bytes of `x` as a `T`. This
// is the only supported unsafe form. The model trusts the C compiler to keep
// the bytes of this same-size pointer reinterpretation of a local, which ISO C
// strict aliasing does not guarantee.
fn (g &Generator) reinterpretation(node &flat.Node, state State) ?(string, Scalar) {
	if node.kind != .prefix || node.op != .mul || node.children_count != 1 {
		return none
	}
	block := g.a.child_node(node, 0)
	if block.kind != .block || block.value != 'unsafe' || block.children_count != 1 {
		return none
	}
	statement := g.a.child_node(block, 0)
	if statement.kind != .expr_stmt || statement.children_count != 1 {
		return none
	}
	cast := g.a.child_node(statement, 0)
	pointer := cast.value_text()
	if cast.kind != .cast_expr || cast.children_count != 1 || !pointer.starts_with('&') {
		return none
	}
	address := g.a.child_node(cast, 0)
	if address.kind != .prefix || address.op != .amp || address.children_count != 1 {
		return none
	}
	source := g.a.child_node(address, 0)
	if source.kind != .ident || source.children_count != 0 || source.value !in state.bindings {
		return none
	}
	target := g.scalar(cast, pointer[1..]) or { return none }
	return source.value, target
}

fn (mut g Generator) bit_cast(node &flat.Node, name string, target Scalar, mut state State) !Value {
	binding := state.bindings[name] or { return g.failure(node, 'unknown variable `${name}`') }
	value := g.stored_value(binding.value)
	source := value.typ
	if !(source.is_integer() || source.is_float()) || !(target.is_integer() || target.is_float())
		|| g.width(source) != g.width(target) || source in [.integer, .native_unsigned, .size_integer]
		|| target in [.integer, .native_unsigned, .size_integer] {
		return g.failure(node, 'unsafe reinterpretation requires fixed-width scalars of equal size')
	}
	if source.is_float() == target.is_float() {
		return Value{
			term: value.term
			typ:  target
		}
	}
	if target.is_float() {
		g.uses_floats = true
		return g.define('((_ to_fp ${target.fp_format()}) ${value.term})', target)
	}
	// Each non-NaN value has exactly one encoding. SMT-LIB equality identifies
	// NaNs, so a NaN may have any NaN payload and sign.
	bits := g.fresh_scalar('bits of ${name}', target)
	g.uses_floats = true
	state.path = g.path_and(state.path, '(= ((_ to_fp ${source.fp_format()}) ${bits.term}) ${value.term})')
	return bits
}
