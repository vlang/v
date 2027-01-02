module verify

import v.flat

// has_wide_size reports whether an operand has the C type `size_t` where V has
// `u32`: V exposes `sizeof` as `u32`, while an uncast C `sizeof` produces `size_t`.
// Sums and products that fit into `u32` have the same value in both; a left shift,
// a negation or a complement does not. A cast, a call or an index ends the wide type.
fn (g &Generator) has_wide_size(id flat.NodeId) bool {
	return g.has_wide_size_in(id, 0)
}

fn (g &Generator) has_wide_size_in(id flat.NodeId, depth int) bool {
	if int(id) < 0 || int(id) >= g.a.nodes.len { return false }
	node := g.a.node(id)
	if node.kind == .sizeof_expr { return true }
	if node.kind in [.cast_expr, .call, .index] { return false }
	if node.kind in [.ident, .selector] {
		// A constant keeps the C type of its initializer. The name can also be the
		// one of a local or a field, which have the V type.
		for _, constants in g.module_constants {
			id_of := constants[node.value] or { continue }
			if int(id_of) >= 0 && int(id_of) < g.a.nodes.len && id_of != id && depth < 8
				&& g.has_wide_size_in(id_of, depth + 1) {
				return true
			}
		}
		return false
	}
	return g.a.children_of(node).any(g.has_wide_size_in(it, depth))
}

fn (mut g Generator) size_or_value(id flat.NodeId, mut state State) !Value {
	if int(id) < 0 || int(id) >= g.a.nodes.len { return g.expression(id, mut state) }
	node := g.a.node(id)
	if node.kind != .sizeof_expr {
		return g.expression(id, mut state)
	}
	name := node.value_text()
	if (node.children_count != 0 || name in state.bindings) && !g.in_contract
		&& g.constant_stack.len == 0 {
		// The size of what the operand names, which is not evaluated.
		return g.fresh_scalar(g.source_text(node), .unsigned)
	}
	if node.children_count != 0 || name in state.bindings {
		return g.failure(node, 'sizeof requires a builtin scalar type')
	}
	// The size of a struct or other type is not modeled, but it fits in the
	// `u32` that V gives it.
	typ := g.scalar(node, name) or { return g.fresh_scalar(g.source_text(node), .unsigned) }
	if typ != .boolean && !typ.is_integer() && !typ.is_float() {
		return g.fresh_scalar(g.source_text(node), .unsigned)
	}
	size := if typ == .boolean { 1 } else { g.width(typ) / 8 }
	return Value{ typ: .unsigned, term: '(_ bv${size} 32)', typed_integer_constant: true }
}

// CBuiltin is a C function whose documented semantics the verifier models.
// Only these exact prototypes are trusted. No headers are read.
struct CBuiltin {
	param  string
	result string
}

const modeled_c_functions = {
	'abs':                  CBuiltin{'i32', 'i32'}
	'__builtin_clz':        CBuiltin{'u32', 'i32'}
	'__builtin_clzll':      CBuiltin{'u64', 'i32'}
	'__builtin_ctz':        CBuiltin{'u32', 'i32'}
	'__builtin_ctzll':      CBuiltin{'u64', 'i32'}
	'__builtin_popcount':   CBuiltin{'u32', 'i32'}
	'__builtin_popcountll': CBuiltin{'u64', 'i32'}
}

// standard_c_decls maps each trusted C builtin declaration to its C name.
// Count conditional declarations too, since a conflicting prototype may
// otherwise be hidden from the unconditional declaration table.
fn (g &Generator) standard_c_decls() map[int]string {
	mut decls := map[string]flat.NodeId{}
	mut duplicates := map[string]bool{}
	for i, node in g.a.nodes {
		if node.kind != .c_fn_decl { continue }
		name := node.value.all_after('C:')
		if name !in modeled_c_functions { continue }
		if name in decls { duplicates[name] = true }
		decls[name] = flat.NodeId(i)
	}
	mut result := map[int]string{}
	for name, decl in decls {
		if duplicates[name] { continue }
		if g.standard_c_decl(decl, name) { result[int(decl)] = name }
	}
	return result
}

fn (g &Generator) standard_c_decl(decl flat.NodeId, name string) bool {
	builtin := modeled_c_functions[name] or { return false }
	node := g.a.node(decl)
	file, source := g.node_source(node)
	// The non-formatter parser drops the interop prefix. Require its exact
	// spelling at the declaration rather than trusting a bare or JS name.
	offset := int(node.pos.offset)
	if node.value == name && (offset < 2 || offset > source.len || source[offset - 2..offset] != 'C.') {
		return false
	}
	if node.typ_text() != builtin.result || node.is_mut
		|| node.children_count != 1 || node.generic_params().len != 0 || node.op != .none
		|| !file.ends_with('.c.v') {
		return false
	}
	param := g.a.child_node(node, 0)
	return param.kind == .param && param.typ_text() == builtin.param && !param.is_mut
		&& param.op == .none && param.children_count == 0
}

// c_builtin_call returns the modeled C function named by a direct `C.name` callee.
fn (g &Generator) c_builtin_call(callee &flat.Node) ?string {
	if callee.kind != .selector || callee.value !in modeled_c_functions || callee.children_count != 1 {
		return none
	}
	owner := g.a.child_node(callee, 0)
	file, _ := g.node_source(callee)
	if owner.kind == .ident && owner.value == 'C' && owner.children_count == 0
		&& g.c_builtins[g.modules[file]][callee.value] {
		return callee.value
	}
	return none
}

fn (mut g Generator) c_builtin(node &flat.Node, name string, mut state State) !Value {
	builtin := modeled_c_functions[name] or { return g.failure(node, 'unknown C builtin') }
	if node.children_count != 2 || g.in_contract || g.constant_stack.len != 0 || 'C' in state.bindings {
		return g.failure(node, 'expected a direct C.${name} call with one ${builtin.param} argument')
	}
	arg := g.expression(g.a.child(node, 1), mut state)!
	param_type := g.scalar(node, builtin.param)!
	value := g.convert_value(node, arg, param_type, '')!
	x := value.term
	if name == 'abs' {
		in_range := '(not (= ${x} ${g.minimum_bits(.signed32)}))'
		g.safety(node, 'C.abs argument is not INT_MIN', in_range, mut state)
		state.path = g.path_and(state.path, in_range)
		negative := '(bvslt ${x} (_ bv0 32))'
		return g.define('(ite ${negative} (bvneg ${x}) ${x})', .signed32)
	}
	width := g.width(param_type)
	bit := fn [x] (i int) string {
		return '(= ((_ extract ${i} ${i}) ${x}) #b1)'
	}
	mut term := ''
	if name.starts_with('__builtin_popcount') {
		mut terms := []string{}
		for i in 0 .. width {
			terms << '((_ zero_extend 31) ((_ extract ${i} ${i}) ${x}))'
		}
		term = '(bvadd ${terms.join(' ')})'
	} else {
		// GCC and Clang leave the result undefined for a zero argument.
		nonzero := '(not (= ${x} (_ bv0 ${width})))'
		g.safety(node, 'C.${name} argument is nonzero', nonzero, mut state)
		state.path = g.path_and(state.path, nonzero)
		term = '(_ bv${width} 32)'
		if name.starts_with('__builtin_clz') {
			// The most significant set bit decides the count.
			for i in 0 .. width {
				term = '(ite ${bit(i)} (_ bv${width - 1 - i} 32) ${term})'
			}
		} else {
			for i := width - 1; i >= 0; i-- {
				term = '(ite ${bit(i)} (_ bv${i} 32) ${term})'
			}
		}
	}
	return g.define(term, .signed32)
}
