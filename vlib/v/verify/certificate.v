module verify

import crypto.sha256
import v.flat
import v.parser
import v.pref

// bitwise_certificate reconstructs a canonical truth table directly from the
// two source expressions. Callers must type-check the same snapshot. No SMT
// translation, solver output or cached proof participates in this comparison.
pub fn bitwise_certificate(file string, source string, implementation string, reference string) !string {
	if implementation == reference || implementation == '' || reference == '' {
		return error('a certificate requires two distinct functions')
	}
	mut prefs := pref.new_preferences()
	prefs.preserve_comptime_conditionals = true
	prefs.preserve_fn_contracts = true
	preflight(file, source, prefs)!
	mut p := parser.Parser.new(prefs)
	a := p.parse_text(file, source)
	check_parse_diagnostics(p)!
	g := Generator{ a: a, file: file, source: source, word_bits: int(sizeof(int)) * 8 }
	mut functions := map[string]Function{}
	for raw in a.file_node_ids {
		for id in a.children_of(a.node(flat.NodeId(raw))) {
			node := a.node(id)
			if node.kind == .module_decl && node.value == 'main' { continue }
			if node.kind != .fn_decl || node.value !in [implementation, reference]
				|| node.value in functions {
				return g.failure(node, 'certificates require exactly two functions in module main')
			}
			f := g.collect_function(id)!
			if f.result_type !in [.unsigned, .unsigned64] || node.typ_text() != f.result_type.name()
				|| node.generic_params().len != 0 || f.parameters.len < 1 || f.parameters.len > 8
				|| f.requires.len != 0 || f.ensures.len != 0 || f.body.len != 1
				|| a.node(f.body[0]).kind != .return_stmt || a.node(f.body[0]).children_count != 1 {
				return g.failure(node, 'expected one bitwise return and one to eight u32 or u64 inputs')
			}
			for param in f.parameters {
				decl := a.node(param.node)
				if param.is_mut || param.name == '_' || param.typ != f.result_type
					|| decl.op != .none || decl.typ_text() != node.typ_text() {
					return g.failure(decl, 'certificate inputs must match the unsigned result type')
				}
			}
			functions[node.value] = f
		}
	}
	left := functions[implementation] or { return error('missing certificate implementation') }
	right := functions[reference] or { return error('missing certificate reference') }
	if left.parameters.len != right.parameters.len || left.result_type != right.result_type {
		return error('certificate signatures differ')
	}
	// At each bit position these operations use only the corresponding
	// operand bits. A row assigns every bit of an argument the same bit.
	// The rows therefore cover every input combination at every position,
	// including positions where a literal mask has a different bit.
	mask := if left.result_type == .unsigned { u64(0xffffffff) } else { ~u64(0) }
	mut rows := ['v-bitwise-v1', sha256.hexhash(source), '${implementation} ${reference}',
		'${left.result_type.name()} ${left.parameters.len}']
	for row in 0 .. (1 << left.parameters.len) {
		expected := g.certificate_row(right, row, mask)!
		actual := g.certificate_row(left, row, mask)!
		if actual != expected {
			return error('bitwise expressions differ on row ${row}')
		}
		rows << '${row} ${expected}'
	}
	return rows.join('\n') + '\n'
}

fn (g &Generator) certificate_row(f Function, row int, mask u64) !u64 {
	mut inputs := map[string]u64{}
	for i, param in f.parameters {
		inputs[param.name] = if (row & (1 << i)) != 0 { mask } else { u64(0) }
	}
	expr := g.a.child(g.a.node(f.body[0]), 0)
	return g.certificate_expr(expr, inputs, mask, 0)
}

fn (g &Generator) certificate_expr(id flat.NodeId, inputs map[string]u64, mask u64, depth int) !u64 {
	node := g.a.node(id)
	if depth > 64 { return g.failure(node, 'certificate expression is too deep') }
	if node.kind == .ident && node.children_count == 0 {
		return inputs[node.value] or { return g.failure(node, 'expected a certificate parameter') }
	}
	if node.kind == .int_literal {
		literal := g.integer_literal(node, false)!
		if literal.literal_integer < 0 || literal.literal_integer > 2147483647 {
			return g.failure(node, 'certificate masks must fit a nonnegative signed 32-bit integer')
		}
		return u64(literal.literal_integer)
	}
	if node.children_count == 1 && (node.kind == .paren || (node.kind == .prefix && node.op == .bit_not)) {
		value := g.certificate_expr(g.a.child(node, 0), inputs, mask, depth + 1)!
		return if node.kind == .paren { value } else { mask ^ value }
	}
	if node.kind != .infix || node.children_count != 2 || node.op !in [.amp, .pipe, .xor] {
		return g.failure(node, 'certificates only support &, |, ^ and ~ over inputs and masks')
	}
	x := g.certificate_expr(g.a.child(node, 0), inputs, mask, depth + 1)!
	y := g.certificate_expr(g.a.child(node, 1), inputs, mask, depth + 1)!
	return match node.op {
		.amp { x & y }
		.pipe { x | y }
		else { x ^ y }
	}
}
