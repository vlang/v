module c

import os
import v.flat
import v.parser
import v.pref
import v.types

fn test_negated_wide_literals_remain_signed_through_parentheses() {
	for spelling in ['2147483648', '3_000_000_000', '0x80000000', '0o20000000000'] {
		for depth in 0 .. 3 {
			mut a := flat.FlatAst.new()
			mut child := a.add_val(.int_literal, spelling)
			for _ in 0 .. depth {
				start := a.begin_children()
				a.add_child(child)
				child = a.add_node(flat.Node{ kind: .paren, children_start: start, children_count: 1 })
			}
			start := a.begin_children()
			a.add_child(child)
			prefix := a.add_node(flat.Node{ kind: .prefix, op: .minus, children_start: start, children_count: 1 })
			mut tc := types.TypeChecker.new(&a)
			mut g := FlatGen.new()
			g.a = &a
			g.tc = &tc
			g.gen_prefix_op_operand(.minus, child)
			expected := '-' + numeric_literal_c_text(&a.nodes[0]) + 'LL'
			assert g.sb.str() == expected
			assert g.const_expr_to_string(prefix, []) == expected
		}
	}
}

fn test_wide_literal_suffix_respects_signed_range() {
	for spelling in ['0', '2147483647', '9223372036854775808', '18446744073709551616'] {
		assert !types.int_literal_needs_long_long_suffix(spelling)
	}
	for spelling in ['2147483648', '3_000_000_000', '0x80000000', '0o20000000000', '9223372036854775807'] {
		assert types.int_literal_needs_long_long_suffix(spelling)
	}
	// V reads a leading 0 with no x, o or b after it as decimal, so these are above INT_MAX (C would
	// read the first as octal 2147483647, and refuses the second).
	for spelling in ['017777777777', '02147483648'] {
		assert types.int_literal_needs_long_long_suffix(spelling), spelling
	}
}

fn test_decimal_literals_above_the_signed_range_are_spelled_unsigned() {
	for spelling in ['9223372036854775809', '10000000000000000000', '18446744073709551615',
		'18_446_744_073_709_551_615'] {
		node := flat.Node{ kind: .int_literal, value: spelling }
		assert numeric_literal_c_text(&node) == spelling.replace('_', '') + 'ULL'
	}
	// 2^63 is min_i64's negated operand; hex and octal are unsigned in C by the standard
	for spelling in ['9223372036854775808', '9223372036854775807', '1000000000', '0xFFFFFFFFFFFFFFFF',
		'0o1777777777777777777777'] {
		node := flat.Node{ kind: .int_literal, value: spelling }
		assert !numeric_literal_c_text(&node).ends_with('ULL'), spelling
	}
}

// negated_c_text parses `source`, checks it, and returns the C the backend writes for each unary
// minus in it, keyed by the source text of its operand.
fn negated_c_text(source string) map[string]string {
	path := os.join_path(os.vtmp_dir(), 'negative_literal_c_${os.getpid()}.v')
	defer { os.rm(path) or {} }
	os.write_file(path, source) or { panic(err) }
	mut p := parser.Parser.new(pref.new_preferences())
	mut a := p.parse_file(path)
	assert p.diagnostics.len == 0, p.diagnostics.str()
	mut tc := types.TypeChecker.new(a)
	tc.collect(a)
	tc.annotate_types()
	mut written := map[string]string{}
	for node in a.nodes {
		if node.kind != .prefix || node.op != .minus || node.children_count != 1 {
			continue
		}
		operand := a.child(&node, 0)
		mut g := FlatGen.new()
		g.a = a
		g.tc = &tc
		g.gen_prefix_op_operand(.minus, operand)
		written[tc.source_text_for_node(operand)] = g.sb.str()
	}
	return written
}

const negated_source = 'module main
fn main() {
	println(i64(-0x8000_0000))
	println(i64(-(0x8000_0000)))
	println(i64(-2147483648))
}
'

// In a translated file a nondecimal literal up to 0xffff_ffff is an `unsigned int`, so its
// negation gets no `LL` and wraps at 32 bits as in C: `i64(-0x8000_0000)` prints 2147483648 there
// and -2147483648 elsewhere. A decimal literal keeps its `LL`.
fn test_a_translated_unsigned_literal_is_negated_without_ll() {
	plain := negated_c_text(negated_source)
	assert plain['0x8000_0000'] or { '' } == '-0x80000000LL', plain.str()
	assert plain['(0x8000_0000)'] or { '' } == '-0x80000000LL', plain.str()
	translated := negated_c_text('@[translated]\n' + negated_source)
	assert !(translated['0x8000_0000'] or { 'LL' }).ends_with('LL'), translated.str()
	assert !(translated['(0x8000_0000)'] or { 'LL' }).ends_with('LL'), translated.str()
	assert translated['2147483648'] or { '' } == '-2147483648LL', translated.str()
}
