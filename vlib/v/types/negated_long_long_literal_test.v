module types

import os
import v.flat
import v.parser
import v.pref

// long_long_operands parses `source`, checks it, and returns, for each unary minus in it, the
// source text of its operand and whether negated_long_long_literal finds a literal there.
// With `checker` false it passes no type checker, as a caller without one does.
fn long_long_operands(source string, checker bool) map[string]bool {
	return long_long_operands_with(source, checker, '')
}

// long_long_operands_with is long_long_operands, with `other` (when not empty) added to the
// checker's translated files as a file that is not the parsed one.
fn long_long_operands_with(source string, checker bool, other string) map[string]bool {
	path := os.join_path(os.vtmp_dir(), 'negated_long_long_${os.getpid()}.v')
	defer { os.rm(path) or {} }
	os.write_file(path, source) or { panic(err) }
	mut p := parser.Parser.new(pref.new_preferences())
	mut a := p.parse_file(path)
	assert p.diagnostics.len == 0, p.diagnostics.str()
	mut tc := TypeChecker.new(a)
	tc.collect(a)
	tc.annotate_types()
	if other != '' {
		tc.translated_files[other] = true
	}
	mut found := map[string]bool{}
	for node in a.nodes {
		if node.kind != .prefix || node.op != .minus || node.children_count != 1 {
			continue
		}
		operand := a.child(&node, 0)
		text := tc.source_text_for_node(operand)
		found[text] = is_long_long(a, if checker { &tc } else { unsafe { nil } }, operand)
	}
	return found
}

fn is_long_long(a &flat.FlatAst, tc &TypeChecker, id flat.NodeId) bool {
	negated_long_long_literal(a, tc, id) or { return false }
	return true
}

const long_long_source = 'module main
fn main() {
	x := u32(1)
	println(x + -0x8000_0000)
	println(x + -(0x8000_0000))
	println(x + -((2147483648)))
	println(x + -(+0x8000_0000))
	println(x + -0x7fff_ffff)
	println(x + -0X8000_0000)
	println(x + -0O20000000000)
	println(x + -0B1000_0000_0000_0000_0000_0000_0000_0000)
	println(x + -9223372036854775807)
	println(x + -9223372036854775808)
	println(x + -x)
}
'

// The C backend writes `LL` after a negated literal above 2147483647 and at most
// 9223372036854775807, looked through parentheses only, in every base and case of prefix.
fn test_a_wide_negated_literal_is_long_long() {
	for checker in [true, false] {
		found := long_long_operands(long_long_source, checker)
		for text in ['0x8000_0000', '(0x8000_0000)', '((2147483648))', '0X8000_0000', '0O20000000000',
			'0B1000_0000_0000_0000_0000_0000_0000_0000', '9223372036854775807'] {
			assert found[text] or { panic('${text} missing: ${found}') }, '${text}: ${found}'
		}
		for text in ['(+0x8000_0000)', '0x7fff_ffff', '9223372036854775808', 'x'] {
			assert !(found[text] or { panic('${text} missing: ${found}') }), '${text}: ${found}'
		}
	}
}

// In a translated file a nondecimal literal up to 0xffff_ffff is an `unsigned int` in C, and its
// negation wraps at 32 bits, so it gets no `LL`. A decimal one is a signed 64-bit type there.
// Without a type checker the file counts as not translated.
fn test_a_translated_unsigned_literal_is_not_long_long() {
	source := '@[translated]\n' + long_long_source
	found := long_long_operands(source, true)
	for text in ['0x8000_0000', '(0x8000_0000)', '0X8000_0000', '0O20000000000',
		'0B1000_0000_0000_0000_0000_0000_0000_0000'] {
		assert !(found[text] or { panic('${text} missing: ${found}') }), '${text}: ${found}'
	}
	for text in ['((2147483648))', '9223372036854775807'] {
		assert found[text] or { panic('${text} missing: ${found}') }, '${text}: ${found}'
	}
	unchecked := long_long_operands(source, false)
	assert unchecked['0x8000_0000'] or { false }, unchecked.str()
}

fn test_a_node_id_out_of_range_is_not_long_long() {
	a := flat.FlatAst.new()
	assert !is_long_long(&a, unsafe { nil }, flat.NodeId(5))
	assert !is_long_long(&a, unsafe { nil }, flat.NodeId(-1))
}

// Only the files the checker read as translated count: another translated file in the same
// build leaves this one's literals as they are.
fn test_another_translated_file_changes_nothing() {
	found := long_long_operands_with(long_long_source, true, 'other_translated.v')
	assert found['0x8000_0000'] or { false }, found.str()
	assert found['0O20000000000'] or { false }, found.str()
}
