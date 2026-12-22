module parser

import v.pref

fn test_packed_array_initializers_share_a_fixed_type() {
	mut p := Parser.new(pref.new_preferences())
	a := p.parse_text('packed.v', 'fn main() {
		_ = [8]u7{packed: true}
		_ = []u7{len: 8, packed: true}
		_ = []u7{packed: true, len: 8}
		_ = []u7{len: 8}
		_ = [8]u7{}
	}')
	assert p.diagnostics.len == 0, p.diagnostics.str()
	arrays := a.nodes.filter(it.kind == .array_init)
	assert arrays.len == 5
	for array in arrays[..3] {
		assert array.typ_text() == '[8]u7{packed: true}'
		assert array.typ == array.source_value_id()
		assert array.children_count == 0
	}
	assert arrays[3].typ_text() == '[]u7'
	assert arrays[4].typ_text() == '[8]u7'
}

fn test_packed_arrays_reject_invalid_lengths_and_fields() {
	for expr in ['[]u7{packed: true}', '[]u7{len: n, packed: true}', '[0]u7{packed: true}',
		'[8]string{packed: true}', '[]u7{len: 8, cap: 9, packed: true}', '[8]u7{packed: true, init: 1}',
		'[8]u7{packed: true, packed: true}', '[8]u7{packed: n}'] {
		mut p := Parser.new(pref.new_preferences())
		p.parse_text('invalid_packed.v', 'fn f(n int) { _ = ${expr} }')
		assert p.diagnostics.any(it.message.contains('packed')), expr
	}
}
