module parser

import v.pref

fn test_bitfield_field_width_in_ast() {
	source := 'struct Flags {\n\ta u32 : 4\n\tb u8 : 3 = 2\n\tc bool : 1\n\td, e i16 : 5\n}'
	for is_fmt in [false, true] {
		mut prefs := pref.new_preferences()
		prefs.is_fmt = is_fmt
		mut p := Parser.new(prefs)
		a := p.parse_text('bitfield_flags.v', source)
		assert p.diagnostics.len == 0, '${p.diagnostics}'
		mut widths := map[string]u16{}
		for i in 0 .. a.nodes.len {
			node := a.nodes[i]
			if node.kind == .field_decl && node.value.len > 0 {
				widths[node.value] = node.bit_width()
			}
		}
		assert widths == {
			'a': u16(4)
			'b': 3
			'c': 1
			'd': 5
			'e': 5
		}, '${widths}'
	}
}
