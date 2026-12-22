module ssa

import v.parser
import v.pref
import v.types

fn test_explicit_native_struct_layout() {
	mut p := parser.Parser.new(pref.new_preferences())
	a := p.parse_text('layout.v', 'module main
@[aligned: 16; size: 32]
struct Record {
	tag u8 @[offset: 2]
	value u32 @[offset: 12]
	count u16
}
fn main() {}')
	assert p.diagnostics.len == 0, p.diagnostics.str()
	mut tc := types.TypeChecker.new(a)
	tc.collect(a)
	tc.annotate_types()
	assert tc.errors.len == 0, tc.errors.str()
	for arch in ['amd64', 'arm64'] {
		m := build_with_options(a, map[string]bool{}, tc,
			target: TargetData{ os: 'linux', arch: arch }
		)
		mut found := false
		for i, typ in m.type_store.types {
			if typ.field_names == ['tag', 'value', 'count'] {
				id := TypeID(i)
				assert m.type_size(id) == 32
				assert m.type_align(id) == 16
				assert m.struct_field_offset(id, 0) == 2
				assert m.struct_field_offset(id, 1) == 12
				assert m.struct_field_offset(id, 2) == 16
				found = true
			}
		}
		assert found, arch
	}
}
