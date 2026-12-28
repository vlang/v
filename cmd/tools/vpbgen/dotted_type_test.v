module main

fn test_dotted_field_type_resolves_inside_declaring_message() {
	file := parse_text('nested.proto', 'syntax = "proto3";
message Outer {
	message Inner { enum Kind { NONE = 0; } }
	Inner.Kind kind = 1;
}')!
	res := resolve_files([file], 'demo')!
	assert res.errors.len == 0, res.errors.str()
	outer := res.messages.filter(it.qualified == 'Outer')[0]
	assert outer.fields[0].kind == .enum
	assert outer.fields[0].v_type == 'Kind'
}

fn test_relative_dotted_type_prefers_local_scope_and_absolute_uses_root() {
	mut idx := new_index()
	idx.messages['Outer'] = true
	idx.enums['Outer.Inner.Kind'] = true
	idx.enums['Inner.Kind'] = true
	assert resolve_type_name(idx, 'Outer', 'Inner.Kind') or { '' } == 'Outer.Inner.Kind'
	assert resolve_type_name(idx, 'Outer', '.Inner.Kind') or { '' } == 'Inner.Kind'
}
