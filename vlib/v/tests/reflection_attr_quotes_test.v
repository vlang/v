import v.reflection as r

struct MyParams {
	p_fpga_ver string @[long: fp_ver; name: 'FPGA Version'; xdoc: 'String to use as simulated FPGA version in Version responses. Must be in the form "a.bb.cccc"']
	p_cm_ver   string @[long: cm_ver; name: 'CM Version'; xdoc: 'String to use as simulated CM version in Version responses. Must be in the form "a.bb.cccc"']
}

fn test_main() {
	a := MyParams{}
	t := r.type_of(a)
	if t.sym.info is r.Struct {
		assert t.sym.info.fields[0].attrs[2] == VAttribute{
			name:    'xdoc'
			has_arg: true
			arg:     'String to use as simulated FPGA version in Version responses. Must be in the form "a.bb.cccc"'
			kind:    .string
		}
	} else {
		assert false
	}
}

struct QuotedField {
	value int @['key: value'; 'tag'; description: 'a: b'; 'a\x00:b']
}

fn test_quoted_field_attributes_match_comptime() {
	info := r.type_of(QuotedField{}).sym.info as r.Struct
	attrs := info.fields[0].attrs
	assert attrs[0].name == 'key: value'
	assert !attrs[0].has_arg
	assert attrs[0].kind == .string
	assert attrs[2].name == 'description'
	assert attrs[2].arg == 'a: b'
	assert attrs[3].name == 'a\x00:b'
	$for field in QuotedField.fields {
		assert attrs == field.attributes
	}
}
