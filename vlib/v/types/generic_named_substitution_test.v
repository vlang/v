module types

import v.flat

fn test_named_receiver_substitution_preserves_method_type_parameters() {
	a := flat.FlatAst.new()
	tc := TypeChecker.new(&a)
	params := generic_param_ids(['S', 'V'])
	args := [flat.source_type_id('[]u8'), flat.source_type_string]
	for name in ['T', 'U', 'X'] {
		method_type := generic_placeholder_type(flat.source_type_id(name))
		substituted := tc.substitute_generic_type(method_type, args, params)
		assert substituted is Unknown
		if substituted is Unknown {
			assert substituted.placeholder == flat.source_type_id(name)
		}
	}
	assert tc.substitute_generic_type(generic_placeholder_type(params[0]), args, params).name() == '[]u8'
	assert tc.substitute_generic_type(generic_placeholder_type(params[1]), args, params).name() == 'string'
}

fn test_named_receiver_substitution_preserves_nested_method_parameters() {
	a := flat.FlatAst.new()
	tc := TypeChecker.new(&a)
	method_type := generic_placeholder_type(flat.source_type_id('T'))
	callback := Type(FnType{
		params:      [
			FnParam{
				typ: tc.intern_type_reference(method_type)
			},
		]
		return_type: tc.intern_type_reference(method_type)
	})
	result := tc.substitute_generic_type(callback, [flat.source_type_id('[]u8')],
		generic_param_ids(['S']))
	assert result is FnType
	if result is FnType {
		assert result.params[0].typ is Unknown
		assert result.return_type is Unknown
	}
}

fn test_unnamed_substitution_keeps_legacy_positional_type_parameters() {
	a := flat.FlatAst.new()
	tc := TypeChecker.new(&a)
	args := [flat.source_type_int, flat.source_type_string]
	assert tc.substitute_generic_type(generic_placeholder_type(flat.source_type_id('T')),
		args, []u32{}).name() == 'int'
	assert tc.substitute_generic_type(generic_placeholder_type(flat.source_type_id('U')),
		args, []u32{}).name() == 'string'
}
