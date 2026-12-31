module transform

import v.flat
import v.types

fn test_void_callback_type_argument_is_concrete() {
	mut a := flat.FlatAst.new()
	mut tc := types.TypeChecker.new(&a)
	t := new_transformer(mut a, &tc, map[string]bool{})
	assert !t.generic_args_have_placeholders([flat.source_type_void])
	assert !t.generic_args_have_placeholders([flat.source_type_int, flat.source_type_void])
	assert t.generic_args_have_placeholders([flat.source_type_void, flat.source_type_id('T')])
	assert t.generic_args_have_placeholders([flat.source_type_void, flat.source_type_unknown])
}

fn test_infer_missing_callback_result_as_void() {
	mut a := flat.FlatAst.new()
	mut tc := types.TypeChecker.new(&a)
	t := new_transformer(mut a, &tc, map[string]bool{})
	mut inferred := map[string]u32{}
	t.infer_generic_fn_type_args(flat.source_type_id('fn () T'), flat.source_type_id('fn ()'), mut inferred)
	assert inferred['T'] == flat.source_type_void
}
