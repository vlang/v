module transform

import v.flat
import v.types

fn test_callback_inference_matches_mutable_storage_types() {
	mut a := flat.FlatAst.new()
	mut tc := types.TypeChecker.new(&a)
	t := new_transformer(mut a, &tc, map[string]bool{})
	for actual in ['fn (mut Holder)', 'fn (&Holder)', 'fn (mut value Holder)'] {
		mut inferred := map[string]u32{}
		t.infer_generic_fn_type_args(flat.source_type_id('fn (mut T)'),
			flat.source_type_id(actual), mut inferred)
		assert inferred['T'] == flat.source_type_id('Holder')
	}
	mut pointer_inferred := map[string]u32{}
	t.infer_generic_fn_type_args(flat.source_type_id('fn (mut T)'),
		flat.source_type_id('fn (mut &Holder)'), mut pointer_inferred)
	assert pointer_inferred['T'] == flat.source_type_id('&Holder')
	mut array_inferred := map[string]u32{}
	t.infer_generic_fn_type_args(flat.source_type_id('fn (mut []T)'),
		flat.source_type_id('fn (&[]int)'), mut array_inferred)
	assert array_inferred['T'] == flat.source_type_int
}
