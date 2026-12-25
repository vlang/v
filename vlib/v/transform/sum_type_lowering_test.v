module transform

import v.flat
import v.types

fn test_transform_without_pointer_prefix_keeps_values() {
	assert transform_without_pointer_prefix(flat.source_type_id('&int')) == flat.source_type_int
	assert transform_without_pointer_prefix(flat.source_type_int) == flat.source_type_int
	assert transform_without_pointer_prefix(flat.source_type_id('&Foo')) == flat.source_type_id('Foo')
}

fn test_interface_pattern_is_collapsed_container_type_accepts_containers() {
	assert interface_pattern_is_collapsed_container_type(flat.source_type_id('[]int'))
	assert interface_pattern_is_collapsed_container_type(flat.source_type_id('map[string]int'))
	assert !interface_pattern_is_collapsed_container_type(flat.source_type_int)
	assert !interface_pattern_is_collapsed_container_type(flat.source_type_id('Foo'))
}

fn test_sum_as_display_type_qualifies_named_types() {
	mut a := flat.FlatAst.new()
	mut tc := types.TypeChecker.new(&a)
	mut t := new_transformer(mut a, &tc, map[string]bool{})
	t.sum_types.set(flat.source_type_id('Bar'), ['int'])
	t.cur_module = 'main'
	assert t.sum_as_display_type(flat.source_type_id('main.Expr')) == 'main.Expr'
	assert t.sum_as_display_type(flat.source_type_id('Foo')) == 'Foo'
	assert t.sum_as_display_type(flat.source_type_id('Bar')) == 'main.Bar'
	assert t.sum_as_display_type(0) == ''
	t.cur_module = ''
	assert t.sum_as_display_type(flat.source_type_id('Bar')) == 'main.Bar'
}

fn test_shared_and_variadic_types_are_normalized() {
	mut a := flat.FlatAst.new()
	mut tc := types.TypeChecker.new(&a)
	mut t := new_transformer(mut a, &tc, map[string]bool{})
	assert t.unshared_type_id(flat.source_type_id('shared int')) == flat.source_type_int
	assert t.unshared_type_id(flat.source_type_int) == flat.source_type_int
	t.alias_cache = &AliasCache{}
	assert t.unshared_type_id(flat.source_type_id('shared int')) == flat.source_type_int
	// The second call answers from the cache filled by the first.
	assert t.unshared_type_id(flat.source_type_id('shared int')) == flat.source_type_int
	assert t.variadic_array_type_id(flat.source_type_id('...int')) == flat.source_type_id('[]int')
	assert t.variadic_array_type_id(flat.source_type_id('...&Foo')) == flat.source_type_id('[]&Foo')
	assert t.variadic_array_type_id(flat.source_type_id('...int')) == flat.source_type_id('[]int')
	assert t.variadic_array_type_id(flat.source_type_id('[]int')) == flat.source_type_id('[]int')
}
