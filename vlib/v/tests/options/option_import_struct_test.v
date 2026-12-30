module main

import another_module as aaa

fn test_import_opt_struct_from_another_module() {
	x := ?aaa.SomeStruct{}
	assert dump(x == none) == true
}

fn test(a ?aaa.SomeStruct) ?aaa.SomeStruct {
	return none
}

fn test_fn_decl_with_struct_from_another_module() {
	x := test(?aaa.SomeStruct(none))
	assert dump(x == none) == true
}

fn test_optional_reference_in_imported_multi_return() {
	items := [aaa.SomeStruct{ x: 7 }]
	found, status := aaa.find_first(items)
	assert status == 200
	item := found or { panic('expected a reference') }
	assert item.x == 7
	assert item == &items[0]
	missing, missing_status := aaa.find_first([])
	assert missing == none
	assert missing_status == 404
}
