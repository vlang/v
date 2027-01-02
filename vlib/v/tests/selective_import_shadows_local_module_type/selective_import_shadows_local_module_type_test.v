module main

import other

// Issue #39208: a selective import of one file wins over a same-named type declared in
// another file of the module, for bare and generic uses, while the declaring file keeps its own.
fn test_selective_import_shadows_type_of_another_file() {
	k, text, same := other.show()
	assert k == 'imported'
	assert text == 'imported!'
	assert same
	assert other.f() == 9
	assert other.show_generic() == 'imported'
	assert other.show_embed() == 'importedimportedimported!'
}

fn test_declaring_file_keeps_its_own_types() {
	assert other.local_uses() == '9 10 18 blue 3 9 9 9 10 imported1 green1 9 importedgreen host.com0'
}

fn test_types_of_the_declaring_file_in_the_importing_file() {
	assert other.show_types_of_other_file() == '10 yellow 10 10 10 18 4 27 9 10 14 18 Item 18 10 imported9 19 25'
}

fn test_generic_struct_with_a_field_of_the_imported_type() {
	assert other.show_generic_field() == 'g1imported'
}

fn test_variadic_parameter_of_the_imported_type() {
	assert other.show_variadic() == 'imported2spread1'
}

fn test_option_field_of_the_imported_type() {
	assert other.show_option() == 'noneimporteddefaultgreencalled'
}

fn test_array_initializers_of_the_imported_type() {
	assert other.show_arrays() == 'importedimportedinit1imported'
}

fn test_imported_alias() {
	assert other.show_alias() == 'q1'
}

fn test_imported_enum_values() {
	assert other.show_red() == 'green1greenmatchedgreen'
}

fn test_static_method_of_the_imported_type() {
	assert other.show_static_method() == 'mademade!imported'
}

fn test_imported_types_in_other_expressions() {
	assert other.show_types() == 'imported imported text ktrue itemno item true importedx imported imported imported imported green'
}

fn test_imported_attribute() {
	assert other.show_attributes() == 'Skip'
}

fn test_types_of_renamed_and_nested_modules() {
	assert other.show_renamed_import()! == 'host.com /path http importedgreenimportedmade 9 same'
}

fn test_comptime_zero_values() {
	expected := 'importedimported0importedimported'
	assert other.show_zero() == expected
	assert other.show_zero2() == expected
}

fn test_match_branches_of_generic_types() {
	expected := 'imported 3 text g itemwrapother'
	assert other.show_match() == expected
	assert other.show_match2() == expected
}

fn test_anonymous_structs() {
	expected := 'importeddeepgreensetgivenimported'
	assert other.show_anonymous() == expected
	assert other.show_anonymous2() == expected
}

fn test_embedded_interface() {
	assert other.show_interface() == 'woof1'
	assert other.show_interface2() == 'woof1'
}

fn test_embedded_fields_have_the_name_of_the_source() {
	for text in [other.show_embedded(), other.show_embedded2()] {
		assert text.contains('\n    Item: value.Item{')
		assert !text.contains('value.Item:') && !text.contains('value.Wrap[int]:')
	}
}

fn test_pointers_to_generic_types() {
	assert other.show_pointers() == '2imported'
	assert other.show_pointers2() == '2imported'
}

fn test_static_methods_of_the_importing_module() {
	assert other.show_own_static_methods() == '4extraextramade'
}

fn test_local_variables_with_the_name_of_the_module() {
	expected := '1 red madeimportedvalue.Item imported2 madetruefalse g 5 imported 41'
	for form in ['for', 'for index', 'for value', 'if', 'if several', 'select'] {
		assert other.show_hidden_module_name(form) == expected, form
	}
	assert other.show_hidden_module_name_in_lambdas() == 'true green1 green0 made1 made0 value.Item1 value.Item0 1 0 1 0 green red'
}

fn test_static_methods_of_the_imported_type_come_first() {
	assert other.show_static_methods_of_both() == 'value d value d label'
	assert other.show_static_methods_of_imported_type() == 'value f value renamed made'
}

fn test_type_constants() {
	assert other.show_type_constants() == '3 2 green 5 6 3 2 7 3 green first 2 4 3 2 first green max best [4, 5][3, 3]'
	assert other.show_own_type_constants() == '7 3 red 7'
	assert other.local_type_constants() == 'own 4 11 yellow 50 2 first green'
}

fn test_static_methods_of_aliases() {
	assert other.show_static_methods_of_aliases() == 'own a base b base c base d'
}
