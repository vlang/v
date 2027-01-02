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
