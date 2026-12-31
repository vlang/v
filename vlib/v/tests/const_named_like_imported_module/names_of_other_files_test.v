module main

import a.sites

// Issue #35891: the imports of a file come before the functions and constants
// that other files of its module declare with the same names.
fn test_import_wins_over_names_of_other_files_of_the_module() {
	assert sites.function_name() == [2, 2, 6, 7, 3, 4, 13, 13]
	assert sites.constant_name()! == [3, 8, 81, 90]
	assert sites.constant_fields() == ['10 11 10', '9 9', '[81, 90] 2', 'bc2', 'a', 'bc']
	assert sites.text() == '4 green 4 green 5 10 9'
	assert sites.array_method_names() == 'module false module true'
	assert sites.string_method_names() == ['module', 'module 2', 'false', '5']
	assert sites.own_sizes() == [10, 10, 20, 2, 3]
}
