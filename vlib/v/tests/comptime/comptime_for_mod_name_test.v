import v.tests.testdata.reflected_enum

fn test_comptime_for_values_of_module_qualified_enum() {
	mut names := []string{}
	$for value in reflected_enum.Mode.values {
		names << value.name
	}
	assert names == ['idle', 'reading', 'writing']
}
