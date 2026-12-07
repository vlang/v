import crypto.pem

fn test_comptime_for_values_of_module_qualified_enum() {
	mut names := []string{}
	$for header in pem.Header.values {
		names << header.name
	}
	assert 'proctype' in names
	assert 'crl' in names
}
