import v.tests.testdata.generic_method_values

pub struct AppJsonValue {
pub:
	file  string
	md5   string
	creat i64
}

pub type AppJson = map[string]AppJsonValue

fn test_generic_map_alias_matches_plain_map() {
	mut plain := map[string]AppJsonValue{}
	mut alias := AppJson{}
	assert generic_method_values.file_entries(plain).len == 0
	assert generic_method_values.file_entries(alias).len == 0

	entry := AppJsonValue{ file: 'fixture.txt' }
	plain['file'] = entry
	alias['file'] = entry
	assert generic_method_values.file_entries(plain) == ['file:fixture.txt']
	assert generic_method_values.file_entries(alias) == ['file:fixture.txt']
}
