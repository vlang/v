module js

fn test_parse_es_version() {
	assert parse_es_version('5') or { panic('5 should parse') } == .es5
	assert parse_es_version('es5') or { panic('es5 should parse') } == .es5
	assert parse_es_version('2015') or { panic('2015 should parse') } == .es2015
	assert parse_es_version('ES6') or { panic('ES6 should parse') } == .es2015
	assert parse_es_version('es2020') or { panic('es2020 should parse') } == .es2020
	assert parse_es_version(' latest ') or { panic('latest should parse') } == .latest
	assert parse_es_version('next') or { panic('next should parse') } == .latest
	assert parse_es_version('1999') == none
	assert parse_es_version('') == none
}

fn test_es_version_ordering() {
	assert EsVersion.es5.at_least(.es5)
	assert !EsVersion.es5.at_least(.es2015)
	assert EsVersion.es2015.at_least(.es2015)
	assert !EsVersion.es2015.at_least(.es2016)
	assert EsVersion.es2017.at_least(.es2016)
	assert EsVersion.latest.at_least(.es2022)
}
