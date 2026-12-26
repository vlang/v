module veb

import strings

fn test_openapi_escape_escapes_json_special_characters() {
	assert openapi_escape('plain/text') == 'plain/text'
	assert openapi_escape('"\\\n\r\t') == '\\"\\\\\\n\\r\\t'
	assert openapi_escape('\x01\x1f') == '\\u0001\\u001f'
}

fn test_write_openapi_parameters_joins_multiple_path_parameters() {
	mut sb := strings.new_builder(256)
	write_openapi_parameters(mut sb, '/users/:id/posts/:post_id')
	assert sb.str() == '{"name":"id","in":"path","required":true,"schema":{"type":"string"}},{"name":"post_id","in":"path","required":true,"schema":{"type":"string"}}'

	mut no_params := strings.new_builder(16)
	write_openapi_parameters(mut no_params, '/static/path')
	assert no_params.str() == ''
}
