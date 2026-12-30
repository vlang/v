module veb

import json2

fn test_openapi_example_value_without_quotes() {
	assert openapi_example_value('example: 42') == '42'
	assert openapi_example_value("example: 'quoted'") == 'quoted'
	assert openapi_example_value('example: "json"') == 'json'
}

fn test_openapi_resolve_schema_without_reference() {
	doc := OpenApiDocument{}
	schema := OpenApiSchema({
		'type': json2.Any('string')
	})
	resolved := doc.resolve_schema(schema)
	assert (resolved['type'] or { panic('missing type') }).str() == 'string'
}

fn test_openapi_configured_tags_accepts_matching_automatic_tag() ! {
	mut doc := OpenApiDocument{
		config: OpenApiConfig{
			openapi_version: '3.0.3'
			tags:            [map[string]json2.Any{
				'name': json2.Any('auto')
			}]
		}
	}
	doc.automatic_tags['auto'] = OpenApiAutomaticTag{
		config: OpenApiTagConfig{
			name: 'auto'
		}
	}
	tags := doc.configured_tags()!
	assert tags.len == 1
	assert 'auto' in tags
}

fn test_openapi_configured_tags_rejects_conflicting_automatic_tag() {
	mut doc := OpenApiDocument{
		config: OpenApiConfig{
			openapi_version: '3.0.3'
			tags:            [
				map[string]json2.Any{
					'name':        json2.Any('auto')
					'description': json2.Any('manual')
				},
			]
		}
	}
	doc.automatic_tags['auto'] = OpenApiAutomaticTag{
		config: OpenApiTagConfig{
			name: 'auto'
		}
	}
	if _ := doc.configured_tags() {
		assert false, 'conflicting automatic and configured tags must fail'
	} else {
		assert err.msg() == 'conflicting OpenAPI tag definitions for `auto`'
	}
}
