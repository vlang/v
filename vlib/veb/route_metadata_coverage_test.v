module veb

import json2

struct MalformedUrlApp {}

@['/first'; '/second']
fn (app &MalformedUrlApp) malformed(mut ctx Context) Result {
	return ctx.text('malformed')
}

fn test_url_for_rejects_malformed_route_attributes() {
	if _ := url_for[MalformedUrlApp]('malformed') {
		assert false, 'malformed route attributes must not produce a URL'
	}
}

fn test_flatten_route_info_skips_child_route_with_mismatched_host() {
	mut app := Controller{
		controllers: [
			&ControllerPath{
				path:              '/child'
				host:              'child.example.com'
				documented_routes: [
					RouteInfo{
						name: 'skipped'
						path: '/skipped'
						host: 'other.example.com'
					},
					RouteInfo{
						name: 'kept'
						path: '/kept'
						host: 'child.example.com'
					},
				]
			},
		]
	}
	routes := flatten_route_info[Controller](&app, map[string]Route{})
	assert routes.len == 1
	assert routes[0].name == 'kept'
	assert routes[0].path == '/child/kept'
	assert routes[0].host == 'child.example.com'
}

fn test_route_info_parameter_schema_fallback() {
	route := RouteInfo{
		parameter_schemas:  [
			map[string]json2.Any{
				'type': json2.Any('integer')
			},
		]
		parameter_required: [true]
	}
	assert (route.parameter_schema(0)['type'] or { panic('missing type') }).str() == 'integer'
	assert (route.parameter_schema(1)['type'] or { panic('missing type') }).str() == 'string'
	assert route.requires_parameter(0)
	assert !route.requires_parameter(1)
}
