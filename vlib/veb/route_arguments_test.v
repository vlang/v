module veb

import net.http

struct RouteArgumentsContext {
	Context
}

struct RouteArgumentsApp {}

@['/index'; get; post]
fn (mut app RouteArgumentsApp) index(mut ctx RouteArgumentsContext, name string, count int) Result {
	return ctx.text('${name}:${count}')
}

@['/forms'; post]
fn (mut app RouteArgumentsApp) forms(mut ctx RouteArgumentsContext, value string) Result {
	return ctx.text(value)
}

@['/query'; get]
fn (mut app RouteArgumentsApp) query(mut ctx RouteArgumentsContext, value string, count int) Result {
	return ctx.text('${value}:${count}')
}

@['/items/:id'; get; post; delete]
fn (mut app RouteArgumentsApp) item(mut ctx RouteArgumentsContext, id int) Result {
	return ctx.text('item:${id}')
}

@['/bools'; get; post]
fn (mut app RouteArgumentsApp) bools(mut ctx RouteArgumentsContext, enabled bool) Result {
	return ctx.text(enabled.str())
}

@['/ping'; get; post; put; patch; delete; head; options]
fn (mut app RouteArgumentsApp) ping(mut ctx RouteArgumentsContext) Result {
	return ctx.text(ctx.req.method.str())
}

fn route_arguments_request(method http.Method, url string, data string) &Context {
	mut app := RouteArgumentsApp{}
	routes := generate_routes[RouteArgumentsApp, RouteArgumentsContext](app) or { panic(err) }
	params := RequestParams{
		routes: &routes
	}
	req := http.Request{
		method: method
		url:    url
		data:   data
		header: http.new_header_from_map({
			http.CommonHeader.host: 'localhost'
			.content_type:          'application/x-www-form-urlencoded'
			.content_length:        '${data.len}'
		})
	}
	return handle_request_and_route[RouteArgumentsApp, RouteArgumentsContext](mut app, req, 0,
		params)
}

fn test_route_arguments_parameterized_index() {
	root := route_arguments_request(.get, '/?name=root+query&count=3', '')
	assert root.res.status_code == int(http.Status.ok)
	assert root.res.body == 'root query:3'

	index := route_arguments_request(.get, '/index?count=4&name=index+query', '')
	assert index.res.status_code == int(http.Status.ok)
	assert index.res.body == 'index query:4'

	form := route_arguments_request(.post, '/', 'count=5&name=root+form')
	assert form.res.status_code == int(http.Status.ok)
	assert form.res.body == 'root form:5'
}

fn test_route_arguments_post_form() {
	ctx := route_arguments_request(.post, '/forms?value=query', 'value=form+%26+value')
	assert ctx.res.status_code == int(http.Status.ok)
	assert ctx.res.body == 'form & value'
}

fn test_route_arguments_get_query() {
	ctx := route_arguments_request(.get, '/query?count=42&value=query+%26+value&ignored=other', '')
	assert ctx.res.status_code == int(http.Status.ok)
	assert ctx.res.body == 'query & value:42'
}

fn test_route_arguments_missing_values() {
	// A missing value for an `int` parameter is a 400 naming it.
	// These requests used to return 200 with a coerced 0.
	// A missing `string` is still `''` with a 200, because a string has no
	// invalid shape.
	query := route_arguments_request(.get, '/query', '')
	assert query.res.status_code == int(http.Status.bad_request)

	form := route_arguments_request(.post, '/forms', '')
	assert form.res.status_code == int(http.Status.ok)
	assert form.res.body == ''

	index := route_arguments_request(.get, '/', '')
	assert index.res.status_code == int(http.Status.bad_request)
}

fn test_route_arguments_path_parameter_on_delete() {
	ctx := route_arguments_request(.delete, '/items/42?id=99', '')
	assert ctx.res.status_code == int(http.Status.ok)
	assert ctx.res.body == 'item:42'
}

fn test_route_arguments_path_parameters_take_precedence_over_query_and_form() {
	query := route_arguments_request(.get, '/items/42?id=99', '')
	assert query.res.body == 'item:42'
	form := route_arguments_request(.post, '/items/43?id=99', 'id=100')
	assert form.res.body == 'item:43'
}

fn test_route_arguments_boolean_conversion_and_missing_value() {
	assert route_arguments_request(.get, '/bools?enabled=true', '').res.body == 'true'
	assert route_arguments_request(.post, '/bools?enabled=false', 'enabled=true').res.body == 'true'
	// A missing `bool` used to coerce to `false` with a 200; it is a 400 now.
	missing := route_arguments_request(.get, '/bools', '')
	assert missing.res.status_code == int(http.Status.bad_request)
}

fn test_route_arguments_context_only_handlers() {
	for method in [http.Method.get, .post, .put, .patch, .delete, .head, .options] {
		ctx := route_arguments_request(method, '/ping', '')
		assert ctx.res.status_code == int(http.Status.ok)
		assert ctx.res.body == method.str()
	}
}

// A value that cannot fill its parameter is a 400.
//
// A route parameter used to be coerced from its string silently: a missing or
// unparsable value for an `int` parameter became 0, and for a `bool` it became
// false, while the handler answered 200. `?count=abc` was indistinguishable
// from `?count=0`. The dispatcher now checks each value against the declared
// kind of the parameter it will fill, before the handler runs, and a value
// that cannot fill an `int` or a `bool` is a 400 naming the parameter.

struct ParamValidationContext {
	Context
}

struct ParamValidationApp {}

@['/search'; get]
fn (mut app ParamValidationApp) search(mut ctx ParamValidationContext, query string, count int) Result {
	return ctx.text('${query}:${count}')
}

@['/toggle'; post]
fn (mut app ParamValidationApp) toggle(mut ctx ParamValidationContext, enabled bool) Result {
	return ctx.text(enabled.str())
}

@['/items/:id'; get]
fn (mut app ParamValidationApp) item(mut ctx ParamValidationContext, id int) Result {
	return ctx.text('item:${id}')
}

fn param_validation_request(method http.Method, url string, data string) &Context {
	mut app := ParamValidationApp{}
	routes := generate_routes[ParamValidationApp, ParamValidationContext](app) or { panic(err) }
	params := RequestParams{
		routes: &routes
	}
	req := http.Request{
		method: method
		url:    url
		data:   data
		header: http.new_header_from_map({
			http.CommonHeader.host: 'localhost'
			.content_type:          'application/x-www-form-urlencoded'
			.content_length:        '${data.len}'
		})
	}
	return handle_request_and_route[ParamValidationApp, ParamValidationContext](mut app, req,
		0, params)
}

fn test_a_parseable_int_reaches_the_handler() {
	ctx := param_validation_request(.get, '/search?query=x&count=3', '')
	assert ctx.res.status_code == int(http.Status.ok)
	assert ctx.res.body == 'x:3'
}

fn test_a_missing_int_is_a_400() {
	// Before, this answered 200 with the body `:0`.
	ctx := param_validation_request(.get, '/search?query=x', '')
	assert ctx.res.status_code == int(http.Status.bad_request)
	assert ctx.res.body.contains('count')
}

fn test_an_unparsable_int_is_a_400() {
	// Before, `?count=abc` was indistinguishable from `?count=0`.
	ctx := param_validation_request(.get, '/search?query=x&count=abc', '')
	assert ctx.res.status_code == int(http.Status.bad_request)
	assert ctx.res.body.contains('count')
}

fn test_a_missing_string_stays_an_empty_string() {
	// Strings have no invalid shape, so a missing one is still `''` with a 200.
	ctx := param_validation_request(.get, '/search?count=3', '')
	assert ctx.res.status_code == int(http.Status.ok)
	assert ctx.res.body == ':3'
}

fn test_a_parseable_bool_reaches_the_handler() {
	ctx := param_validation_request(.post, '/toggle', 'enabled=true')
	assert ctx.res.status_code == int(http.Status.ok)
	assert ctx.res.body == 'true'
}

fn test_a_missing_bool_is_a_400() {
	// Before, this answered 200 with the body `false`.
	ctx := param_validation_request(.post, '/toggle', '')
	assert ctx.res.status_code == int(http.Status.bad_request)
	assert ctx.res.body.contains('enabled')
}

fn test_an_unparsable_bool_is_a_400() {
	ctx := param_validation_request(.post, '/toggle', 'enabled=yes')
	assert ctx.res.status_code == int(http.Status.bad_request)
	assert ctx.res.body.contains('enabled')
}

fn test_a_parseable_path_int_reaches_the_handler() {
	ctx := param_validation_request(.get, '/items/42', '')
	assert ctx.res.status_code == int(http.Status.ok)
	assert ctx.res.body == 'item:42'
}

fn test_an_unparsable_path_int_is_a_400() {
	// Before, `/items/abc` answered 200 with the body `item:0`.
	ctx := param_validation_request(.get, '/items/abc', '')
	assert ctx.res.status_code == int(http.Status.bad_request)
	assert ctx.res.body.contains('id')
}
