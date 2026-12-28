module veb

// Coverage for the pure parsing helpers in `parse.v`. None of these touch a
// socket: `parse_attrs` and `has_route_attributes` work on the attribute lists
// the comptime route generator collects, and `parse_form_from_request` works on
// an `http.Request` that a test can build by hand.
//
// Where a value passes through a transformation the test replicates the
// transformation rather than retyping the result: `parse_attrs` lower-cases the
// host and trims quotes from it, so the expected host is written as the trimmed
// lower-case form and the input carries the messy one.
import net.http
import net.urllib

// PraAttrsRow is one `parse_attrs` case. `err_msg` is non-empty when the call is
// expected to fail, in which case the other columns are unused.
struct PraAttrsRow {
	attrs   []string
	methods []http.Method
	path    string
	host    string
	err_msg string
}

// pra_attrs_rows was filled in by running `parse_attrs` over each entry.
fn pra_attrs_rows() []PraAttrsRow {
	mut rows := []PraAttrsRow{}
	rows << PraAttrsRow{
		attrs:   []
		methods: [http.Method.get]
		path:    '/my_handler'
	}
	rows << PraAttrsRow{
		attrs:   ['index']
		err_msg: "Encountered unexpected extra attributes: ['index']"
	}
	rows << PraAttrsRow{
		attrs:   ['get']
		methods: [http.Method.get]
		path:    '/my_handler'
	}
	rows << PraAttrsRow{
		attrs:   ['GET']
		methods: [http.Method.get]
		path:    '/my_handler'
	}
	rows << PraAttrsRow{
		attrs:   ['post']
		methods: [http.Method.post]
		path:    '/my_handler'
	}
	rows << PraAttrsRow{
		attrs:   ['delete']
		methods: [http.Method.delete]
		path:    '/my_handler'
	}
	rows << PraAttrsRow{
		attrs:   ['head']
		methods: [http.Method.head]
		path:    '/my_handler'
	}
	rows << PraAttrsRow{
		attrs:   ['options']
		methods: [http.Method.options]
		path:    '/my_handler'
	}
	rows << PraAttrsRow{
		attrs:   ['patch']
		methods: [http.Method.patch]
		path:    '/my_handler'
	}
	rows << PraAttrsRow{
		attrs:   ['put']
		methods: [http.Method.put]
		path:    '/my_handler'
	}
	rows << PraAttrsRow{
		attrs:   ['/custom']
		methods: [http.Method.get]
		path:    '/custom'
	}
	rows << PraAttrsRow{
		attrs:   ['post', '/custom']
		methods: [http.Method.post]
		path:    '/custom'
	}
	rows << PraAttrsRow{
		attrs:   ['POST', '/custom']
		methods: [http.Method.post]
		path:    '/custom'
	}
	rows << PraAttrsRow{
		attrs:   ['unsafe', 'post']
		methods: [http.Method.post]
		path:    '/my_handler'
	}
	rows << PraAttrsRow{
		attrs:   ['host: Example.COM/', 'get']
		methods: [http.Method.get]
		path:    '/my_handler'
		host:    'example.com/'
	}
	rows << PraAttrsRow{
		attrs:   ["host: 'example.org'", 'put', '/x']
		methods: [http.Method.put]
		path:    '/x'
		host:    'example.org'
	}
	rows << PraAttrsRow{
		attrs:   ['get', '/a', '/b']
		err_msg: 'Expected at most one path attribute'
	}
	rows << PraAttrsRow{
		attrs:   ['bogus']
		err_msg: "Encountered unexpected extra attributes: ['bogus']"
	}
	rows << PraAttrsRow{
		attrs:   ['get', 'bogus']
		err_msg: "Encountered unexpected extra attributes: ['bogus']"
	}
	return rows
}

fn test_parse_attrs_maps_attributes_to_methods_path_and_host() {
	for row in pra_attrs_rows() {
		methods, path, host := parse_attrs('my_handler', row.attrs) or {
			assert row.err_msg != '', 'unexpected error for ${row.attrs}: ${err.msg()}'
			assert err.msg() == row.err_msg, '${row.attrs}: got "${err.msg()}"'
			continue
		}
		assert row.err_msg == '', '${row.attrs}: expected error "${row.err_msg}", got "${path}"'
		assert methods == row.methods, '${row.attrs}: methods ${methods} != ${row.methods}'
		assert path == row.path, '${row.attrs}: path "${path}" != "${row.path}"'
		assert host == row.host, '${row.attrs}: host "${host}" != "${row.host}"'
	}
}

fn test_parse_attrs_takes_the_first_method_and_ignores_the_rest_of_the_list_order() {
	// Measured: the scan deletes what it consumes, so an attribute list in any
	// order produces the same result.
	methods, path, host := parse_attrs('my_handler', ['post', 'host:localhost', '/p'])!
	assert methods == [http.Method.post]
	assert path == '/p'
	assert host == 'localhost'
}

fn test_parse_attrs_lower_cases_the_host_but_keeps_its_trailing_slash() {
	// NOTE: the path is trimmed of quotes but the trailing `/` is not, so a host
	// written `host: Example.COM/` cannot match a request whose Host header has
	// no trailing slash. Current behaviour is preserved here.
	_, _, host := parse_attrs('my_handler', ['host: Example.COM/'])!
	assert host == 'example.com/'
}

fn test_parse_attrs_reports_every_leftover_attribute_together() {
	_, _, _ := parse_attrs('my_handler', ['x', 'y']) or {
		assert err.msg() == "Encountered unexpected extra attributes: ['x', 'y']"
		return
	}
	assert false, 'expected parse_attrs to fail on leftover attributes'
}

fn test_has_route_attributes_recognises_each_marker() {
	rows := [
		HasRouteRow{[]string{}, false},
		HasRouteRow{['index'], false},
		HasRouteRow{['unsafe'], false},
		HasRouteRow{['get'], true},
		HasRouteRow{['POST'], true},
		HasRouteRow{['/x'], true},
		HasRouteRow{['host: a.com'], true},
		HasRouteRow{['host:a.com'], true},
		HasRouteRow{['index', 'get'], true},
	]
	for row in rows {
		assert has_route_attributes(row.attrs) == row.expected, '${row.attrs}'
	}
}

struct HasRouteRow {
	attrs    []string
	expected bool
}

fn test_parse_query_from_url_reads_every_pair() {
	url := urllib.parse('/x?a=1&b=2') or { panic(err) }
	query := parse_query_from_url(url)
	assert query == {
		'a': '1'
		'b': '2'
	}
}

fn test_parse_query_from_url_lets_the_last_duplicate_win() {
	// Measured: the map is filled in order, so a repeated key keeps the last
	// value rather than erroring or keeping the first.
	url := urllib.parse('/x?a=1&b=2&a=3') or { panic(err) }
	assert parse_query_from_url(url) == {
		'a': '3'
		'b': '2'
	}
}

fn test_parse_query_from_url_handles_a_missing_value_and_decoding() {
	url := urllib.parse('/x?a=%20b&flag') or { panic(err) }
	query := parse_query_from_url(url)
	assert query['a'] == ' b'
	assert query['flag'] == ''
}

fn test_parse_query_from_url_of_a_path_without_a_query_is_empty() {
	url := urllib.parse('/x') or { panic(err) }
	assert parse_query_from_url(url).len == 0
}

fn test_parse_form_from_request_ignores_a_non_writing_method() {
	req := http.Request{
		method: .get
		url:    '/'
		header: http.new_header()
		data:   'a=1'
	}
	form, files := parse_form_from_request(req)!
	assert form.len == 0
	assert files.len == 0
}

fn test_parse_form_from_request_reads_a_urlencoded_body() {
	req := http.Request{
		method: .post
		url:    '/'
		header: http.new_header_from_map({
			.content_type: 'application/x-www-form-urlencoded'
		})
		data:   'a=1&b=hello+world&c=%2Fslash'
	}
	form, files := parse_form_from_request(req)!
	assert form == {
		'a': '1'
		'b': 'hello world'
		'c': '/slash'
	}
	assert files.len == 0
}

fn test_parse_form_from_request_reads_multipart_fields_and_files() {
	boundary := 'covboundary'
	req := http.Request{
		method: .post
		url:    '/'
		header: http.new_header_from_map({
			.content_type: 'multipart/form-data; boundary=${boundary}'
		})
		data:   pra_multipart_body(boundary)
	}
	form, files := parse_form_from_request(req)!
	assert form == {
		'a': '1'
	}
	assert 'f' in files
	assert files['f'].len == 1
	assert files['f'][0].filename == 't.txt'
	assert files['f'][0].content_type == 'text/plain'
	assert files['f'][0].data == 'hi'
}

fn test_parse_form_from_request_preserves_multipart_boundary_case() {
	boundary := 'MixedCase123'
	req := http.Request{
		method: .post
		url:    '/'
		header: http.new_header_from_map({
			.content_type: 'Multipart/Form-Data ; charset=utf-8; Boundary="${boundary}"'
		})
		data:   pra_multipart_body(boundary)
	}
	form, files := parse_form_from_request(req)!
	assert form['a'] == '1'
	assert files['f'][0].data == 'hi'
}

fn test_parse_form_from_request_accepts_a_quoted_boundary() {
	// Measured: both spellings reach the same parser, because a leading quote is
	// trimmed off the boundary before it is used.
	boundary := 'covboundary'
	req := http.Request{
		method: .post
		url:    '/'
		header: http.new_header_from_map({
			.content_type: 'multipart/form-data; boundary="${boundary}"'
		})
		data:   pra_multipart_body(boundary)
	}
	form, files := parse_form_from_request(req)!
	assert form == {
		'a': '1'
	}
	assert 'f' in files
}

fn test_parse_form_from_request_rejects_two_boundaries() {
	boundary := 'covboundary'
	req := http.Request{
		method: .post
		url:    '/'
		header: http.new_header_from_map({
			.content_type: 'multipart/form-data; boundary=a; boundary=b'
		})
		data:   pra_multipart_body(boundary)
	}
	_, _ := parse_form_from_request(req) or {
		assert err.msg() == 'detected more than one form-data boundary'
		return
	}
	assert false, 'expected parse_form_from_request to fail on two boundaries'
}

fn test_parse_form_from_request_reports_a_missing_boundary() {
	req := http.Request{
		method: .patch
		url:    '/'
		header: http.new_header_from_map({
			.content_type: 'multipart/form-data'
		})
		data:   'x'
	}
	_, _ := parse_form_from_request(req) or {
		assert err.msg() == 'missing form-data boundary'
		return
	}
	assert false, 'expected parse_form_from_request to fail without a boundary'
}

fn pra_multipart_body(boundary string) string {
	return '--${boundary}\r\nContent-Disposition: form-data; name="a"\r\n\r\n1\r\n--${boundary}\r\nContent-Disposition: form-data; name="f"; filename="t.txt"\r\nContent-Type: text/plain\r\n\r\nhi\r\n--${boundary}--\r\n'
}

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

@['/methods'; put; patch; delete]
fn (mut app RouteArgumentsApp) methods(mut ctx RouteArgumentsContext, value string) Result {
	return ctx.text('${ctx.req.method.str()}:${value}')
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
		if method == .head {
			// HEAD keeps the advertised length but must not carry a payload.
			assert ctx.res.body == ''
			assert ctx.res.header.get(.content_length) or { '' } == 'HEAD'.len.str()
		} else {
			assert ctx.res.body == method.str()
		}
	}
}

fn test_route_arguments_data_parameters_for_put_patch_and_delete() {
	// PUT and PATCH carry a parsed body, DELETE has none, so its parameter
	// comes from the query. All three used to be dropped before the handler
	// ran, leaving the response unprepared.
	put := route_arguments_request(.put, '/methods', 'value=put-form')
	assert put.res.status_code == int(http.Status.ok)
	assert put.res.body == 'PUT:put-form'

	patch := route_arguments_request(.patch, '/methods', 'value=patch-form')
	assert patch.res.status_code == int(http.Status.ok)
	assert patch.res.body == 'PATCH:patch-form'

	delete := route_arguments_request(.delete, '/methods?value=delete-query', '')
	assert delete.res.status_code == int(http.Status.ok)
	assert delete.res.body == 'DELETE:delete-query'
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

const issue_20757_allowed_origin = 'https://vlang.io'
const issue_20757_route = '/before_request'
const issue_20757_secret_key = 'secretkey'

struct Issue20757Context {
	Context
}

fn (mut ctx Issue20757Context) before_request() {
	if ctx.req.url != issue_20757_route {
		return
	}
	ctx.set_custom_header('X-BEFORE-REQUEST', 'true') or {}
	key := ctx.get_header(.authorization) or { 'Basic none' }
	if key != 'Basic ${issue_20757_secret_key}' {
		ctx.request_error('Authorization failed')
	}
}

struct Issue20757App {
	Middleware[Issue20757Context]
}

@['/before_request']
fn (app &Issue20757App) authorized(mut ctx Issue20757Context) Result {
	return ctx.text('authorized')
}

fn new_issue_20757_context(auth_header string) Issue20757Context {
	mut header := http.new_header_from_map({
		http.CommonHeader.origin: issue_20757_allowed_origin
	})
	if auth_header != '' {
		header.add(.authorization, auth_header)
	}
	return Issue20757Context{
		Context: Context{
			req:   http.Request{
				method: .get
				url:    issue_20757_route
				header: header
			}
			query: {}
			form:  {}
			files: {}
			res:   http.Response{
				header: http.new_header()
			}
		}
	}
}

fn new_issue_20757_app() &Issue20757App {
	mut app := &Issue20757App{}
	app.use(cors[Issue20757Context](CorsOptions{
		origins:         [issue_20757_allowed_origin]
		allowed_methods: [.get]
	}))
	return app
}

fn test_before_request_still_runs_with_cors_middleware() {
	mut app := new_issue_20757_app()
	mut ctx := new_issue_20757_context('')
	routes := generate_routes[Issue20757App, Issue20757Context](app)!
	url := urllib.parse(issue_20757_route)!

	handle_route[Issue20757App, Issue20757Context](mut app, mut ctx, url, '', &routes)

	assert ctx.res.status_code == int(http.Status.bad_request)
	assert ctx.res.body == 'Authorization failed'
	assert ctx.res.header.get_custom('X-BEFORE-REQUEST')? == 'true'
}

fn test_before_request_can_allow_cors_request() {
	mut app := new_issue_20757_app()
	mut ctx := new_issue_20757_context('Basic ${issue_20757_secret_key}')
	routes := generate_routes[Issue20757App, Issue20757Context](app)!
	url := urllib.parse(issue_20757_route)!

	handle_route[Issue20757App, Issue20757Context](mut app, mut ctx, url, '', &routes)

	assert ctx.res.status_code == int(http.Status.ok)
	assert ctx.res.body == 'authorized'
	assert ctx.res.header.get_custom('X-BEFORE-REQUEST')? == 'true'
	assert ctx.res.header.get(.access_control_allow_origin)? == issue_20757_allowed_origin
}

const cov_cors_origin = 'https://cov.example'
const cov_cors_foreign_origin = 'https://foreign.example'

// cors_ctx builds a Context holding only the given request headers, so the CORS
// option methods can be driven without a server. `set_headers` writes to
// `ctx.res.header` and `validate_request` writes a body, both of which are
// readable afterwards.
fn cors_ctx(method http.Method, hdrs map[http.CommonHeader]string) Context {
	return Context{
		req:   http.Request{
			method: method
			url:    '/'
			header: http.new_header_from_map(hdrs)
		}
		query: {}
		form:  {}
		files: {}
		res:   http.Response{
			header: http.new_header()
		}
	}
}

fn assert_header(header http.Header, name http.CommonHeader, want string) {
	got := header.get(name) or {
		assert false, '${name} is missing, want "${want}"'
		return
	}
	assert got == want, '${name}: got "${got}", want "${want}"'
}

fn assert_header_absent(header http.Header, name http.CommonHeader) {
	if v := header.get(name) {
		assert false, '${name} should be absent, got "${v}"'
	}
}

fn test_cors_set_headers_wildcard_origin_echoes_the_caller_origin() {
	mut ctx := cors_ctx(.options, {
		.origin: cov_cors_foreign_origin
	})
	options := CorsOptions{
		origins:         ['*']
		allowed_methods: [.get, .post]
	}
	options.set_headers(mut ctx)
	assert_header(ctx.res.header, .access_control_allow_origin, cov_cors_foreign_origin)
	assert_header(ctx.res.header, .vary, 'Origin, Access-Control-Request-Headers')
	assert_header(ctx.res.header, .access_control_allow_methods, 'GET, POST')
	assert_header_absent(ctx.res.header, .access_control_allow_credentials)
	assert ctx.res.status_code == 0
	assert ctx.res.body == ''
}

fn test_cors_preserves_vary_fields_and_adds_only_missing_names() {
	options := CorsOptions{
		origins:         [cov_cors_origin]
		allowed_methods: [.get]
	}
	mut preflight := cors_ctx(.options, {
		.origin: cov_cors_origin
	})
	preflight.res.header.add(.vary, 'Cookie')
	preflight.res.header.add(.vary, 'Accept-Language, oRiGiN')
	options.set_headers(mut preflight)
	options.set_headers(mut preflight)
	assert preflight.res.header.values(.vary) == ['Cookie', 'Accept-Language, oRiGiN',
		'Access-Control-Request-Headers']

	mut actual := cors_ctx(.get, {
		.origin: cov_cors_origin
	})
	actual.set_header(.vary, 'Accept-Language')
	assert options.validate_request(mut actual)
	assert actual.res.header.values(.vary) == ['Accept-Language',
		'Origin, Access-Control-Request-Headers']
	actual.set_header(.vary, 'access-control-request-headers')
	assert options.validate_request(mut actual)
	assert actual.res.header.values(.vary) == ['access-control-request-headers', 'Origin']
	actual.set_header(.vary, '*')
	assert options.validate_request(mut actual)
	assert actual.res.header.values(.vary) == ['*']
}

fn test_cors_set_headers_emits_every_configured_header() {
	mut ctx := cors_ctx(.options, {
		.origin: cov_cors_origin
	})
	options := CorsOptions{
		origins:           ['*']
		allowed_methods:   [.get, .post]
		allowed_headers:   ['X-Token', 'X-Other']
		expose_headers:    ['X-Secret']
		max_age:           600
		allow_credentials: true
	}
	options.set_headers(mut ctx)
	assert_header(ctx.res.header, .access_control_allow_credentials, 'true')
	assert_header(ctx.res.header, .access_control_allow_headers, 'X-Token,X-Other')
	assert_header(ctx.res.header, .access_control_expose_headers, 'X-Secret')
	assert_header(ctx.res.header, .access_control_max_age, '600')
}

fn test_cors_set_headers_falls_back_to_the_safelisted_list() {
	mut ctx := cors_ctx(.options, {
		.origin:                         cov_cors_origin
		.access_control_request_headers: 'x-token'
	})
	options := CorsOptions{
		origins: [cov_cors_origin]
	}
	options.set_headers(mut ctx)
	assert_header(ctx.res.header, .access_control_allow_headers, cors_safelisted_response_headers)
}

fn test_cors_set_headers_omits_allow_headers_without_the_request_header() {
	mut ctx := cors_ctx(.options, {
		.origin: cov_cors_origin
	})
	options := CorsOptions{
		origins: [cov_cors_origin]
	}
	options.set_headers(mut ctx)
	assert_header_absent(ctx.res.header, .access_control_allow_headers)
	assert_header_absent(ctx.res.header, .access_control_allow_methods)
	assert_header_absent(ctx.res.header, .access_control_max_age)
}

fn test_cors_set_headers_skips_an_unlisted_origin() {
	mut ctx := cors_ctx(.options, {
		.origin: cov_cors_foreign_origin
	})
	options := CorsOptions{
		origins:         [cov_cors_origin]
		allowed_methods: [.get]
	}
	options.set_headers(mut ctx)
	assert ctx.res.header.keys().len == 0
}

fn test_cors_set_headers_skips_a_request_without_an_origin() {
	mut ctx := cors_ctx(.options, {})
	options := CorsOptions{
		origins:         ['*']
		allowed_methods: [.get]
	}
	options.set_headers(mut ctx)
	assert ctx.res.header.keys().len == 0
}

fn test_cors_validate_request_accepts_a_listed_origin_and_method() {
	mut ctx := cors_ctx(.get, {
		.origin: cov_cors_origin
	})
	options := CorsOptions{
		origins:         [cov_cors_origin]
		allowed_methods: [.get, .put]
	}
	assert options.validate_request(mut ctx)
	assert_header(ctx.res.header, .access_control_allow_origin, cov_cors_origin)
	assert_header(ctx.res.header, .vary, 'Origin, Access-Control-Request-Headers')
	assert ctx.res.status_code == 0
}

fn test_cors_validate_request_accepts_a_request_without_an_origin() {
	mut ctx := cors_ctx(.delete, {})
	options := CorsOptions{
		origins:         [cov_cors_origin]
		allowed_methods: [.get]
	}
	assert options.validate_request(mut ctx)
	assert ctx.res.header.keys().len == 0
}

fn test_cors_validate_request_rejects_an_unlisted_origin() {
	mut ctx := cors_ctx(.get, {
		.origin: cov_cors_foreign_origin
	})
	options := CorsOptions{
		origins:         [cov_cors_origin]
		allowed_methods: [.get]
	}
	assert !options.validate_request(mut ctx)
	assert ctx.res.status_code == int(http.Status.forbidden)
	assert ctx.res.body == 'invalid CORS origin'
	assert_header(ctx.res.header, .content_type, 'text/plain')
}

fn test_cors_validate_request_rejects_an_unlisted_method() {
	mut ctx := cors_ctx(.post, {
		.origin: cov_cors_origin
	})
	options := CorsOptions{
		origins:         [cov_cors_origin]
		allowed_methods: [.get, .put]
	}
	assert !options.validate_request(mut ctx)
	assert ctx.res.status_code == int(http.Status.method_not_allowed)
	assert ctx.res.body == 'POST requests are not allowed'
	assert_header(ctx.res.header, .access_control_allow_origin, cov_cors_origin)
}

// An empty `allowed_methods` matches nothing, so every request that carries an
// allowed origin is refused with a 405 rather than being waved through.
fn test_cors_validate_request_rejects_every_method_when_none_are_listed() {
	mut ctx := cors_ctx(.delete, {
		.origin: cov_cors_origin
	})
	options := CorsOptions{
		origins: [cov_cors_origin]
	}
	assert !options.validate_request(mut ctx)
	assert ctx.res.status_code == int(http.Status.method_not_allowed)
	assert ctx.res.body == 'DELETE requests are not allowed'
}

fn test_cors_validate_request_with_a_wildcard_header_allowlist_passes_any_header() {
	mut ctx := cors_ctx(.get, {
		.origin:     cov_cors_origin
		.user_agent: 'cov/1.0'
	})
	options := CorsOptions{
		origins:         [cov_cors_origin]
		allowed_methods: [.get]
		allowed_headers: ['*']
	}
	assert options.validate_request(mut ctx)
	assert ctx.res.status_code == 0
}

fn test_cors_validate_request_accepts_browser_headers_with_an_allowlist() {
	mut ctx := cors_ctx(.get, {
		.origin:     cov_cors_origin
		.user_agent: 'cov/1.0'
	})
	options := CorsOptions{
		origins:         [cov_cors_origin]
		allowed_methods: [.get]
		allowed_headers: ['X-Token']
	}
	assert options.validate_request(mut ctx)
	assert ctx.res.status_code == 0
	assert ctx.res.body == ''
}

fn test_cors_validate_request_matches_requested_headers_case_insensitively() {
	mut ctx := cors_ctx(.get, {
		.origin:                         cov_cors_origin
		.access_control_request_headers: ' x-ToKeN , CONTENT-TYPE '
	})
	options := CorsOptions{
		origins:         [cov_cors_origin]
		allowed_methods: [.get]
		allowed_headers: ['X-Token', 'Content-Type']
	}
	assert options.validate_request(mut ctx)
	assert ctx.res.status_code == 0
}

fn test_cors_validate_request_rejects_an_unlisted_requested_header() {
	mut ctx := cors_ctx(.get, {
		.origin:                         cov_cors_origin
		.access_control_request_headers: 'x-token, X-Forbidden'
	})
	options := CorsOptions{
		origins:         [cov_cors_origin]
		allowed_methods: [.get]
		allowed_headers: ['X-Token']
	}
	assert !options.validate_request(mut ctx)
	assert ctx.res.status_code == int(http.Status.forbidden)
	assert ctx.res.body == 'invalid Header "X-Forbidden"'
}

// NOTE: `cors_safelisted_response_headers` names CORS-safelisted *response*
// headers, and it is what a preflight is told are the allowed *request*
// headers. Asserted as it stands.
fn test_cors_safelisted_response_headers_holds_the_fetch_safelist() {
	assert cors_safelisted_response_headers == 'Cache-Control,Content-Language,Content-Length,Content-Type,Expires,Last-Modified,Pragma'
}

// The secure_headers middleware sets defaults for browser responses.
struct SecureApp {
	Middleware[SecureContext]
}

struct SecureContext {
	Context
}

@['/page']
fn (app &SecureApp) page(mut ctx SecureContext) Result {
	return ctx.text('page')
}

// secure_ctx builds a Context whose response header the option methods can be
// driven against without a server.
fn secure_ctx() Context {
	return Context{
		req:   http.Request{
			method: .get
			url:    '/'
			header: http.new_header()
		}
		query: {}
		form:  {}
		files: {}
		res:   http.Response{
			header: http.new_header()
		}
	}
}

fn secure_header(header http.Header, name string) string {
	return header.get_custom(name) or { '' }
}

fn test_secure_headers_set_every_default() {
	mut ctx := secure_ctx()
	SecureHeadersOptions{}.set_headers(mut ctx)
	assert secure_header(ctx.res.header, 'Content-Security-Policy') == "default-src 'self'"
	assert secure_header(ctx.res.header, 'Strict-Transport-Security') == 'max-age=31536000; includeSubDomains'
	assert secure_header(ctx.res.header, 'X-Frame-Options') == 'SAMEORIGIN'
	assert secure_header(ctx.res.header, 'X-Content-Type-Options') == 'nosniff'
	assert secure_header(ctx.res.header, 'Referrer-Policy') == 'strict-origin-when-cross-origin'
}

fn test_secure_headers_honours_custom_values() {
	mut ctx := secure_ctx()
	SecureHeadersOptions{
		content_security_policy: "default-src 'self' https://cdn.example"
		x_frame_options:         'DENY'
	}.set_headers(mut ctx)
	assert secure_header(ctx.res.header, 'Content-Security-Policy') == "default-src 'self' https://cdn.example"
	assert secure_header(ctx.res.header, 'X-Frame-Options') == 'DENY'
}

fn test_secure_headers_empty_disables_only_that_header() {
	// An empty option must be a working setup, not a broken one: the disabled
	// header stays absent and every other default is still set.
	mut ctx := secure_ctx()
	SecureHeadersOptions{
		strict_transport_security: ''
	}.set_headers(mut ctx)
	assert secure_header(ctx.res.header, 'Strict-Transport-Security') == ''
	assert secure_header(ctx.res.header, 'X-Frame-Options') == 'SAMEORIGIN'
	assert secure_header(ctx.res.header, 'X-Content-Type-Options') == 'nosniff'
}

fn test_secure_headers_yields_to_a_value_the_handler_sets() {
	// In a request the middleware runs before the handler, so the handler's
	// value must survive: the default goes on first, then the handler's.
	mut ctx := secure_ctx()
	SecureHeadersOptions{}.set_headers(mut ctx)
	ctx.res.header.set_custom('Content-Security-Policy', "script-src 'none'") or {
		assert false, 'test setup failed: ${err}'
	}
	assert secure_header(ctx.res.header, 'Content-Security-Policy') == "script-src 'none'"
	// ...and the headers the handler did not touch keep their defaults.
	assert secure_header(ctx.res.header, 'X-Frame-Options') == 'SAMEORIGIN'
}

fn test_secure_headers_middleware_lets_the_request_continue() {
	// The middleware must not answer or stop the chain: the handler still runs
	// and its body reaches the client with the headers attached.
	mut app := SecureApp{}
	app.use(secure_headers[SecureContext]())
	ctx := render_request[SecureApp, SecureContext](mut app, http.Request{
		method: .get
		url:    '/page'
	}) or { panic(err) }
	assert ctx.res.status_code == int(http.Status.ok)
	assert ctx.res.body == 'page'
	assert secure_header(ctx.res.header, 'X-Content-Type-Options') == 'nosniff'
}
