// One call decodes the request and validates it.
//
// Binding is what turns an untyped bag of strings into the struct the handler
// actually wants, or into an error naming the field that refused. A JSON body
// decodes into the full type; query and form fill the scalar fields, form
// winning on conflict. The handlers below bind exactly the way user code
// does, driven through `render_request`, so what is asserted is what a route
// receives.
module veb

import net.http
import net.urllib

struct SignupInput {
	name     string @[required; max: 64]
	email    string @[required; email]
	password string @[required; min: 12]
	age      int    @[min: 13]
	nick     string
	active   bool
}

struct SearchInput {
	name   string
	age    int
	active bool
}

struct BindApp {}

struct BindContext {
	Context
}

@['/signup'; post]
fn (app &BindApp) signup(mut ctx BindContext) Result {
	input := ctx.bind[SignupInput]() or {
		return ctx.request_error(err.msg())
	}
	return ctx.text('${input.name}:${input.email}:${input.age}:${input.nick}:${input.active}')
}

@['/search'; get; post]
fn (app &BindApp) search(mut ctx BindContext) Result {
	input := ctx.bind[SearchInput]() or {
		return ctx.request_error(err.msg())
	}
	return ctx.text('${input.name}:${input.age}')
}

// bind_request posts or gets one body through the dispatcher.
fn bind_request(method http.Method, url string, data string, content_type string) &Context {
	mut app := BindApp{}
	mut header := http.new_header_from_map({
		http.CommonHeader.host: 'localhost'
	})
	if content_type != '' {
		header.set(.content_type, content_type)
	}
	header.set(.content_length, '${data.len}')
	return render_request[BindApp, BindContext](mut app, http.Request{
		method: method
		url:    url
		data:   data
		header: header
	}) or { panic(err) }
}

fn valid_signup_json() string {
	return '{"name":"amy","email":"amy@example.com","password":"twelve-chars-here","age":20,"nick":"a","active":true}'
}

fn test_bind_decodes_a_json_body_into_the_struct() {
	ctx := bind_request(.post, '/signup', valid_signup_json(), 'application/json')
	assert ctx.res.status_code == int(http.Status.ok)
	assert ctx.res.body == 'amy:amy@example.com:20:a:true'
}

fn test_bind_recognizes_json_media_types_without_case_or_parameters() {
	for content_type in ['Application/JSON', 'application/json; charset=utf-8',
		'APPLICATION/JSON ; charset=UTF-8'] {
		ctx := bind_request(.post, '/signup', valid_signup_json(), content_type)
		assert ctx.res.status_code == int(http.Status.ok), content_type
		assert ctx.res.body == 'amy:amy@example.com:20:a:true', content_type
	}
}

fn test_bind_does_not_treat_json_substrings_as_the_json_media_type() {
	for content_type in ['application/jsonp', 'application/json-seq', 'text/application/json',
		'text/plain; note=application/json'] {
		ctx := bind_request(.post, '/search?name=query&age=20', '{"name":"body","age":30}',
			content_type)
		assert ctx.res.status_code == int(http.Status.ok), content_type
		assert ctx.res.body == 'query:20', content_type
	}
}

fn test_bind_rejects_a_missing_required_field() {
	ctx := bind_request(.post, '/signup', '{"email":"amy@example.com","password":"twelve-chars-here","age":20}',
		'application/json')
	assert ctx.res.status_code == int(http.Status.bad_request)
	assert ctx.res.body.contains('name')
}

fn test_bind_rejects_a_short_password() {
	ctx := bind_request(.post, '/signup', '{"name":"amy","email":"amy@example.com","password":"short","age":20}',
		'application/json')
	assert ctx.res.status_code == int(http.Status.bad_request)
	assert ctx.res.body.contains('password')
}

fn test_bind_rejects_a_bad_email() {
	ctx := bind_request(.post, '/signup', '{"name":"amy","email":"not-an-email","password":"twelve-chars-here","age":20}',
		'application/json')
	assert ctx.res.status_code == int(http.Status.bad_request)
	assert ctx.res.body.contains('email')
}

fn test_bind_rejects_an_underage_value() {
	ctx := bind_request(.post, '/signup', '{"name":"amy","email":"amy@example.com","password":"twelve-chars-here","age":12}',
		'application/json')
	assert ctx.res.status_code == int(http.Status.bad_request)
	assert ctx.res.body.contains('age')
}

fn test_bind_rejects_a_body_that_is_not_an_object() {
	ctx := bind_request(.post, '/signup', '[1,2]', 'application/json')
	assert ctx.res.status_code == int(http.Status.bad_request)
}

fn test_bind_fills_scalars_from_the_query() {
	ctx := bind_request(.get, '/search?name=amy&age=20', '', '')
	assert ctx.res.status_code == int(http.Status.ok)
	assert ctx.res.body == 'amy:20'
}

fn test_bind_rejects_an_unparsable_query_int() {
	// The value cannot fill an `int`, so it is an error rather than a
	// silently coerced zero.
	ctx := bind_request(.get, '/search?name=amy&age=abc', '', '')
	assert ctx.res.status_code == int(http.Status.bad_request)
	assert ctx.res.body.contains('age')
}

fn test_bind_fills_scalars_from_the_form() {
	ctx := bind_request(.post, '/search', 'name=amy&age=20', 'application/x-www-form-urlencoded')
	assert ctx.res.status_code == int(http.Status.ok)
	assert ctx.res.body == 'amy:20'
}

fn test_bind_prefers_the_form_over_the_query() {
	ctx := bind_request(.post, '/search?name=amy&age=20', 'name=zed&age=21',
		'application/x-www-form-urlencoded')
	assert ctx.res.status_code == int(http.Status.ok)
	assert ctx.res.body == 'zed:21'
}

fn test_bind_rejects_an_empty_required_string_without_a_min() {
	// `name` carries no `min`, so only the shared required-string check
	// rejects the empty value on the JSON path as it does on the form path.
	ctx := bind_request(.post, '/signup',
		'{"name":"","email":"amy@example.com","password":"twelve-chars-here","age":20}',
		'application/json')
	assert ctx.res.status_code == int(http.Status.bad_request)
	assert ctx.res.body.contains('name')
}

fn test_bind_rejects_empty_required_strings_on_the_json_path() {
	ctx := bind_request(.post, '/signup',
		'{"name":"","email":"","password":"twelve-chars-here","age":20}', 'application/json')
	assert ctx.res.status_code == int(http.Status.bad_request)
	assert ctx.res.body.contains('name') || ctx.res.body.contains('email')
}

fn test_bind_rejects_a_present_but_empty_query_int() {
	ctx := bind_request(.get, '/search?name=amy&age=', '', '')
	assert ctx.res.status_code == int(http.Status.bad_request)
	assert ctx.res.body.contains('age')
}

fn test_bind_rejects_a_present_but_empty_query_bool() {
	ctx := bind_request(.get, '/search?name=amy&age=20&active=', '', '')
	assert ctx.res.status_code == int(http.Status.bad_request)
	assert ctx.res.body.contains('active')
}

fn test_bind_rejects_a_present_but_empty_form_int() {
	ctx := bind_request(.post, '/search', 'name=amy&age=',
		'application/x-www-form-urlencoded')
	assert ctx.res.status_code == int(http.Status.bad_request)
	assert ctx.res.body.contains('age')
}

fn test_bind_rejects_an_empty_form_value_over_a_valid_query_value() {
	// The form wins on conflict, so its empty value must fail even though
	// the query holds a parsable one.
	ctx := bind_request(.post, '/search?name=amy&age=20', 'age=',
		'application/x-www-form-urlencoded')
	assert ctx.res.status_code == int(http.Status.bad_request)
	assert ctx.res.body.contains('age')
}

fn test_bind_accepts_a_valid_form_value_over_an_empty_query_value() {
	ctx := bind_request(.post, '/search?name=amy&age=', 'age=21',
		'application/x-www-form-urlencoded')
	assert ctx.res.status_code == int(http.Status.ok)
	assert ctx.res.body == 'amy:21'
}

// A JSON body fills the same form map a urlencoded body does.
//
// `parse_form` used to glob-match anything that looked like `{...}` and file the
// raw text under a literal `json` key. Two cases follow from that: a handler
// receiving `{"name":"x"}` saw `ctx.form['json'] == '{"name":"x"}'`, and an
// object body with a single trailing space never matched the glob, so it went
// to the urlencoded path, produced no keys at all, and the body vanished while
// the handler still answered 200.
//
// These go through `render_request` rather than a listener, so what is asserted
// is what a route handler actually receives.

struct JsonApp {}

struct JsonContext {
	Context
}

@['/echo'; post; put; patch]
fn (app &JsonApp) echo(mut ctx JsonContext) Result {
	return ctx.text(ctx.form.str())
}

// json_request posts one body with one content type through the dispatcher.
fn json_request(url string, body string, content_type string) &Context {
	return json_method_request(.post, url, body, content_type)
}

fn json_method_request(method http.Method, url string, body string, content_type string) &Context {
	mut app := JsonApp{}
	mut header := http.new_header_from_map({
		http.CommonHeader.host: 'localhost'
	})
	if content_type != '' {
		header.set(.content_type, content_type)
	}
	header.set(.content_length, '${body.len}')
	return render_request[JsonApp, JsonContext](mut app, http.Request{
		method: method
		url:    url
		data:   body
		header: header
	}) or { panic(err) }
}

fn test_a_json_object_body_fills_the_form_map() {
	// The behaviour being added. Before it this was `{'json': '{"name":"x","id":3}'}`.
	ctx := json_request('/echo', '{"name":"x","id":3}', 'application/json')
	assert ctx.res.status_code == int(http.Status.ok)
	assert ctx.form == {
		'name': 'x'
		'id':   '3'
	}
}

fn test_json_values_of_every_scalar_kind_are_read() {
	ctx := json_request('/echo', '{"s":"text","i":7,"f":1.5,"b":true}', 'application/json')
	assert ctx.form == {
		's': 'text'
		'i': '7'
		'f': '1.5'
		'b': 'true'
	}
}

fn test_a_json_object_with_a_trailing_space_is_not_dropped() {
	// The dangerous half of the old bug: the glob did not match, the urlencoded
	// path found no `=`, and the body was silently discarded with a 200.
	ctx := json_request('/echo', '{"name":"x"} ', 'application/json')
	assert ctx.res.status_code == int(http.Status.ok)
	assert ctx.form == {
		'name': 'x'
	}
	assert ctx.req.data == '{"name":"x"} '
}

fn test_a_charset_suffixed_json_content_type_is_recognised() {
	for content_type in [
		'application/json; charset=utf-8',
		'Application/JSON',
		'APPLICATION/JSON; charset=UTF-8',
		' \tApplication/Json \t; charset=utf-8',
	] {
		ctx := json_request('/echo', '{"name":"x"}', content_type)
		assert ctx.res.status_code == int(http.Status.ok), content_type
		assert ctx.form == {
			'name': 'x'
		}, content_type
	}
}

fn test_json_nested_values_and_null_fields_are_skipped() {
	body := '{"name":"x","object":{"name":"nested"},"array":[1,2],"empty":null}'
	ctx := json_request('/echo', body, 'application/json')
	assert ctx.res.status_code == int(http.Status.ok)
	assert ctx.form == {
		'name': 'x'
	}
	assert ctx.req.data == body
	assert ctx.files.len == 0
}

fn test_json_objects_with_surrounding_whitespace_are_accepted() {
	for body in [' \r\n\t{"name":"x"}\n\t ', ' \t{}\r\n'] {
		ctx := json_request('/echo', body, 'application/json')
		assert ctx.res.status_code == int(http.Status.ok)
		assert ctx.form == if body.contains('name') {
			{
				'name': 'x'
			}
		} else {
			map[string]string{}
		}
		assert ctx.req.data == body
	}
}

fn test_a_urlencoded_body_still_goes_through_the_urlencoded_path() {
	ctx := json_request('/echo', 'name=x&id=3', 'application/x-www-form-urlencoded')
	assert ctx.form == {
		'name': 'x'
		'id':   '3'
	}
}

fn test_json_is_decoded_for_post_put_and_patch() {
	for method in [http.Method.post, .put, .patch] {
		ctx := json_method_request(method, '/echo', '{"name":"x"}', 'application/json')
		assert ctx.res.status_code == int(http.Status.ok)
		assert ctx.form == {
			'name': 'x'
		}
	}
}

fn test_json_is_not_guessed_from_the_body() {
	for content_type in ['', 'text/plain', 'application/x-www-form-urlencoded'] {
		ctx := json_request('/echo', '{"name":"x"}', content_type)
		assert ctx.res.status_code == int(http.Status.ok)
		assert ctx.form.len == 0
		assert ctx.req.data == '{"name":"x"}'
	}
}

fn test_a_json_body_that_is_not_an_object_is_an_error() {
	for body in ['null', ' \r\nnull\t ', '[]', '[{"id":3}]', '"text"', '3', '1.5', 'true', 'false'] {
		ctx := json_request('/echo', body, 'application/json')
		assert ctx.res.status_code == int(http.Status.bad_request), body
		assert ctx.res.body.starts_with('Failed to parse form data:'), body
	}
}

fn test_malformed_json_is_an_error() {
	for body in ['', ' \r\n\t ', '{', '{"name":}', '{"name":"x"} trailing'] {
		ctx := json_request('/echo', body, 'application/json')
		assert ctx.res.status_code == int(http.Status.bad_request), body
	}
}

fn test_tls_json_parsing_uses_the_existing_bad_request_policy() ! {
	mut app := JsonApp{}
	routes := generate_routes[JsonApp, JsonContext](app)!
	params := &SslRequestParams{
		// The TLS dispatcher stores a type-erased pointer to this live application.
		global_app: unsafe { voidptr(&app) }
		routes:     &routes
	}
	for body in ['null', '[]', '3', '{'] {
		if _ := handle_ssl_request[JsonApp, JsonContext](http.Request{
			method: .post
			url:    '/echo'
			header: http.new_header(key: .content_type, value: 'application/json')
			data:   body
		}, params, none) {
			assert false, 'TLS must select its 400 response for ${body}'
		}
	}
	ctx := handle_ssl_request[JsonApp, JsonContext](http.Request{
		method: .post
		url:    '/echo'
		header: http.new_header(key: .content_type, value: 'Application/JSON; charset=utf-8')
		data:   '{"name":"x"}'
	}, params, none) or { panic('TLS rejected a JSON object') }
	assert ctx.res.status_code == int(http.Status.ok)
	assert ctx.form == {
		'name': 'x'
	}
	assert ctx.req.data == '{"name":"x"}'
}

// In-process tests for signed-cookie sessions. No network involved.
fn session_test_request(cookie_pair string) http.Request {
	mut headers := {
		'Host': '127.0.0.1'
	}
	mut cookie_name := ''
	mut cookie_value := ''
	if cookie_pair != '' {
		headers['Cookie'] = cookie_pair
		kv := cookie_pair.split_nth('=', 2)
		if kv.len == 2 {
			cookie_name = kv[0]
			cookie_value = kv[1]
		}
	}
	mut req := http.Request{
		method: .get
		url:    '/'
		header: http.new_custom_header_from_map(headers) or { panic(err) }
	}
	if cookie_name != '' {
		// Mirror the wire parser, which fills req.cookies from the header.
		req.add_cookie(http.Cookie{
			name:  cookie_name
			value: cookie_value
		})
	}
	return req
}

fn session_roundtrip(opts SessionOptions, values map[string]string) Session {
	mut save_ctx := &Context{
		req: session_test_request('')
	}
	mut s := save_ctx.session(opts)
	for key, value in values {
		s.set(key, value)
	}
	save_ctx.save_session(s)
	set_cookie := save_ctx.res.header.get(.set_cookie) or { panic('missing Set-Cookie') }
	cookie_pair := set_cookie.all_before(';')
	mut load_ctx := &Context{
		req: session_test_request(cookie_pair)
	}
	return load_ctx.session(opts)
}

fn test_session_roundtrip() {
	opts := SessionOptions{
		secret: 'test-secret-that-is-long-enough'
	}
	loaded := session_roundtrip(opts, {
		'user': 'ada'
		'role': 'admin'
	})
	assert loaded.get('user') or { '' } == 'ada'
	assert loaded.get('role') or { '' } == 'admin'
	if _ := loaded.get('missing') {
		assert false, 'absent key must be none'
	}
}

fn test_session_roundtrip_empty_keys_and_values() {
	opts := SessionOptions{
		secret: 'test-secret-that-is-long-enough'
	}
	loaded := session_roundtrip(opts, {
		'':      'empty key'
		'empty': ''
		'user':  'ada'
	})
	assert loaded.get('') or { panic('missing empty key') } == 'empty key'
	assert loaded.get('empty') or { panic('missing empty value') } == ''
	assert loaded.get('user') or { panic('missing user') } == 'ada'
	blank := session_roundtrip(opts, {
		'': ''
	})
	assert blank.get('') or { panic('missing empty entry') } == ''
}

fn test_session_rejects_tampering() {
	opts := SessionOptions{
		secret: 'test-secret-that-is-long-enough'
	}
	mut save_ctx := &Context{
		req: session_test_request('')
	}
	mut s := save_ctx.session(opts)
	s.set('user', 'ada')
	save_ctx.save_session(s)
	set_cookie := save_ctx.res.header.get(.set_cookie) or { panic('missing Set-Cookie') }
	mut pair := set_cookie.all_before(';')
	// Tamper with the first payload character: any single base64 change breaks
	// the HMAC. (The last char may hold only zero padding bits, so flipping
	// it is not guaranteed to change the decoded bytes.)
	eq := pair.index('=') or { panic('no = in cookie') }
	rest := pair[eq + 1..]
	flipped_first := if rest[0] == `A` { 'B' } else { 'A' }
	pair = pair[..eq + 1] + flipped_first + rest[1..]
	mut load_ctx := &Context{
		req: session_test_request(pair)
	}
	loaded := load_ctx.session(opts)
	if _ := loaded.get('user') {
		assert false, 'tampered cookie must not load'
	}
}

fn test_session_rejects_wrong_secret_and_expiry() {
	mut save_ctx := &Context{
		req: session_test_request('')
	}
	mut s := save_ctx.session(SessionOptions{
		secret: 'correct-secret'
	})
	s.set('user', 'ada')
	save_ctx.save_session(s)
	set_cookie := save_ctx.res.header.get(.set_cookie) or { panic('missing Set-Cookie') }
	pair := set_cookie.all_before(';')

	mut wrong_ctx := &Context{
		req: session_test_request(pair)
	}
	wrong := wrong_ctx.session(SessionOptions{
		secret: 'wrong-secret'
	})
	if _ := wrong.get('user') {
		assert false, 'wrong secret must not load'
	}

	expired_opts := SessionOptions{
		secret:  'correct-secret'
		max_age: -100
	}
	mut exp_ctx := &Context{
		req: session_test_request('')
	}
	mut exp_session := exp_ctx.session(expired_opts)
	exp_session.set('user', 'ada')
	exp_ctx.save_session(exp_session)
	exp_cookie := exp_ctx.res.header.get(.set_cookie) or { panic('missing Set-Cookie') }
	mut load_ctx := &Context{
		req: session_test_request(exp_cookie.all_before(';'))
	}
	if _ := load_ctx.session(expired_opts).get('user') {
		assert false, 'expired session must not load'
	}
}

fn test_session_empty_secret_loads_and_saves_nothing() {
	mut save_ctx := &Context{
		req: session_test_request('')
	}
	opts := SessionOptions{
		secret: ''
	}
	mut s := save_ctx.session(opts)
	s.set('user', 'ada')
	save_ctx.save_session(s)
	if _ := save_ctx.res.header.get(.set_cookie) {
		assert false, 'empty secret must not set a cookie'
	}
}

fn test_session_clear_deletes_cookie() {
	opts := SessionOptions{
		secret: 'test-secret-that-is-long-enough'
	}
	mut ctx := &Context{
		req: session_test_request('veb_session=anything')
	}
	ctx.clear_session(opts)
	set_cookie := ctx.res.header.get(.set_cookie) or { panic('missing Set-Cookie') }
	assert set_cookie.contains('veb_session=')
	// Negative max-age is rendered as Max-Age=0: the browser deletes it.
	assert set_cookie.contains('Max-Age=0')
}

struct MetadataContext {
	Context
}

struct MetadataApp {
	Middleware[MetadataContext]
}

@['/items/:id'; get; delete; host: 'example.test']
fn (app &MetadataApp) item(mut ctx MetadataContext, id int) Result {
	return ctx.text(id.str())
}

@['/search'; get; post]
fn (app &MetadataApp) search(mut ctx MetadataContext, query string, page int) Result {
	return ctx.text('${query}:${page}')
}

@['/health'; get]
fn (app &MetadataApp) health(mut ctx MetadataContext) Result {
	return ctx.text('ok')
}

fn test_shared_route_metadata_keeps_arguments_hosts_and_middleware() {
	mut app := MetadataApp{}
	app.route_use('/items/:id', handler: fn (mut ctx MetadataContext) bool { return true })
	app.route_use('/search',
		after:   true
		handler: fn (mut ctx MetadataContext) bool { return true }
	)
	routes := generate_routes[MetadataApp, MetadataContext](app)!
	assert routes.len == 3
	item := routes['item'] or { panic('missing item route') }
	assert item.path == '/items/:id'
	assert item.words == ['items', ':id']
	assert item.methods == [http.Method.get, .delete]
	assert item.host == 'example.test'
	assert item.parameter_names == ['id']
	assert item.middlewares.len == 1
	assert item.after_middlewares.len == 0
	search := routes['search'] or { panic('missing search route') }
	assert search.parameter_names == ['query', 'page']
	assert search.middlewares.len == 0
	assert search.after_middlewares.len == 1
	health := routes['health'] or { panic('missing health route') }
	assert health.parameter_names.len == 0
	assert health.words == ['health']
}

struct ImplicitCtxApp {}

@['/implicit/:user/post/:id']
fn (app &ImplicitCtxApp) implicit_two(user string, id int) Result {
	return ctx.text('${user}|${id}')
}

@['/explicit/:user/post/:id']
fn (app &ImplicitCtxApp) explicit_two(mut ctx Context, user string, id int) Result {
	return ctx.text('${user}|${id}')
}

@['/implicit/:id']
fn (app &ImplicitCtxApp) implicit_one(id int) Result {
	return ctx.text('id ${id}')
}

@['/wide/:id']
fn (app &ImplicitCtxApp) implicit_wide(id u32) Result {
	return ctx.text('wide ${id}')
}

@['/form'; post]
fn (app &ImplicitCtxApp) implicit_form(name string, admin bool) Result {
	return ctx.text('${name}|${admin}')
}

@['/none']
fn (app &ImplicitCtxApp) implicit_none() Result {
	return ctx.text('none')
}

fn test_route_parameters_of_handlers_with_an_implicit_context() {
	app := &ImplicitCtxApp{}
	routes := generate_routes[ImplicitCtxApp, Context](app)!
	expected_names := {
		'implicit_two':  ['user', 'id']
		'explicit_two':  ['user', 'id']
		'implicit_one':  ['id']
		'implicit_wide': ['id']
		'implicit_form': ['name', 'admin']
		'implicit_none': []string{}
	}
	expected_kinds := {
		'implicit_two':  [ParamKind.string_, .integer]
		'explicit_two':  [ParamKind.string_, .integer]
		'implicit_one':  [ParamKind.integer]
		'implicit_wide': [ParamKind.other]
		'implicit_form': [ParamKind.string_, .boolean]
		'implicit_none': []ParamKind{}
	}
	assert routes.len == expected_names.len
	for name, names in expected_names {
		route := routes[name] or { panic('missing route ${name}') }
		assert route.parameter_names == names, name
		assert route.parameter_kinds == expected_kinds[name], name
	}

	args := {
		'implicit_two':  ['bob', '7']
		'explicit_two':  ['bob', '7']
		'implicit_one':  ['7']
		'implicit_wide': ['8']
		'implicit_form': ['bob', 'true']
		'implicit_none': []string{}
	}
	bodies := {
		'implicit_two':  'bob|7'
		'explicit_two':  'bob|7'
		'implicit_one':  'id 7'
		'implicit_wide': 'wide 8'
		'implicit_form': 'bob|true'
		'implicit_none': 'none'
	}
	for name, body in bodies {
		mut ctx := Context{}
		route := routes[name] or { panic('missing route ${name}') }
		route.handler(voidptr(app), voidptr(&ctx), args[name])
		assert ctx.res.body == body, name
	}

	for info in route_info[ImplicitCtxApp, Context](app)! {
		match info.name {
			'implicit_two', 'explicit_two' {
				assert info.parameter_types == ['string', 'integer'], info.name
			}
			'implicit_one' {
				assert info.parameter_types == ['integer']
			}
			'implicit_form' {
				assert info.parameter_types == ['string', 'boolean']
			}
			else {}
		}
	}
}

fn test_controller_metadata_flag_preserves_dispatch_and_middleware() {
	mut app := MetadataApp{}
	app.route_use('/items/:id',
		handler: fn (mut ctx MetadataContext) bool {
			ctx.res.header.set_custom('X-Metadata-Test', 'visited') or { panic(err) }
			return true
		}
	)
	ctrl := controller[MetadataApp, MetadataContext]('/api', mut app)!
	$if veb_skip_route_metadata ? {
		assert ctrl.documented_routes.len == 0
	} $else {
		assert ctrl.documented_routes.any(it.path == '/items/:id')
	}
	mut url := urllib.parse_request_uri('/api/items/7')!
	ctx := &Context{
		req: http.Request{
			method: .get
			url:    '/api/items/7'
		}
	}
	completed := ctrl.handler(ctx, mut url, 'example.test')
	assert completed.res.body == '7'
	header_value := completed.res.header.get_custom('X-Metadata-Test') or { '' }
	assert header_value == 'visited'
}

struct SharedDispatchContext {
	Context
}

@[heap]
struct SharedDispatchApp {
	Middleware[SharedDispatchContext]
}

@['/:path...'; get]
fn (mut app SharedDispatchApp) fallback(mut ctx SharedDispatchContext, path string) Result {
	return ctx.text('fallback:${path}')
}

@['/api/:path...'; get]
fn (mut app SharedDispatchApp) api_fallback(mut ctx SharedDispatchContext, path string) Result {
	return ctx.text('api:${path}')
}

@['/api/items/:id'; get; delete]
fn (mut app SharedDispatchApp) item(mut ctx SharedDispatchContext, id int) Result {
	return ctx.text('item:${id}')
}

@['/fixed'; get; host: 'example.test']
fn (mut app SharedDispatchApp) fixed(mut ctx SharedDispatchContext) Result {
	return ctx.text('fixed')
}

fn shared_dispatch_request(method http.Method, path string, host string) &Context {
	mut app := &SharedDispatchApp{}
	app.route_use('/fixed',
		handler: fn (mut ctx SharedDispatchContext) bool {
			if ctx.query['block'] == '1' {
				ctx.text('blocked-before')
				return false
			}
			ctx.req.header.add_custom('X-Before', 'yes') or { panic(err) }
			return true
		}
	)
	app.use(
		after:   true
		handler: fn (mut ctx SharedDispatchContext) bool {
			ctx.res.body += ':global-after'
			return true
		}
	)
	app.route_use('/fixed',
		after:   true
		handler: fn (mut ctx SharedDispatchContext) bool {
			assert ctx.req.header.get_custom('X-Before') or { '' } == 'yes'
			ctx.res.body += ':route-after'
			return true
		}
	)
	routes := generate_routes[SharedDispatchApp, SharedDispatchContext](app) or { panic(err) }
	return handle_request_and_route[SharedDispatchApp, SharedDispatchContext](mut app,
		http.Request{
			method: method
			url:    path
			header: http.new_header_from_map({
				http.CommonHeader.host: host
			})
		}, 0, RequestParams{ routes: &routes })
}

fn test_shared_dispatch_preserves_variadic_host_and_middleware_rules() {
	assert shared_dispatch_request(.get, '/other/path', 'example.test').res.body == 'fallback:/other/path:global-after'
	assert shared_dispatch_request(.get, '/api/other/path', 'example.test').res.body == 'api:other/path:global-after'
	assert shared_dispatch_request(.get, '/api/items/42', 'example.test').res.body == 'item:42:global-after'
	assert shared_dispatch_request(.delete, '/api/items/43', 'example.test').res.body == 'item:43:global-after'
	assert shared_dispatch_request(.get, '/fixed', 'example.test').res.body == 'fixed:global-after:route-after'
	assert shared_dispatch_request(.get, '/fixed', 'other.test').res.body == 'fallback:/fixed:global-after'
	// /fixed is registered for `get` on example.test, so a POST is still not
	// handled. It is now a 405 rather than a 404, because the path does belong to
	// a route.
	assert shared_dispatch_request(.post, '/fixed', 'example.test').res.status_code == 405
	assert shared_dispatch_request(.get, '/fixed?block=1', 'example.test').res.body == 'blocked-before'
}

// A wrong method returns 405 with an Allow header.
struct MethodApp {}

struct MethodContext {
	Context
}

fn (app &MethodApp) index(mut ctx MethodContext) Result {
	return ctx.text('index')
}

@['/'; post]
fn (app &MethodApp) root_post(mut ctx MethodContext) Result {
	return ctx.text('root post')
}

@['/only-get']
fn (app &MethodApp) only_get(mut ctx MethodContext) Result {
	return ctx.text('got it')
}

@['/two-verbs'; get; delete]
fn (app &MethodApp) two_verbs(mut ctx MethodContext) Result {
	return ctx.text('either is fine')
}

@['/param/:id'; put]
fn (app &MethodApp) param_put(mut ctx MethodContext, id int) Result {
	return ctx.text('put ${id}')
}

@['/param/:item'; post]
fn (app &MethodApp) param_post(mut ctx MethodContext, item int) Result {
	return ctx.text('post ${item}')
}

@['/same'; get; delete]
fn (app &MethodApp) same_get(mut ctx MethodContext) Result {
	return ctx.text('same get')
}

@['/same'; post; delete]
fn (app &MethodApp) same_post(mut ctx MethodContext) Result {
	return ctx.text('same post')
}

@['/host-only'; get; host: 'example.test']
fn (app &MethodApp) host_get(mut ctx MethodContext) Result {
	return ctx.text('host get')
}

@['/host-only'; post; host: 'example.test']
fn (app &MethodApp) host_post(mut ctx MethodContext) Result {
	return ctx.text('host post')
}

@['/host-only'; put; host: 'other.test']
fn (app &MethodApp) other_host_put(mut ctx MethodContext) Result {
	return ctx.text('other host put')
}

// method_request renders one method and URL through the dispatcher.
fn method_request(method http.Method, url string) &Context {
	return method_host_request(method, url, 'localhost')
}

fn method_host_request(method http.Method, url string, host string) &Context {
	mut app := MethodApp{}
	return render_request[MethodApp, MethodContext](mut app, http.Request{
		method: method
		url:    url
		header: http.new_header_from_map({
			.host: host
		})
	}) or { panic(err) }
}

fn test_a_matching_method_still_answers_200() {
	ctx := method_request(.get, '/only-get')
	assert ctx.res.status_code == int(http.Status.ok)
	assert ctx.res.body == 'got it'
}

fn test_a_wrong_method_answers_405() {
	// The behaviour change itself: this was `404 Not Found`.
	ctx := method_request(.post, '/only-get')
	assert ctx.res.status_code == int(http.Status.method_not_allowed)
}

fn test_a_405_carries_an_allow_header_naming_the_accepted_methods() {
	ctx := method_request(.post, '/only-get')
	assert ctx.res.header.get_custom('Allow') or { '' } == 'GET,HEAD'
}

fn test_405_lists_every_method_a_multi_verb_route_accepts() {
	ctx := method_request(.patch, '/two-verbs')
	assert ctx.res.status_code == int(http.Status.method_not_allowed)
	assert ctx.res.header.get_custom('Allow') or { '' } == 'GET,HEAD,DELETE'
}

fn test_a_parameterised_route_also_reports_405() {
	// A parameterised route must not be mistaken for an unknown path; the client
	// asked for /param/1 with the wrong verb, not for a path that does not exist.
	ctx := method_request(.post, '/param/1')
	assert ctx.res.status_code == int(http.Status.ok)
	assert ctx.res.body == 'post 1'
	wrong_method := method_request(.patch, '/param/1')
	assert wrong_method.res.status_code == int(http.Status.method_not_allowed)
	assert wrong_method.res.header.get_custom('Allow') or { '' } == 'PUT,POST'
}

fn test_405_combines_separate_handlers_and_deduplicates_methods() {
	ctx := method_request(.put, '/same')
	assert ctx.res.status_code == int(http.Status.method_not_allowed)
	assert ctx.res.header.get_custom('Allow') or { '' } == 'GET,HEAD,DELETE,POST'
	assert method_request(.get, '/same').res.body == 'same get'
	assert method_request(.post, '/same').res.body == 'same post'
}

fn test_405_combines_root_handlers_and_the_index_alias() {
	root := method_request(.put, '/')
	assert root.res.status_code == int(http.Status.method_not_allowed)
	assert root.res.header.get_custom('Allow') or { '' } == 'GET,HEAD,POST'
	ctx := method_request(.put, '/index')
	assert ctx.res.status_code == int(http.Status.method_not_allowed)
	assert ctx.res.header.get_custom('Allow') or { '' } == 'GET,HEAD'
	// Empty paths can reach the selector, but are not valid HTTP request URIs.
	app := MethodApp{}
	routes := generate_routes[MethodApp, MethodContext](&app) or { panic(err) }
	selected := select_route_ignoring_method(&routes, urllib.URL{ path: '' }, 'localhost') or { panic('missing route') }
	assert allowed_methods_for_route(&routes, selected, '', 'localhost') == [
		http.Method.get,
		.head,
		.post,
	]
}

fn test_405_combines_only_handlers_for_the_request_host() {
	ctx := method_host_request(.delete, '/host-only', 'example.test')
	assert ctx.res.status_code == int(http.Status.method_not_allowed)
	assert ctx.res.header.get_custom('Allow') or { '' } == 'GET,HEAD,POST'
	other := method_host_request(.delete, '/host-only', 'other.test')
	assert other.res.status_code == int(http.Status.method_not_allowed)
	assert other.res.header.get_custom('Allow') or { '' } == 'PUT'
	unknown := method_host_request(.delete, '/host-only', 'unknown.test')
	assert unknown.res.status_code == int(http.Status.not_found)
	assert unknown.res.header.get_custom('Allow') or { '' } == ''
}

fn test_405_keeps_first_matching_resource_and_host_fallbacks() {
	mut routes := map[string]Route{}
	insert_route_metadata(mut routes, 'parameter', ['/items/:id', 'get', 'host: example.test'], [], [], unsafe { nil }) or { panic(err) }
	insert_route_metadata(mut routes, 'literal', ['/items/fixed', 'put'], [], [], unsafe { nil }) or { panic(err) }
	insert_route_metadata(mut routes, 'other_parameter', ['/items/:name', 'post', 'host: example.test'], [], [], unsafe { nil }) or { panic(err) }
	insert_route_metadata(mut routes, 'fallback', ['/items/:value', 'delete'], [], [], unsafe { nil }) or { panic(err) }
	selected := select_route_ignoring_method(&routes, urllib.URL{ path: '/items/fixed' }, 'example.test') or { panic('missing route') }
	assert selected.name == 'parameter'
	assert allowed_methods_for_route(&routes, selected, '/items/fixed', 'example.test') == [
		http.Method.get,
		.head,
		.post,
		.delete,
	]
	other := select_route_ignoring_method(&routes, urllib.URL{ path: '/items/fixed' }, 'other.test') or { panic('missing route') }
	assert other.name == 'literal'
	assert allowed_methods_for_route(&routes, other, '/items/fixed', 'other.test') == [http.Method.put]
}

fn test_405_keeps_variadic_specificity_and_non_variadic_precedence() {
	mut routes := map[string]Route{}
	insert_route_metadata(mut routes, 'catch_all', ['/:path...', 'delete'], [], [], unsafe { nil }) or { panic(err) }
	insert_route_metadata(mut routes, 'api', ['/api/:path...', 'get'], [], [], unsafe { nil }) or { panic(err) }
	insert_route_metadata(mut routes, 'api_post', ['/api/:other...', 'post'], [], [], unsafe { nil }) or { panic(err) }
	insert_route_metadata(mut routes, 'item', ['/api/items/:id', 'patch'], [], [], unsafe { nil }) or { panic(err) }
	selected := select_route_ignoring_method(&routes, urllib.URL{ path: '/api/other/path' }, '') or { panic('missing route') }
	assert selected.name == 'api'
	assert allowed_methods_for_route(&routes, selected, '/api/other/path', '') == [
		http.Method.get,
		.head,
		.post,
	]
	item := select_route_ignoring_method(&routes, urllib.URL{ path: '/api/items/1' }, '') or { panic('missing route') }
	assert item.name == 'item'
	assert allowed_methods_for_route(&routes, item, '/api/items/1', '') == [http.Method.patch]
}

fn test_an_unknown_path_is_still_a_404() {
	// The companion assertion: fixing 405 must not swallow 404. An unknown path
	// must not answer 405, because no route claimed it.
	ctx := method_request(.get, '/no-such-route')
	assert ctx.res.status_code == int(http.Status.not_found)
	assert ctx.res.header.get_custom('Allow') or { '' } == ''
}

// Build URLs from handler names.
//
// Every redirect, every link in a template and every `Location` header is a
// route path written by hand somewhere else than the route, and renames rot
// them silently. `url_for` reads the same attributes the router reads, so the
// name and the parameters are checked where they are used. It is pure — no
// server, no request — which is what makes it fully testable here.
struct UrlApp {}

struct UrlContext {
	Context
}

@['/']
fn (app &UrlApp) index(mut ctx UrlContext) Result {
	return ctx.text('home')
}

@['/user/:id']
fn (app &UrlApp) user(mut ctx UrlContext, id int) Result {
	return ctx.text('user ${id}')
}

@['/tag/:name']
fn (app &UrlApp) tag(mut ctx UrlContext, name string) Result {
	return ctx.text(name)
}

@['/profile/:id']
fn (app &UrlApp) profile(mut ctx UrlContext, id int) !Result {
	return ctx.text('profile ${id}')
}

@['/items/:category/:id']
fn (app &UrlApp) item(mut ctx UrlContext, category string, id int) Result {
	return ctx.text('${category}/${id}')
}

@['/files/:path...']
fn (app &UrlApp) files(mut ctx UrlContext, path string) Result {
	return ctx.text(path)
}

fn (app &UrlApp) auto_mapped(mut ctx UrlContext) Result {
	return ctx.text('auto')
}

// cache_key is an app helper, not a handler: it returns `string`, so the
// dispatcher never registers a route for it and `url_for` must not either.
fn (app &UrlApp) cache_key() string {
	return 'k'
}

fn test_url_for_builds_a_static_route() {
	assert url_for[UrlApp]('index') or { '' } == '/'
}

fn test_url_for_substitutes_one_parameter() {
	assert url_for[UrlApp]('user', '42') or { '' } == '/user/42'
}

fn test_url_for_resolves_a_fallible_handler() {
	assert url_for[UrlApp]('profile', '42') or { '' } == '/profile/42'
}

fn test_url_for_substitutes_parameters_in_route_order() {
	assert url_for[UrlApp]('item', 'books', '7') or { '' } == '/items/books/7'
}

fn test_url_for_joins_a_variadic_tail() {
	assert url_for[UrlApp]('files', 'a/b/c') or { '' } == '/files/a/b/c'
}

fn test_url_for_resolves_an_auto_mapped_route() {
	// No attribute means `GET /<method name>`, and the builder reads the same
	// rule the router does.
	assert url_for[UrlApp]('auto_mapped') or { '' } == '/auto_mapped'
}

fn test_url_for_rejects_an_unknown_handler() {
	if _ := url_for[UrlApp]('no_such_handler') {
		assert false, 'an unknown handler must be none, not a path'
	}
}

fn test_url_for_rejects_a_missing_parameter() {
	if _ := url_for[UrlApp]('user') {
		assert false, 'a route with an unfilled parameter must be none'
	}
}

fn test_url_for_rejects_an_extra_parameter() {
	// Extra values have nowhere to go; silently dropping them would hide a
	// caller that drifted from the route.
	if _ := url_for[UrlApp]('user', '42', 'spare') {
		assert false, 'surplus parameters must be none, not a longer path'
	}
}

fn test_url_for_escapes_reserved_characters_in_a_segment() {
	assert url_for[UrlApp]('user', 'a?b') or { '' } == '/user/a%3Fb'
	assert url_for[UrlApp]('user', 'a#b') or { '' } == '/user/a%23b'
	assert url_for[UrlApp]('user', 'a b') or { '' } == '/user/a%20b'
	assert url_for[UrlApp]('user', 'a/b') or { '' } == '/user/a%2Fb'
}

fn test_url_for_round_trips_reserved_characters() {
	for value in ['a?b', 'a#b', 'a b', 'a/b', 'a%20b'] {
		built := url_for[UrlApp]('user', value) or { '' }
		segment := built.all_after_last('/')
		assert urllib.path_unescape(segment)! == value
	}
}

fn test_url_for_escapes_each_variadic_component() {
	// Separators stay `/`; reserved characters inside a component are escaped.
	assert url_for[UrlApp]('files', 'a?b/c#d') or { '' } == '/files/a%3Fb/c%23d'
	assert url_for[UrlApp]('files', 'a b', 'c/d') or { '' } == '/files/a%20b/c/d'
}

fn test_url_for_rejects_a_non_handler_helper() {
	// `cache_key` returns `string`, so the dispatcher has no such route.
	if _ := url_for[UrlApp]('cache_key') {
		assert false, 'a non-handler helper must be none, not a path'
	}
}

struct RoutePair {
	url   string
	route string
}

fn (rp RoutePair) test() ?[]string {
	url := rp.url.split('/').filter(it != '')
	route := rp.route.split('/').filter(it != '')
	return route_matches(url, route)
}

fn (rp RoutePair) test_match() {
	rp.test() or { panic('should match: ${rp}') }
}

fn (rp RoutePair) test_no_match() {
	rp.test() or { return }
	panic('should not match: ${rp}')
}

fn (rp RoutePair) test_param(expected []string) {
	res := rp.test() or { panic('should match: ${rp}') }
	assert res == expected
}

fn test_route_no_match() {
	tests := [
		RoutePair{
			url:   '/a'
			route: '/a/b/c'
		},
		RoutePair{
			url:   '/a/'
			route: '/a/b/c'
		},
		RoutePair{
			url:   '/a/b'
			route: '/a/b/c'
		},
		RoutePair{
			url:   '/a/b/'
			route: '/a/b/c'
		},
		RoutePair{
			url:   '/a/c/b'
			route: '/a/b/c'
		},
		RoutePair{
			url:   '/a/c/b/'
			route: '/a/b/c'
		},
		RoutePair{
			url:   '/a/b/c/d'
			route: '/a/b/c'
		},
		RoutePair{
			url:   '/a/b/c'
			route: '/'
		},
	]
	for test in tests {
		test.test_no_match()
	}
}

fn test_route_exact_match() {
	tests := [
		RoutePair{
			url:   '/a/b/c'
			route: '/a/b/c'
		},
		RoutePair{
			url:   '/a/b/c/'
			route: '/a/b/c'
		},
		RoutePair{
			url:   '/a'
			route: '/a'
		},
		RoutePair{
			url:   '/'
			route: '/'
		},
	]
	for test in tests {
		test.test_match()
	}
}

fn test_route_params_match() {
	RoutePair{
		url:   '/a/b/c'
		route: '/:a/b/c'
	}.test_match()

	RoutePair{
		url:   '/a/b/c'
		route: '/a/:b/c'
	}.test_match()

	RoutePair{
		url:   '/a/b/c'
		route: '/a/b/:c'
	}.test_match()

	RoutePair{
		url:   '/a/b/c'
		route: '/:a/b/:c'
	}.test_match()

	RoutePair{
		url:   '/a/b/c'
		route: '/:a/:b/:c'
	}.test_match()

	RoutePair{
		url:   '/one/two/three'
		route: '/:a/:b/:c'
	}.test_match()

	RoutePair{
		url:   '/one/b/c'
		route: '/:a/b/c'
	}.test_match()

	RoutePair{
		url:   '/one/two/three'
		route: '/:a/b/c'
	}.test_no_match()

	RoutePair{
		url:   '/one/two/three'
		route: '/:a/:b/c'
	}.test_no_match()

	RoutePair{
		url:   '/one/two/three'
		route: '/:a/b/:c'
	}.test_no_match()

	RoutePair{
		url:   '/a/b/c/d'
		route: '/:a/:b/:c'
	}.test_no_match()

	RoutePair{
		url:   '/1/2/3/4'
		route: '/:a/:b/:c'
	}.test_no_match()

	RoutePair{
		url:   '/a/b'
		route: '/:a/:b/:c'
	}.test_no_match()

	RoutePair{
		url:   '/1/2'
		route: '/:a/:b/:c'
	}.test_no_match()
}

fn test_route_params() {
	RoutePair{
		url:   '/a/b/c'
		route: '/:a/b/c'
	}.test_param(['a'])

	RoutePair{
		url:   '/one/b/c'
		route: '/:a/b/c'
	}.test_param(['one'])

	RoutePair{
		url:   '/one/two/c'
		route: '/:a/:b/c'
	}.test_param(['one', 'two'])

	RoutePair{
		url:   '/one/two/three'
		route: '/:a/:b/:c'
	}.test_param(['one', 'two', 'three'])

	RoutePair{
		url:   '/one/b/three'
		route: '/:a/b/:c'
	}.test_param(['one', 'three'])
}

fn test_route_params_array_match() {
	// array can only be used on the last word (TODO: add parsing / tests to ensure this)

	RoutePair{
		url:   '/a/b/c'
		route: '/a/b/:c...'
	}.test_match()

	RoutePair{
		url:   '/a/b/c/d'
		route: '/a/b/:c...'
	}.test_match()

	RoutePair{
		url:   '/a/b/c/d/e'
		route: '/a/b/:c...'
	}.test_match()

	RoutePair{
		url:   '/one/b/c/d/e'
		route: '/:a/b/:c...'
	}.test_match()

	RoutePair{
		url:   '/one/two/c/d/e'
		route: '/:a/:b/:c...'
	}.test_match()

	RoutePair{
		url:   '/one/two/three/four/five'
		route: '/:a/:b/:c...'
	}.test_match()

	RoutePair{
		url:   '/a/b'
		route: '/:a/:b/:c...'
	}.test_no_match()

	RoutePair{
		url:   '/a/b/'
		route: '/:a/:b/:c...'
	}.test_no_match()
}

fn test_route_params_array() {
	RoutePair{
		url:   '/a/b/c'
		route: '/a/b/:c...'
	}.test_param(['c'])

	RoutePair{
		url:   '/a/b/c/d'
		route: '/a/b/:c...'
	}.test_param(['c/d'])

	RoutePair{
		url:   '/a/b/c/d/'
		route: '/a/b/:c...'
	}.test_param(['c/d'])

	RoutePair{
		url:   '/a/b/c/d/e'
		route: '/a/b/:c...'
	}.test_param(['c/d/e'])

	RoutePair{
		url:   '/one/b/c/d/e'
		route: '/:a/b/:c...'
	}.test_param(['one', 'c/d/e'])

	RoutePair{
		url:   '/one/two/c/d/e'
		route: '/:a/:b/:c...'
	}.test_param(['one', 'two', 'c/d/e'])

	RoutePair{
		url:   '/one/two/three/d/e'
		route: '/:a/:b/:c...'
	}.test_param(['one', 'two', 'three/d/e'])
}

fn test_route_index_path() {
	RoutePair{
		url:   '/'
		route: '/:path...'
	}.test_param(['/'])

	RoutePair{
		url:   '/foo/bar'
		route: '/:path...'
	}.test_param(['/foo/bar'])
}

// Coverage for the free `controller_host` function. `register_host_controller`
// is already covered (vlib/veb/tests/register_host_controller_test.v), but it
// asserts only what the method appends to `Controller.controllers`. This locks
// the value `controller_host` returns: the path the inner controller was built
// with, and the host it was given, plus the fact that the handler is populated.
//
// The handler is never called, so no socket and no `not_found` resolution.
struct ChCtx {
	veb.Context
}

struct ChSubApp {}

pub fn (app &ChSubApp) index(mut ctx ChCtx) veb.Result {
	return ctx.text('sub')
}

struct ChMainApp {
	veb.Controller
}

pub fn (app &ChMainApp) index(mut ctx ChCtx) veb.Result {
	return ctx.text('main')
}

fn test_controller_host_sets_the_host_on_the_controller_it_returns() {
	mut sub := &ChSubApp{}

	ctrl := controller_host[ChSubApp, ChCtx]('example.com', '/', mut sub)!

	assert ctrl.path == '/'
	assert ctrl.host == 'example.com'
	assert !isnil(ctrl.handler)
}

fn test_controller_host_keeps_the_path_it_was_given() {
	mut sub := &ChSubApp{}

	ctrl := controller_host[ChSubApp, ChCtx]('api.example.com', '/api/v1/', mut sub)!

	assert ctrl.path == '/api/v1/'
	assert ctrl.host == 'api.example.com'
}

fn test_controller_host_returns_a_handle_that_can_be_registered() {
	mut sub := &ChSubApp{}
	mut app := &ChMainApp{}

	ctrl := controller_host[ChSubApp, ChCtx]('example.com', '/', mut sub)!
	app.controllers << ctrl

	assert app.controllers.len == 1
	assert app.controllers[0].host == 'example.com'
	assert app.controllers[0].path == '/'
}

struct MountedUrlApp {
	Controller
}

fn test_url_for_round_trips_through_dispatch() {
	mut app := UrlApp{}
	mut parent := MountedUrlApp{}
	parent.register_controller[UrlApp, UrlContext]('/api', mut app)!
	for value in ['a/b', 'a%2Fb', '/first', 'last/', 'a/b c+?'] {
		path := url_for[UrlApp]('tag', value) or { panic('missing route') }
		ctx := render_request[UrlApp, UrlContext](mut app, http.Request{ method: .get, url: path })!
		assert ctx.res.body == value
		mounted := render_request[MountedUrlApp, UrlContext](mut parent, http.Request{ method: .get, url: '/api' + path })!
		assert mounted.res.body == value
	}
	double := render_request[MountedUrlApp, UrlContext](mut parent, http.Request{ method: .get, url: '/api//tag/a%2fb' })!
	assert double.res.body == 'a/b'
	wrong := render_request[UrlApp, UrlContext](mut app, http.Request{ method: .post, url: '/tag/a%2fb' })!
	assert wrong.res.status_code == 405
}

struct RootParameterApp {}

@['/:name']
fn (app &RootParameterApp) echo(mut ctx UrlContext, name string) Result {
	return ctx.text(name)
}

fn test_root_controller_preserves_a_leading_encoded_slash() {
	mut child := RootParameterApp{}
	mut parent := MountedUrlApp{}
	parent.register_controller[RootParameterApp, UrlContext]('/', mut child)!
	for value in ['/first', '/'] {
		path := url_for[RootParameterApp]('echo', value) or { panic('missing route') }
		ctx := render_request[MountedUrlApp, UrlContext](mut parent, http.Request{ method: .get, url: path })!
		assert ctx.res.body == value
	}
}

fn test_binding_bounds_for_integer_widths() {
	validate_bound_value(BoundIntegerInput{ quantity: 10, delta: 0, small: 0 })!
	validate_bound_value(BoundIntegerInput{ quantity: 1, wide: 4294967295, extra: 4294967295 })!
	for input in [
		BoundIntegerInput{ quantity: 1, wide: 4294967296 },
		BoundIntegerInput{ quantity: 1, extra: 4294967296 },
		BoundIntegerInput{ quantity: 5000 },
		BoundIntegerInput{ quantity: 1, delta: -3 },
		BoundIntegerInput{ quantity: 1, small: 11 },
		BoundIntegerInput{ quantity: 1, count: u64(1) << 63 },
	] {
		validate_bound_value(input) or { continue }
		assert false, input.str()
	}
}

struct BoundIntegerInput {
	quantity u32 @[min: 1; max: 10]
	delta    i64 @[min: 0]
	small    u8  @[max: 10]
	count    u64 @[max: 100]
	wide     u64 @[max: 4294967295]
	extra    i64 @[max: 4294967295]
}
