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
