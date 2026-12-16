// vrender_test.v - `render_request`, the in-process render path.
//
// The point of these tests is that a route can be rendered without a listener.
// veb's own suite has done this by hand since long before this helper existed
// (route_arguments_test.v, cors_before_request_test.v,
// middleware_response_lifetime_test.v all build a `RequestParams` and call the
// dispatcher directly); this file pins the single public way to do it, so an app
// does not have to know veb's internals to test a route or export a site.
//
// The last test is the one that would fail if `render_request` ever started a
// server: it renders, then asserts the context's connection is nil. A helper
// that quietly opened a port would still pass every assertion below, which is
// exactly why it gets one of its own.
module veb

import net.http

// VrenderApp is deliberately small. The point is the entry path, not the routes.
struct VrenderApp {
	veb.StaticHandler
}

struct VrenderContext {
	veb.Context
}

@['/']
fn (mut app VrenderApp) index(mut ctx VrenderContext) Result {
	return ctx.text('home')
}

@['/docs/getting-started']
fn (mut app VrenderApp) getting_started(mut ctx VrenderContext) Result {
	return ctx.text('getting started')
}

// vrender_request renders one URL through the same path a server request takes.
fn vrender_request(url string) &Context {
	mut app := VrenderApp{}
	return render_request[VrenderApp, VrenderContext](mut app, http.Request{
		method: .get
		url:    url
	}) or { panic(err) }
}

fn test_render_request_answers_the_route_body() {
	assert vrender_request('/').res.body == 'home'
	assert vrender_request('/docs/getting-started').res.body == 'getting started'
}

fn test_render_request_reports_a_200_for_a_route_that_answered() {
	// Not merely "not an error": `res.status_code` is filled by the same
	// `send_response_to_client` the server path uses, so a route that answered
	// 200 in a browser answers 200 here.
	assert vrender_request('/').res.status_code == int(http.Status.ok)
}

fn test_render_request_of_an_unknown_path_is_a_404() {
	// The export case that matters: a static site writes its 404 page through
	// the same route table, and a renderer that returned an empty body instead
	// of a 404 would ship a blank error page.
	ctx := vrender_request('/no-such-page')
	assert ctx.res.status_code == int(http.Status.not_found)
	assert ctx.res.body != ''
}

fn test_render_request_does_not_open_a_connection() {
	// The load-bearing assertion of this file. `Context.conn` stays nil and
	// `takeover_mode` stays `.none`, so `send_response_to_client` has nothing to
	// write to - which is what makes this usable without a port, and what a
	// future change that "helpfully" started a listener would break.
	ctx := vrender_request('/')
	assert ctx.conn == unsafe { nil }
	assert ctx.takeover_mode == .none
	assert ctx.done
}

fn test_render_request_is_repeatable() {
	// The route table is generated per call, so the second render does not see
	// state left by the first. A static export renders every route in sequence
	// through one app, which is the shape that would leak if it did not.
	mut app := VrenderApp{}
	req := http.Request{
		method: .get
		url:    '/'
	}
	first := render_request[VrenderApp, VrenderContext](mut app, req) or { panic(err) }
	second := render_request[VrenderApp, VrenderContext](mut app, req) or { panic(err) }
	assert first.res.body == second.res.body
}

struct VrenderInvalidApp {}

@['/invalid']
fn (app &VrenderInvalidApp) invalid(mut ctx VrenderContext) string {
	return 'invalid handler'
}

fn test_render_request_reports_invalid_route_configuration() {
	mut app := VrenderInvalidApp{}
	render_request[VrenderInvalidApp, VrenderContext](mut app, http.Request{ url: '/invalid' }) or {
		assert err.msg().contains('invalid return type')
		return
	}
	assert false, 'invalid routes must not produce an empty successful context'
}

struct VrenderControllerApp {
	Controller
}

struct VrenderController {}

struct VrenderExtendedContext {
	Context
mut:
	message string
}

fn (app &VrenderController) index(mut ctx VrenderExtendedContext) Result {
	ctx.message = 'controller response'
	return ctx.text(ctx.message)
}

fn test_render_request_dispatches_registered_controllers() {
	mut app := VrenderControllerApp{}
	mut ctrl := VrenderController{}
	app.register_controller[VrenderController, VrenderExtendedContext]('/nested', mut ctrl) or {
		panic(err)
	}
	ctx := render_request[VrenderControllerApp, VrenderExtendedContext](mut app, http.Request{
		url: '/nested/'
	}) or { panic(err) }
	assert ctx.res.body == 'controller response'
	assert ctx.res.status_code == int(http.Status.ok)
	assert ctx.conn == unsafe { nil }
}

fn test_render_request_rejects_duplicate_controllers() {
	mut app := VrenderControllerApp{}
	mut first := VrenderController{}
	mut second := VrenderController{}
	app.register_controller[VrenderController, VrenderExtendedContext]('/nested', mut first) or {
		panic(err)
	}
	app.register_controller[VrenderController, VrenderExtendedContext]('/nested', mut second) or {
		panic(err)
	}
	render_request[VrenderControllerApp, VrenderExtendedContext](mut app, http.Request{
		url: '/nested/'
	}) or {
		assert err.msg().contains('duplicate controller')
		return
	}
	assert false, 'conflicting controllers must be reported'
}

// Coverage for `filter_html`, the function the template compiler emits for a
// `$veb.html()` interpolation.
//
// Nothing in the tree calls `filter_html` from a test: the veb template tests
// exercise `$tmpl`-generated code, which reaches it only through the generated
// `veb__filter` wrapper. It is the one place in the module where a
// user-controlled string is turned into markup, so it deserves direct
// assertions.
//
// The compile-time branch is `$if T is string`, and inside it the trusted type
// is recognised by its exact name. That makes the type-dispatch observable, so
// the interesting cases are the ones a caller can actually hit: a plain string,
// a `veb.RawHtml`, a *different* alias of string, and the non-string types that
// fall through to `str()`.

// UntrustedHtml is a second alias of `string`, declared in this module. The
// escaping decision is made by matching the name `veb.RawHtml` exactly, so this
// must be escaped rather than emitted verbatim.
type UntrustedHtml = string

struct Named {
pub:
	name string = 'x'
	age  int    = 7
}

// ---------------------------------------------------------------------
// string: the case that matters
// ---------------------------------------------------------------------

fn test_filter_html_escapes_the_five_special_characters() {
	assert veb.filter_html('<') == '&lt;'
	assert veb.filter_html('>') == '&gt;'
	assert veb.filter_html('&') == '&amp;'
	assert veb.filter_html('"') == '&#34;'
	assert veb.filter_html("'") == '&#39;'
	// All five in one string, in both orders, so the escaping is not
	// order-dependent.
	assert veb.filter_html('<>&"\'') == '&lt;&gt;&amp;&#34;&#39;'
	assert veb.filter_html('\'"&><') == '&#39;&#34;&amp;&gt;&lt;'
}

fn test_filter_html_leaves_text_without_specials_alone() {
	assert veb.filter_html('') == ''
	assert veb.filter_html('plain text') == 'plain text'
	assert veb.filter_html('a b\tc\nd') == 'a b\tc\nd'
	assert veb.filter_html('ünïcödé') == 'ünïcödé'
}

fn test_filter_html_escapes_a_typical_injection_attempt() {
	attack := '<script>alert("xss")</script>'
	out := veb.filter_html(attack)
	assert out == '&lt;script&gt;alert(&#34;xss&#34;)&lt;/script&gt;'
	assert out.contains('<script>') == false
}

// ---------------------------------------------------------------------
// veb.RawHtml is emitted verbatim
// ---------------------------------------------------------------------

fn test_filter_html_emits_raw_html_verbatim() {
	assert veb.filter_html(veb.RawHtml('<b>bold</b>')) == '<b>bold</b>'
	assert veb.filter_html(veb.RawHtml('')) == ''
	// The same text through a plain string is escaped, so the branch really
	// is dispatching on the type and not on the value.
	assert veb.filter_html('<b>bold</b>') == '&lt;b&gt;bold&lt;/b&gt;'
	assert veb.filter_html(veb.RawHtml('<b>bold</b>')) != veb.filter_html('<b>bold</b>')
}

fn test_filter_html_emits_raw_html_verbatim_through_a_variable() {
	raw := veb.RawHtml('<i>x</i>')
	assert veb.filter_html(raw) == '<i>x</i>'
}

fn test_filter_html_escapes_another_alias_of_string() {
	// A caller's own alias of `string` is not the trusted type, so it is
	// escaped even though it holds markup.
	alias := UntrustedHtml('<i>not trusted</i>')
	assert veb.filter_html(alias) == '&lt;i&gt;not trusted&lt;/i&gt;'
	assert veb.filter_html(alias) == veb.filter_html('<i>not trusted</i>')
}

// ---------------------------------------------------------------------
// non-string types fall through to str()
// ---------------------------------------------------------------------

fn test_filter_html_uses_str_for_non_string_types() {
	assert veb.filter_html(42) == '42'
	assert veb.filter_html(-7) == '-7'
	assert veb.filter_html(1.5) == '1.5'
	assert veb.filter_html(true) == 'true'
	assert veb.filter_html(false) == 'false'
	assert veb.filter_html(`A`) == 'A'
}

fn test_filter_html_does_not_escape_the_str_of_a_non_string() {
	// `str()` of a non-string is emitted as-is: the escaping branch is only
	// taken for `string`. This is the documented behaviour, and it is the
	// reason a value that is not a `string` must already be trusted.
	assert veb.filter_html(Named{}) == Named{}.str()
	assert veb.filter_html([1, 2, 3]) == [1, 2, 3].str()
	assert veb.filter_html({
		'a': 1
	}) == {
		'a': 1
	}.str()
}

fn test_filter_html_of_a_string_that_str_renders_differently() {
	// `str()` of a string is the string itself, so the escaping branch and
	// the fallback branch differ only for the special characters.
	s := 'a&b'
	assert veb.filter_html(s) != s.str()
	assert veb.filter_html(veb.RawHtml(s)) == s.str()
}
