// template_rendering_test.v - `$tmpl` and `$veb.html` rendered for real.
//
// No other test in this module compiles a template, so the template paths of
// the veb API (`Context.html` from `$veb.html`, and plain `$tmpl` rendering)
// were only exercised by compiler tests elsewhere in the tree.
module main

import net.http
import veb

struct TemplateContext {
	veb.Context
}

struct TemplateApp {
	plain   string
	trusted veb.RawHtml
	count   int
}

@['/escape']
fn (app &TemplateApp) escape(mut ctx TemplateContext) veb.Result {
	return $veb.html('testdata/tmpl_veb_escape.html')
}

fn test_tmpl_renders_interpolation_loop_and_conditional() {
	title := 'T'
	items := ['a', 'b']
	tail := true
	rendered := $tmpl('testdata/tmpl_text_render.txt')
	expected := 'header: T
- a
- b
footer
'
	assert rendered == expected
}

fn test_tmpl_conditional_is_skipped_when_false() {
	title := 'T'
	items := ['a']
	tail := false
	rendered := $tmpl('testdata/tmpl_text_render.txt')
	assert rendered == 'header: T\n- a\n'
}

fn test_veb_template_escapes_strings_and_trusts_raw_html() {
	mut app := &TemplateApp{
		plain:   '<b>&"x"</b>'
		trusted: veb.RawHtml('<b>ok</b>')
		count:   7
	}
	ctx := veb.render_request[TemplateApp, TemplateContext](mut app, http.Request{
		url: '/escape'
	}) or { panic(err) }
	assert ctx.res.body.trim_space() == '<p>&lt;b&gt;&amp;&#34;x&#34;&lt;/b&gt;</p>
<p><b>ok</b></p>
<p>7</p>'
}

fn test_veb_template_leaves_plain_text_alone() {
	mut app := &TemplateApp{
		plain:   'plain text'
		trusted: veb.RawHtml('')
	}
	ctx := veb.render_request[TemplateApp, TemplateContext](mut app, http.Request{
		url: '/escape'
	}) or { panic(err) }
	body := ctx.res.body
	assert body.starts_with('<p>plain text</p>')
	assert body.contains('<p></p>')
	assert body.contains('<p>0</p>')
}
