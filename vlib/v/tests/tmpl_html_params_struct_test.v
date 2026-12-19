module main

import x.templating.html

struct Page {
	title string
}

@[params]
struct Layout {
pub:
	title   string
	content html.Html
	sidebar ?html.Html
}

fn test_typed_trailing_struct_params() {
	page := Page{ title: 'P' }
	content := html.raw('<b>body</b>')
	out := $html('tmpl_html/layout.html', page, title: page.title, content: content).str()
	assert out.trim_space() == '<title>P</title>\n<main><b>body</b></main>'
}

fn test_typed_optional_slot() {
	page := Page{ title: 'P' }
	content := html.raw('<b>body</b>')
	side := html.raw('<i>side</i>')
	out := $html('tmpl_html/layout.html', page, title: page.title, content: content, sidebar: side).str()
	assert out.trim_space() == '<title>P</title>\n<main><b>body</b></main>\n<aside><i>side</i></aside>'
}

fn test_typed_trailing_struct_can_be_omitted() {
	page := Page{ title: 'P' }
	out := $html('tmpl_html/layout.html', page).str()
	assert out.trim_space() == '<title></title>\n<main></main>'
}

struct OptionalLayout {
	sidebar ?html.Html
}

fn test_typed_optional_direct_interpolation() {
	with_side := OptionalLayout{ sidebar: html.raw('<i>s</i>') }
	without_side := OptionalLayout{}
	assert $html('tmpl_html/optional_direct.html', with_side).str().trim_space() == '<aside><i>s</i></aside>'
	assert $html('tmpl_html/optional_direct.html', without_side).str().trim_space() == '<aside></aside>'
}
