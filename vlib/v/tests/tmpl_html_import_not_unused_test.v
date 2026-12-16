// vtest vflags: -W -gc none
module main

import x.templating.html

fn test_html_is_the_only_use_of_the_import() {
	name := '<x>'
	out := $html('tmpl_html/alias.html', name)
	assert out.trim_space() == '<p>&lt;x&gt;</p>'
}
