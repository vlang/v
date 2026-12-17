// vtest vflags: -W -gc none
module main

import arena
import x.templating.html

fn test_html_is_the_only_use_of_the_import() {
	// In -gc none mode the escaped interpolation and rendered output share this lifetime.
	mut storage := arena.new()
	storage.push()
	defer {
		storage.pop()
		storage.free()
	}
	name := '<x>'
	out := $html('tmpl_html/alias.html', name).str()
	assert out.trim_space() == '<p>&lt;x&gt;</p>'
}
