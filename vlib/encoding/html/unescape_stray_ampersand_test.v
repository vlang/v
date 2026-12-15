import encoding.html

fn test_unescape_all_decodes_entities_after_a_stray_ampersand() {
	assert html.unescape('AT&T &amp; co;', all: true) == 'AT&T & co;'
	assert html.unescape('a & b &lt; c', all: true) == 'a & b < c'
	assert html.unescape('&&lt;', all: true) == '&<'
	assert html.unescape('&#zz &gt;', all: true) == '&#zz >'
	assert html.unescape('&foo &#60; &#x3c;', all: true) == '&foo < <'
	assert html.unescape('&lt &gt;', all: true) == '&lt >'
}

fn test_unescape_all_preserves_interrupted_names() {
	assert html.unescape('&lt&amp;', all: true) == '&lt&'
	assert html.unescape('&amp&#60;', all: true) == '&amp<'
	assert html.unescape('&lt&', all: true) == '&lt&'
}
