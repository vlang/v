import net.urllib

fn resolve(base string, ref string) string {
	b := urllib.parse(base) or { panic(err) }
	r := urllib.parse(ref) or { panic(err) }
	return b.resolve_reference(&r) or { panic(err) }.str()
}

// RFC 3986 section 5.4: reference resolution examples.
fn test_rfc3986_examples() {
	base := 'http://a/b/c/d;p?q'
	examples := {
		'g:h':           'g:h'
		'g':             'http://a/b/c/g'
		'./g':           'http://a/b/c/g'
		'g/':            'http://a/b/c/g/'
		'/g':            'http://a/g'
		'//g':           'http://g'
		'?y':            'http://a/b/c/d;p?y'
		'g?y':           'http://a/b/c/g?y'
		'#s':            'http://a/b/c/d;p?q#s'
		'g#s':           'http://a/b/c/g#s'
		'g?y#s':         'http://a/b/c/g?y#s'
		';x':            'http://a/b/c/;x'
		'g;x':           'http://a/b/c/g;x'
		'g;x?y#s':       'http://a/b/c/g;x?y#s'
		'':              'http://a/b/c/d;p?q'
		'.':             'http://a/b/c/'
		'./':            'http://a/b/c/'
		'..':            'http://a/b/'
		'../':           'http://a/b/'
		'../g':          'http://a/b/g'
		'../..':         'http://a/'
		'../../':        'http://a/'
		'../../g':       'http://a/g'
		'../../../g':    'http://a/g'
		'../../../../g': 'http://a/g'
		'/./g':          'http://a/g'
		'/../g':         'http://a/g'
		'g.':            'http://a/b/c/g.'
		'.g':            'http://a/b/c/.g'
		'g..':           'http://a/b/c/g..'
		'..g':           'http://a/b/c/..g'
		'./../g':        'http://a/b/g'
		'./g/.':         'http://a/b/c/g/'
		'g/./h':         'http://a/b/c/g/h'
		'g/../h':        'http://a/b/c/h'
		'g;x=1/./y':     'http://a/b/c/g;x=1/y'
		'g;x=1/../y':    'http://a/b/c/y'
	}
	for ref, expected in examples {
		assert resolve(base, ref) == expected, 'ref `${ref}`'
	}
}

// A reference with an empty query (`?`) defines the query, so the base query is dropped.
fn test_empty_query_reference_replaces_the_base_query() {
	assert resolve('http://a/b/c/d;p?q', '?') == 'http://a/b/c/d;p?'
	assert resolve('http://a/b/c/d;p?q#f', '?#s') == 'http://a/b/c/d;p?#s'
}

fn test_inherit_explicitly_empty_query() {
	assert resolve('http://a/b?', '#s') == 'http://a/b?#s'
	assert resolve('http://a/b?', '') == 'http://a/b?'
	assert resolve('http://a/b?', 'c') == 'http://a/c'
}

// Empty path segments are part of the path (RFC 3986 section 5.2.4), also at its start.
fn test_resolve_reference_keeps_leading_empty_path_segments() {
	assert resolve('http://x/', 'http://h//x') == 'http://h//x'
	assert resolve('http://x/', 'https://cdn.example//img//a.png') == 'https://cdn.example//img//a.png'
	assert resolve('http://a/', './/a') == 'http://a//a'
	assert resolve('http://a/b/', '/.//') == 'http://a//'
	assert resolve('http://h//p/', 'q') == 'http://h//p/q'
}

fn test_resolve_reference_still_adds_a_single_leading_slash() {
	assert resolve('http://a', 'g') == 'http://a/g'
	assert resolve('http://a/b/c', '../../../g') == 'http://a/g'
	assert resolve('http://a/b/c', '/../g') == 'http://a/g'
}

fn test_empty_segments_after_root_or_parent_reference() {
	assert resolve('http://a/', '/..//g') == 'http://a//g'
	assert resolve('http://a/b/', '../..//g') == 'http://a//g'
	assert resolve('http://a', './/g') == 'http://a//g'
}
