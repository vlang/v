import net.urllib

fn resolve(base string, ref string) string {
	b := urllib.parse(base) or { panic(err) }
	r := urllib.parse(ref) or { panic(err) }
	return b.resolve_reference(&r) or { panic(err) }.str()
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
