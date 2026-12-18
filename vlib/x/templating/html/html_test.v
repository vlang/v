module html

struct Point {
	x int
	y int
}

struct Named {
	name string
}

type TrustedValue = Html | int | string

fn test_raw_is_verbatim() {
	assert raw('<b>ok</b>').str() == '<b>ok</b>'
}

fn test_filter_escapes_a_plain_string() {
	assert filter('<b>ok</b>') == '&lt;b&gt;ok&lt;/b&gt;'
}

fn test_filter_leaves_trusted_html_verbatim() {
	assert filter(raw('<b>ok</b>')) == '<b>ok</b>'
}

fn test_filter_escapes_non_string_values() {
	assert filter(42) == '42'
	assert filter(true) == 'true'
	assert filter(Point{ x: 1, y: 2 }) == 'html.Point{\n    x: 1\n    y: 2\n}'
	assert filter(Named{ name: '<b>' }) == 'html.Named{\n    name: &#39;&lt;b&gt;&#39;\n}'
}

fn test_filter_trusts_a_present_optional_html() {
	assert filter(?Html(raw('<b>ok</b>'))) == '<b>ok</b>'
	assert filter(?Html(raw(''))) == ''
}

fn test_filter_escapes_a_sum_type_containing_html() {
	// Sum types are not trusted implicitly; an Html variant must be matched explicitly.
	out := filter(TrustedValue(raw('<b>ok</b>')))
	assert !out.contains('<b>')
	assert out.contains('&lt;b&gt;')
	assert filter(TrustedValue('plain')) == 'TrustedValue(&#39;plain&#39;)'
	assert filter(TrustedValue(42)) == 'TrustedValue(42)'
}

fn test_raw_str_round_trip() {
	h := raw('<b>ok</b>')
	assert h.str() == '<b>ok</b>'
	assert filter(h) == '<b>ok</b>'
	assert filter(h.str()) == '&lt;b&gt;ok&lt;/b&gt;'
}

fn test_filter_renders_a_none_as_an_empty_string() {
	assert filter(?Html(none)) == ''
	assert filter(?string(none)) == ''
	assert filter(?int(none)) == ''
}

fn test_filter_escapes_a_present_optional_string() {
	assert filter(?string('<b>ok</b>')) == '&lt;b&gt;ok&lt;/b&gt;'
}

fn test_filter_escapes_a_present_optional_non_string() {
	assert filter(?int(42)) == '42'
}
