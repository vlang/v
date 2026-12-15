import encoding.html

fn test_unescape_numeric_unicode_scalars() {
	assert html.unescape('&#x1F600;&#X1f600;&#128512;', all: true) == '😀😀😀'
	assert html.unescape('&#65;&#x41;&#x9;&#10;', all: true) == 'AA\t\n'
	assert html.unescape('&#55295;&#xD7FF;&#57344;&#xE000;', all: true) == '\uD7FF\uD7FF\uE000\uE000'
	// U+10FFFF is encoded as F4 8F BF BF in UTF-8.
	assert html.unescape('&#1114111;&#x10FFFF;', all: true) == '\xf4\x8f\xbf\xbf\xf4\x8f\xbf\xbf'
	assert html.unescape('&#0000000000000000000000000000128512;&#x000000000000000000000000000001f600;',
		all: true
	) == '😀😀'
}

fn test_unescape_numeric_replaces_invalid_scalars() {
	for input in ['&#0;', '&#x0;', '&#55296;', '&#xD800;', '&#57343;', '&#xDFFF;', '&#1114112;',
		'&#x110000;', '&#4294967296;', '&#x100000000;', '&#999999999999999999999999999999999999;',
		'&#xFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFF;'] {
		assert html.unescape(input, all: true) == '�'
	}
	assert html.unescape('before &#0; &#x110000; after', all: true) == 'before � � after'
}

fn test_unescape_numeric_preserves_malformed_references() {
	for input in ['&#;', '&#x;', '&#X;', '&#-1;', '&#+65;', '&#xG;', '&#12q;',
		'&#xFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFg;'] {
		assert html.unescape(input, all: true) == input
	}
	assert html.unescape('&#xG;&amp;&#65;', all: true) == '&#xG;&A'
}

fn test_unescape_decodes_each_entity_once() {
	assert html.unescape('&amp;#34;') == '&#34;'
	assert html.unescape('&amp;#39;') == '&#39;'
	assert html.unescape('&amp;amp;') == '&amp;'
	assert html.unescape('&amp;lt;') == '&lt;'
	assert html.unescape('&amp;#34;&#34;&amp;#39;&#39;') == '&#34;"&#39;\''
	assert html.unescape('&amp;#34;&#34;', quote: false) == '&#34;&#34;'
	assert html.unescape('&amp;#34;&#34;', all: true) == '&#34;"'
	assert html.unescape(html.escape('&#34; " &#39; \'')) == '&#34; " &#39; \''
}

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

fn test_unescape_all_unterminated_entities() {
	for input in ['&', 'plain &', '&foo', 'a&b', 'café &unknown', '&#', '&#x', '&unknown; &'] {
		assert html.unescape(input, all: true) == input
	}
	assert html.unescape('&amp; plain &', all: true) == '& plain &'
	assert html.unescape('&unknown; &lt; café &foo', all: true) == '&unknown; < café &foo'
	assert html.unescape('&amp', all: true) == '&'
}
