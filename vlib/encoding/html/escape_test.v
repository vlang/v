import encoding.html

fn test_escape_html() {
	assert html.escape('<>&') == '&lt;&gt;&amp;'
	assert html.escape('No change') == 'No change'
	assert html.escape('<b>Bold text</b>') == '&lt;b&gt;Bold text&lt;/b&gt;'
	assert html.escape('<img />') == '&lt;img /&gt;'
	assert html.escape("' onmouseover='alert(1)'") == '&#39; onmouseover=&#39;alert(1)&#39;'
	assert html.escape("<a href='http://www.example.com'>link</a>") == '&lt;a href=&#39;http://www.example.com&#39;&gt;link&lt;/a&gt;'
	assert html.escape("<script>alert('hello');</script>") == '&lt;script&gt;alert(&#39;hello&#39;);&lt;/script&gt;'
	// Cases obtained from:
	// https://github.com/apache/commons-lang/blob/master/src/test/java/org/apache/commons/lang3/StringEscapeUtilsTest.java
	assert html.escape('plain text') == 'plain text'
	assert html.escape('') == ''
	assert html.escape('bread & butter') == 'bread &amp; butter'
	assert html.escape('"bread" & butter') == '&#34;bread&#34; &amp; butter'
	assert html.escape('greater than >') == 'greater than &gt;'
	assert html.escape('< less than') == '&lt; less than'
	// Leave accents as-is
	assert html.escape('café') == 'café'
	assert html.escape('<p>façade</p>') == '&lt;p&gt;façade&lt;/p&gt;'
}

fn test_escape_html_without_quotes() {
	assert html.escape('"a" & \'b\' <c>', quote: false) == '"a" &amp; \'b\' &lt;c&gt;'
	assert html.escape('it\'s "fine"', quote: false) == 'it\'s "fine"'
	assert html.escape('', quote: false) == ''
}

fn test_escape_html_matches_sequential_replacements() {
	inputs := ['', 'plain', '&', '<<>>', '&&amp;', '"\'"\'', 'a<b>c&d"e\'f', '&lt;already&gt;',
		'café <€> & "日本"', 'trailing &', '< leading', 'nul\0byte<']!
	tag_replacements := ['&', '&amp;', '<', '&lt;', '>', '&gt;']
	quote_replacements := ['"', '&#34;', "'", '&#39;']
	for input in inputs {
		tags := input.replace_each(tag_replacements)
		assert html.escape(input) == tags.replace_each(quote_replacements), input
		assert html.escape(input, quote: false) == tags, input
	}
}

fn test_unescape_html() {
	// Test different formats
	assert html.unescape('&#39;&#x27;&apos;') == "'&#x27;&apos;"
	// Converse escape tests
	assert html.unescape('&lt;&gt;&amp;') == '<>&'
	assert html.unescape('No change') == 'No change'
	assert html.unescape('&lt;b&gt;Bold text&lt;/b&gt;') == '<b>Bold text</b>'
	assert html.unescape('&lt;img /&gt;') == '<img />'
	assert html.unescape('&#39; onmouseover=&#39;alert(1)&#39;') == "' onmouseover='alert(1)'"
	assert html.unescape('&lt;a href=&#39;http://www.example.com&#39;&gt;link&lt;/a&gt;') == "<a href='http://www.example.com'>link</a>"
	assert html.unescape('&lt;script&gt;alert(&#39;hello&#39;);&lt;/script&gt;') == "<script>alert('hello');</script>"
	// Cases obtained from:
	// https://github.com/apache/commons-lang/blob/master/src/test/java/org/apache/commons/lang3/StringEscapeUtilsTest.java
	assert html.unescape('plain text') == 'plain text'
	assert html.unescape('') == ''
	assert html.unescape('bread &amp; butter') == 'bread & butter'
	assert html.unescape('&#34;bread&#34; &amp; butter') == '"bread" & butter'
	assert html.unescape('greater than &gt;') == 'greater than >'
	assert html.unescape('&lt; less than') == '< less than'
	// Leave accents as-is
	assert html.unescape('café') == 'café'
	assert html.unescape('&lt;p&gt;façade&lt;/p&gt;') == '<p>façade</p>'
}

fn test_unescape_all_html() {
	// Test different formats
	assert html.unescape('&#39;&#x27;&apos;', all: true) == "'''"
	assert html.unescape('&#10836; = &#x02a54; = &#X02A54; = &Or;', all: true) == '⩔ = ⩔ = ⩔ = ⩔'
	// Converse escape tests
	assert html.unescape('&lt;&gt;&amp;', all: true) == '<>&'
	assert html.unescape('No change', all: true) == 'No change'
	assert html.unescape('&lt;b&gt;Bold text&lt;/b&gt;', all: true) == '<b>Bold text</b>'
	assert html.unescape('&lt;img /&gt;', all: true) == '<img />'
	assert html.unescape('&#39; onmouseover=&#39;alert(1)&#39;', all: true) == "' onmouseover='alert(1)'"
	assert html.unescape('&lt;a href=&#39;http://www.example.com&#39;&gt;link&lt;/a&gt;', all: true) == "<a href='http://www.example.com'>link</a>"
	assert html.unescape('&lt;script&gt;alert(&#39;hello&#39;);&lt;/script&gt;', all: true) == "<script>alert('hello');</script>"
	// Cases obtained from:
	// https://github.com/apache/commons-lang/blob/master/src/test/java/org/apache/commons/lang3/StringEscapeUtilsTest.java
	assert html.unescape('plain text', all: true) == 'plain text'
	assert html.unescape('', all: true) == ''
	assert html.unescape('bread &amp; butter', all: true) == 'bread & butter'
	assert html.unescape('&#34;bread&#34; &amp; butter', all: true) == '"bread" & butter'
	assert html.unescape('greater than &gt;', all: true) == 'greater than >'
	assert html.unescape('&lt; less than', all: true) == '< less than'
	// Leave accents as-is
	assert html.unescape('café', all: true) == 'café'
	assert html.unescape('&lt;p&gt;façade&lt;/p&gt;', all: true) == '<p>façade</p>'
}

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

fn test_unescape_all_decodes_every_single_character_named_reference() {
	assert html.unescape('&sqcap;&sqcup;', all: true) == '⊓⊔'
	assert html.unescape('&NotLeftTriangle;&NotRightTriangle;', all: true) == '⋪⋫'
}

fn test_unescape_numeric_c1_references_use_windows_1252() {
	assert html.unescape('&#128;&#x80;&#150;&#x97;&#153;&#x9F;', all: true) == '€€–—™Ÿ'
	assert html.unescape('price: &#128;5 &#8364;5', all: true) == 'price: €5 €5'
	// Windows-1252 leaves these five codes undefined, so they keep their code point.
	assert html.unescape('&#x81;&#x8D;&#x8F;&#x90;&#x9D;', all: true) == '\u0081\u008d\u008f\u0090\u009d'
	assert html.unescape('&#127;&#160;', all: true) == '\x7f\u00a0'
}
