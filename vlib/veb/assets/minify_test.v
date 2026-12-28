import veb.assets

fn test_minify_css_preserves_selector_whitespace() {
	assert assets.minify_css('div\n span {\n color: red;\n }\n') == 'div span { color: red; }'
	assert assets.minify_css('a{}\n\n b{}\n') == 'a{} b{}'
	assert assets.minify_css('\n\t \n') == ''
}

fn test_minify_css_preserves_string_line_continuations() {
	for newline in ['\n', '\r\n', '\r', '\f'] {
		for quote in ['"', "'"] {
			css := 'a::before {content: ${quote}hello\\${newline}world${quote};}'
			// Keeping the escape and newline preserves the string value "helloworld".
			assert assets.minify_css(css) == css
			indented := 'a::before {content: ${quote}hello\\${newline} world${quote};}'
			assert assets.minify_css(indented) == indented
		}
	}
	// Ordinary line breaks in the same stylesheet retain selector whitespace.
	css := 'div\n span {content: "hello\\\nworld";}\na {color: red;}'
	assert assets.minify_css('  ${css}\n ') == css
}

fn test_minify_js_preserves_automatic_semicolon_insertion() {
	js := 'let a = 1\nlet b = 2\nconsole.log(a + b)'
	assert assets.minify_js(js) == js
	assert assets.minify_js('function f() { return // note\n  42 }') == 'function f() { return\n42 }'
}

fn test_minify_js_has_no_trailing_whitespace() {
	assert assets.minify_js('  const x = 1;\n\nconst y = 2;\n') == 'const x = 1;\nconst y = 2;'
	assert assets.minify_js('const x = 1;') == 'const x = 1;'
	assert assets.minify_js('\n\t \n') == ''
}

fn test_minify_js_drops_line_comments_without_swallowing_the_next_line() {
	// Joining a comment line with the next one used to comment the code out.
	assert assets.minify_js('// comment\nconsole.log(1)') == 'console.log(1)'
	assert assets.minify_js('const x = 1; // note\nconst y = 2;') == 'const x = 1;\nconst y = 2;'
	// A `//` inside a quoted string is not a comment.
	assert assets.minify_js("const url = 'http://example.com'") == "const url = 'http://example.com'"
	assert assets.minify_js('const re = "a//b"') == 'const re = "a//b"'
	// Escaped slashes in a regex literal do not start a comment.
	assert assets.minify_js('if (/^https?:\\/\\//.test(u)) {\n  go(u)\n}') == 'if (/^https?:\\/\\//.test(u)) {\ngo(u)\n}'
}

fn test_minify_js_keeps_block_comments_containing_slashes() {
	// A URL inside a block comment must not cut the line before the closing `*/`.
	assert assets.minify_js('/*! lib v1 | https://example.com/license */\nfoo()\nbar()') == '/*! lib v1 | https://example.com/license */\nfoo()\nbar()'
	assert assets.minify_js('/* see http://x.com */ a()\nb()') == '/* see http://x.com */ a()\nb()'
	// A block comment open across lines keeps its `//` text, and code after it still counts.
	assert assets.minify_js('/*\n * see https://x.com\n */\na() // note\nb()') == '/*\n* see https://x.com\n*/\na()\nb()'
	// Quotes inside a block comment do not open a string.
	assert assets.minify_js("/* don't */ a() // note\nb()") == "/* don't */ a()\nb()"
}

fn test_minify_js_keeps_slashes_in_multi_line_template_literals() {
	// The text of a template literal that spans lines is not code, so a `//`
	// on a later line must not be cut off as a comment.
	assert assets.minify_js('let t = `a\nhttp://x`\nz()') == 'let t = `a\nhttp://x`\nz()'
	assert assets.minify_js('let s = `\n  <a href="//cdn.x/y">\n` // note\nz()') == 'let s = `\n  <a href="//cdn.x/y">\n`\nz()'
	// Code after the closing backtick is scanned again.
	assert assets.minify_js('let t = `a\nb` // note\nz()') == 'let t = `a\nb`\nz()'
}

fn test_minify_js_preserves_template_whitespace() {
	for newline in ['\n', '\r\n'] {
		literal := '`first  ${newline}${newline}\t  ${newline}    second${newline}  `'
		js := '  const s = ${literal};  // note\n  log(s);  '
		assert assets.minify_js(js) == 'const s = ${literal};\nlog(s);'
	}
}
