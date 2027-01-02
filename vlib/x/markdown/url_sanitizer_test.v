import x.markdown

// The default ("safe") HTML renderer must not emit executable URL schemes.
fn test_default_renderer_blocks_dangerous_url_schemes() {
	cases := [
		'[click](javascript:alert(1))',
		'[click](JAVASCRIPT:alert(1))',
		'[click](  javascript:alert(1))',
		'[click](java\tscript:alert(1))',
		'![x](data:text/html;base64,PHNjcmlwdD4=)',
		'[click](vbscript:msgbox(1))',
		'<javascript:alert(1)>',
		'<data:text/html,hi>',
	]
	for src in cases {
		html := markdown.to_html(src, markdown.Options{})
		assert !html.contains('href="javascript:'), '${src} -> ${html}'
		assert !html.contains('href="data:text/html'), '${src} -> ${html}'
		assert !html.contains('src="data:text/html'), '${src} -> ${html}'
		assert !html.contains('href="vbscript:'), '${src} -> ${html}'
		assert !html.contains('href="  javascript:'), '${src} -> ${html}'
	}
	// Safe schemes and relative URLs still work.
	assert markdown.to_html('[ok](https://example.com)') == '<p><a href="https://example.com">ok</a></p>\n'
	assert markdown.to_html('[ok](mailto:a@b.com)') == '<p><a href="mailto:a@b.com">ok</a></p>\n'
	assert markdown.to_html('[ok](/local/path)') == '<p><a href="/local/path">ok</a></p>\n'
	assert markdown.to_html('[ok](#section)') == '<p><a href="#section">ok</a></p>\n'
	// An explicit opt-in keeps arbitrary schemes available.
	html := markdown.to_html('[x](javascript:alert(1))',
		renderer_opts: markdown.RendererOptions{
			allow_dangerous_urls: true
		}
	)
	assert html.contains('href="javascript:alert(1)"')
}
