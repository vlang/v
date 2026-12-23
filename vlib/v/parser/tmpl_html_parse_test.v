module parser

import os
import v.pref

fn segment_texts(plan TypedHtmlLinePlan) []string {
	mut out := []string{}
	for seg in plan.segments {
		out << plan.text[seg.start..seg.end]
	}
	return out
}

fn test_typed_html_raw_and_directive_after_raw() {
	lines := ['<script>@if true</script>@if y', '@end']
	res := parse_typed_html_lines('t.html', lines, map[int]bool{}, false)
	assert res.diagnostics.len == 0
	assert res.lines.len == 2
	plan := res.lines[0]
	assert plan.kind == .directive
	assert plan.directive.kind == .if_
	assert plan.directive.header == 'y'
	assert segment_texts(plan) == ['<script>', '@if true</script>']
}

fn test_typed_html_pre_is_normal_and_textarea_is_raw() {
	lines := ['<pre>', '@if ok', '@end', '</pre>', '<textarea>@for x in xs</textarea>']
	res := parse_typed_html_lines('t.html', lines, map[int]bool{}, false)
	assert res.diagnostics.len == 0
	assert res.lines[1].kind == .directive
	assert res.lines[1].directive.kind == .if_
	assert res.lines[1].directive.header == 'ok'
	assert res.lines[4].kind == .content
	assert res.lines[4].segments.len == 2
	assert res.lines[4].segments[1].kind == .raw
	assert res.lines[4].text[res.lines[4].segments[1].start..res.lines[4].segments[1].end] == '@for x in xs</textarea>'
}

fn test_typed_html_multiline_raw_tag_and_close_in_js_string() {
	lines := [
		'<script',
		' type="module">',
		'@if not_directive',
		'const s = "</script>"',
		r'<div>@{x}</div>',
	]
	res := parse_typed_html_lines('t.html', lines, map[int]bool{}, false)
	assert res.diagnostics.len == 0
	assert res.lines[0].kind == .content
	assert res.lines[1].kind == .content
	assert res.lines[2].kind == .content
	assert res.lines[3].kind == .content
	assert res.lines[4].kind == .content
	assert res.lines[2].segments[0].kind == .raw
	// `</script>` inside the JS string closes the raw element per HTML rules, so
	// the following line is normal HTML again.
	mut kinds := []TypedHtmlSegmentKind{}
	for seg in res.lines[4].segments {
		kinds << seg.kind
	}
	assert kinds == [TypedHtmlSegmentKind.text]
}

fn test_typed_html_interpolation_hides_raw_close_tag() {
	lines := [r"<script>const x = `@{'</script>'}`; </script>"]
	res := parse_typed_html_lines('t.html', lines, map[int]bool{}, false)
	assert res.diagnostics.len == 0
	assert res.lines[0].kind == .content
	assert res.lines[0].segments.len == 2
	assert res.lines[0].segments[0].kind == .text
	assert res.lines[0].segments[1].kind == .raw
	assert res.lines[0].text[res.lines[0].segments[1].start..res.lines[0].segments[1].end] == r"const x = `@{'</script>'}`; </script>"
}

fn test_typed_html_comments_multiline_and_directive_after_comment() {
	lines := [
		'<div><!-- @if inside',
		'@for still comment -->@if ok</div>',
		'@end',
	]
	res := parse_typed_html_lines('t.html', lines, map[int]bool{}, false)
	assert res.diagnostics.len == 0
	assert res.lines[0].kind == .content
	assert res.lines[0].segments.len == 2
	assert res.lines[0].segments[1].kind == .comment
	assert res.lines[1].kind == .directive
	assert res.lines[1].directive.kind == .if_
	assert res.lines[1].directive.header == 'ok</div>'
	assert res.lines[1].segments.len == 1
	assert res.lines[1].segments[0].kind == .comment
}

fn test_typed_html_unclosed_raw_reports_opening_tag_span() {
	lines := ['<div>', '  <script type="module">', 'const x = 1']
	res := parse_typed_html_lines('t.html', lines, map[int]bool{}, false)
	assert res.diagnostics.len == 1
	diag := res.diagnostics[0]
	assert diag.path == 't.html'
	assert diag.line == 2
	assert diag.start == 2
	assert diag.end == 24
	assert diag.message.contains('unclosed `<script>`')
}

fn test_typed_html_brace_block_close_and_literal_close() {
	lines := ['@if ok {', 'x', '}', '}', '@if ok { body }']
	res := parse_typed_html_lines('t.html', lines, map[int]bool{}, false)
	assert res.diagnostics.len == 0
	assert res.lines[0].kind == .directive
	assert res.lines[0].directive.opens_brace_block
	assert res.lines[2].kind == .directive
	assert res.lines[2].directive.kind == .brace_close
	assert res.lines[3].kind == .content
	assert res.lines[4].kind == .directive
	assert res.lines[4].directive.has_inline_body
	assert res.lines[4].directive.inline_body == 'body'
}

fn test_typed_html_skip_params_with_script_default() {
	lines := ["@params tag string = '<script>'", '<p>ok</p>']
	res := parse_typed_html_lines('t.html', lines, map[int]bool{}, false)
	assert res.diagnostics.len == 0
	assert res.lines[0].kind == .skip
	assert res.lines[1].kind == .content
	assert res.lines[1].segments[0].kind == .text
}

fn test_typed_html_params_line_inside_multiline_comment_is_literal() {
	lines := [
		'<div>',
		'<!--',
		'@params x int',
		'-->',
		'<p>ok</p>',
		'</div>',
	]
	res := parse_typed_html_lines('t.html', lines, map[int]bool{}, false)
	assert res.diagnostics.len == 0
	assert res.lines[2].kind == .content
	assert res.lines[2].segments.len == 1
	assert res.lines[2].segments[0].kind == .comment
	assert res.lines[2].text[res.lines[2].segments[0].start..res.lines[2].segments[0].end] == '@params x int'
}

fn test_typed_html_tag_scanner_requires_letter_and_skips_quoted_interpolation() {
	// A digit after `<` is not a tag, so its `>` is plain text, not a directive boundary.
	digit_res := parse_typed_html_lines('t.html', ['<123>@if x'], map[int]bool{}, false)
	assert digit_res.diagnostics.len == 0
	assert digit_res.lines[0].kind == .content

	// A quote inside `@{...}` in an attribute does not close the attribute early.
	quote_lines := [r'<script data-x="@{' + '\'a"b\'' + r'}">@if x</script>']
	quote_res := parse_typed_html_lines('t.html', quote_lines, map[int]bool{}, false)
	assert quote_res.diagnostics.len == 0
	assert quote_res.lines[0].kind == .content
	assert quote_res.lines[0].segments.len == 2
	assert quote_res.lines[0].segments[1].kind == .raw
	assert quote_res.lines[0].text[quote_res.lines[0].segments[1].start..quote_res.lines[0].segments[1].end] == '@if x</script>'
}

fn test_typed_html_directive_boundary_rejects_text_and_email() {
	lines := [
		'<p>contact user@if.com</p>',
		'<p>hello @for world</p>',
		'<p>user@else.com</p>',
		'<p>text @if x</p>',
		'<p>a > @if x</p>',
		'<p>a } @if x</p>',
	]
	res := parse_typed_html_lines('t.html', lines, map[int]bool{}, false)
	assert res.diagnostics.len == 0
	for i in 0 .. lines.len {
		assert res.lines[i].kind == .content, res.lines[i].text
	}
}

fn test_typed_html_directive_boundary_allows_real_tag_and_interpolation_end() {
	lines := [
		'<p>@{x}@if y',
		'@end',
		'</div>@if z',
		'@end',
	]
	res := parse_typed_html_lines('t.html', lines, map[int]bool{}, false)
	assert res.diagnostics.len == 0
	assert res.lines[0].kind == .directive
	assert res.lines[0].directive.header == 'y'
	assert res.lines[2].kind == .directive
	assert res.lines[2].directive.header == 'z'
}

fn test_typed_html_brace_open_closed_by_end_keyword_keeps_literal_brace() {
	lines := ['@if ok {', '<p>IN</p>', '@endif', '<p>AFTER</p>', '}']
	res := parse_typed_html_lines('t.html', lines, map[int]bool{}, false)
	assert res.diagnostics.len == 0
	assert res.lines[0].kind == .directive
	assert res.lines[2].kind == .directive
	assert res.lines[2].directive.kind == .end_
	assert res.lines[4].kind == .content
	assert res.lines[4].text == '}'
}

fn test_typed_html_nested_keyword_block_inside_brace_block() {
	lines := ['@if a {', '@if b', 'x', '@endif', '}']
	res := parse_typed_html_lines('t.html', lines, map[int]bool{}, false)
	assert res.diagnostics.len == 0
	assert res.lines[3].directive.kind == .end_
	assert res.lines[4].kind == .directive
	assert res.lines[4].directive.kind == .brace_close
}

fn test_typed_html_unmatched_directives_report_diagnostics() {
	lines := ['@endif', '@else', '@if']
	res := parse_typed_html_lines('t.html', lines, map[int]bool{}, false)
	assert res.diagnostics.len == 3
	assert res.diagnostics[0].message.contains('`@end` without')
	assert res.diagnostics[1].message.contains('`@else` without')
	assert res.diagnostics[2].message.contains('`@if` requires a condition')
	assert res.lines[0].kind == .content
	assert res.lines[1].kind == .content
	assert res.lines[2].kind == .content
}

fn test_typed_html_unclosed_block_reports_opening_span() {
	lines := ['<div>', '  @if ok {', 'x']
	res := parse_typed_html_lines('t.html', lines, map[int]bool{}, false)
	assert res.diagnostics.len == 1
	diag := res.diagnostics[0]
	assert diag.line == 2
	assert diag.start == 2
	assert diag.end == 5
	assert diag.message.contains('unclosed `@if` block')
}

fn test_typed_html_unclosed_comment_reports_opening_span() {
	lines := ['<div>', '  <!-- comment', 'still comment']
	res := parse_typed_html_lines('t.html', lines, map[int]bool{}, false)
	assert res.diagnostics.len == 1
	diag := res.diagnostics[0]
	assert diag.line == 2
	assert diag.start == 2
	assert diag.end == 6
	assert diag.message.contains('unclosed HTML comment')
}

fn test_typed_html_remap_fallback_keeps_source_line_numbers() {
	root := os.join_path(os.vtmp_dir(), 'v_typed_html_fallback_${os.getpid()}')
	os.mkdir_all(root)!
	defer {
		os.rmdir_all(root) or {}
	}
	path := os.join_path(root, 'page.html')
	lines := ['@import math // <script>', '@params x bool', r'<p>@{x}</p>', '@if x', '<p>yes</p>',
		'@end']
	os.write_file(path, lines.join('\n') + '\n')!
	real_path := os.real_path(path)
	mut p := Parser.new(pref.new_preferences())
	mut source_lines := []TemplateSourceLine{}
	for i, line in lines {
		if i == 0 {
			continue
		}
		source_lines << TemplateSourceLine{
			text: line
			path: real_path
			line: i + 1
		}
	}
	plans := p.typed_html_plans_for_remap(real_path, source_lines, false)
	assert plans.len == source_lines.len
	assert plans[0].line == 2
	assert plans[0].kind == .skip
	assert plans[1].line == 3
	assert plans[1].kind == .content
	assert plans[2].line == 4
	assert plans[2].kind == .directive
	assert plans[2].directive.kind == .if_
	assert plans[3].line == 5
	assert plans[3].kind == .content
	assert plans[4].line == 6
	assert plans[4].kind == .directive
	assert plans[4].directive.kind == .end_
}

fn test_typed_html_css_import_with_tag_text_stays_literal() {
	lines := ['@import url("<script>");', '@if ok', '<p>yes</p>', '@end']
	res := parse_typed_html_lines('t.html', lines, map[int]bool{}, false)
	assert res.diagnostics.len == 0
	assert res.lines[0].kind == .content
	assert res.lines[0].segments.len == 1
	assert res.lines[0].segments[0].kind == .text
	assert segment_texts(res.lines[0]) == ['@import url("<script>");']
	assert res.lines[1].kind == .directive
	assert res.lines[1].directive.kind == .if_
	assert res.lines[2].kind == .content
}

fn test_compile_html_template_source_lines_skip_header_and_params() {
	root := os.join_path(os.vtmp_dir(), 'v_typed_html_source_lines_${os.getpid()}')
	os.mkdir_all(root)!
	defer {
		os.rmdir_all(root) or {}
	}
	path := os.join_path(root, 'page.html')
	os.write_file(path, '@import math\n@params n int\n<p>@{n}</p>\n')!
	header, diagnostics := parse_template_header(path)
	assert diagnostics.len == 0
	mut p := Parser.new(pref.new_preferences())
	source, source_lines := p.compile_html_template_file(path, 'b', .html, 'html.filter',
		header, []string{})
	assert source_lines.len == 1
	assert source_lines[0].line == 3
	assert source_lines[0].text == '<p>@{n}</p>'
	assert source.contains('b')
}

fn test_typed_html_end_directive_rejects_trailing_text() {
	lines := ['@if ok', '<p>yes</p>', '@end <p>tail</p>']
	res := parse_typed_html_lines('t.html', lines, map[int]bool{}, false)
	assert res.diagnostics.len == 1
	diag := res.diagnostics[0]
	assert diag.line == 3
	assert diag.start == 5
	assert diag.end == lines[2].len
	assert diag.message.contains('unexpected text after `@end`')
	// The directive still closes the block so the user does not get a cascading
	// unclosed-block diagnostic in addition to the trailing-text error.
	assert res.lines[2].kind == .directive
	assert res.lines[2].directive.kind == .end_
}

fn test_typed_html_else_after_for_is_rejected() {
	lines := ['@for x in xs {', '<p>@{x}</p>', '@else { <p>none</p> }', '@end']
	res := parse_typed_html_lines('t.html', lines, map[int]bool{}, false)
	assert res.diagnostics.len == 1
	assert res.diagnostics[0].message.contains('`@else` without a matching `@if` block')
	assert res.lines[2].kind == .content
}

fn test_typed_html_inline_body_segments_keep_comment_and_raw_includes_literal() {
	comment := "<!-- @include('missing.html') -->"
	comment_segments := typed_html_inline_body_segments(comment, false)
	assert comment_segments.len == 1
	assert comment_segments[0].kind == .comment

	raw := "<script>@include('missing.html')</script>"
	raw_segments := typed_html_inline_body_segments(raw, false)
	assert raw_segments.len == 2
	assert raw_segments[0].kind == .text
	assert raw_segments[1].kind == .raw
	assert raw[raw_segments[1].start..raw_segments[1].end] == "@include('missing.html')</script>"

	plain_segments := typed_html_inline_body_segments("@include('x.html')", true)
	assert plain_segments.len == 1
	assert plain_segments[0].kind == .text

	mut p := Parser.new(pref.new_preferences())
	mut comment_spans := []TemplateInterpolationSpan{}
	rendered_comment := p.render_html_inline_body(comment, 't.html', 1, 'html.filter',
		false, true, 0, false, mut comment_spans)
	assert rendered_comment.contains('@include')
	assert p.pending_template_diagnostics.len == 0
	mut raw_spans := []TemplateInterpolationSpan{}
	rendered_raw := p.render_html_inline_body(raw, 't.html', 1, 'html.filter', false,
		true, 0, false, mut raw_spans)
	assert rendered_raw.contains('@include')
	assert p.pending_template_diagnostics.len == 0
}

fn test_typed_html_simple_text_prefix_directive_is_supported() {
	lines := ['Hello @if ok', '<p>yes</p>', '@end']
	res := parse_typed_html_lines('t.txt', lines, map[int]bool{}, true)
	assert res.diagnostics.len == 0
	assert res.lines[0].kind == .directive
	assert res.lines[0].directive.kind == .if_
	assert res.lines[0].directive.header == 'ok'
	assert segment_texts(res.lines[0]) == ['Hello ']
}

fn test_typed_html_missing_tag_close_does_not_hide_directives() {
	lines := ['<a <a', '@if ok', 'yes', '@end']
	res := parse_typed_html_lines('t.html', lines, map[int]bool{}, false)
	assert res.diagnostics.len == 0
	assert res.lines[0].kind == .content
	assert res.lines[1].kind == .directive
	assert res.lines[1].directive.kind == .if_
	assert res.lines[1].directive.header == 'ok'
}

fn test_typed_html_unclosed_quote_tag_does_not_hide_later_tag() {
	lines := ['<a " <script>@if true</script>']
	res := parse_typed_html_lines('t.html', lines, map[int]bool{}, false)
	assert res.diagnostics.len == 0
	assert res.lines[0].kind == .content
	assert res.lines[0].segments.len == 2
	assert res.lines[0].segments[0].kind == .text
	assert res.lines[0].segments[1].kind == .raw
	assert res.lines[0].text[res.lines[0].segments[1].start..res.lines[0].segments[1].end] == '@if true</script>'
}

fn test_legacy_css_line_escapes_dollar_interpolation() {
	assert escape_tmpl_css_line(r'a { color: $x; }') == r'a { color: \$x; }'
	assert escape_tmpl_css_line(r'a { color: ${x}; }') == r'a { color: \${x}; }'
}

fn test_typed_html_params_prefix_with_punctuation_is_content() {
	lines := ['@params: keep me', '<p>ok</p>']
	res := parse_typed_html_lines('t.html', lines, map[int]bool{}, false)
	assert res.diagnostics.len == 0
	assert res.lines[0].kind == .content
	assert res.lines[0].text == '@params: keep me'
}

fn test_typed_html_directive_allows_braces_in_header() {
	lines := ["@if {'a': 1} == {'a': 1}", '<p>ok</p>', '@end']
	res := parse_typed_html_lines('t.html', lines, map[int]bool{}, false)
	assert res.diagnostics.len == 0
	assert res.lines[0].kind == .directive
	assert res.lines[0].directive.kind == .if_
	assert res.lines[0].directive.header == "{'a': 1} == {'a': 1}"
	assert !res.lines[0].directive.has_inline_body
	assert !res.lines[0].directive.opens_brace_block

	inline_lines := ["@if x == {'a': 1} { <p>@{x}</p> }"]
	inline_res := parse_typed_html_lines('t.html', inline_lines, map[int]bool{}, false)
	assert inline_res.diagnostics.len == 0
	directive := inline_res.lines[0].directive
	assert directive.header == "x == {'a': 1}"
	assert directive.has_inline_body
	assert directive.inline_body == '<p>@{x}</p>'
	assert directive.closes_inline_block
}

fn test_nested_template_call_issue_ignores_string_literals() {
	assert nested_template_call_issues("@{'$html(1)'}").len == 0
	assert nested_template_call_issues(r'@{"$tmpl(x)"}').len == 0
	assert nested_template_call_issues(r"@{'$veb.html(x)'}").len == 0
	issues := nested_template_call_issues("@{$html('x')}")
	assert issues.len == 1
}

fn test_unclosed_include_reports_one_diagnostic() {
	mut issues := []HtmlInterpolationIssue{}
	html_interpolation_issues_in("<p>@include('x'</p>", 0, mut issues)
	assert issues.len == 0
	mut p := Parser.new(pref.new_preferences())
	p.expand_html_template_calls_offset("<p>@include('x'</p>", 't.html', 1, true, 0)
	assert p.pending_template_diagnostics.len == 1
	assert p.pending_template_diagnostics[0].message.contains('requires a call')
}

fn test_include_path_decodes_string_escapes() {
	root := os.join_path(os.vtmp_dir(), 'v_typed_html_include_escape_${os.getpid()}')
	os.mkdir_all(root)!
	defer {
		os.rmdir_all(root) or {}
	}
	source := os.join_path(root, 'page.html')
	os.write_file(source, '')!
	os.write_file(os.join_path(root, "it's.html"), '<b>ok</b>\n')!
	os.write_file(os.join_path(root, 'it$s.html'), '<b>ok</b>\n')!
	mut p := Parser.new(pref.new_preferences())
	quoted := p.expand_html_template_calls_offset("@include('it\\'s.html')", source, 1, true, 0)
	assert p.pending_template_diagnostics.len == 0
	assert quoted.contains('@{__v_html_')
	assert !quoted.contains('@include')
	dollar := p.expand_html_template_calls_offset("@include('it\\$s.html')", source, 1, true, 0)
	assert p.pending_template_diagnostics.len == 0
	assert dollar.contains('@{__v_html_')
	assert !dollar.contains('@include')
}
