// Copyright 2026 The V Language. All rights reserved.
// Use of this source code is governed by an MIT license
// that can be found in the LICENSE file.
module markdown

fn test_to_html_heading() {
	assert to_html('# Hello') == '<h1>Hello</h1>\n'
	assert to_html('## World') == '<h2>World</h2>\n'
}

fn test_to_html_paragraph() {
	assert to_html('Hello world') == '<p>Hello world</p>\n'
}

fn test_to_html_thematic_break() {
	assert to_html('---') == '<hr>\n'
}

fn test_to_html_emphasis() {
	html := to_html('*em*')
	assert html.contains('<em>')
}

fn test_to_html_strong() {
	html := to_html('**bold**')
	assert html.contains('<strong>')
}

fn test_to_html_code_span() {
	html := to_html('`code`')
	assert html.contains('<code>')
	assert html.contains('code')
}

fn test_to_html_link() {
	html := to_html('[link](https://example.com)')
	assert html.contains('<a href="https://example.com">')
	assert html.contains('link')
}

fn test_html_escape_in_text() {
	html := to_html('A < B')
	assert html.contains('&lt;')
}

fn test_named_entities_are_decoded_before_render() {
	assert to_html('&copy;') == '<p>©</p>\n'
	assert to_html('&amp;') == '<p>&amp;</p>\n'
}

fn test_unknown_named_entity_is_left_as_literal_text() {
	assert to_html('&not_a_real_entity;') == '<p>&amp;not_a_real_entity;</p>\n'
}

fn test_numeric_entities_are_decoded() {
	assert to_html('&#169; &#xA9;') == '<p>© ©</p>\n'
}

fn test_empty_input() {
	assert to_html('') == ''
}

fn test_multiline_paragraph() {
	html := to_html('line one\nline two')
	assert html.contains('<p>')
	assert html.contains('line one')
}

fn test_fenced_code() {
	html := to_html('```go\nfn main() {}\n```')
	assert html.contains('<code')
	assert html.contains('fn main')
}

fn test_list() {
	html := to_html('- item')
	assert html.contains('<ul>')
	assert html.contains('<li>')
	assert html.contains('item')
}

fn test_ordered_list() {
	html := to_html('1. first')
	assert html.contains('<ol>')
	assert html.contains('<li>')
	assert html.contains('first')
}

fn test_ordered_list_marker_requires_whitespace_or_eol() {
	assert to_html('1.test') == '<p>1.test</p>\n'
	assert to_html('1)test') == '<p>1)test</p>\n'
}

fn test_ordered_list_marker_allows_space_tab_or_eol() {
	assert to_html('1. item') == '<ol>\n<li>item</li>\n</ol>\n'
	assert to_html('1)\titem') == '<ol>\n<li>item</li>\n</ol>\n'
	assert to_html('1.') == '<ol>\n<li></li>\n</ol>\n'
}

fn test_blockquote() {
	html := to_html('> quote')
	assert html.contains('<blockquote>')
	assert html.contains('quote')
}

fn test_list_multiple_items() {
	html := to_html('- item 1\n- item 2')
	assert html.contains('<ul>')
	assert html.contains('item 1')
	assert html.contains('item 2')
}

fn test_invalid_link_ref_def_does_not_create_reference() {
	src := '[bad]: <https://example.com\n\n[bad]'
	html := to_html(src)
	assert !html.contains('<a href=')
	assert html.contains('[bad]')
}

fn test_valid_link_ref_def_is_resolved() {
	src := '[ok]: <https://example.com>\n\n[ok]'
	html := to_html(src)
	assert html.contains('<a href="https://example.com">ok</a>')
}

fn test_full_reference_does_not_fallback_to_shortcut_when_label_is_undefined() {
	src := '[text]: https://example.com/text\n\n[text][missing]'
	html := to_html(src)
	assert html == '<p>[text][missing]</p>\n'
}

fn test_shortcut_reference_still_resolves_normally() {
	src := '[text]: https://example.com/text\n\n[text]'
	html := to_html(src)
	assert html == '<p><a href="https://example.com/text">text</a></p>\n'
}

fn test_gfm_table_header_uses_th_cells() {
	src := '| a | b |\n| --- | --- |\n| 1 | 2 |'
	html := to_html(src, extensions: gfm())
	assert html.contains('<thead>')
	assert html.contains('<th>a</th>')
	assert html.contains('<th>b</th>')
}

fn test_emphasis_underscore_intraword_does_not_emphasize() {
	assert to_html('foo_bar_baz') == '<p>foo_bar_baz</p>\n'
	assert to_html('foo_bar_') == '<p>foo_bar_</p>\n'
	assert to_html('_foo_bar') == '<p>_foo_bar</p>\n'
}

fn test_emphasis_star_delimiters_still_emphasize() {
	assert to_html('a*b*c') == '<p>a<em>b</em>c</p>\n'
}

fn test_emphasis_triple_delimiters() {
	assert to_html('***foo***') == '<p><em><strong>foo</strong></em></p>\n'
	assert to_html('___foo___') == '<p><em><strong>foo</strong></em></p>\n'
	assert to_html('foo***bar***baz') == '<p>foo<em><strong>bar</strong></em>baz</p>\n'
}

fn test_emphasis_nested_mixed_runs() {
	assert to_html('**foo *bar***') == '<p><strong>foo <em>bar</em></strong></p>\n'
	assert to_html('*foo **bar***') == '<p><em>foo <strong>bar</strong></em></p>\n'
	assert to_html('*foo**bar**baz*') == '<p><em>foo<strong>bar</strong>baz</em></p>\n'
	assert to_html('*foo **bar** baz*') == '<p><em>foo <strong>bar</strong> baz</em></p>\n'
	assert to_html('**foo *bar* baz**') == '<p><strong>foo <em>bar</em> baz</strong></p>\n'
}

fn test_emphasis_multiple_of_three_resolution() {
	assert to_html('***foo** bar*') == '<p><em><strong>foo</strong> bar</em></p>\n'
	assert to_html('***foo* bar**') == '<p><strong><em>foo</em> bar</strong></p>\n'
	assert to_html('***foo**bar*') == '<p><em><strong>foo</strong>bar</em></p>\n'
}

fn test_emphasis_underscore_punctuation_flanking() {
	assert to_html('foo-_(bar)_') == '<p>foo-<em>(bar)</em></p>\n'
	assert to_html('foo__bar__baz') == '<p>foo__bar__baz</p>\n'
	assert to_html('foo__bar__') == '<p>foo__bar__</p>\n'
	assert to_html('__foo__bar') == '<p>__foo__bar</p>\n'
}

fn test_setext_heading_leading_spaces() {
	// CommonMark allows 0-3 leading spaces on the setext underline.
	assert to_html('Foo\n   ===') == '<h1>Foo</h1>\n'
	assert to_html('Foo\n  ---') == '<h2>Foo</h2>\n'
	assert to_html('Foo\n ===') == '<h1>Foo</h1>\n'
}

fn test_emphasis_leftover_delimiters_are_literal() {
	// Unmatched delimiters become literal text.
	assert to_html('*a**b**') == '<p>*a<strong>b</strong></p>\n'
	assert to_html('**a**b*') == '<p><strong>a</strong>b*</p>\n'
	assert to_html('*foo bar') == '<p>*foo bar</p>\n'
}

fn test_emphasis_mixed_star_underscore() {
	// * and _ delimiters do not pair with each other.
	assert to_html('*foo _bar_ baz*') == '<p><em>foo <em>bar</em> baz</em></p>\n'
	assert to_html('__foo *bar* baz__') == '<p><strong>foo <em>bar</em> baz</strong></p>\n'
}

fn test_link_ref_def_with_leading_spaces() {
	// CommonMark allows 0-3 leading spaces before a link ref def.
	assert to_html(' [foo]: https://example.com\n\n[foo]') == '<p><a href="https://example.com">foo</a></p>\n'
	assert to_html('  [bar]: https://example.org\n\n[bar]') == '<p><a href="https://example.org">bar</a></p>\n'
	assert to_html('   [baz]: https://v-lang.io\n\n[baz]') == '<p><a href="https://v-lang.io">baz</a></p>\n'
}

fn test_link_ref_def_with_four_leading_spaces_is_not_a_ref() {
	// Four leading spaces start an indented code block, not a reference definition.
	src := '    [foo]: https://example.com\n\n[foo]'
	html := to_html(src)
	assert !html.contains('<a href=')
	assert html.contains('[foo]: https://example.com')
}

fn test_setext_heading_multiline_text() {
	// Multi-line setext heading text should preserve soft breaks.
	html := to_html('Foo\nbar\n===')
	assert html == '<h1>Foo\nbar</h1>\n'
}

fn test_task_list() {
	src := '- [ ] unchecked\n- [x] checked\n- [X] also checked'
	html := to_html(src, task_list: true)
	assert html.contains('<input type="checkbox" disabled="">')
	assert html.contains('<input type="checkbox" disabled="" checked="">')
	assert html.contains('unchecked')
	assert html.contains('checked')
}

fn test_task_list_not_applied_without_extension() {
	// Without the extension, task markers are rendered as plain text.
	html := to_html('- [ ] item')
	assert !html.contains('<input')
	assert html.contains('[ ] item')
}

fn test_task_list_marker_requires_space_after_closing_bracket() {
	// GFM task markers are [ ]/[x]/[X] followed by whitespace or end of item.
	src := '- [x]ok\n- [ ]todo'
	html := to_html(src, task_list: true)
	assert !html.contains('<input')
	assert html.contains('[x]ok')
	assert html.contains('[ ]todo')
}

fn test_task_list_xhtml_checkbox_self_closing() {
	html := to_html('- [x] done',
		task_list:     true
		renderer_opts: RendererOptions{
			xhtml: true
		}
	)
	assert html.contains('<input type="checkbox" disabled="" checked="" />')
}

fn test_footnote_definition_inside_list_item_is_preserved() {
	src := '- item[^note]\n\n  [^note]: footnote in list\n\noutside[^note]'
	html := to_html(src, footnotes: true)
	assert html.contains('item<sup><a href="#fn-note" id="fnref-note">1</a></sup>')
	assert html.contains('outside<sup><a href="#fn-note" id="fnref-note">1</a></sup>')
	assert html.contains('<li id="fn-note">footnote in list')
	assert html.contains('<a href="#fnref-note">&#x21A9;</a></li>')
}

fn test_footnote_definition_inside_blockquote_is_preserved() {
	src := '> quote[^q]\n>\n> [^q]: footnote in quote'
	html := to_html(src, footnotes: true)
	assert html.contains('quote<sup><a href="#fn-q" id="fnref-q">1</a></sup>')
	assert html.contains('<li id="fn-q">footnote in quote')
	assert html.contains('<a href="#fnref-q">&#x21A9;</a></li>')
}

fn test_link_ref_def_multiline_title() {
	// CommonMark allows the title on the next line when the destination is alone.
	src := '[foo]: /url\n"a title"\n\n[foo]'
	html := to_html(src)
	assert html.contains('<a href="/url"')
	assert html.contains('title="a title"')
	assert html.contains('>foo</a>')
}

fn test_link_ref_def_multiline_title_single_quotes() {
	src := "[bar]: /path\n'my title'\n\n[bar]"
	html := to_html(src)
	assert html.contains('<a href="/path"')
	assert html.contains('title="my title"')
}

fn test_link_ref_def_multiline_no_title_next_line_is_content() {
	// If the next line is not a title, it becomes normal content.
	src := '[baz]: /url\n\nsome text\n\n[baz]'
	html := to_html(src)
	assert html.contains('<a href="/url">baz</a>')
	assert html.contains('some text')
}

fn test_gfm_helper_sets_core_extension_flags() {
	md := Markdown.new(extensions: gfm())
	assert md.opts.tables
	assert md.opts.strikethrough
	assert md.opts.linkify
	assert md.opts.task_list
}

fn test_individual_extension_helpers_set_flags() {
	md_footnote := Markdown.new(extensions: [Extension(footnote())])
	assert md_footnote.opts.footnotes

	md_typographer := Markdown.new(extensions: [Extension(typographer())])
	assert md_typographer.opts.typographer

	md_definition_list := Markdown.new(extensions: [Extension(definition_list())])
	assert md_definition_list.opts.definition_list
}

fn test_emphasis_goldmark_parity_edge_cases() {
	assert to_html('_a* __*_* b b') == '<p><em>a* __*</em>* b b</p>\n'
	assert to_html('* bb _ *__*a* a_') == '<ul>\n<li>bb _ *__<em>a</em> a_</li>\n</ul>\n'
	assert to_html('baa _ a*aba**_ba') == '<p>baa _ a*aba**_ba</p>\n'
	assert to_html('_a_*_b**_aba*') == '<p><em>a</em><em>_b**_aba</em></p>\n'
	assert to_html('x_ ***b*ab*bb_a*a a') == '<p>x_ <em><em><em>b</em>ab</em>bb_a</em>a a</p>\n'
}

fn test_to_plaintext_basic_blocks_and_inlines() {
	text := to_plaintext('# Héllo\n\nA *b* [site](https://example.com)')
	assert text.contains('# Héllo')
	assert text.contains('A *b* site (https://example.com)')
}

fn test_to_plaintext_task_list() {
	text := to_plaintext('- [ ] todo\n- [x] done', task_list: true)
	assert text.contains('☐')
	assert text.contains('☑')
	assert text.contains('todo')
	assert text.contains('done')
}

fn test_to_plaintext_footnotes() {
	text := to_plaintext('Text[^n]\n\n[^n]: note body', footnotes: true)
	assert text.contains('Text[1]')
	assert text.contains('Footnotes:')
	assert text.contains('[1] note body')
}

fn test_to_plaintext_table_rows_are_separated() {
	text := to_plaintext('| a | b |\n|---|---|\n| 1 | 2 |', extensions: gfm())
	assert text.contains('a | b |')
	assert text.contains('1 | 2 |')
	assert text.contains('a | b | \n1 | 2 |')
	assert !text.contains('a | b | 1 | 2 |')
}

fn test_to_plaintext_blockquote_footnotes_share_global_order() {
	text := to_plaintext('> quote[^q]\n\n[^q]: note body', footnotes: true)
	assert text.contains('> quote[1]')
	assert text.contains('Footnotes:')
	assert text.contains('[1] note body')
}

fn test_indented_list_item_is_not_nested() {
	// an indented list item is still one item: the marker must be matched
	// after the item's own indentation, not re-parsed as a nested list.
	// See https://github.com/vlang/v/issues/30170
	assert to_html('  - item') == '<ul>\n<li>item</li>\n</ul>\n'
	assert to_html('  1. item') == '<ol>\n<li>item</li>\n</ol>\n'
	assert to_html('- item') == '<ul>\n<li>item</li>\n</ul>\n'
	for spaces in [' ', '  ', '   '] {
		for marker in ['-', '*', '+'] {
			assert to_html('${spaces}${marker} item') == '<ul>\n<li>item</li>\n</ul>\n'
		}
		assert to_html('${spaces}1) item') == '<ol>\n<li>item</li>\n</ol>\n'
	}
	assert to_html('  - first\n    second') == '<ul>\n<li>first\nsecond</li>\n</ul>\n'
	// A tight list emits a newline between its paragraph and nested list.
	assert to_html('  - outer\n    - inner') == '<ul>\n<li>outer\n<ul>\n<li>inner</li>\n</ul>\n</li>\n</ul>\n'
}

fn test_expand_tabs_preserves_interior_tabs() {
	// leading tabs expand to the next tab stop; tabs elsewhere are literal
	// content (notably inside code blocks) and must survive byte for byte.
	// See https://github.com/vlang/v/issues/30171
	assert expand_tabs('\treturn 1') == '    return 1'
	assert expand_tabs('  \tx') == '    x'
	assert expand_tabs('a\tb') == 'a\tb'
	assert expand_tabs('no tabs') == 'no tabs'
	assert expand_tabs(' \t\tx\ty') == '        x\ty'
	assert expand_tabs('\t\t') == '        '
	assert expand_tabs('世界\ttext') == '世界\ttext'
	assert expand_tabs('') == ''
}

fn test_fenced_code_preserves_literal_tabs() {
	// a tab inside a code line is literal content and must survive byte
	// for byte; only leading tabs expand (see test_expand_tabs_...).
	html := to_html('```\na\tb\n```\n')
	assert html.contains('a\tb')
	assert to_html('    a\tb\n').contains('a\tb')
}

fn test_linkify_leaves_out_a_closing_parenthesis_that_is_not_part_of_the_url() {
	mut md := Markdown.new(extensions: [Extension(linkify())])
	assert md.convert('(see https://vlang.io)') == '<p>(see <a href="https://vlang.io">https://vlang.io</a>)</p>\n'
	assert md.convert('(see https://vlang.io).') == '<p>(see <a href="https://vlang.io">https://vlang.io</a>).</p>\n'
	// A parenthesis that the URL opens is part of it.
	assert md.convert('https://en.wikipedia.org/wiki/Clamp_(function)') == '<p><a href="https://en.wikipedia.org/wiki/Clamp_(function)">https://en.wikipedia.org/wiki/Clamp_(function)</a></p>\n'
	assert md.convert('(https://w.org/a_(b))') == '<p>(<a href="https://w.org/a_(b)">https://w.org/a_(b)</a>)</p>\n'
}

fn test_linkify_keeps_the_destination_of_a_link_whose_text_is_a_url() {
	mut md := Markdown.new(extensions: [Extension(linkify())])
	assert md.convert('[https://vlang.io](https://docs.vlang.io)') == '<p><a href="https://docs.vlang.io">https://vlang.io</a></p>\n'
	assert md.convert('[https://vlang.io][docs]\n\n[docs]: https://docs.vlang.io') == '<p><a href="https://docs.vlang.io">https://vlang.io</a></p>\n'
	assert md.convert('[https://vlang.io]\n\n[https://vlang.io]: https://docs.vlang.io') == '<p><a href="https://docs.vlang.io">https://vlang.io</a></p>\n'
	// Also inside emphasis in the text of the link.
	assert md.convert('[*https://vlang.io*](https://docs.vlang.io)') == '<p><a href="https://docs.vlang.io"><em>https://vlang.io</em></a></p>\n'
}

fn test_linkify_follows_the_gfm_boundaries_of_a_url() {
	mut md := Markdown.new(extensions: [Extension(linkify())])
	// A scheme in the middle of a word does not start a link.
	assert md.convert('foohttps://vlang.io') == '<p>foohttps://vlang.io</p>\n'
	// Trailing emphasis markers are not part of the URL.
	assert md.convert('*https://vlang.io*') == '<p><em><a href="https://vlang.io">https://vlang.io</a></em></p>\n'
	assert md.convert('see https://vlang.io: it') == '<p>see <a href="https://vlang.io">https://vlang.io</a>: it</p>\n'
}

fn test_numeric_entities_replace_invalid_unicode_values() {
	for source in ['&#0;', '&#x0;', '&#55296;', '&#xDFFF;', '&#1114112;', '&#9999999;', '&#x110000;',
		'&#xFFFFFF;'] {
		assert to_html(source) == '<p>�</p>\n', source
	}
	assert to_html('&#1114111; &#x10FFFF;') == '<p>${rune(0x10ffff)} ${rune(0x10ffff)}</p>\n'
	assert to_html('&#0000065; &#x000041; &#X000041;') == '<p>A A A</p>\n'
}

fn test_numeric_entity_digit_limits_and_malformed_controls() {
	for source in ['&#00000065;', '&#11141110;', '&#x0000041;', '&#x1000000;', '&#;', '&#x;', '&#-1;',
		'&#+65;', '&#xG;', '&#12z;', '&# 65;', '&#65', '&#x41'] {
		assert to_html(source) == '<p>${source.replace('&', '&amp;')}</p>\n', source
	}
}

fn test_uri_autolinks_allow_empty_payload_and_validate_schemes() {
	for source in ['ab:', 'http:', 'a+.-:', 'abcdefghijklmnopqrstuvwxyzabcdef:'] {
		assert to_html('<${source}>') == '<p><a href="${source}">${source}</a></p>\n', source
	}
	for source in ['a:', 'abcdefghijklmnopqrstuvwxyzabcdefg:', '1a:', 'a_:', ':'] {
		assert to_html('<${source}>') == '<p>&lt;${source}&gt;</p>\n', source
	}
}

fn test_uri_autolinks_reject_ascii_controls() {
	for c in 0 .. 33 {
		assert try_autolink('<ab:${u8(c).ascii_str()}payload>') == -1, c.str()
	}
	assert try_autolink('<ab:${u8(127).ascii_str()}payload>') == -1
	for c in [u8(1), u8(11), u8(31), u8(127)] {
		control := c.ascii_str()
		assert to_html('<ab:${control}payload>') == '<p>&lt;ab:${control}payload&gt;</p>\n'
	}
	assert to_html('<ab:foo>') == '<p><a href="ab:foo">ab:foo</a></p>\n'
}
