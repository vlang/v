// Copyright 2026 The V Language. All rights reserved.
// Use of this source code is governed by an MIT license
// that can be found in the LICENSE file.
module markdown

fn test_typographic_quotes_use_both_neighboring_runes() {
	assert smart_punctuate('("...hello")') == '(“…hello”)'
	assert to_html('She said "Hello."', typographer: true).contains('She said “Hello.”')
	assert to_html("voilà's", typographer: true).contains('voilà’s')
	assert smart_punctuate('("hello!")') == '(“hello!”)'
	assert smart_punctuate('你好 "世界"') == '你好 “世界”'
}

fn test_uri_autolinks_keep_schemes_and_bare_links_need_payloads() {
	assert to_html('<sip:user@example.com>').contains('href="sip:user@example.com"')
	assert to_html('<user@example.com>').contains('href="mailto:user@example.com"')
	for scheme in ['http://', 'https://', 'ftp://', 'mailto:'] {
		assert !to_html('prefix ${scheme} here', linkify: true).contains('<a ')
		assert !to_html('prefix ${scheme}.', linkify: true).contains('<a ')
	}
	assert to_html('http://example.com', linkify: true).contains('href="http://example.com"')
}

fn test_unindented_blocks_after_list_items() {
	assert to_html('- item\n> quote').contains('</ul>\n<blockquote>')
	assert to_html('- item\n~~~\ncode\n~~~\n\nafter').contains('</ul>\n<pre><code>code\n</code></pre>\n<p>after</p>')
	assert to_html('- see issue\n#123 for more').contains('<li>see issue\n#123 for more</li>')
}

fn test_definition_colon_requires_whitespace() {
	html := to_html('Term\n: description\n:smile: thanks', definition_list: true)
	assert html.contains('</dl>\n<p>:smile: thanks</p>'), html
	assert to_html('Good work\n:smile: thanks', definition_list: true) == '<p>Good work\n:smile: thanks</p>\n'
	assert to_html('Term\n: description', definition_list: true).contains('<dl>')
}

fn test_text_content_keeps_unexpanded_blocks_and_image_breaks() {
	mut md := Markdown.new(Options{})
	doc := md.parse('# Title\n\nSome text')
	assert doc.text_content() == 'TitleSome text'
	mut defs := Markdown.new(Options{ definition_list: true })
	assert defs.parse('Term\n: description').text_content() == 'Termdescription'
	assert to_html('![red\ncar](car.png)').contains('alt="red car"')
	assert to_html('![red  \ncar](car.png)').contains('alt="red car"')
}

fn test_plaintext_zero_start_is_not_a_bullet() {
	assert to_plaintext('0. zero\n1. one').trim_space() == '0. zero\n1. one'
	assert to_plaintext('- zero\n- one').trim_space() == '- zero\n- one'
}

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

fn test_table_final_escaped_pipe_is_cell_content() {
	src := 'x | y\n--- | ---\na | b \\|'
	html := to_html(src, tables: true)
	assert html.contains('<td>b |</td>')
}

fn test_table_trailing_pipe_escapes() {
	assert split_table_cells(r'|a|b\|  ') == ['a', 'b|']
	assert split_table_cells(r'a|b\||') == ['a', 'b|']
	assert split_table_cells(r'a|b\\|') == ['a', r'b\\']
	assert split_table_cells(r'a|b\\\|') == ['a', r'b\\|']
	assert split_table_cells('|a||') == ['a', '']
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
	assert html.contains('outside<sup><a href="#fn-note" id="fnref-note-2">1</a></sup>')
	assert html.contains('<li id="fn-note">footnote in list')
	assert html.contains('<a href="#fnref-note">&#x21A9;</a>')
	assert html.contains('<a href="#fnref-note-2">&#x21A9;</a></li>')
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

const test_list_indents = [' ', '  ', '   ']!
const test_bullet_markers = ['-', '*', '+']!

fn test_indented_list_item_is_not_nested() {
	// an indented list item is still one item: the marker must be matched
	// after the item's own indentation, not re-parsed as a nested list.
	// See https://github.com/vlang/v/issues/30170
	assert to_html('  - item') == '<ul>\n<li>item</li>\n</ul>\n'
	assert to_html('  1. item') == '<ol>\n<li>item</li>\n</ol>\n'
	assert to_html('- item') == '<ul>\n<li>item</li>\n</ul>\n'
	for spaces in test_list_indents {
		for marker in test_bullet_markers {
			assert to_html('${spaces}${marker} item') == '<ul>\n<li>item</li>\n</ul>\n'
		}
		assert to_html('${spaces}1) item') == '<ol>\n<li>item</li>\n</ol>\n'
	}
	assert to_html('  - first\n    second') == '<ul>\n<li>first\nsecond</li>\n</ul>\n'
	// A tight list emits a newline between its paragraph and nested list.
	assert to_html('  - outer\n    - inner') == '<ul>\n<li>outer\n<ul>\n<li>inner</li>\n</ul>\n</li>\n</ul>\n'
}

fn test_line_that_starts_with_inline_code_in_three_backticks_continues_a_block() {
	// The info string of a backtick fence cannot contain a backtick.
	line := '```x``` y'
	assert to_html('a\n${line}\nb') == '<p>a\n<code>x</code> y\nb</p>\n'
	assert to_html('1. a\n${line}\nb\n2. c') == '<ol>\n<li>a\n<code>x</code> y\nb</li>\n<li>c</li>\n</ol>\n'
	assert to_html('> a\n${line}\nb') == '<blockquote>\n<p>a\n<code>x</code> y\nb</p>\n</blockquote>\n'
	assert to_html('- ${line}\n\n  b') == '<ul>\n<li>\n<p><code>x</code> y</p>\n<p>b</p>\n</li>\n</ul>\n'
	table := to_html('| a | b |\n|---|---|\n${line} | 2', tables: true)
	assert table.contains('<tr>\n<td><code>x</code> y</td>\n<td>2</td>\n</tr>'), table
	// That of a tilde fence can.
	assert to_html('a\n~~~ x`y`\nb\n~~~') == '<p>a</p>\n<pre><code class="language-x`y`">b\n</code></pre>\n'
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
	html := to_html('```\na\tb\n```\n')
	assert html.contains('a\tb')
	assert to_html('    a\tb\n').contains('a\tb')
	assert to_html('```make\nall:\n\techo hi\n```').contains('all:\n\techo hi\n')
	// Remove two columns, preserving each tab beyond the opening fence's indent.
	assert to_html('  ~~~\n  \tx\n\t\ty\n  ~~~') == '<pre><code>\tx\n  \ty\n</code></pre>\n'
	// A tab puts this apparent closing fence at column four.
	assert to_html('~~~\n\t~~~\n~~~') == '<pre><code>\t~~~\n</code></pre>\n'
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

const test_invalid_unicode_entities = ['&#0;', '&#x0;', '&#55296;', '&#xDFFF;', '&#1114112;',
	'&#9999999;', '&#x110000;', '&#xFFFFFF;']!

fn test_numeric_entities_replace_invalid_unicode_values() {
	for source in test_invalid_unicode_entities {
		assert to_html(source) == '<p>�</p>\n', source
	}
	assert to_html('&#1114111; &#x10FFFF;') == '<p>${rune(0x10ffff)} ${rune(0x10ffff)}</p>\n'
	assert to_html('&#0000065; &#x000041; &#X000041;') == '<p>A A A</p>\n'
}

const test_malformed_numeric_entities = ['&#00000065;', '&#11141110;', '&#x0000041;', '&#x1000000;',
	'&#;', '&#x;', '&#-1;', '&#+65;', '&#xG;', '&#12z;', '&# 65;', '&#65', '&#x41']!

fn test_numeric_entity_digit_limits_and_malformed_controls() {
	for source in test_malformed_numeric_entities {
		assert to_html(source) == '<p>${source.replace('&', '&amp;')}</p>\n', source
	}
}

const test_valid_uri_schemes = ['ab:', 'http:', 'a+.-:', 'abcdefghijklmnopqrstuvwxyzabcdef:']!
const test_invalid_uri_schemes = ['a:', 'abcdefghijklmnopqrstuvwxyzabcdefg:', '1a:', 'a_:', ':']!

fn test_uri_autolinks_allow_empty_payload_and_validate_schemes() {
	for source in test_valid_uri_schemes {
		assert to_html('<${source}>') == '<p><a href="${source}">${source}</a></p>\n', source
	}
	for source in test_invalid_uri_schemes {
		assert to_html('<${source}>') == '<p>&lt;${source}&gt;</p>\n', source
	}
}

const test_autolink_controls = [u8(1), u8(11), u8(31), u8(127)]!

fn test_uri_autolinks_reject_ascii_controls() {
	for c in 0 .. 33 {
		assert try_autolink('<ab:${u8(c).ascii_str()}payload>') == -1, c.str()
	}
	assert try_autolink('<ab:${u8(127).ascii_str()}payload>') == -1
	for c in test_autolink_controls {
		control := c.ascii_str()
		assert to_html('<ab:${control}payload>') == '<p>&lt;ab:${control}payload&gt;</p>\n'
	}
	assert to_html('<ab:foo>') == '<p><a href="ab:foo">ab:foo</a></p>\n'
}

fn highlight_for_renderer_hook_test(lang string, code string) string {
	return '<b>${lang}:${code}</b>'
}

fn resolve_for_renderer_hook_test(base string, url string) string {
	return '${base}/${url}'
}

fn test_renderer_code_highlighter_preserves_commonmark_block_boundaries() {
	mut r := HTMLRenderer{
		code_highlighter: highlight_for_renderer_hook_test
	}
	assert render('- first\n  ```v ignored\n  <&\n  ```', mut r) == '<ul>\n<li>first\n<pre><code class="language-v"><b>v:<&\n</b></code></pre>\n</li>\n</ul>\n'
	assert render('    <&', mut r) == '<pre><code><b>:<&\n</b></code></pre>\n'
	assert render('```\ntext\n```', mut r) == '<pre><code><b>:text\n</b></code></pre>\n'
}

fn test_renderer_link_resolver_preserves_commonmark_image_alt_text() {
	mut r := HTMLRenderer{
		link_base:     '/docs'
		link_resolver: resolve_for_renderer_hook_test
	}
	assert render('![*label* <https://example.com>](image.png "Title")', mut r) == '<p><img src="/docs/image.png" alt="label https://example.com" title="Title"></p>\n'
	assert render('[link](other.md)', mut r) == '<p><a href="/docs/other.md">link</a></p>\n'
}

// Coverage for the `x/markdown` surface that `markdown_test.v` leaves out:
// the `Markdown` processor entry points (`convert`, `convert_plaintext`,
// `parse`), the AST walkers (`walk`, `new_node`, `append_child`,
// `text_content`), the `HTMLRenderer` entry point, `parse_inline` and the
// `Extension.extend` interface itself.
//
// `markdown_test.v` drives everything through `to_html`, which builds and
// throws away a processor internally. These tests build one and reuse it, use
// `parse` to reach the tree, and reach the two members that are unreachable
// from outside the module: `HTMLRenderer.render`, and `parse_inline`, whose
// `ref_map` parameter has an unexported type.
//
// Every value below was read off the running library. There is no clock, no
// file and no network: the inputs are literals and the outputs are HTML or
// plain text.

const heading_doc = '# Hi\n\nWorld'

// WalkRecorder accumulates the nodes `walk` visits, and can stop the walk.
// `walk` takes a plain `fn` value, and a `fn [mut x]` closure captures a *copy*
// in this compiler — the same limitation `vlib/arrays/arrays_test.v` works
// around with a pointer — so the state lives on a heap receiver and `visit` is
// passed as a method value.
@[heap]
struct WalkRecorder {
mut:
	kinds []NodeKind
	stop  ?NodeKind
}

// visit records `n` and returns false once the node named by `stop` is seen.
fn (mut w WalkRecorder) visit(n &Node) bool {
	w.kinds << n.kind
	if kind := w.stop {
		if n.kind == kind {
			return false
		}
	}
	return true
}

fn new_markdown() Markdown {
	return Markdown.new(Options{})
}

fn collect_kinds(doc &Node) []NodeKind {
	mut recorder := &WalkRecorder{}
	doc.walk(recorder.visit)
	return recorder.kinds
}

// ---------------------------------------------------------------------
// Markdown.convert
// ---------------------------------------------------------------------

fn test_convert_renders_the_same_html_to_html_does() {
	mut md := new_markdown()
	// `to_html` is a one-shot wrapper around this exact path, so it is the
	// strongest available control on `convert` itself.
	assert md.convert('# Hi') == to_html('# Hi', Options{})
	assert md.convert('hello') == to_html('hello', Options{})
	assert md.convert('- a\n- b') == to_html('- a\n- b', Options{})
	assert md.convert(heading_doc) == to_html(heading_doc, Options{})
}

fn test_convert_of_empty_input_is_empty() {
	mut md := new_markdown()
	// Measured: an empty source produces no document at all, so there is no
	// trailing newline either.
	assert md.convert('') == ''
	assert md.convert('   \n\n  ') == ''
}

fn test_convert_of_an_empty_source_has_no_blocks() {
	mut md := new_markdown()
	doc := md.parse('')
	assert doc.children.len == 0
	assert doc.kind == .document
}

fn test_convert_is_stable_across_calls_on_one_instance() {
	mut md := new_markdown()
	first := md.convert(heading_doc)
	assert md.convert(heading_doc) == first
	assert md.convert(heading_doc) == '<h1>Hi</h1>\n<p>World</p>\n'
	assert md.convert('- a\n- b') == '<ul>\n<li>a</li>\n<li>b</li>\n</ul>\n'
}

fn test_convert_shares_the_reference_definitions_the_parser_collected() {
	mut md := new_markdown()
	// Measured: the definition is written in the same document as its use,
	// and the parse pass that collected it feeds the render pass that follows.
	assert md.convert('[a]\n\n[a]: /x "T"') == '<p><a href="/x" title="T">a</a></p>\n'
}

// ---------------------------------------------------------------------
// Markdown.parse
// ---------------------------------------------------------------------

fn test_parse_returns_a_document_root_holding_the_blocks_in_order() {
	mut md := new_markdown()
	doc := md.parse(heading_doc)
	assert doc.kind == .document
	// Measured: the heading's own level is on the heading node; the document
	// root itself carries level 0.
	assert doc.level == 0
	assert doc.children.len == 2
	assert doc.children[0].kind == .heading
	assert doc.children[1].kind == .paragraph
}

fn test_parse_puts_block_text_in_literal_rather_than_in_children() {
	mut md := new_markdown()
	doc := md.parse(heading_doc)
	// Measured: block-level text is stored in `literal`; the inline tree is
	// rebuilt by the renderer, so a parsed heading has no children at all.
	heading := doc.children[0]
	assert heading.level == 1
	assert heading.literal == 'Hi'
	assert heading.children.len == 0
	paragraph := doc.children[1]
	assert paragraph.literal == 'World'
	assert paragraph.children.len == 0
}

fn test_parse_of_a_list_keeps_the_items_as_children() {
	mut md := new_markdown()
	doc := md.parse('- a\n- b')
	assert doc.children.len == 1
	list := doc.children[0]
	assert list.kind == .list
	assert !list.is_ordered
	assert list.children.len == 2
	// Measured: a list item holds a paragraph, and the item's own text is the
	// paragraph's `literal` rather than a text grandchild.
	assert list.children[0].kind == .list_item
	assert list.children[0].children.len == 1
	assert list.children[0].children[0].kind == .paragraph
	assert list.children[0].children[0].literal == 'a'
	assert list.children[0].children[0].children.len == 0
	assert list.children[1].children[0].literal == 'b'
}

fn test_parse_marks_an_ordered_list_and_its_start() {
	mut md := new_markdown()
	doc := md.parse('3. a\n4. b')
	list := doc.children[0]
	assert list.is_ordered
	assert list.list_start == 3
	assert list.children.len == 2
}

fn test_parse_of_a_document_with_one_paragraph_has_one_child() {
	mut md := new_markdown()
	doc := md.parse('hello')
	assert doc.children.len == 1
	assert doc.children[0].kind == .paragraph
	assert doc.children[0].literal == 'hello'
}

fn test_parse_is_repeatable_and_consumes_a_link_reference_definition() {
	mut md := new_markdown()
	first := md.parse('# Hi')
	assert first.children.len == 1
	second := md.parse('# Hi')
	assert second.children.len == 1
	assert second.children[0].literal == 'Hi'

	// Measured: the definition line is consumed rather than kept as a child,
	// so the paragraph above it has exactly one child.
	defined := md.parse('[a]\n\n[a]: /x')
	assert defined.children.len == 1
	assert defined.children[0].kind == .paragraph
	assert defined.children[0].children.len == 0

	// The definition collected above still resolves a later `[a]`; the link is
	// built by the renderer rather than by `parse`.
	assert md.convert('[a]') == '<p><a href="/x">a</a></p>\n'
}

// ---------------------------------------------------------------------
// Node.walk
// ---------------------------------------------------------------------

fn test_walk_visits_the_root_then_each_block_in_pre_order() {
	mut md := new_markdown()
	doc := md.parse(heading_doc)
	// Measured: pre-order, root first. Inline content is not part of the
	// parsed tree, so the walk is exactly the three block nodes.
	assert collect_kinds(doc) == [NodeKind.document, .heading, .paragraph]
}

fn test_walk_descends_into_nested_blocks() {
	mut md := new_markdown()
	doc := md.parse('- a\n- b')
	// list > item > paragraph, twice, under the document root.
	assert collect_kinds(doc) == [NodeKind.document, .list, .list_item, .paragraph, .list_item,
		.paragraph]
}

fn test_walk_stops_early_when_the_callback_returns_false() {
	mut md := new_markdown()
	doc := md.parse('# a\n\nb\n\nc')
	assert doc.children.len == 3
	mut recorder := &WalkRecorder{
		stop: .paragraph
	}
	// Measured: `walk` reports the callback's decision, so a document it did
	// not finish returns false. The node the callback said false on is still
	// recorded, because it is recorded before the decision is returned.
	assert !doc.walk(recorder.visit)
	assert recorder.kinds == [NodeKind.document, .heading, .paragraph]
}

fn test_walk_of_a_document_with_no_children_visits_only_the_root() {
	mut md := new_markdown()
	doc := md.parse('')
	assert collect_kinds(doc) == [NodeKind.document]
}

fn test_walk_reports_true_when_it_visits_everything() {
	mut md := new_markdown()
	doc := md.parse('- a\n- b')
	completed := doc.walk(collector_visit_always_true)
	assert completed
	assert collect_kinds(doc).len == 6
}

// ---------------------------------------------------------------------
// new_node / append_child / text_content
// ---------------------------------------------------------------------

const test_node_kinds = [NodeKind.document, .heading, .paragraph, .text, .emphasis, .strong,
	.code_span]!

fn test_new_node_has_the_requested_kind_and_no_children() {
	for kind in test_node_kinds {
		mut node := new_node(kind)
		assert node.kind == kind
		assert node.children.len == 0
		assert node.literal == ''
		assert node.level == 0
		assert node.list_start == 1
		assert !node.is_ordered
		assert node.align == .none_
	}
}

fn test_append_child_appends_in_call_order() {
	root := new_node(.document)
	mut first := new_node(.text)
	first.literal = 'a'
	mut second := new_node(.text)
	second.literal = 'b'
	mut third := new_node(.text)
	third.literal = 'c'
	root.append_child(first)
	root.append_child(second)
	root.append_child(third)
	assert root.children.len == 3
	assert root.children[0].literal == 'a'
	assert root.children[1].literal == 'b'
	assert root.children[2].literal == 'c'
	// A child may itself have children, and the parent's own count is
	// unchanged by that.
	second.append_child(new_node(.emphasis))
	assert second.children.len == 1
	assert root.children.len == 3
}

fn test_text_content_concatenates_descendants_in_document_order() {
	root := new_node(.document)
	emphasis := new_node(.emphasis)
	mut inside := new_node(.text)
	inside.literal = 'a '
	emphasis.append_child(inside)
	strong := new_node(.strong)
	mut second := new_node(.text)
	second.literal = 'b'
	strong.append_child(second)
	root.append_child(emphasis)
	root.append_child(strong)
	assert root.text_content() == 'a b'
	assert emphasis.text_content() == 'a '
	assert strong.text_content() == 'b'
}

const test_leaf_kinds = [NodeKind.text, .code_span, .raw_html]!

fn test_text_content_of_a_leaf_node_is_its_literal() {
	// Measured: `text`, `code_span` and `raw_html` are the three kinds the
	// match arm treats as leaves.
	for kind in test_leaf_kinds {
		mut node := new_node(kind)
		node.literal = 'x'
		assert node.text_content() == 'x'
	}
}

const test_container_kinds = [NodeKind.document, .heading, .paragraph, .emphasis]!

fn test_text_content_of_a_childless_container_is_empty() {
	// Measured: the `else` arm builds a string from the children, so a
	// container with none yields the empty string rather than a literal.
	for kind in test_container_kinds {
		assert new_node(kind).text_content() == ''
	}
}

fn test_text_content_ignores_the_literal_of_a_container_that_has_children() {
	mut root := new_node(.document)
	// Measured: the container arm reads only the children, so its own
	// `literal` is not part of the answer even when set.
	root.literal = 'ignored'
	mut child := new_node(.text)
	child.literal = 'kept'
	root.append_child(child)
	assert root.text_content() == 'kept'
}

// ---------------------------------------------------------------------
// HTMLRenderer.render
// ---------------------------------------------------------------------

fn test_html_renderer_renders_a_parsed_document() {
	mut md := new_markdown()
	doc := md.parse(heading_doc)
	mut r := HTMLRenderer{
		opts: md.opts
	}
	// Measured: `convert` is exactly this, so the renderer called directly
	// agrees with the processor.
	assert r.render(doc) == md.convert(heading_doc)
	assert r.render(doc) == '<h1>Hi</h1>\n<p>World</p>\n'
}

fn test_html_renderer_is_reusable_across_documents() {
	mut md := new_markdown()
	mut r := HTMLRenderer{
		opts:    md.opts
		ref_map: map[string]LinkRef{}
	}
	first := r.render(md.parse('# a'))
	assert first == '<h1>a</h1>\n'
	// Measured: the builder is reset on every call, so nothing leaks from the
	// previous document.
	assert r.render(md.parse('# b')) == '<h1>b</h1>\n'
	assert r.render(md.parse('# a')) == first
}

fn test_html_renderer_omits_raw_html_unless_unsafe_is_set() {
	mut md := new_markdown()
	doc := md.parse('<b>x</b>')
	mut default_r := HTMLRenderer{
		opts: md.opts
	}
	// Measured: the default renderer replaces raw HTML with a comment.
	assert default_r.render(doc) == '<p><!-- raw HTML omitted -->x<!-- raw HTML omitted --></p>\n'
	mut unsafe_r := HTMLRenderer{
		opts: Options{
			renderer_opts: RendererOptions{
				unsafe_: true
			}
		}
	}
	assert unsafe_r.render(doc) == '<p><b>x</b></p>\n'
	mut plain := new_markdown()
	assert plain.convert('<b>x</b>') == default_r.render(doc)
}

// ---------------------------------------------------------------------
// parse_inline
// ---------------------------------------------------------------------

fn test_parse_inline_returns_the_inline_nodes_of_a_line() {
	nodes := parse_inline('plain text', Options{}, map[string]LinkRef{})
	assert nodes.len == 1
	assert nodes[0].kind == .text
	assert nodes[0].literal == 'plain text'
}

fn test_parse_inline_resolves_emphasis_into_a_nested_node() {
	nodes := parse_inline('a *b*', Options{}, map[string]LinkRef{})
	// Measured: the text before the run is one node, and the run becomes an
	// `emphasis` whose child is the emphasised text.
	assert nodes.len == 2
	assert nodes[0].kind == .text
	assert nodes[0].literal == 'a '
	assert nodes[1].kind == .emphasis
	assert nodes[1].children.len == 1
	assert nodes[1].children[0].kind == .text
	assert nodes[1].children[0].literal == 'b'
}

fn test_parse_inline_reads_a_code_span_as_one_node() {
	nodes := parse_inline('`x`', Options{}, map[string]LinkRef{})
	assert nodes.len == 1
	assert nodes[0].kind == .code_span
	assert nodes[0].literal == 'x'
}

fn test_parse_inline_applies_the_strikethrough_option() {
	// Measured: without the flag the `~` run is literal text.
	plain := parse_inline('~~x~~', Options{}, map[string]LinkRef{})
	assert plain.len == 1
	assert plain[0].kind == .text
	assert plain[0].literal == '~~x~~'

	struck := parse_inline('~~x~~', Options{
		strikethrough: true
	}, map[string]LinkRef{})
	assert struck.len == 1
	assert struck[0].kind == .strikethrough
	assert struck[0].children.len == 1
	assert struck[0].children[0].literal == 'x'
	words := parse_inline('~~one two~~', Options{ strikethrough: true }, map[string]LinkRef{})
	assert words[0].children.len == 1
	assert words[0].children[0].literal == 'one two'
}

fn test_parse_inline_of_an_empty_string_has_no_nodes() {
	assert parse_inline('', Options{}, map[string]LinkRef{}).len == 0
}

fn test_parse_inline_resolves_a_reference_the_ref_map_already_holds() {
	mut refs := map[string]LinkRef{}
	refs['a'] = LinkRef{
		dest: '/x'
	}
	nodes := parse_inline('[a]', Options{}, refs)
	// Measured: `parse_inline` consults the map it is handed, so a reference
	// defined elsewhere resolves to a `link`.
	assert nodes.len == 1
	assert nodes[0].kind == .link
	assert nodes[0].dest == '/x'
}

// ---------------------------------------------------------------------
// convert_plaintext and to_plaintext
// ---------------------------------------------------------------------

fn test_convert_plaintext_strips_the_markup() {
	mut md := new_markdown()
	// Measured: the same document goes in, and the markup comes out as the
	// text that was written rather than as HTML.
	assert md.convert_plaintext(heading_doc) == '# Hi\n\nWorld\n'
	assert md.convert_plaintext('- a\n- b') == '- a\n- b\n'
	assert md.convert_plaintext('**b**') == '**b**\n'
}

fn test_convert_plaintext_agrees_with_to_plaintext() {
	mut heading := new_markdown()
	mut items := new_markdown()
	assert heading.convert_plaintext(heading_doc) == to_plaintext(heading_doc, Options{})
	assert items.convert_plaintext('- a\n- b') == to_plaintext('- a\n- b', Options{})
}

fn test_convert_plaintext_of_an_empty_source_is_one_newline() {
	// Measured: the plain text renderer always terminates with a newline, so
	// an empty document is a single one.
	mut md := new_markdown()
	assert md.convert_plaintext('') == '\n'
}

// ---------------------------------------------------------------------
// Extension.extend
// ---------------------------------------------------------------------

fn test_extend_sets_only_the_flag_it_owns() {
	mut md := new_markdown()
	assert !md.opts.tables
	TableExt{}.extend(mut md)
	assert md.opts.tables
	// Measured: `extend` writes one flag and leaves every other one alone.
	assert !md.opts.strikethrough
	assert !md.opts.linkify
	assert !md.opts.task_list
	assert !md.opts.footnotes
	assert !md.opts.typographer
	assert !md.opts.definition_list
}

fn test_extend_runs_when_an_extension_is_passed_to_new() {
	mut md := Markdown.new(Options{
		extensions: [Extension(TableExt{})]
	})
	assert md.opts.tables
	// Measured: the table only renders once the extension has set the flag.
	assert md.convert('| a | b |\n|---|---|\n| 1 | 2 |').contains('<table>')
	mut plain := new_markdown()
	assert !plain.convert('| a | b |\n|---|---|\n| 1 | 2 |').contains('<table>')
}

fn test_table_helper_sets_the_flag_when_extend_is_called_by_hand() {
	mut by_helper := new_markdown()
	table().extend(mut by_helper)
	// Measured: applying `table()` directly by hand gives the same flags as
	// passing it to `new`.
	assert by_helper.opts.tables
	assert !by_helper.opts.strikethrough
}

fn test_gfm_extension_reaches_the_parser_through_extend() {
	mut md := Markdown.new(Options{
		extensions: gfm()
	})
	// Measured: `gfm` is four extensions, and the strikethrough and task
	// list ones are visible in the rendered output.
	assert md.opts.tables
	assert md.opts.strikethrough
	assert md.opts.linkify
	assert md.opts.task_list
	assert md.convert('~~x~~').contains('<del>')
	assert md.convert('- [x] done').contains('checkbox')
}

// ---------------------------------------------------------------------

// collector_visit_always_true is a plain `fn` value with no state, used where
// the return value of `walk` is what is under test.
fn collector_visit_always_true(_ &Node) bool {
	return true
}

fn test_html_renderer_clears_footnote_state_between_documents() {
	mut r := HTMLRenderer{
		opts: Options{ footnotes: true }
	}
	first := render('First[^a]\n\n[^a]: first note', mut r)
	assert first.contains('<li id="fn-a">first note')
	second := render('Second[^b]\n\n[^b]: second note', mut r)
	assert second.contains('<sup><a href="#fn-b" id="fnref-b">1</a></sup>')
	assert second.contains('<li id="fn-b">second note')
	assert !second.contains('fn-a')
	assert render('First[^a]\n\n[^a]: first note', mut r) == first
	assert !second.contains('first note')
}

fn test_plaintext_renderer_clears_footnote_state_between_documents() {
	mut md := Markdown.new(Options{ footnotes: true })
	mut r := PlainTextRenderer{
		opts: md.opts
	}
	first := r.render(md.parse('First[^a]\n\n[^a]: first note'))
	assert first.contains('[1] first note')
	second := r.render(md.parse('Second[^b]\n\n[^b]: second note'))
	assert second.contains('[1] second note')
	assert !second.contains('[1] first note')
	assert !second.contains('first note')
}

fn test_strikethrough_delimiters_need_flanking_text() {
	for src in ['about ~~ 5 and ~~ 6', '~~ text~~', '~~text ~~', '~~\ttext~~', '~~text\u00a0~~',
		'a~~~b~~~c', 'a ~~ b ~~ c'] {
		assert to_html(src, strikethrough: true) == '<p>${src}</p>\n'
	}
	assert to_html('~~*ok*~~ and ~~好~~', strikethrough: true) == '<p><del><em>ok</em></del> and <del>好</del></p>\n'
}

fn test_strikethrough_ignores_code_and_escaped_tildes() {
	assert to_html('~~use `a~~b` here~~', strikethrough: true) == '<p><del>use <code>a~~b</code> here</del></p>\n'
	assert to_html('~~use ``a`~~b`` here~~', strikethrough: true) == '<p><del>use <code>a`~~b</code> here</del></p>\n'
	assert to_html(r'~~a\~~b~~', strikethrough: true) == '<p><del>a~~b</del></p>\n'
	assert to_html('~~use `a~~b`', strikethrough: true) == '<p>~~use <code>a~~b</code></p>\n'
}

fn test_one_word_footnote_takes_precedence_over_link_reference() {
	src := 'Text[^1]\n\n[^1]: Source'
	assert to_html(src, footnotes: true).contains('<li id="fn-1">Source')
	assert to_html(src).contains('<a href="Source">^1</a>')
	assert to_plaintext(src, footnotes: true).contains('[1] Source')
}

fn test_undefined_footnotes_do_not_consume_numbers() {
	src := 'A[^x] and B[^ok]\n\n[^ok]: note text here'
	html := to_html(src, footnotes: true)
	assert html.contains('A[^x] and B<sup><a href="#fn-ok" id="fnref-ok">1</a></sup>')
	assert to_html('A[^x&y]', footnotes: true) == '<p>A[^x&amp;y]</p>\n'
	assert to_plaintext(src, footnotes: true).contains('A[^x] and B[1]')
}

fn test_footnotes_preserve_block_structure() {
	src := 'Text[^1]\n\n[^1]: First paragraph.\n\n    - a\n    - b\n\n    Second paragraph.\n\n        code\n'
	html := to_html(src, footnotes: true)
	assert html.contains('<p>First paragraph.</p>')
	assert html.contains('<ul>\n<li>a</li>\n<li>b</li>\n</ul>')
	assert html.contains('<p>Second paragraph.</p>')
	assert html.contains('<pre><code>code\n</code></pre>')
	text := to_plaintext(src, footnotes: true)
	assert text.contains('- a\n- b')
	assert text.contains('```\ncode\n```')
}

fn test_repeated_footnote_references_have_distinct_backlinks() {
	html := to_html('A[^n] B[^n]\n\n[^n]: note text here', footnotes: true)
	assert html.count('id="fnref-n"') == 1
	assert html.contains('id="fnref-n-2">1</a>')
	assert html.contains('href="#fnref-n"')
	assert html.contains('href="#fnref-n-2"')
}

fn test_footnote_reference_ids_avoid_label_collisions() {
	html := to_html('A[^n] B[^n] C[^n-2]\n\n[^n]: first note\n[^n-2]: second note', footnotes: true)
	assert html.count('id="fnref-n-2"') == 1
	assert html.count('id="fnref-n"') == 1
	assert html.count('href="#fnref-') == 3
}

fn test_footnotes_can_refer_to_one_another() {
	src := 'A[^a]\n\n[^a]: see [^b]\n[^b]: see [^a]'
	html := to_html(src, footnotes: true)
	assert html.count('<li id="fn-') == 2
	assert html.contains('href="#fnref-a-2"')
	assert to_plaintext(src, footnotes: true).contains('[2] see [1]')
}

fn test_auto_heading_ids_use_inline_text() {
	mut md := Markdown.new(parser_opts: ParserOptions{ auto_heading_id: true })
	src := '# See [docs](https://example.com)\n\n' +
		'**Read** [more][ref] ![Alt](image.png) <i>Now</i> `x y` &amp; test\n===\n\n' +
		'[ref]: /other'
	doc := md.parse(src)
	assert doc.children[0].id == 'see-docs'
	assert doc.children[1].id == 'read-more-alt-now-x-y-test'
	assert md.convert(src).contains('<h1 id="see-docs">See <a href="https://example.com">docs</a></h1>')
}

fn test_auto_heading_ids_preserve_unicode() {
	mut md := Markdown.new(parser_opts: ParserOptions{ auto_heading_id: true })
	assert md.convert('# Привет') == '<h1 id="привет">Привет</h1>\n'
	assert md.convert('# Größe 中文 Δ ٣').contains('id="größe-中文-δ-٣"')
	assert md.convert('# Cafe\u0301').contains('id="cafe\u0301"')
}

fn test_auto_heading_ids_are_unique_per_document() {
	mut md := Markdown.new(parser_opts: ParserOptions{ auto_heading_id: true })
	html := md.convert('# Example\n\n# Example\n\n# Example-2\n\n> example\n> ===\n\n- # Example')
	assert html.count('id="example"') == 1
	for n in 1 .. 5 {
		assert html.count('id="example-${n}"') == 1
	}
	assert md.convert('# Example') == '<h1 id="example">Example</h1>\n'
	assert to_html('# Example') == '<h1>Example</h1>\n'
}

fn test_auto_heading_ids_include_undefined_footnote_text() {
	mut md := Markdown.new(footnotes: true, parser_opts: ParserOptions{ auto_heading_id: true })
	html := md.convert('# [^missing]\n\n# Title[^known]\n\n[^known]: Source')
	assert html.contains('<h1 id="missing">[^missing]</h1>')
	assert html.contains('<h1 id="title">Title<sup>')
}

fn test_table_header_must_match_separator_width() {
	assert to_html('a | b\n---', tables: true) == '<h2>a | b</h2>\n'
	for sep in ['|---|', '|---|---|---|', '|---||---|'] {
		assert !to_html('a | b\n${sep}', tables: true).contains('<table>')
	}
	assert to_html('a \\| b | c\n--- | ---', tables: true).contains('<th>a | b</th>')
}

fn test_table_body_rows_use_header_width_and_alignment() {
	src := '| a | b |\n|---|---:|\n| 1 |\n| 1 | 2 | 3 |'
	html := to_html(src, tables: true)
	assert html.contains('<tr>\n<td>1</td>\n<td align="right"></td>\n</tr>')
	assert html.contains('<tr>\n<td>1</td>\n<td align="right">2</td>\n</tr>')
}

fn test_table_rows_without_pipes_continue_until_blank_or_block() {
	header := '| a | b |\n|---|---|\n| 1 | 2 |\n'
	html := to_html(header + 'last\n\ntext', tables: true)
	assert html.contains('<td>last</td>\n<td></td>\n</tr>\n</tbody>\n</table>\n<p>text</p>')
	assert to_html(header + '> quote | text', tables: true).contains('</table>\n<blockquote>')
	assert to_html(header + '# head | text', tables: true).contains('</table>\n<h1>head | text</h1>')
	assert to_html(header + '- list', tables: true).contains('</table>\n<ul>')
}

fn test_table_ends_before_footnote_definitions() {
	footnote := to_html('| a[^n] |\n|---|\n[^n]: note', tables: true, footnotes: true)
	assert footnote.contains('<th>a<sup><a href="#fn-n"')
	assert footnote.contains('<li id="fn-n">note')
	assert !footnote.contains('<tbody>')
}

fn test_table_ends_before_link_definitions() {
	link := to_html('| [ref] |\n|---|\n  [ref]: /url\nafter', tables: true)
	assert link.contains('<th><a href="/url">ref</a></th>')
	assert link.contains('</table>\n<p>after</p>')
	assert !link.contains('<tbody>')
	rows := to_html('| a |\n|---|\n[ref]: not a definition\n[label](/url)', tables: true)
	assert rows.contains('<td>[ref]: not a definition</td>')
	assert rows.contains('<td><a href="/url">label</a></td>')
}

fn test_safe_mode_blocks_dangerous_link_and_image_urls() {
	blocked_links := [
		'[click](javascript:alert(1))',
		'[click](JaVaScRiPt:alert(1))',
		'[click](<  javascript:alert(1)>)',
		'[click](<\x01javascript:alert(1)>)',
		'[click](<&#x09;javascript:alert(1)>)',
		'[click](java&#x73;cript:alert(1))',
		'[click](&#106;avascript:alert(1))',
		'[click](java&#x09;script:alert(1))',
		'[click](java&#x0a;script:alert(1))',
		'[click](java&#x0d;script:alert(1))',
		'[click](vbscript:msgbox(1))',
		'[click](file:///etc/passwd)',
		'[click](data:text/html,<script>alert(1)</script>)',
		'[click](data:image/svg+xml,<svg/onload=alert(1)>)',
		'[click](data:image/svg+xml;base64,PHN2Zz4=)',
		'[click](data:image/png+xml;base64,AAAA)',
		'[click](data:image/png)',
		'[click](<data: image/png;base64,iVBORw0KGgo=>)',
		'[click]\n\n[click]: javascript:alert(1)',
	]
	for src in blocked_links {
		assert to_html(src) == '<p><a href="">click</a></p>\n', src
	}
	assert to_html('[title](javascript:alert(1) "t")') == '<p><a href="" title="t">title</a></p>\n'

	blocked_images := [
		'![](javascript:alert(1))',
		'![](vbscript:msgbox(1))',
		'![](file:///etc/passwd)',
		'![](data:text/html;base64,PHNjcmlwdD4=)',
		'![](data:image/svg+xml;base64,PHN2Zz4=)',
		'![](data:image/svg+xml,<svg>)',
		'![](data:image/pngx;base64,iVBORw0KGgo=)',
	]
	for src in blocked_images {
		assert to_html(src) == '<p><img src="" alt=""></p>\n', src
	}
	assert to_html('![ref]\n\n[ref]: data:image/svg+xml,<svg>') == '<p><img src="" alt="ref"></p>\n'

	blocked_autolinks := [
		'javascript:alert(1)',
		'JaVaScRiPt:alert(1)',
		'vbscript:msgbox(1)',
		'file:///etc/passwd',
		'data:text/html,hi',
		'data:image/svg+xml,hi',
	]
	for uri in blocked_autolinks {
		assert to_html('<${uri}>') == '<p><a href="">${uri}</a></p>\n', uri
	}
}

fn test_safe_mode_allows_safe_urls_and_raster_data_images() {
	safe_urls := [
		'https://example.com',
		'http://example.com',
		'mailto:user@example.com',
		'ftp://example.com',
		'tel:12345',
		'/foo',
		'#frag',
		'foo/bar.html',
		'./a:b',
		'java%73cript:alert(1)',
		'data:image/png;base64,iVBORw0KGgo=',
		'data:image/png,raw',
		'data:image/gif;base64,R0lGODlh',
		'data:image/jpeg;base64,/9j/',
		'data:image/webp;base64,UklGRg==',
		'data:IMAGE/PNG;base64,iVBORw0KGgo=',
	]
	for url in safe_urls {
		assert to_html('[ok](${url})') == '<p><a href="${url}">ok</a></p>\n', url
	}
	for url in [
		'data:image/png;base64,iVBORw0KGgo=',
		'data:image/gif;base64,R0lGODlh',
		'data:image/jpeg;base64,/9j/',
		'data:image/webp;base64,UklGRg==',
	] {
		assert to_html('![img](${url})') == '<p><img src="${url}" alt="img"></p>\n', url
	}
	assert to_html('<data:image/png;base64,iVBORw0KGgo=>') == '<p><a href="data:image/png;base64,iVBORw0KGgo=">data:image/png;base64,iVBORw0KGgo=</a></p>\n'
	assert to_html('<https://example.com>') == '<p><a href="https://example.com">https://example.com</a></p>\n'
	assert to_html('<user@example.com>') == '<p><a href="mailto:user@example.com">user@example.com</a></p>\n'
}

fn test_unsafe_mode_preserves_dangerous_urls_verbatim() {
	opts := Options{
		renderer_opts: RendererOptions{
			unsafe_: true
		}
	}
	assert to_html('[click](javascript:alert(1))', opts) == '<p><a href="javascript:alert(1)">click</a></p>\n'
	assert to_html('<javascript:alert(1)>', opts) == '<p><a href="javascript:alert(1)">javascript:alert(1)</a></p>\n'
	assert to_html('[click](vbscript:msgbox(1))', opts) == '<p><a href="vbscript:msgbox(1)">click</a></p>\n'
	assert to_html('[click](file:///etc/passwd)', opts) == '<p><a href="file:///etc/passwd">click</a></p>\n'
	assert to_html('[click](data:text/html,<script>alert(1)</script>)', opts) == '<p><a href="data:text/html,%3Cscript%3Ealert(1)%3C/script%3E">click</a></p>\n'
	assert to_html('![alt](data:image/svg+xml,<svg>)', opts) == '<p><img src="data:image/svg+xml,%3Csvg%3E" alt="alt"></p>\n'
}

fn test_is_dangerous_url_edge_cases() {
	assert is_dangerous_url('\x00javascript:alert(1)')
	assert is_dangerous_url('\x7fJaVaScRiPt:alert(1)')
	assert is_dangerous_url(' \t\n\rjavascript:alert(1)')
	assert is_dangerous_url('java\t\n\rscript:alert(1)')
	assert is_dangerous_url('vb\tscript:msgbox(1)')
	assert is_dangerous_url('fi\nle:///etc/passwd')
	assert is_dangerous_url('da\rta:text/html,hi')
	assert !is_dangerous_url('javascriptx:alert(1)')
	assert !is_dangerous_url('?a=javascript:alert(1)')
	assert !is_dangerous_url('#javascript:alert(1)')
	assert !is_dangerous_url('/javascript:alert(1)')
	assert !is_dangerous_url('data:image/png;charset=utf-8;base64,iVBORw0KGgo=')
}

fn test_safe_mode_checks_link_resolver_output() {
	mut r := HTMLRenderer{
		link_resolver: fn (_ string, url string) string {
			return url
		}
	}
	assert render('[x](javascript:alert(1))', mut r) == '<p><a href="">x</a></p>\n'
	assert render('![x](data:image/svg+xml,<svg>)', mut r) == '<p><img src="" alt="x"></p>\n'
}
