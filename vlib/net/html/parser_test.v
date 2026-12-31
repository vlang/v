module html

import strings

fn test_parse_empty_string() {
	mut parser := Parser{}

	parser.parse_html('')

	assert parser.tags.len == 0
}

fn test_parse_text() {
	mut parser := Parser{}
	text_content := 'test\nparse\ntext'

	parser.parse_html(text_content)

	assert parser.tags.len == 1
	assert parser.tags.first().text() == text_content
}

fn test_parse_one_tag_with_text() {
	mut parser := Parser{}
	text_content := 'tag\nwith\ntext'
	p_tag := '<p>${text_content}</p>'

	parser.parse_html(p_tag)

	assert parser.tags.first().text() == text_content
}

fn test_parse_html_reuse_starts_a_fresh_document() {
	mut parser := Parser{}
	first_input := '<div>'.repeat(6) + '</div>'.repeat(6)
	second_input := '<p>ok</p>'
	assert first_input.len == 66
	assert second_input.len == 9

	parser.parse_html(first_input)
	first_dom := parser.get_dom()
	assert first_dom.get_root().children.len == 1
	assert first_dom.source_bytes == first_input.len

	parser.parse_html(second_input)
	second_dom := parser.get_dom()
	second_root := second_dom.get_root()
	assert parser.tags.len == 2
	assert parser.tags[0].name == 'p'
	assert parser.tags[1].name == '/p'
	assert second_dom.parse_error() == none
	assert second_dom.source_bytes == second_input.len
	assert second_root.name == 'p'
	assert second_root.content == 'ok'
	assert second_root.children.len == 0
	assert second_root.str() == second_input
	assert second_dom.get_tags(name: 'div').len == 0
	assert second_dom.get_tags(name: 'p').len == 1
	mut normalized_content_bytes := i64(0)
	for tag in second_dom.all_tags {
		if tag.children.len > 0 {
			normalized_content_bytes += i64(tag.content.len)
		}
	}
	assert normalized_content_bytes <= i64(second_input.len) * html_max_content_expansion_ratio
}

fn test_parse_html_reuse_after_limit_error_resets_error_state() {
	mut parser := Parser{}
	depth := html_max_nesting_depth + 1
	parser.parse_html('<div>'.repeat(depth) + '</div>'.repeat(depth))
	assert parser.get_dom().parse_error() != none

	parser.parse_html_checked('<p>ok</p>') or { panic(err) }
	dom := parser.get_dom()
	assert dom.parse_error() == none
	assert dom.source_bytes == 9
	assert dom.get_root().name == 'p'
	assert dom.get_root().content == 'ok'
}

fn test_parse_html_reuse_preserves_custom_code_tags() {
	mut parser := Parser{}
	parser.add_code_tag('sample-code')
	first_input := '<sample-code>first <b>raw</sample-code>'
	parser.parse_html(first_input)
	first_root := parser.get_dom().get_root()
	assert first_root.content == 'first <b>raw'
	assert first_root.str() == first_input

	second_input := '<sample-code>second <i>raw</sample-code>'
	parser.parse_html(second_input)
	second_dom := parser.get_dom()
	second_root := second_dom.get_root()
	assert second_dom.parse_error() == none
	assert second_root.name == 'sample-code'
	assert second_root.children.len == 0
	assert second_root.content == 'second <i>raw'
	assert second_root.str() == second_input
	for input in ['<sample-code>&amp;</sample-code>', '<sample-code>&amp;'] {
		parser.parse_html(input)
		assert parser.get_dom().get_root().text() == '&amp;'
	}
	assert parse('<textarea>&amp;</textarea>').get_root().text() == '&'
}

fn test_split_parse() {
	mut parser := Parser{}
	parser.init()
	parser.split_parse('<!doctype htm')
	parser.split_parse('l public')
	parser.split_parse('><html><he')
	parser.split_parse('ad><t')
	parser.split_parse('itle> Hum... ')
	parser.split_parse('A Tit')
	parser.split_parse('\nle</ti')
	parser.split_parse('tle>')
	parser.split_parse('</\nhead><body>\t\t\t<h3>')
	parser.split_parse('Nice Test!</h3>')
	parser.split_parse('</bo\n\n\ndy></html>')
	parser.finalize()
	assert parser.tags.len == 11
	assert parser.tags[3].content == ' Hum... A Tit\nle'
}

fn test_giant_string() {
	mut temp_html := strings.new_builder(200)
	mut parser := Parser{}
	temp_html.write_string('<!doctype html><html><head><title>Giant String</title></head><body>')
	for counter := 0; counter < 2000; counter++ {
		temp_html.write_string("<div id='name_${counter}' class='several-${counter}'>Look at ${counter}</div>")
	}
	temp_html.write_string('</body></html>')
	parser.parse_html(temp_html.str())
	assert parser.tags.len == 4009
}

fn test_script_tag() {
	mut parser := Parser{}
	script_content := '\nvar googletag = googletag || {};\ngoogletag.cmd = googletag.cmd || [];if(3 > 5) {console.log("Quoted \'message\'");}\n'
	temp_html := '<html><body><script>${script_content}</script></body></html>'
	parser.parse_html(temp_html)
	assert parser.tags[2].content.len == script_content.len
}

fn test_parse_script_and_style_keep_their_body() {
	for sample in ['<script>var x = 1;</script>', '<style>body { color: red; }</style>'] {
		mut parser := Parser{}
		parser.parse_html(sample)
		assert parser.tags.len == 1, sample
		tag := parser.tags.first()
		assert tag.content != '', sample
		assert tag.str() == sample, tag.str()
	}
	// the normal text path is unchanged
	mut parser := Parser{}
	parser.parse_html('<textarea>keep me</textarea>')
	assert parser.tags.first().content == 'keep me'
	assert parser.tags.first().str() == '<textarea>keep me</textarea>'
}

fn test_code_body_stays_separate_from_following_text() {
	for sample in ['<div><script>let x = 1;</script>after<p>end</p></div>',
		'<div><style>p { color: red; }</style>after</div>'] {
		mut dom := parse(sample)
		root := dom.get_root()
		assert root.str() == sample
		assert root.children[0].content.ends_with('after') == false
		assert root.children[1].name == 'text'
		assert root.children[1].content == 'after'
	}
	mut parser := Parser{}
	parser.split_parse('<script>a();</script>after')
	parser.finalize()
	assert parser.tags.len == 2
	assert parser.tags[0].content == 'a();'
	assert parser.tags[1].name == 'text'
	assert parser.tags[1].content == 'after'
}

fn test_split_code_body_is_preserved() {
	mut parser := Parser{}
	parser.split_parse('<script>a\n')
	parser.split_parse('b</scr')
	parser.split_parse('ipt><style>x</style>')
	parser.finalize()
	assert parser.tags.len == 2
	assert parser.tags[0].content == 'a\nb'
	assert parser.tags[1].content == 'x'
}

fn test_unterminated_code_body_is_preserved_at_eof() {
	for name in ['script', 'style'] {
		mut parser := Parser{}
		parser.parse_html('<${name}>raw <text>\nkept')
		assert parser.tags.len == 1
		assert parser.tags[0].content == 'raw <text>\nkept'
	}
	mut streaming := Parser{}
	streaming.split_parse('<script>first')
	streaming.split_parse(' second')
	dom := streaming.get_dom()
	assert dom.get_root().name == 'script'
	assert dom.get_root().content == 'first second'
}

fn test_parse_quoted_attribute_adds_no_empty_key() {
	// a quoted attribute must not leave an empty-key attribute behind, which
	// also corrupted str() round-trips with a stray space.
	// See https://github.com/vlang/v/issues/30139
	dom := parse('<div><span class="a b">x</span></div>')
	span := dom.get_tags(name: 'span')[0]
	assert span.attributes == {
		'class': 'a b'
	}
	assert span.str() == '<span class="a b">x</span>'
}

fn test_parse_unquoted_attribute_values() {
	// unquoted values belong to the preceding `name=`, they are not
	// attributes of their own.
	// See https://github.com/vlang/v/issues/30139
	dom := parse('<div><input type=text name=q></div>')
	input := dom.get_tags(name: 'input')[0]
	assert input.attributes == {
		'type': 'text'
		'name': 'q'
	}
}

fn test_parse_tag_split_across_lines() {
	// a newline inside a tag separates like a space: without this the tag
	// name glues to the first attribute (`divclass`).
	// See https://github.com/vlang/v/issues/30423
	dom := parse('<div>\n<span\nclass="x">t</span>\n</div>')
	span := dom.get_tags(name: 'span')[0]
	assert span.attributes['class'] == 'x'
	assert span.text() == 't'
}

fn test_parse_newline_before_quoted_attribute_value() {
	dom := parse('<span class=\n"x" id="y">t</span>')
	span := dom.get_tags(name: 'span')[0]
	assert span.attributes['class'] == 'x'
	assert span.attributes['id'] == 'y'
	assert span.text() == 't'
	assert '' !in span.attributes
}

fn test_parse_repeated_newlines_inside_tag() {
	dom := parse('<span\n\nclass="x"\n\nid="y">t</span>')
	span := dom.get_tags(name: 'span')[0]
	assert span.attributes['class'] == 'x'
	assert span.attributes['id'] == 'y'
	assert '' !in span.attributes
}

fn test_parse_trailing_text_after_last_tag() {
	// text after the last tag must survive parsing instead of being
	// dropped: it becomes a text node following the tags.
	// See https://github.com/vlang/v/issues/30161
	mut dom := parse('<p>a</p>trailing')
	mut found := false
	for t in dom.get_tags() {
		if t.name == 'text' && t.text_content == 'trailing' {
			found = true
		}
	}
	assert found, 'trailing text was dropped'
}

fn test_parse_unclosed_tag_keeps_text() {
	// text inside an element that is never closed belongs to it.
	// See https://github.com/vlang/v/issues/30161
	mut dom := parse('<div><p>unclosed')
	mut p := dom.get_tags(name: 'p')[0]
	assert p.text_content == 'unclosed'
}

fn test_parse_trailing_text_belongs_to_the_surrounding_element() {
	dom := parse('<div><p>a</p>trailing')
	p := dom.get_tags(name: 'p')[0]
	assert p.text() == 'a'
	assert p.children.len == 0
	texts := dom.get_tags(name: 'text')
	assert texts.len == 1
	assert texts[0].text() == 'trailing'
	assert texts[0].parent.name == 'div'
	assert dom.get_root().text() == 'atrailing'
}

fn test_parse_unquoted_values_preserve_case_and_class_lookup() {
	dom := parse('<div><span CLASS = Hero ID=Mixed\nDATA-X = A=B checked>t</span></div>')
	span := dom.get_tags(name: 'span')[0]
	assert span.attributes == {
		'class':   'Hero'
		'id':      'Mixed'
		'data-x':  'A=B'
		'checked': ''
	}
	assert dom.get_tags_by_class_name('Hero')[0].attributes['id'] == 'Mixed'
}

fn test_parse_unquoted_values_separated_by_html_whitespace() {
	for separator in [' ', '\t', '\n', '\r', '\f'] {
		dom := parse('<div><input value=Mixed${separator}name=Q></div>')
		input := dom.get_tags(name: 'input')[0]
		assert input.attributes['value'] == 'Mixed'
		assert input.attributes['name'] == 'Q'
		assert '' !in input.attributes
	}
}

struct CommentTextCase {
	input    string
	expected string
}

fn test_text_after_comments() {
	cases := [
		CommentTextCase{'<div><p><!--[-->hello<!--]--></p></div>', 'hello'},
		CommentTextCase{'<div><p>a<!--[-->hello<!--]-->b</p></div>', 'ahellob'},
		CommentTextCase{'<div><!-- a comment -->text</div>', 'text'},
		CommentTextCase{'<div><p>x</p><!--[-->text<!--]--></div>', 'xtext'},
		CommentTextCase{'<div><p>a<!--\ncomment\n-->b</p></div>', 'ab'},
		CommentTextCase{'<div>a<!-- one -->b<!-- two -->c<span>d</span>e<!-- three -->f</div>', 'abcdef'},
		CommentTextCase{'<!-- before root --><div>text<!-- after text --></div>', 'text'},
		CommentTextCase{'<div><!-- one --><!-- two --><span>text</span><!-- three --></div>', 'text'},
	]
	for c in cases {
		doc := parse(c.input)
		assert doc.get_root().text() == c.expected, c.input
	}
}

fn test_comment_text_keeps_nested_markup() {
	doc := parse('<div>a<!-- marker -->b<span>c<!-- marker -->d</span>e<!-- marker -->f</div>')
	root := doc.get_root()
	assert root.text() == 'abcdef'
	assert root.content == 'ab<span>cd</span>ef'
	span := root.get_tag('span') or { panic('missing span') }
	assert span.text() == 'cd'
	assert span.content == 'cd'
	assert doc.get_tags(name: 'span').len == 1
}

fn test_empty_comments_do_not_create_text_nodes() {
	doc := parse('<!-- --><div><!-- --><span>text</span><!-- --></div>')
	assert doc.get_root().name == 'div'
	assert doc.get_root().text() == 'text'
	assert doc.get_tags(name: 'text').len == 0
}

fn test_comments_preserve_empty_element_named_text() {
	doc := parse('<div><text></text><!-- marker -->hello</div>')
	root := doc.get_root()
	assert root.text() == 'hello'
	assert root.children.len == 2
	assert root.children[0].name == 'text'
	assert root.children[0].content == ''
}

fn test_comment_text_split_at_each_byte() {
	input := '<div>a<!--[-->hello<!--]-->b<span>c<!--\ncomment\n-->d</span>e</div>'
	for boundary in 1 .. input.len {
		mut parser := Parser{}
		parser.split_parse(input[..boundary])
		parser.split_parse(input[boundary..])
		parser.finalize()
		doc := parser.get_dom()
		assert doc.get_root().text() == 'ahellobcde', 'boundary ${boundary}'
	}
	mut parser := Parser{}
	for byte in input.bytes() {
		parser.split_parse(byte.ascii_str())
	}
	parser.finalize()
	doc := parser.get_dom()
	assert doc.get_root().text() == 'ahellobcde'
}

fn test_comment_followed_by_text_at_end_of_input() {
	for input in ['<!-- comment -->text', '<!-- one --><!-- two -->text'] {
		doc := parse(input)
		assert doc.get_root().text() == 'text'
	}
}

fn test_comment_syntax_inside_script_remains_content() {
	script := 'const marker = "<!-- marker -->";'
	doc := parse('<div><script>${script}</script><!-- marker -->text</div>')
	root := doc.get_root()
	script_tag := root.get_tag('script') or { panic('missing script') }
	assert script_tag.content == script
	assert root.text() == script + 'text'
}

fn test_tree_growth_keeps_parent_and_child_indices() {
	mut tree := BTree{}
	assert tree.add_children(Tag{ name: 'root' }) == 0
	assert tree.add_children(Tag{ name: 'first' }) == 1
	tree.move_pointer(1)
	assert tree.add_children(Tag{ name: 'leaf' }) == 2
	tree.move_pointer(0)
	assert tree.add_children(Tag{ name: 'second' }) == 3
	assert tree.get_children() == [1, 3]
	tree.move_pointer(1)
	assert tree.get_children() == [2]
	assert tree.get_parent() == 0
	tree.move_pointer(2)
	assert tree.get_parent() == 1
	assert tree.get_stored().name == 'leaf'
	tree.move_pointer(3)
	assert tree.get_parent() == 0
}

fn allocation_growth_bytes(fragment string, count int) uint {
	page := fragment.repeat(count)
	before := gc_heap_usage().total_bytes
	doc := parse(page)
	allocated := gc_heap_usage().total_bytes - before
	assert doc.get_tags(name: 'div').len == count
	return allocated
}

fn test_parse_allocations_grow_with_input_size() {
	$if gcboehm ? {
		_ = parse('<div>text</div>')
		for fragment in ['<div>text</div>', '<div><span>t</span></div>', '<div><span>t</span>'] {
			small := allocation_growth_bytes(fragment, 256)
			large := allocation_growth_bytes(fragment, 1024)
			assert small > 0
			// Four times the input may grow backing capacities, but must not copy
			// the complete parent/child tables on every inserted node.
			assert large < small * 6, '${fragment}: ${small} -> ${large} allocated bytes'
		}
	}
}

fn generate_temp_html() string {
	mut temp_html := strings.new_builder(200)
	temp_html.write_string('<!doctype html><html><head><title>Giant String</title></head><body>')
	for counter := 0; counter < 4; counter++ {
		temp_html.write_string("<div id='name_${counter}' ")
		temp_html.write_string("class='several-${counter}'>Look at ${counter}</div>")
	}
	temp_html.write_string('</body></html>')
	return temp_html.str()
}

fn test_search_by_tag_type() {
	dom := parse(generate_temp_html())
	assert dom.get_tags(name: 'div').len == 4
	assert dom.get_tags(name: 'head').len == 1
	assert dom.get_tags(name: 'body').len == 1
}

fn test_search_by_attribute_value() {
	mut dom := parse(generate_temp_html())
	// println(temp_html)
	print('Amount ')
	println(dom.get_tags_by_attribute_value('id', 'name_0'))
	assert dom.get_tags_by_attribute_value('id', 'name_0').len == 1
}

fn test_access_parent() {
	mut dom := parse(generate_temp_html())
	div_tags := dom.get_tags(name: 'div')
	parent := div_tags[0].parent
	assert unsafe { parent != 0 }
	for div_tag in div_tags {
		assert div_tag.parent == parent
	}
}

fn test_search_by_attributes() {
	dom := parse(generate_temp_html())
	assert dom.get_tags_by_attribute('id').len == 4
}

fn test_tags_used() {
	dom := parse(generate_temp_html())
	assert dom.get_root().name == 'html'
	assert dom.get_tags().map(it.name) == ['html', 'head', 'title', 'body', 'div', 'div', 'div',
		'div']
}

fn test_access_tag_fields() {
	dom := parse(generate_temp_html())
	id_tags := dom.get_tags_by_attribute('id')
	assert id_tags[0].name == 'div'
	assert id_tags[1].attributes['class'] == 'several-1'
}

fn generate_temp_html_with_classes() string {
	mut temp_html := strings.new_builder(400)
	temp_html.write_string('<!doctype html><html><head><title>Giant String</title></head><body>')
	temp_html.write_string("<div class='single'>Single</div>")
	for counter := 0; counter < 4; counter++ {
		temp_html.write_string("<div id='name_${counter}' ")
		temp_html.write_string("class='common'>Common No. ${counter}</div>")
	}
	temp_html.write_string("<div class='complex-0 complex-1 complex-2'>Complex</div>")
	temp_html.write_string("<div class='complex-0 complex-2'>Partial</div>")
	temp_html.write_string('</body></html>')
	return temp_html.str()
}

fn test_search_by_class() {
	dom := parse(generate_temp_html_with_classes())
	single_class_tags := dom.get_tags_by_class_name('single')
	common_class_tags := dom.get_tags_by_class_name('common')
	complex_class_tags := dom.get_tags_by_class_name('complex-0', 'complex-1', 'complex-2')
	partial_class_tags := dom.get_tags_by_class_name('complex-0', 'complex-2')
	shuffled_class_tags := dom.get_tags_by_class_name('complex-2', 'complex-0', 'complex-1')
	assert single_class_tags.len == 1
	assert common_class_tags.len == 4
	assert complex_class_tags.len == 1
	assert complex_class_tags[0].attributes['class'] == 'complex-0 complex-1 complex-2'
	assert partial_class_tags.len == 2
	assert shuffled_class_tags.len == 1
	assert shuffled_class_tags[0].attributes['class'] == 'complex-0 complex-1 complex-2'
}

fn test_unmatched_close_tag_is_ignored() {
	content := '<!doctype html><html><body><div><a href="#">x</a></a></div><article class="news-post">hello</article></body></html>'
	mut dom := parse(content)
	by_attr := dom.get_tags_by_attribute_value('class', 'news-post')
	by_class := dom.get_tags_by_class_name('news-post')
	assert by_attr.len == 1
	assert by_class.len == 1
	assert by_class[0].name == 'article'
}

fn test_document_root_is_indexed() {
	mut dom := parse('<div id="a" class="x">hi</div>')
	assert dom.get_tags().len == 1
	assert dom.get_tags(name: 'div').len == 1
	assert dom.get_tags_by_attribute('id').len == 1
	assert dom.get_tags_by_attribute_value('id', 'a').len == 1
	assert dom.get_tags_by_class_name('x').len == 1
}

fn test_document_root_matches_its_own_classes() {
	mut dom := parse('<div class="x"><p class="y">hi</p></div>')
	assert dom.get_tags_by_class_name('x').len == 1
	assert dom.get_tags_by_class_name('y').len == 1
	assert dom.get_tags_by_attribute('class').len == 2
}

fn test_document_class_search_handles_empty_and_multiple_names() {
	empty := parse('')
	assert empty.get_tags_by_class_name('x').len == 0
	mut dom := parse('<div class="x y"><p class="x">hi</p><span class="x y"></span></div>')
	assert dom.get_tags_by_class_name().len == 0
	matches := dom.get_tags_by_class_name('x', 'y')
	assert matches.len == 2
	assert matches[0].name == 'div'
	assert matches[1].name == 'span'
	assert dom.get_tags_by_class_name('x').len == 3
	assert dom.get_tags(name: 'div')[0] == dom.get_root()
}

fn test_attribute_value_indexes_keep_first_seen_order() {
	mut dom := parse('<html><body><div id="same"></div><p id="other"></p><span id="same"></span><i id=""></i><b id></b></body></html>')
	same := dom.get_tags_by_attribute_value('id', 'same')
	empty := dom.get_tags_by_attribute_value('id', '')
	assert same.len == 2
	assert same[0].name == 'div'
	assert same[1].name == 'span'
	assert empty.len == 2
	assert empty[0].name == 'i'
	assert empty[1].name == 'b'
}

fn test_unknown_attribute_value_queries_do_not_grow_indexes() {
	mut dom := parse('<div id="known"></div>')
	id_indexes := dom.attribute_value_indexes['id'] or { panic('id index was not built') }
	assert id_indexes.len() == 1
	for index in 0 .. 100 {
		assert dom.get_tags_by_attribute_value('id', 'missing_${index}').len == 0
	}
	assert id_indexes.len() == 1
	assert dom.get_tags_by_attribute_value('missing', 'value').len == 0
	assert 'missing' !in dom.attribute_value_indexes
}

fn test_many_distinct_attribute_values_remain_searchable() {
	mut temp_html := strings.new_builder(200_000)
	temp_html.write_string('<div>')
	for index in 0 .. 4096 {
		temp_html.write_string('<span id="value_')
		temp_html.write_u_decimal(u64(index))
		temp_html.write_string('"></span>')
	}
	temp_html.write_string('</div>')
	mut dom := parse(temp_html.str())
	assert dom.get_tags_by_attribute('id').len == 4096
	assert dom.get_tags_by_attribute_value('id', 'value_0').len == 1
	assert dom.get_tags_by_attribute_value('id', 'value_4095').len == 1
}

fn test_synthetic_text_nodes_cannot_become_dom_containers() {
	mut dom := DocumentObjectModel{
		source_bytes: 1024
	}
	dom.close_tags['/text'] = true
	mut tags := [&Tag{
		name: 'root'
	}]
	for _ in 0 .. 300 {
		tags << &Tag{
			name:         'text'
			content:      'x'
			is_text_node: true
		}
	}
	dom.construct(tags)
	assert dom.parse_error() == none
	assert dom.get_root().children.len == 300
	assert dom.get_root().content == 'x'.repeat(300)
}

fn test_normalized_tag_names_and_first_attributes() {
	doc := parse('<body><DIV/><br/><p a="1" A=2 class = "x" CLASS = "y" checked checked="no">v</p></body>')
	assert doc.get_tags(name: 'DIV').len == 1
	assert doc.get_tags(name: 'br').len == 1
	assert !doc.get_root().str().contains('<div//>')
	p := doc.get_tags(name: 'P')[0]
	assert p.attributes['a'] == '1'
	assert p.attributes['class'] == 'x'
	assert p.attributes['checked'] == ''
	assert doc.get_tags_by_class_name('y').len == 0
}

fn test_closed_code_tags_preserve_following_siblings() ! {
	doc := parse('<body><script/><style/><BR/><p>after</p></body>')
	root := doc.get_root()
	assert root.get_tags('BR/').len == 1
	assert root.get_tag('P')?.text() == 'after'
}

fn test_fragment_root_and_sibling_elements() {
	doc := parse('<?xml version="1.0"?><!doctype html></p><p>1</p><p class="x"><b>2</b></p><p>3</p>')
	assert doc.get_root().name == 'p'
	assert doc.get_root().str() == '<p>1</p>'
	assert doc.get_tags(name: 'p').map(it.text()) == ['1', '2', '3']
	assert doc.get_tags_by_class_name('x')[0].content == '<b>2</b>'
	assert doc.get_tags().map(it.name) == ['p', 'p', 'b', 'p']
}

fn test_implicit_table_cell_and_row_closures() {
	doc := parse('<body><table><tr><td>1<td>2<tr><td>3</table></body>')
	assert doc.get_tags(name: 'tr').map(it.text()) == ['12', '3']
	assert doc.get_tags(name: 'td').map(it.text()) == ['1', '2', '3']
}

fn test_text_after_processing_instruction() {
	doc := parse('<p>one<?pi?>two</p>')
	assert doc.get_root().text() == 'onetwo'
}

fn test_leading_text_after_processing_instruction() {
	assert parse('<?pi?>hello').get_root().text() == 'hello'
	assert parse('<?pi?>  <html></html>').get_root().name == 'html'
}

fn test_html_text_boundaries() {
	input := '<body>a < b <i>c</i> <b>2</b><!-- x --!>y</body>'
	for boundary in 0 .. input.len + 1 {
		mut parser := Parser{}
		parser.split_parse(input[..boundary])
		parser.split_parse(input[boundary..])
		root := parser.get_dom().get_root()
		assert root.text() == 'a < b c 2y', boundary.str()
		assert root.str() == '<body>a < b <i>c</i> <b>2</b>y</body>'
	}
	assert parse('<p>x<').get_root().text() == 'x<'
}

fn test_html_text_only_elements() {
	for name in ['textarea', 'title', 'script', 'style'] {
		input := '<body><${name}><b>x</b></${name.to_upper()} \t><i>end</i></body>'
		mut parser := Parser{}
		for ch in input {
			parser.split_parse(ch.ascii_str())
		}
		doc := parser.get_dom()
		assert doc.get_tags(name: 'b').len == 0
		assert doc.get_tags(name: name)[0].content == '<b>x</b>'
		assert doc.get_tags(name: 'i')[0].text() == 'end'
	}
}

fn test_title_requires_a_matching_end_tag() {
	doc := parse('<title> Hum... A Tit\nle</ti\ntle><b>x</b></title>')
	assert doc.get_root().text() == ' Hum... A Tit\nle</ti\ntle><b>x</b>'
	assert doc.get_tags(name: 'b').len == 0
}

fn test_plain_text_stream_ending_in_less_than() {
	for input in ['x<', 'x< y', 'x<<'] {
		for boundary in 0 .. input.len + 1 {
			mut parser := Parser{}
			parser.split_parse(input[..boundary])
			parser.split_parse(input[boundary..])
			assert parser.get_dom().get_root().text() == input
		}
	}
}

fn test_cdata_across_chunks() {
	input := '<svg>a<![CDATA[x>y<g>]]>b<![CDATA[]]><path/></svg>'
	for boundary in 1 .. input.len {
		mut parser := Parser{}
		parser.split_parse(input[..boundary])
		parser.split_parse(input[boundary..])
		parser.finalize()
		doc := parser.get_dom()
		assert doc.get_tags().filter(!it.is_synthetic_text()).map(it.name) == ['svg', 'path']
		assert doc.get_root().text() == 'ax>y<g>b', 'boundary ${boundary}'
	}
	svg := parse('<svg><![CDATA[x>y]]></svg>')
	assert svg.get_tags().map(it.name) == ['svg']
	assert svg.get_root().text() == 'x>y'
	assert parse('<svg><[CDATA[x>y]]></svg>').get_root().text() == '<[CDATA[x>y]]>'
	assert parse('<script><![CDATA[x>y]]></script>').get_root().text() == '<![CDATA[x>y]]>'
}

fn test_cdata_serialization_preserves_markup_as_text() {
	for input in ['<svg><![CDATA[<g/>]]></svg>', '<svg>a<![CDATA[<g/>]]>b</svg>'] {
		root := parse(input).get_root()
		assert root.str() == input
		again := parse(root.str())
		assert again.get_tags(name: 'g').len == 0
		assert again.get_root().text() == root.text()
	}
}

fn test_void_elements_do_not_consume_following_text() {
	mut parser := Parser{}
	parser.parse_html('<body><p>a<br>b</p><img src="x"> hi <b>y</b></body>')
	dom := parser.get_dom()
	p := dom.get_tags(name: 'p')[0]
	assert p.text() == 'a\nb'
	assert dom.get_root().str() == '<body><p>a<br>b</p><img src="x"> hi <b>y</b></body>'
	images := dom.get_tags(name: 'img')
	assert images.len == 1
	assert images[0].children.len == 0
}

fn test_void_element_followed_by_text_at_eof() {
	for name in ['area', 'base', 'br', 'col', 'embed', 'hr', 'img', 'input', 'link', 'meta', 'param',
		'source', 'track', 'wbr'] {
		mut parser := Parser{}
		parser.split_parse('<body><${name}>')
		parser.split_parse('tail')
		root := parser.get_dom().get_root()
		assert root.str() == '<body><${name}>tail</body>'
		assert root.children.len == 2
		assert root.children[0].content == ''
		assert root.children[1].text() == 'tail'
	}
}

fn test_text_decodes_character_references() {
	doc := parse('<body><p>1 &lt; 2 &amp; 3 &#65; &copy;</p></body>')
	p := doc.get_tags(name: 'p')[0]
	assert p.text() == '1 < 2 & 3 A ©'
	// Serialization keeps the original source markup.
	assert p.str() == '<p>1 &lt; 2 &amp; 3 &#65; &copy;</p>'
	// Raw text elements do not interpret character references.
	assert parse('<script>1 &lt; 2</script>').get_tags(name: 'script')[0].text() == '1 &lt; 2'
}

fn test_attribute_values_decode_character_references() {
	doc := parse('<body><a href="/?a=1&amp;b=2" title="&lt;b&gt;&#39;" data-x=1&amp;2>x</a></body>')
	a := doc.get_tags(name: 'a')[0]
	assert a.attributes['href'] == '/?a=1&b=2'
	assert a.attributes['title'] == "<b>'"
	assert a.attributes['data-x'] == '1&2'
	// Serialization escapes the decoded values again.
	assert a.str().contains('href="/?a=1&amp;b=2"')
}

fn test_reference_decoding_preserves_cdata_and_decodes_once() {
	assert parse('<body><![CDATA[&amp;]]>&amp;</body>').get_root().text() == '&amp;&'
	assert parse('<p>&amp;lt;</p>').get_root().text() == '&lt;'
	assert parse('<style>&lt;</style>').get_root().text() == '&lt;'
	a := parse('<a class="a&#32;b" CLASS="c" title="&quot;&amp;">x</a>').get_root()
	assert a.attributes['class'] == 'a b'
	assert a.attributes['title'] == '"&'
	assert parse(a.str()).get_root().attributes == a.attributes
	assert tag_open_size(a) == a.str().len - '</a>x'.len
}

fn test_code_end_tag_edge_cases() {
	for close_tag in ['</script>', '</SCRIPT>', '</ScRiPt>', '</script \t\n\r\f>'] {
		body := 'const f = x => x > 1 ? x : 0; const s = "héllo 🌍 > 世界";'
		doc := parse('<div><script>${body}${close_tag}<p>after</p></div>')
		script := doc.get_tags(name: 'script')[0]
		assert script.content == body, close_tag
		assert doc.get_tags(name: 'p')[0].text() == 'after', close_tag
	}
	for body in ['', '>', '/>', '</scri>', '</scrip>', '<script>x', 'a</scriptx>b', 'a</sc\xc3\x80pt>b',
		'a</script\v>b'] {
		doc := parse('<script>${body}</script>')
		script := doc.get_tags(name: 'script')[0]
		assert script.content == body, body
		assert script.closed, body
	}
	unclosed_gt := parse('<script>>')
	assert unclosed_gt.get_tags(name: 'script')[0].content == '>'
	assert !unclosed_gt.get_tags(name: 'script')[0].closed
	unclosed := parse('<script>a => b; c > d</scrip>')
	assert unclosed.get_tags(name: 'script')[0].content == 'a => b; c > d</scrip>'
	assert !unclosed.get_tags(name: 'script')[0].closed
	for name in ['style', 'title', 'textarea'] {
		doc := parse('<div><${name}>a > b</${name.to_upper()} \t><p>after</p></div>')
		tag := doc.get_tags(name: name)[0]
		assert tag.content == 'a > b'
		assert tag.closed == (name == 'style')
		assert doc.get_tags(name: 'p')[0].text() == 'after'
	}
	mut custom := Parser{}
	custom.add_code_tag('café')
	custom.parse_html('<div><café>a>b</CAFÉ><p>ok</p></div>')
	custom_dom := custom.get_dom()
	assert custom_dom.get_tags(name: 'café')[0].content == 'a>b'
	assert custom_dom.get_tags(name: 'p')[0].text() == 'ok'
	mut chunked := Parser{}
	input := '<script>a=>b;</SCRIPT \t><p>end</p>'
	for boundary in 1 .. input.len {
		chunked = Parser{}
		chunked.split_parse(input[..boundary])
		chunked.split_parse(input[boundary..])
		dom := chunked.get_dom()
		assert dom.get_tags(name: 'script')[0].content == 'a=>b;', boundary.str()
		assert dom.get_tags(name: 'p')[0].text() == 'end', boundary.str()
	}
}

fn script_allocation_growth_bytes(count int) uint {
	page := '<script>' + 'a=>b;'.repeat(count) + '</script>'
	before := gc_heap_usage().total_bytes
	doc := parse(page)
	allocated := gc_heap_usage().total_bytes - before
	assert doc.get_tags(name: 'script')[0].content.len == count * 5
	return allocated
}

fn test_script_with_many_gt_chars_does_not_copy_quadratically() {
	body := 'a=>b;'.repeat(40_000)
	doc := parse('<script>${body}</script>')
	assert doc.get_tags(name: 'script')[0].content == body
	$if gcboehm ? {
		_ = parse('<script>a=>b;</script>')
		small := script_allocation_growth_bytes(256)
		large := script_allocation_growth_bytes(2048)
		assert small > 0
		assert large < small * 16, '${small} -> ${large} allocated bytes'
	}
}
