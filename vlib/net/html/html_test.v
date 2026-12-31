module html

import os
import strings

fn nested_element_markup(name string, depth int, content string) string {
	mut markup := strings.new_builder(depth * (name.len * 2 + 5) + content.len)
	for _ in 0 .. depth {
		markup.write_string('<${name}>')
	}
	markup.write_string(content)
	for _ in 0 .. depth {
		markup.write_string('</${name}>')
	}
	return markup.str()
}

fn nested_markup(depth int, content string) string {
	return nested_element_markup('x', depth, content)
}

fn test_parse() {
	doc := parse('<html><body><h1 class="title">Hello world!</h1></body></html>')
	tags := doc.get_tags(name: 'h1')
	assert tags.len == 1
	h1_tag := tags[0] // <h1>Hello world!</h1>
	assert h1_tag.name == 'h1'
	assert h1_tag.content == 'Hello world!'
	assert h1_tag.attributes.len == 1
	assert h1_tag.str() == '<h1 class="title">Hello world!</h1>'
}

fn test_parse_inline_tags() {
	doc := parse('<html><body><p>before <span>in between</span> after</p></body></html>')
	tags := doc.get_tags(name: 'span')
	assert tags.len == 1

	span_tag := tags[0]
	assert span_tag.str() == '<span>in between</span>'

	p_tags := doc.get_tags(name: 'p')
	assert p_tags.len == 1

	p_tag := p_tags[0]
	assert p_tag.content == 'before <span>in between</span> after'
	assert p_tag.str() == '<p>before <span>in between</span> after</p>'

	assert p_tag.text() == 'before in between after'
}

fn test_parse_content_with_nested_tags() {
	doc := parse('<tr id="line"><td><a href="#">wom<nobr>All</a></td></tr>')
	td_tag := doc.get_tags(name: 'td')[0]
	a_tag := td_tag.get_tags('a')[0]
	assert td_tag.content == '<a href="#">wom<nobr>All</nobr></a>'
	assert a_tag.content == 'wom<nobr>All</nobr>'
	assert td_tag.text() == 'womAll'
}

fn test_synthetic_text_and_real_text_elements_keep_distinct_semantics() {
	synthetic := parse('plain text')
	assert synthetic.get_root().name == 'text'
	assert synthetic.get_root().text() == 'plain text'
	assert synthetic.get_root().str() == 'plain text'

	actual_markup := nested_element_markup('text', 256, 'body')
	actual := parse_checked(actual_markup) or { panic(err) }
	assert actual.get_root().str() == actual_markup
	assert actual.get_root().text() == 'body'
	too_deep_text := nested_element_markup('text', 257, '')
	if _ := parse_checked(too_deep_text) {
		assert false, 'actual text elements must count toward the nesting limit'
	} else {
		assert err.msg().contains('nesting')
	}
}

fn test_parser_text_nodes_do_not_become_containers_when_text_closes_exist() {
	markup := '<div>' + '<span>x</span>tail'.repeat(300) + '</text></div>'
	dom := parse_checked(markup) or {
		panic(err)
	}
	root := dom.get_root()
	text_nodes := root.get_tags('text')
	assert root.children.len == 600
	assert text_nodes.len == 300
	assert root.get_tags('span').len == 300
	for text_node in text_nodes {
		assert text_node.is_text_node
		assert text_node.children.len == 0
		assert text_node.parent == root
	}
}

fn test_parse_nesting_limit_and_atomic_fallbacks() {
	valid := parse_checked(nested_markup(256, '')) or { panic(err) }
	assert valid.get_tags().len == 256
	assert valid.parse_error() == none
	doctype_valid := parse_checked('<!doctype html>' + nested_markup(256, '')) or { panic(err) }
	assert doctype_valid.get_tags(name: 'x').len == 256

	too_deep := nested_markup(257, '')
	if _ := parse_checked(too_deep) {
		assert false, 'parse_checked must reject depth 257'
	} else {
		assert err.msg().contains('nesting')
	}
	legacy := parse(too_deep)
	assert legacy.parse_error() != none
	assert legacy.get_tags().len == 0
	assert legacy.get_root().name == ''

	mut checked_parser := Parser{}
	if _ := checked_parser.parse_html_checked(too_deep) {
		assert false, 'parse_html_checked must reject depth 257'
	} else {
		assert err.msg().contains('nesting')
	}
	assert checked_parser.get_dom().get_tags().len == 0

	mut legacy_parser := Parser{}
	legacy_parser.parse_html(too_deep)
	legacy_parser_dom := legacy_parser.get_dom()
	assert legacy_parser_dom.parse_error() != none
	assert legacy_parser_dom.get_tags().len == 0

	mut split_parser := Parser{}
	split_parser.split_parse(too_deep)
	split_dom := split_parser.get_dom()
	assert split_dom.parse_error() != none
	assert split_dom.get_tags().len == 0

	mut siblings := strings.new_builder(20_000)
	siblings.write_string('<div>')
	for _ in 0 .. 1024 {
		siblings.write_string('<span></span>')
	}
	siblings.write_string('</div>')
	sibling_dom := parse_checked(siblings.str()) or { panic(err) }
	assert sibling_dom.parse_error() == none
	assert sibling_dom.get_tags(name: 'span').len == 1024

	wide_tag_count := 32_768
	tags_per_block := 256
	block := '<i></i>'.repeat(tags_per_block)
	mut parts := []string{len: wide_tag_count / tags_per_block + 2, init: block}
	parts[0] = '<div>'
	parts[parts.len - 1] = '</div>'
	wide := parse_checked(parts.join('')) or { panic(err) }
	assert wide.get_root().content.len == '<i></i>'.len * wide_tag_count
	assert wide.get_tags(name: 'i').len == wide_tag_count

	code_body := nested_markup(257, '')
	for name in ['script', 'style'] {
		raw_dom := parse_checked('<${name}>${code_body}</${name}>') or { panic(err) }
		assert raw_dom.parse_error() == none
		assert raw_dom.get_root().name == name
	}
}

fn test_parse_normalized_content_budget_preflights_expansion() {
	nested_payload := strings.repeat(`x`, 512 * 1024)
	large_nested := nested_markup(256, nested_payload)
	assert large_nested.len < 1024 * 1024
	if _ := parse_checked(large_nested) {
		assert false, 'nested content expansion must be rejected'
	} else {
		assert err.msg().contains('normalized content')
	}
	large_text_nested := nested_element_markup('text', 256, nested_payload)
	if _ := parse_checked(large_text_nested) {
		assert false, 'nested text elements must be included in the content budget'
	} else {
		assert err.msg().contains('normalized content')
	}
	legacy := parse(large_nested)
	assert legacy.parse_error() != none
	assert legacy.get_tags().len == 0

	flat_payload := strings.repeat(`x`, 1024 * 1024)
	flat := parse_checked('<div>${flat_payload}</div>') or { panic(err) }
	assert flat.parse_error() == none
	assert flat.get_root().content.len == flat_payload.len
}

fn test_parse_file_checked_and_legacy_error_are_visible() {
	path := os.join_path(os.temp_dir(), 'html_depth_limit_${os.getpid()}.html')
	os.write_file(path, nested_markup(257, '')) or { panic(err) }
	if _ := parse_file_checked(path) {
		assert false, 'parse_file_checked must reject depth 257'
	} else {
		assert err.msg().contains('nesting')
	}
	legacy := parse_file(path)
	assert legacy.parse_error() != none
	assert legacy.get_tags().len == 0
	os.rm(path) or {}
}

const tag_document = '<!doctype html>
<html>
<head></head>
<body>
  <div id="1st">
    <div class="foo bar"></div>
  </div>
  <div id="2nd">
    <div class="foo">
      <a href="https://vlang.io/">V</a>
    </div>
    <div class="bar"></div>
    <a href="https://modules.vlang.io/">vlib</a>
    <div class="bar">
      <div class="bar">
        <p>
        <div>modules</div>
        </p>
        <a href="https://vpm.vlang.io/">vpm</a>
      </div>
    </div>
  </div>
  <div id="3rd"></div>
</body>
</html>'

fn test_search_tag_by_type() {
	mut dom := parse(tag_document)
	tag := dom.get_tags(name: 'body')[0]
	assert tag.get_tag('div')?.attributes['id'] == '1st'
	assert tag.get_tag_by_attribute('href')?.content == 'V'
	assert tag.get_tag_by_attribute_value('id', '3rd')?.str() == '<div id="3rd"></div>'
	assert tag.get_tag_by_class_name('foo')?.attributes['class'] == 'foo bar'
}

fn test_search_tags_by_type() {
	mut dom := parse(tag_document)
	tag := dom.get_tags_by_attribute_value('id', '2nd')[0]
	assert tag.get_tags('div').len == 5
	assert tag.get_tags_by_attribute('href')[2].content == 'vpm'
	assert tag.get_tags_by_attribute_value('class', 'bar').len == 3
	assert tag.get_tags_by_class_name('bar').len == 3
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
	mut dom := parse(generate_temp_html_with_classes())
	tag := dom.get_tags(name: 'body')[0]
	single_class_tags := tag.get_tags_by_class_name('single')
	common_class_tags := tag.get_tags_by_class_name('common')
	complex_class_tags := tag.get_tags_by_class_name('complex-0', 'complex-1', 'complex-2')
	partial_class_tags := tag.get_tags_by_class_name('complex-0', 'complex-2')
	shuffled_class_tags := tag.get_tags_by_class_name('complex-2', 'complex-0', 'complex-1')
	assert single_class_tags.len == 1
	assert common_class_tags.len == 4
	assert complex_class_tags.len == 1
	assert complex_class_tags[0].attributes['class'] == 'complex-0 complex-1 complex-2'
	assert partial_class_tags.len == 2
	assert shuffled_class_tags.len == 1
	assert shuffled_class_tags[0].attributes['class'] == 'complex-0 complex-1 complex-2'
}

fn test_search_by_no_class_name() {
	mut dom := parse(generate_temp_html_with_classes())
	tag := dom.get_tags(name: 'body')[0]
	// no class name means no match, not "every tag"
	assert tag.get_tag_by_class_name() == none
	assert tag.get_tags_by_class_name().len == 0
}

fn test_text_returns_newline_only_for_br() {
	// text() must map exactly the line-break element to a newline: a prefix
	// match also catches custom elements like `bracket` and drops their
	// content and children.
	// See https://github.com/vlang/v/issues/30163
	// NOTE: the tags are read from get_tags() rather than get_tags(name:),
	// because the document root is missing from the type index; that is
	// tracked in https://github.com/vlang/v/issues/30268.
	mut dom := parse('<bracket>inner text</bracket>')
	mut bracket := dom.get_tags()[0]
	assert bracket.name == 'bracket'
	assert bracket.text() == 'inner text'

	mut dom_br := parse('<div><p>a<br/>b</p></div>')
	mut brs := dom_br.get_tags(name: 'br/')
	assert brs.len == 1
	assert brs[0].text() == '\n'
}

fn test_br_prefix_elements_preserve_own_text_and_children() {
	for name in ['b', 'bracket', 'broom', 'br-widget'] {
		tag := Tag{
			name:     name
			content:  'before'
			children: [&Tag{ name: 'text', content: 'after' }]
		}
		assert tag.text() == 'beforeafter'
	}
	for name in ['br', 'br/'] {
		assert Tag{ name: name }.text() == '\n'
	}
	legacy_text := Tag{
		name:    'text'
		content: 'raw text'
	}
	assert legacy_text.text() == 'raw text'
	assert legacy_text.str() == 'raw text'
	assert Tag{}.text() == ''
}

fn test_search_by_valueless_attribute() {
	mut dom := parse('<div><input disabled><input value=""></div>')
	// the div is the document root; reach it without the dom index
	tag := dom.get_root()
	assert tag.name == 'div'
	// a present attribute with an empty value is still present
	assert tag.get_tag_by_attribute('disabled')?.name == 'input'
	assert tag.get_tags_by_attribute('disabled').len == 1
	assert tag.get_tags_by_attribute('value').len == 1
	// an absent attribute never matches, even for an empty value
	assert tag.get_tag_by_attribute('nonexistent') == none
	assert tag.get_tags_by_attribute('nonexistent').len == 0
	assert tag.get_tag_by_attribute_value('nonexistent', '') == none
	assert tag.get_tags_by_attribute_value('nonexistent', '').len == 0
	// an empty value matches only where it is actually present
	assert tag.get_tag_by_attribute_value('value', '')?.name == 'input'
}

fn test_search_by_empty_attribute_value_recurses_in_document_order() {
	mut dom := parse('<div><section><input value="" disabled></section><input disabled></div>')
	tag := dom.get_root()
	matches := tag.get_tags_by_attribute_value('value', '')
	assert matches.len == 1
	assert matches[0] == tag.get_tag_by_attribute_value('value', '')?
	assert tag.get_tags_by_attribute('disabled').len == 2
	assert tag.get_tags_by_attribute_value('disabled', '').len == 2
	assert tag.get_tag_by_attribute('disabled')? == matches[0]
}

fn test_tag_walkers_handle_deep_caller_built_tree() {
	small_leaf := &Tag{
		name:    'leaf'
		content: 'x'
	}
	small_root := &Tag{
		name:     'root'
		children: [small_leaf]
	}
	assert small_root.str() == '<root><leaf>x</leaf></root>'

	depth := 150_000
	// The interior tags share empty attributes and class sets.
	node := Tag{ name: 'node', content: 'x' }
	mut tags := []Tag{len: depth, init: node}
	tags[depth - 1] = Tag{
		name:       'leaf'
		content:    'x'
		attributes: {
			'id': 'target'
		}
	}
	tags[depth - 1].class_set.add('target')
	// The tag array never grows, so its element addresses stay valid.
	children := unsafe { []&Tag{len: depth, init: &tags[index]} }
	for i in 0 .. depth - 1 {
		tags[i].children = children[i + 1..i + 2]
	}
	root := &Tag{
		name:     'root'
		content:  'r'
		children: children[..1]
	}
	assert root.get_tags('node').len == depth - 1
	leaf := root.get_tag('leaf')?
	assert leaf.name == 'leaf'
	assert root.get_tag_by_attribute('id')?.name == 'leaf'
	assert root.get_tags_by_attribute('id').len == 1
	assert root.get_tag_by_attribute_value('id', 'target')?.name == 'leaf'
	assert root.get_tags_by_attribute_value('id', 'target').len == 1
	assert root.get_tag_by_class_name('target')?.name == 'leaf'
	assert root.get_tags_by_class_name('target').len == 1
	assert root.text().len == depth + 1
	assert leaf.str() == '<leaf id="target">x</leaf>'
	serialized := root.str()
	leaf_index := serialized.index('<leaf id="target">') or { -1 }
	assert leaf_index >= 0, 'serialized length ${serialized.len}, tail: ${serialized[serialized.len - 100..]}'
	assert serialized[leaf_index..].starts_with('<leaf id="target">x</leaf>')
}

fn test_tag_walkers_skip_cycles_and_revisit_shared_children() {
	mut cyclic := &Tag{
		name:    'cycle'
		content: 'safe'
	}
	cyclic.children << cyclic
	assert cyclic.get_tag('cycle') == none
	assert cyclic.get_tags('cycle').len == 0
	assert cyclic.text() == 'safe'
	assert cyclic.str() == '<cycle>safe</cycle>'

	shared := &Tag{
		name:    'leaf'
		content: 'x'
	}
	left := &Tag{
		name:     'left'
		content:  'l'
		children: [shared]
	}
	right := &Tag{
		name:     'right'
		content:  'r'
		children: [shared]
	}
	root := &Tag{
		name:     'root'
		children: [left, right]
	}
	shared_matches := root.get_tags('leaf')
	assert shared_matches.len == 2
	assert shared_matches[0].name == 'leaf'
	assert shared_matches[1].name == 'leaf'
	assert root.text() == 'lxrx'
	assert root.str() == '<root><left>l<leaf>x</leaf></left><right>r<leaf>x</leaf></right></root>'
}

fn test_end_tag_whitespace_keeps_children() {
	for space in [' ', '\t', '\n', '\r', '\f', ' \t\n'] {
		doc := parse('<body><div class="a"><b>x</b></DIV${space}><p>y</p></body>')
		div := doc.get_tags(name: 'div')[0]
		assert div.children.len == 1
		assert div.children[0].name == 'b'
		assert div.text() == 'x'
		assert doc.get_tags(name: 'body')[0].children[1].name == 'p'
	}
}
