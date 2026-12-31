module xml

import io

const sample_doc = '
<root>
	<c id="c1"/>
	<c id="c2">
		Sample Text
	</c>
	<empty/>
	<c id="c3"/>
	<abc id="c4"/>
	<xyz id="c5"/>
	<c id="c6"/>
	<cx id="c7"/>
	<cd id="c8"/>
	<child id="c9">
		More Sample Text
	</child>
	<cz id="c10"/>
</root>'

const xml_elements = [
	XMLNode{
		name:       'c'
		attributes: {
			'id': 'c1'
		}
	},
	XMLNode{
		name:       'c'
		attributes: {
			'id': 'c2'
		}
		children:   [
			'Sample Text',
		]
	},
	XMLNode{
		name:       'empty'
		attributes: {}
	},
	XMLNode{
		name:       'c'
		attributes: {
			'id': 'c3'
		}
	},
	XMLNode{
		name:       'abc'
		attributes: {
			'id': 'c4'
		}
	},
	XMLNode{
		name:       'xyz'
		attributes: {
			'id': 'c5'
		}
	},
	XMLNode{
		name:       'c'
		attributes: {
			'id': 'c6'
		}
	},
	XMLNode{
		name:       'cx'
		attributes: {
			'id': 'c7'
		}
	},
	XMLNode{
		name:       'cd'
		attributes: {
			'id': 'c8'
		}
	},
	XMLNode{
		name:       'child'
		attributes: {
			'id': 'c9'
		}
		children:   [
			'More Sample Text',
		]
	},
	XMLNode{
		name:       'cz'
		attributes: {
			'id': 'c10'
		}
	},
]

fn test_single_element_parsing() ! {
	mut reader := FullBufferReader{
		contents: sample_doc.bytes()
	}
	// Skip the "<root>" tag
	mut skip := []u8{len: 6}
	reader.read(mut skip)!

	mut local_buf := [u8(0)]
	mut ch := next_char(mut reader, mut local_buf)!

	mut count := 0

	for count < xml_elements.len {
		match ch {
			`<` {
				next_ch := next_char(mut reader, mut local_buf)!
				match next_ch {
					`/` {}
					else {
						parsed_element := parse_single_node(next_ch, mut reader)!
						assert xml_elements[count] == parsed_element
						count++
					}
				}

				ch = next_char(mut reader, mut local_buf)!
			}
			else {
				for ch != `<` {
					ch = next_char(mut reader, mut local_buf)!
				}
			}
		}
	}
}

fn nested_xml(depth int) string {
	return '<r>'.repeat(depth) + '</r>'.repeat(depth)
}

fn test_parser_accepts_maximum_nesting_depth() ! {
	doc := XMLDocument.from_string(nested_xml(xml_max_nesting_depth))!
	assert doc.root.name == 'r'
}

fn test_parser_rejects_excessive_nesting_depth() {
	if _ := XMLDocument.from_string(nested_xml(xml_max_nesting_depth + 1)) {
		assert false, 'XML beyond the nesting limit should return an error'
	} else {
		assert err.msg() == 'XML element nesting exceeds the maximum depth of ${xml_max_nesting_depth}.'
	}
}

fn test_parser_resets_nesting_depth_for_siblings() ! {
	deep_sibling := nested_xml(xml_max_nesting_depth - 1)
	doc := XMLDocument.from_string('<root>${deep_sibling}${deep_sibling}</root>')!
	assert doc.root.children.len == 2
}

fn test_parse_single_node_accepts_maximum_nesting_depth() ! {
	mut reader := FullBufferReader{
		contents: nested_xml(xml_max_nesting_depth).bytes()
	}
	mut local_buf := [u8(0)]
	assert next_char(mut reader, mut local_buf)! == `<`
	first_char := next_char(mut reader, mut local_buf)!
	node := parse_single_node(first_char, mut reader)!
	assert node.name == 'r'
}

fn test_parse_single_node_rejects_excessive_nesting_depth() ! {
	mut reader := FullBufferReader{
		contents: nested_xml(xml_max_nesting_depth + 1).bytes()
	}
	mut local_buf := [u8(0)]
	assert next_char(mut reader, mut local_buf)! == `<`
	first_char := next_char(mut reader, mut local_buf)!
	if _ := parse_single_node(first_char, mut reader) {
		assert false, 'XML beyond the nesting limit should return an error'
	} else {
		assert err.msg() == 'XML element nesting exceeds the maximum depth of ${xml_max_nesting_depth}.'
	}
}

const gt_in_attribute_values = '<r a="x > y" b=\'>\' c="\'>\'"><e d="->"/></r>'

fn check_gt_in_attribute_values(root XMLNode) {
	assert root.name == 'r'
	assert root.attributes == {
		'a': 'x > y'
		'b': '>'
		'c': "'>'"
	}
	assert root.children.len == 1
	child := root.children[0] as XMLNode
	assert child.name == 'e'
	assert child.attributes == {
		'd': '->'
	}
}

fn test_gt_in_an_attribute_value_does_not_end_the_tag() ! {
	check_gt_in_attribute_values(XMLDocument.from_string(gt_in_attribute_values)!.root)
	mut reader := FullBufferReader{
		contents: gt_in_attribute_values.bytes()
	}
	mut local_buf := [u8(0)]
	assert next_char(mut reader, mut local_buf)! == `<`
	first_char := next_char(mut reader, mut local_buf)!
	check_gt_in_attribute_values(parse_single_node(first_char, mut reader)!)
	if _ := XMLDocument.from_string('<r a="x > y></r>') {
		assert false, 'an unterminated attribute value should return an error'
	}
}

fn test_parser_decodes_entities_in_text_and_attributes() {
	doc := XMLDocument.from_string('<r a="&lt;&gt;&amp;&quot;&apos;">&lt;&gt;&amp;&quot;&apos;</r>')!
	assert doc.root.attributes['a'] == '<>&"\''
	assert doc.root.children == [XMLNodeContents('<>&"\'')]
	assert XMLDocument.from_string(doc.str())!.root == doc.root
}

fn test_parser_decodes_numeric_character_references() {
	doc := XMLDocument.from_string('<r a="&#65;&#x42;&#x1F600;">&#65;&#x42;&#128512;&#32;</r>')!
	assert doc.root.attributes['a'] == 'AB😀'
	assert doc.root.children == [XMLNodeContents('AB😀 ')]
	space := XMLDocument.from_string('<r>&#32;<c/>&#x20;</r>')!
	assert space.root.children == [XMLNodeContents(' '), XMLNode{ name: 'c' }, ' ']
}

const invalid_entity_references = ['&unknown;', '&amp', '&#0;', '&#xD800;', '&#xFFFE;', '&#x110000;',
	'&#999999999999999999999;', '&#;', '&#x;', '&#-1;', '&#xG;', '&#1;']!

fn test_parser_rejects_invalid_entity_references() {
	for reference in invalid_entity_references {
		for input in ['<r>${reference}</r>', '<r a="${reference}"/>']! {
			if doc := XMLDocument.from_string(input) {
				assert false, 'accepted ${input}: ${doc}'
			} else {
				assert err.msg().len > 0
			}
		}
	}
}

fn test_cdata_requires_opening_bracket() {
	assert parse_error('<r><![CDATAhello]]></r>') == 'Expected "[" after "<![CDATA".'
	assert parse_error('<r><![CDATA]]></r>') == 'Expected "[" after "<![CDATA".'
	assert children_of('<r><![CDATA[ hi ]]></r>')! == [XMLNodeContents(XMLCData{ text: ' hi ' })]
}

fn test_parser_preserves_cdata_and_decodes_separate_text_runs() {
	doc := XMLDocument.from_string('<r>a&amp;<!--c-->b&lt;<![CDATA[&amp;]]>c&gt;</r>')!
	assert doc.root.children == [XMLNodeContents('a&'), XMLComment{ text: 'c' }, 'b<',
		XMLCData{ text: '&amp;' }, 'c>']
}

const comment_whitespace_cases = ['<r>a <!--c-->b</r>', '<r>a<!--c--> b</r>', '<r>a <!--c--> b</r>',
	'<r>a<!--c--> <!--d-->b</r>', '<r> a <!--c--> b </r>']!
const cdata_whitespace_cases = ['<r>a <![CDATA[b]]> c</r>', '<r>a <!--c--><![CDATA[b]]> c</r>',
	'<r>a <![CDATA[]]><!--c--> b</r>']!

fn test_parser_preserves_whitespace_inside_text_runs_split_by_comments_and_cdata() {
	for input in comment_whitespace_cases {
		doc := XMLDocument.from_string(input)!
		mut text := ''
		for child in doc.root.children {
			if child is string {
				text += child
			}
		}
		assert text == if input.contains('a <!--c--> b') { 'a  b' } else { 'a b' }
		assert XMLDocument.from_string(doc.str())!.root == doc.root
		assert XMLDocument.from_string(doc.pretty_str('\t'))!.root == doc.root
	}
	for input in cdata_whitespace_cases {
		doc := XMLDocument.from_string(input)!
		assert doc.root.children[0] == XMLNodeContents('a ')
		assert doc.root.children.last() == XMLNodeContents(' c')
			|| doc.root.children.last() == XMLNodeContents(' b')
		assert XMLDocument.from_string(doc.str())!.root == doc.root
		assert XMLDocument.from_string(doc.pretty_str('\t'))!.root == doc.root
	}
}

const text_edge_whitespace_cases = ['<r> \n<!--c--> \nhello \n<!--d--> \n</r>',
	'<r><!--c--> hello <!--d--></r>']!

fn test_parser_still_trims_text_run_edges_and_formatting_whitespace() {
	for input in text_edge_whitespace_cases {
		doc := XMLDocument.from_string(input)!
		assert doc.root.children == [XMLNodeContents(XMLComment{ text: 'c' }), 'hello',
			XMLComment{ text: 'd' }]
	}
	doc := XMLDocument.from_string('<r> \n<!--c--> \n<c/> \n<![CDATA[x]]> \n</r>')!
	assert doc.root.children == [XMLNodeContents(XMLComment{ text: 'c' }), XMLNode{ name: 'c' },
		XMLCData{ text: 'x' }]
}

const numeric_whitespace_cases = ['<r>&#32;<c/>&#x20;</r>', '<r>&#32;hello&#32;</r>',
	'<r>&#9;&#10;&#13;</r>', '<r>&#x9;&#xA;&#xD;hello&#xD;&#xA;&#x9;</r>', '<r>a&#13;&#10;b</r>',
	'<r>&#32;<!--c-->&#9;<![CDATA[x]]>&#10;&#13;</r>',
	'<r a="&#9;&#10;&#13;">&#32;&amp;&lt;😀&#32;</r>']!

fn test_serialization_preserves_numeric_whitespace_in_text() {
	for input in numeric_whitespace_cases {
		doc := XMLDocument.from_string(input)!
		for rendered in [doc.str(), doc.pretty_str('\t'), doc.root.pretty_str('  ', 0,
			default_entities_reverse)]! {
			reparsed := XMLDocument.from_string(rendered)!
			assert reparsed.root == doc.root
			assert XMLDocument.from_string(reparsed.str())!.root == doc.root
		}
	}
}

fn test_validation_does_not_decode_entities_twice() {
	doc := XMLDocument.from_string('<?xml version="1.0"?><!DOCTYPE r [<!ELEMENT r (#PCDATA)>]><r>&amp;amp;</r>')!
	assert doc.root.children == [XMLNodeContents('&amp;')]
	assert doc.validate()!.root == doc.root
}

fn test_parser_decodes_declared_entities() {
	doc := XMLDocument.from_string('<?xml version="1.0"?><!DOCTYPE r [<!ENTITY warning "hello">]><r a="&warning;">&warning;</r>')!
	assert doc.root.attributes['a'] == 'hello'
	assert doc.root.children == [XMLNodeContents('hello')]
	assert doc.validate()!.root == doc.root
}

const declaration_prefixes = ['', '<?xml version="1.0"?>']!
const external_identifiers = ['SYSTEM "root.dtd"', "SYSTEM 'root.dtd'",
	'PUBLIC "-//Example//DTD Root//EN" "root.dtd"', 'SYSTEM "a>b[1].dtd"', 'SYSTEM ""', 'PUBLIC "" ""']!

fn test_doctype_external_identifiers() {
	for prefix in declaration_prefixes {
		for identifier in external_identifiers {
			doc := XMLDocument.from_string('${prefix}<!DOCTYPE root ${identifier}><root/>')!
			assert doc.root.name == 'root'
			assert doc.doctype.name == 'root'
			assert doc.doctype.external_id == identifier
			rendered := doc.str()
			assert rendered.contains('<!DOCTYPE root ${identifier}>')
			assert XMLDocument.from_string(rendered)!.doctype == doc.doctype
		}
	}
}

fn test_doctype_external_identifier_with_internal_subset() {
	doc := XMLDocument.from_string('<!DOCTYPE root SYSTEM "root.dtd" [<!ELEMENT root (child)>]><root><child/></root>')!
	assert doc.doctype.name == 'root'
	assert doc.doctype.external_id == 'SYSTEM "root.dtd"'
	if doc.doctype.dtd is DocumentTypeDefinition {
		assert doc.doctype.dtd.list.len == 1
	} else {
		assert false
	}
	assert doc.validate()!.root == doc.root
	rendered := doc.str()
	assert rendered.contains('SYSTEM "root.dtd" [')
	assert XMLDocument.from_string(rendered)!.doctype == doc.doctype
}

const malformed_external_id_cases = ['<!DOCTYPE root SYSTEM><root/>',
	'<!DOCTYPE root SYSTEM root.dtd><root/>', '<!DOCTYPE root PUBLIC "id"><root/>',
	'<!DOCTYPE root PUBLIC "id""root.dtd"><root/>', '<!DOCTYPE root SYSTEM "root.dtd" extra><root/>',
	'<!DOCTYPE root SYSTEM "root.dtd', '<!DOCTYPE root SYSTEM "root.dtd"',
	'<!DOCTYPE root OTHER "root.dtd"><root/>']!

fn test_doctype_malformed_external_identifiers() {
	for input in malformed_external_id_cases {
		if doc := XMLDocument.from_string(input) {
			assert false, 'accepted ${input}: ${doc}'
		} else {
			assert err.msg().len > 0
			assert err.msg().contains('DOCTYPE')
		}
	}
}

const duplicate_attribute_cases = ['<r a="1" a="2"/>', '<r a="1" a="2"></r>',
	'<r><child a="1" a="1"/></r>', '<?xml version="1.0" version="1.0"?><r/>', '<r x:a="1" x:a="2"/>']!

fn test_duplicate_attributes_are_rejected() {
	for input in duplicate_attribute_cases {
		if doc := XMLDocument.from_string(input) {
			assert false, 'accepted duplicate attribute: ${doc}'
		} else {
			assert err.msg().starts_with('Duplicate XML attribute: ')
		}
	}
}

fn test_attributes_remain_case_sensitive() {
	doc := XMLDocument.from_string('<r a="1" A="2" x:a="3"/>')!
	assert doc.root.attributes == {
		'a':   '1'
		'A':   '2'
		'x:a': '3'
	}
}

fn test_doctype_entities_and_significant_whitespace_roundtrip_together() {
	doc := XMLDocument.from_string('<!DOCTYPE r SYSTEM "r.dtd" [<!ENTITY sep " ">]><r a="&amp;">&sep;a <!--c-->&#32;<c/>&#9;&#10;&#13;</r>')!
	assert doc.doctype.external_id == 'SYSTEM "r.dtd"'
	assert doc.root.attributes['a'] == '&'
	assert doc.root.children == [XMLNodeContents(' a '), XMLComment{ text: 'c' }, ' ',
		XMLNode{ name: 'c' }, '\t\n\r']
	for rendered in [doc.str(), doc.pretty_str('\t')]! {
		reparsed := XMLDocument.from_string(rendered)!
		assert reparsed.doctype == doc.doctype
		assert reparsed.root == doc.root
	}
}

// parse_error returns the message of the error that parsing `source` fails with.
fn parse_error(source string) string {
	XMLDocument.from_string(source) or { return err.msg() }
	return 'parsed without an error'
}

fn attributes_of(source string) !map[string]string {
	return XMLDocument.from_string(source)!.root.attributes
}

fn children_of(source string) ![]XMLNodeContents {
	return XMLDocument.from_string(source)!.root.children
}

fn test_attribute_without_a_value_is_an_error() {
	// It was merged into the key of the next attribute: {'disabled k': 'v'}
	assert parse_error('<a disabled k="v"></a>') == 'Attribute "disabled" has no value in attribute string: "disabled k="v""'
	assert parse_error('<a disabled k="v"/>') == 'Attribute "disabled" has no value in attribute string: "disabled k="v""'
	assert parse_error('<a k="v" disabled j="w"/>') == 'Attribute "disabled" has no value in attribute string: "k="v" disabled j="w""'
	assert parse_error('<a x y z="1"/>') == 'Attribute "x" has no value in attribute string: "x y z="1""'
	assert parse_error('<a x\ty="1"/>').starts_with('Attribute "x" has no value')
	assert parse_error('<a x\r\ny="1"/>').starts_with('Attribute "x" has no value')
	// After the last value, or alone, it was dropped.
	assert parse_error('<a k="v" disabled></a>') == 'Attribute "disabled" has no value in attribute string: "k="v" disabled"'
	assert parse_error('<a k="v" disabled/>') == 'Attribute "disabled" has no value in attribute string: "k="v" disabled"'
	assert parse_error('<a disabled></a>') == 'Attribute "disabled" has no value in attribute string: "disabled"'
	assert parse_error('<a disabled/>') == 'Attribute "disabled" has no value in attribute string: "disabled"'
	assert parse_error('<?xml version="1.0" standalone?><r/>').starts_with('Attribute "standalone" has no value')
}

fn test_whitespace_in_attribute_values_is_normalized() ! {
	// XML 1.0 3.3.3: literal tab, CR, LF and CRLF become one space each;
	// character references keep the character they refer to.
	assert attributes_of('<a k="x\ty\nz\r\nw\rv" j="&#9;&#10;&#13;" m="\t&amp;\n" e="\u00e9\t"/>')! == {
		'k': 'x y z w v'
		'j': '\t\n\r'
		'm': ' & '
		'e': '\u00e9 '
	}
	doc, _ := XMLDocument.from_string_with_consumed('<a k="x\ty" j="v"/>', borrow_text: true)!
	assert doc.root.attributes == {
		'k': 'x y'
		'j': 'v'
	}
}

fn test_whitespace_around_attributes() ! {
	expected := {
		'k': 'v'
		'j': 'w'
	}
	assert attributes_of('<a k="v" j="w"/>')! == expected
	assert attributes_of("<a k='v' j='w'></a>")! == expected
	assert attributes_of('<a k="v"  j="w" />')! == expected
	assert attributes_of('<a\tk="v"\n\tj=\'w\'/>')! == expected
	assert attributes_of('<a\r\n  k="v"\r\n  j="w"\r\n/>')! == expected
	assert attributes_of('<a\n  k="v"\n  j="w"\n>text</a>')! == expected
	assert attributes_of('<a k ="v" j\t="w"/>')! == expected
	assert attributes_of('<a k\n="v" j\r\n="w"/>')! == expected
	assert attributes_of('<a k="v"j="w"/>')! == expected
	assert attributes_of('<a k="a b  c" j=" pad " e="" eq="x=y"/>')! == {
		'k':  'a b  c'
		'j':  ' pad '
		'e':  ''
		'eq': 'x=y'
	}
	assert attributes_of('<a ns:k="v" k-2="w" k.3="x" _k="y"/>')! == {
		'ns:k': 'v'
		'k-2':  'w'
		'k.3':  'x'
		'_k':   'y'
	}
}

fn test_attribute_value_keeps_the_other_kind_of_quote() ! {
	// The value ended at the first quote of any kind, which left `s"` behind as a name without a value.
	assert attributes_of('<a k="it\'s" j=\'say "hi"\' l="x"/>')! == {
		'k': "it's"
		'j': 'say "hi"'
		'l': 'x'
	}
}

fn test_text_before_a_comment_or_cdata_keeps_the_document_order() ! {
	comment := XMLNodeContents(XMLComment{
		text: ' c '
	})
	cdata := XMLNodeContents(XMLCData{
		text: 'q'
	})
	x, y, z := XMLNodeContents('x'), XMLNodeContents('y'), XMLNodeContents('z')
	node := XMLNodeContents(XMLNode{
		name: 'a'
	})

	// The text was added after the comment or CDATA, as one merged 'xy'.
	assert children_of('<r>x<!-- c -->y</r>')! == [x, comment, y]
	assert children_of('<r>x<![CDATA[q]]>y</r>')! == [x, cdata, y]
	assert children_of('<r>x<!-- c --></r>')! == [x, comment]
	assert children_of('<r>x<![CDATA[q]]></r>')! == [x, cdata]
	assert children_of('<r>x<!-- c -->y<![CDATA[q]]>z</r>')! == [x, comment, y, cdata, z]
	assert children_of('<r>x<a/>y<!-- c -->z</r>')! == [x, node, y, comment, z]
	assert children_of('<r>l1\r\nl2<!-- c -->l3\r\nl4</r>')! == [
		XMLNodeContents('l1\nl2'),
		comment,
		XMLNodeContents('l3\nl4'),
	]
	// Element boundaries trim text; separators around a comment remain in the text run.
	assert children_of('<r> x <!-- c --> y </r>')! == [XMLNodeContents('x '), comment,
		XMLNodeContents(' y')]
	assert children_of('<r> x <a/> y </r>')! == [x, node, y]
}

fn test_whitespace_around_a_comment_or_cdata_is_not_a_child() ! {
	comment := XMLNodeContents(XMLComment{
		text: ' c '
	})
	cdata := XMLNodeContents(XMLCData{
		text: 'q'
	})
	node := XMLNodeContents(XMLNode{
		name: 'a'
	})
	assert children_of('<r>\n  <!-- c -->\n  <a/>\n</r>')! == [comment, node]
	assert children_of('<r>\n  <a/>\n  <!-- c -->\n</r>')! == [node, comment]
	assert children_of('<r>\r\n\t<![CDATA[q]]>\r\n\t<a/>\r\n</r>')! == [cdata, node]
	assert children_of('<r>\n  <!-- c -->\n  <!-- c -->\n  text\n  <!-- c -->\n</r>')! == [
		comment,
		comment,
		XMLNodeContents('text'),
		comment,
	]
	assert children_of('<r>y<!-- c --></r>')! == children_of('<r>\n  y\n  <!-- c -->\n</r>')!
}

fn test_comments_before_the_root_without_an_xml_declaration() ! {
	// The comment was read as the tag of the root node.
	doc := XMLDocument.from_string('<!-- hello --><r/>')!
	assert doc.comments == [XMLComment{
		text: ' hello '
	}]
	assert doc.root == XMLNode{
		name: 'r'
	}
	assert doc.version == '1.0'
	assert doc.encoding == 'UTF-8'

	// The document has the same structure with and without the declaration.
	declaration := '<?xml version="1.0" encoding="UTF-8"?>'
	for rest in [
		'<!-- hello --><r/>',
		'<!-- a --><!-- b --><r k="v">text</r>',
		'\n<!-- a -->\r\n\t<!-- b -->\n<r>\n  <!-- c -->\n  <a/>\n</r>\n',
	] {
		assert XMLDocument.from_string(rest)! == XMLDocument.from_string(declaration + rest)!
	}
	two := XMLDocument.from_string('\xEF\xBB\xBF<!-- a -->\n<!-- b -->\n<r/>')!
	assert two.comments.map(it.text) == [' a ', ' b ']
}

fn test_doctype_before_the_root_without_an_xml_declaration() ! {
	declaration := '<?xml version="1.0" encoding="UTF-8"?>'
	for rest in [
		'<!DOCTYPE note [<!ELEMENT note (#PCDATA)>]><note/>',
		'<!-- a -->\n<!DOCTYPE note [\n  <!ENTITY w "x">\n]>\n<!-- b -->\n<note>text</note>',
	] {
		doc := XMLDocument.from_string(rest)!
		assert doc.doctype.name == 'note'
		assert doc.root.name == 'note'
		assert doc == XMLDocument.from_string(declaration + rest)!
	}
	// The errors are the ones that the same prolog has after a declaration.
	for rest in [
		'<!DOCTYPE a [<!ELEMENT a (#PCDATA)>]><!DOCTYPE a [<!ELEMENT a (#PCDATA)>]><a/>',
		'<!x><r/>',
		'<!-x --><r/>',
		'<!DOCTYPX a><r/>',
	] {
		message := parse_error(rest)
		assert message != ''
		assert message == parse_error(declaration + rest)
	}
}

fn test_from_reader_accepts_markup_split_across_reads() {
	source := '\xef\xbb\xbf<!DOCTYPE root><root><!--note--><![CDATA[a<b]]></root>'
	expected := XMLDocument.from_string(source)!
	for size in 1 .. 8 {
		mut reader := io.new_buffered_reader(reader: io.new_string_reader(source), cap: size)
		doc := XMLDocument.from_reader(mut reader)!
		assert doc.doctype == expected.doctype
		assert doc.root == expected.root
	}
}

fn test_from_reader_rejects_truncated_closing_tag_after_short_reads() {
	mut reader := io.new_buffered_reader(reader: io.new_string_reader('<root></roo'), cap: 1)
	if _ := XMLDocument.from_reader(mut reader) {
		assert false, 'expected an incomplete closing tag'
	} else {
		assert err.msg() == 'Invalid XML. Incomplete node end.'
	}
}

fn test_unterminated_document_error_has_a_message() {
	// All of these returned an `io.Eof`, which has no message.
	assert parse_error('<r>') == 'XML node <r> not closed.'
	assert parse_error('<r>text') == 'XML node <r> not closed.'
	assert parse_error('<r><a>') == 'XML node <a> not closed.'
	assert parse_error('<r><a></a>') == 'XML node <r> not closed.'
	assert parse_error('<r><a/>') == 'XML node <r> not closed.'
	assert parse_error('<r></') == 'XML node <r> not closed.'
	assert parse_error('<r><!') == 'XML node <r> not closed.'
	assert parse_error('<?xml version="1.0"?><r>') == 'XML node <r> not closed.'
	assert parse_error('<r') == 'XML tag not closed. Expected ">".'
	assert parse_error('<r k="v"') == 'XML tag not closed. Expected ">".'
	assert parse_error('<r><a') == 'XML tag not closed. Expected ">".'
	assert parse_error('<r><!-- c') == 'XML Comment not closed.'
	assert parse_error('<r><!-- c --') == 'XML Comment not closed.'
	assert parse_error('<r><![CDATA[x') == 'CDATA section not closed.'
	assert parse_error('<r><![CDATA[x]]') == 'CDATA section not closed.'
	assert parse_error('<!-- hello') == 'XML Comment not closed.'
	assert parse_error('<?xml version="1.0"?><!-- hello') == 'XML Comment not closed.'
	assert parse_error('<!DOCTYPE a [') == 'Invalid DOCTYPE: declaration not closed.'
	assert parse_error('<?xml version="1.0"?><!DOCTYPE a [') == 'Invalid DOCTYPE: declaration not closed.'
	// A document without a root node keeps the message that it had.
	assert parse_error('') == 'XML document is empty.'
	assert parse_error('<?xml version="1.0"?>\n') == 'XML document is empty.'
	assert parse_error('<!-- hello -->') == 'XML document is empty.'
}

fn test_every_truncated_document_has_an_error_message() {
	body := '<!-- a -->\n<!DOCTYPE r [\n  <!ELEMENT r (e)>\n  <!ENTITY w "x">\n]>\n<r k="v" j=\'w\'>\n  text\n  <!-- c -->\n  <![CDATA[d]]>\n  <e k="v"/>\n  <e>&w;</e>\n</r>'
	for document in [body, '<?xml version="1.0" encoding="UTF-8"?>\n' + body, '\xEF\xBB\xBF' + body]! {
		XMLDocument.from_string(document) or {
			assert false, 'the complete document has to parse: ${err.msg()}'
			return
		}
		for end in 0 .. document.len {
			truncated := document[..end]
			if _ := XMLDocument.from_string(truncated) {
				assert false, 'parsed a truncated document: `${truncated}`'
			} else {
				assert err.msg() != '', 'no error message for: `${truncated}`'
			}
		}
	}
}

fn test_processing_instruction_is_reported_as_unsupported() {
	// In content it was read as a node named `?pi`, which gave `Invalid XML. Incomplete node end.`
	unsupported := 'XML processing instructions are not supported.'
	assert parse_error('<r><?pi x?></r>') == unsupported
	assert parse_error('<r>a<?pi?>b</r>') == unsupported
	assert parse_error('<r><a/><?pi k="v"?></r>') == unsupported
	// Before the root node it gave an error without a message.
	assert parse_error('<?xml version="1.0"?><?pi x?><r/>') == unsupported
	assert parse_error('<?xml version="1.0"?><?xml-stylesheet type="text/xsl" href="s.xsl"?><r/>') == unsupported
}

fn test_empty_element_name_is_an_error() {
	missing := 'XML node is missing name.'
	// It was accepted as a node named `><`.
	assert parse_error('<></>') == missing
	assert parse_error('<>x</>') == missing
	assert parse_error('<r><></></r>') == missing
	assert parse_error('<>') == missing
	// It was accepted as a node with an empty name.
	assert parse_error('</>') == missing
	assert parse_error('< />') == missing
	assert parse_error('<r>< /></r>') == missing
	// It was a panic: `array.get: index out of range`.
	assert parse_error('< >') == missing
	assert parse_error('<r>< ></ ></r>') == missing
	assert parse_error('<\n>') == missing
}

const incomplete_attribute_cases = ['<a k=/>', '<a k=></a>', '<a k="/>', "<a k='/>"]!

fn test_attribute_assignment_without_a_complete_value_is_an_error() {
	for source in incomplete_attribute_cases {
		message := parse_error(source)
		assert message != 'parsed without an error', source
		assert message != '', source
	}
	assert parse_error('<a ="v"/>') == 'XML attribute is missing name.'
}

fn test_string_parser_reports_the_end_of_the_document_and_preserves_text_on_request() {
	source := '<r>  a\r\nb  </r> trailing'
	document, consumed := XMLDocument.from_string_with_consumed(source, preserve_text: true)!
	assert document.root.children == [XMLNodeContents('  a\r\nb  ')]
	assert source[consumed..] == ' trailing'
	assert XMLDocument.from_string(source)!.root.children == [XMLNodeContents('a\nb')]
}

fn test_inline_markup_result_must_consume_input_and_end_within_the_source() {
	source := '<r>text<?work?> done</r>'
	handler := fn (input string, start int) !XMLInlineMarkupResult {
		assert input[start..start + 8] == '<?work?>'
		return XMLInlineMarkupResult{ node: XMLComment{'work'}, end: start + 8 }
	}
	document, consumed := XMLDocument.from_string_with_consumed(source,
		preserve_text: true
		inline_markup: handler
	)!
	assert consumed == source.len
	assert document.root.children == [XMLNodeContents('text'), XMLNodeContents(XMLComment{'work'}),
		XMLNodeContents(' done')]
	for advance in [1, source.len + 1]! {
		bad_handler := fn [advance] (_ string, start int) !XMLInlineMarkupResult {
			return XMLInlineMarkupResult{ node: XMLComment{'work'}, end: start + advance }
		}
		if _, _ := XMLDocument.from_string_with_consumed(source,
			preserve_text: true
			inline_markup: bad_handler
		) {
			assert false, 'expected an invalid inline markup extent'
		}
	}
}

fn test_string_parser_borrows_only_plain_attribute_values_on_request() {
	source := '<root a="borrowed" b="x&amp;y" c="café"><item a="nested"/></root>'
	document, consumed := XMLDocument.from_string_with_consumed(source, borrow_text: true)!
	assert consumed == source.len
	assert document.version == '1.0'
	assert document.encoding == 'UTF-8'
	assert document.comments.len == 0
	assert document.doctype.name == ''
	assert document.root.attributes['b'] or { '' } == 'x&y'
	assert document.root.attributes['c'] or { '' } == 'café'

	plain := document.root.attributes['a'] or { panic('missing root attribute') }
	item := document.root.children[0] as XMLNode
	nested := item.attributes['a'] or { panic('missing nested attribute') }
	assert voidptr(plain.str) == voidptr(source.substr_unsafe(9, 17).str)
	nested_start := source.index('nested') or { panic('missing nested attribute in fixture') }
	assert voidptr(nested.str) == voidptr(source.substr_unsafe(nested_start, nested_start + 6).str)

	owned := XMLDocument.from_string(source)!.root.attributes['a'] or { panic('missing owned attribute') }
	assert owned == plain
	assert voidptr(owned.str) != voidptr(plain.str)
}

fn test_plain_attributes_and_text_preserve_owned_values() ! {
	mut source := '<r a="plain" empty="">plain<child x="value"/></r>'.clone()
	doc := XMLDocument.from_string(source)!
	unsafe { source.free() }
	assert doc.root.name == 'r'
	assert doc.root.attributes == {
		'a':     'plain'
		'empty': ''
	}
	assert doc.root.children[0] as string == 'plain'
	assert (doc.root.children[1] as XMLNode).attributes['x'] == 'value'
}

fn test_dtd_entity_overrides_do_not_modify_default_maps() ! {
	first := XMLDocument.from_string('<!DOCTYPE r [<!ENTITY amp "overridden"><!ENTITY own "custom">]><r a="&amp;">&own;</r>')!
	assert first.root.attributes['a'] == 'overridden'
	assert first.root.children[0] as string == 'custom'
	assert default_entities['amp'] == '&'
	second := XMLDocument.from_string('<r a="&amp;">&amp;</r>')!
	assert second.root.attributes['a'] == '&'
	assert second.root.children[0] as string == '&'
	if _ := XMLDocument.from_string('<r>&own;</r>') {
		assert false, 'custom DTD entity leaked into a subsequent document'
	}
}

fn test_node_name_scan_preserves_attribute_whitespace_and_unicode_values() ! {
	doc := XMLDocument.from_string('<root\t a="one two"\r\n b="Привет 文 😀"><empty/><child></child></root>')!
	assert doc.root.name == 'root'
	assert doc.root.attributes == {
		'a': 'one two'
		'b': 'Привет 文 😀'
	}
	assert doc.root.children.len == 2
	assert (doc.root.children[0] as XMLNode).name == 'empty'
	assert (doc.root.children[1] as XMLNode).name == 'child'
}

fn test_node() {
	nodes := [
		XMLNode{
			name:       'test'
			attributes: {
				'test:key':   ' test_value '
				'test:other': '123456'
			}
			children:   [
				XMLNode{
					name:       'child'
					attributes: {
						'child:key': 'child_value'
					}
				},
				'Sample text',
			]
		},
		XMLNode{
			name:       's'
			attributes: {
				'k': 'v'
			}
			children:   [
				'Hello, world!',
				XMLNode{
					name:       'c'
					attributes: {
						'k2': 'v2'
					}
				},
			]
		},
		XMLNode{
			name:       'ext'
			attributes: {
				'uri':          '{B58B0392-4F1F-4190-BB64-5DF3571DCE5F}'
				'xmlns:xcalcf': 'http://schemas.microsoft.com/office/spreadsheetml/2018/calcfeatures'
			}
			children:   [
				XMLNode{
					name:     'xcalcf:calcFeatures'
					children: [
						XMLNode{
							name:       'xcalcf:feature'
							attributes: {
								'name': 'microsoft.com:RD'
							}
						},
						XMLNode{
							name:       'xcalcf:feature'
							attributes: {
								'name': 'microsoft.com:Single'
							}
						},
						XMLNode{
							name:       'xcalcf:feature'
							attributes: {
								'name': 'microsoft.com:FV'
							}
						},
						XMLNode{
							name:       'xcalcf:feature'
							attributes: {
								'name': 'microsoft.com:CNMTM'
							}
						},
						XMLNode{
							name:       'xcalcf:feature'
							attributes: {
								'name': 'microsoft.com:LET_WF'
							}
						},
						XMLNode{
							name:       'xcalcf:feature'
							attributes: {
								'name': 'microsoft.com:LAMBDA_WF'
							}
						},
						XMLNode{
							name:       'xcalcf:feature'
							attributes: {
								'name': 'microsoft.com:ARRAYTEXT_WF'
							}
						},
					]
				},
			]
		},
	]
	values := [
		'
		<test test:key=" test_value " test:other="123456">
			<child child:key="child_value"/>
			Sample text
		</test>'.trim_indent(),
		'
		<s k="v">
			Hello, world!
			<c k2="v2"/>
		</s>'.trim_indent(),
		'
		<ext uri="{B58B0392-4F1F-4190-BB64-5DF3571DCE5F}" xmlns:xcalcf="http://schemas.microsoft.com/office/spreadsheetml/2018/calcfeatures">
			<xcalcf:calcFeatures>
				<xcalcf:feature name="microsoft.com:RD"/>
				<xcalcf:feature name="microsoft.com:Single"/>
				<xcalcf:feature name="microsoft.com:FV"/>
				<xcalcf:feature name="microsoft.com:CNMTM"/>
				<xcalcf:feature name="microsoft.com:LET_WF"/>
				<xcalcf:feature name="microsoft.com:LAMBDA_WF"/>
				<xcalcf:feature name="microsoft.com:ARRAYTEXT_WF"/>
			</xcalcf:calcFeatures>
		</ext>'.trim_indent(),
	]
	for i, node in nodes {
		assert node.pretty_str('\t', 0, default_entities_reverse) == values[i]
	}
}

fn test_doc() {
	docs := [
		XMLDocument{
			root: XMLNode{
				name:       'test'
				attributes: {
					'test:key':   ' test_value '
					'test:other': '123456'
				}
				children:   [
					XMLNode{
						name:       'child'
						attributes: {
							'child:key': 'child_value'
						}
					},
					'Sample text',
				]
			}
		},
		XMLDocument{
			root: XMLNode{
				name:       's'
				attributes: {
					'k': 'v'
				}
				children:   [
					'Hello, world!',
					XMLNode{
						name:       'c'
						attributes: {
							'k2': 'v2'
						}
					},
				]
			}
		},
	]
	values := [
		'
		<?xml version="1.0" encoding="UTF-8"?>
		<test test:key=" test_value " test:other="123456">
			<child child:key="child_value"/>
			Sample text
		</test>'.trim_indent(),
		'
		<?xml version="1.0" encoding="UTF-8"?>
		<s k="v">
			Hello, world!
			<c k2="v2"/>
		</s>'.trim_indent(),
	]
	for i, doc in docs {
		assert doc.pretty_str('\t') == values[i]
	}
}

fn test_large_doc_str() {
	depth := 1500
	payload := '0123456789abcdef'.repeat(16)
	mut node := XMLNode{
		name: 'leaf'
	}
	for i in 0 .. depth {
		node = XMLNode{
			name:     'n${i}'
			children: [
				payload,
				node,
			]
		}
	}
	doc := XMLDocument{
		root: node
	}

	rendered := doc.str()
	assert rendered.starts_with('<?xml version="1.0" encoding="UTF-8"?>\n<n${depth - 1}>')
	assert rendered.contains('<leaf/>')
	assert rendered.ends_with('</n${depth - 1}>')
	assert rendered.len > 5_000_000
}

fn test_newline() {
	doc := XMLDocument.from_string('<?xml version="1.0" encoding="UTF-8"?>
<feed\r\nattr="value">
	<title>Test</title>
</feed>
\r\n<\r\ntest\r\n>\r
<\r\n/\ntest\r>
')!
	_ = doc
}

fn test_escape() {
	assert escape_text('Normal string') == 'Normal string'
	assert escape_text('12 < 34') == '12 &lt; 34'
	assert escape_text('12 > 34') == '12 &gt; 34'
	assert escape_text('12 & 34') == '12 &amp; 34'
	assert escape_text('He said, "Very well, let us proceed."') == 'He said, &quot;Very well, let us proceed.&quot;'
	assert escape_text("He said, 'Very well, let us proceed.'") == 'He said, &apos;Very well, let us proceed.&apos;'

	assert escape_text('Do not escape ©.') == 'Do not escape ©.'

	mut reverse_entities := default_entities_reverse.clone()
	reverse_entities['©'] = 'copy'
	assert escape_text('Do escape ©.', reverse_entities: reverse_entities) == 'Do escape &copy;.'
}

fn test_unescape() ! {
	assert unescape_text('Normal string')! == 'Normal string'
	assert unescape_text('12 &lt; 34')! == '12 < 34'
	assert unescape_text('12 &gt; 34')! == '12 > 34'
	assert unescape_text('12 &amp; 34')! == '12 & 34'
	assert unescape_text('He said, &quot;Very well, let us proceed.&quot;')! == 'He said, "Very well, let us proceed."'
	assert unescape_text('He said, &apos;Very well, let us proceed.&apos;')! == "He said, 'Very well, let us proceed.'"

	unescape_text('12 &invalid; 34') or { assert err.msg() == 'Unknown entity: invalid' }

	unescape_text('Do not unescape &copy;') or { assert err.msg() == 'Unknown entity: copy' }

	mut entities := default_entities.clone()
	entities['copy'] = '©'
	assert unescape_text('Do unescape &copy;.', entities: entities)! == 'Do unescape ©.'
}

fn test_unescape_max_expanded_size() ! {
	entities := {
		'e': '123456'
	}
	assert unescape_text('&e;ab', entities: entities, max_expanded_size: 8)! == '123456ab'
	if _ := unescape_text('&e;abc', entities: entities, max_expanded_size: 8) {
		assert false, 'expected unescape_text to reject output exceeding max_expanded_size'
	} else {
		assert err.msg() == 'XML unescaped text exceeds the maximum size of 8 bytes.'
	}
	if _ := unescape_text('a&e;', entities: entities, max_expanded_size: 6) {
		assert false, 'expected unescape_text to reject entity expansion exceeding max_expanded_size'
	} else {
		assert err.msg() == 'XML unescaped text exceeds the maximum size of 6 bytes.'
	}
	if _ := unescape_text('&#128512;', max_expanded_size: 3) {
		assert false, 'expected unescape_text to count multi-byte UTF-8 rune length'
	} else {
		assert err.msg() == 'XML unescaped text exceeds the maximum size of 3 bytes.'
	}
	if _ := unescape_text('abc', max_expanded_size: -1) {
		assert false, 'expected negative max_expanded_size to be rejected'
	} else {
		assert err.msg().contains('non-negative')
	}
}

fn test_configurable_nesting_and_entity_limits() ! {
	// Custom nesting depth
	doc3, _ := XMLDocument.from_string_with_consumed('<a><b><c/></b></a>', max_nesting_depth: 3)!
	assert doc3.root.name == 'a'
	if _, _ := XMLDocument.from_string_with_consumed('<a><b><c><d/></c></b></a>',
		max_nesting_depth: 3
	) {
		assert false, 'expected custom max_nesting_depth to reject deeper nesting'
	} else {
		assert err.msg() == 'XML element nesting exceeds the maximum depth of 3.'
	}

	// Custom DOCTYPE size limit
	small_dtd := '<!DOCTYPE r [<!ENTITY e "abcd">]><r>&e;</r>'
	doc_dtd, _ := XMLDocument.from_string_with_consumed(small_dtd, max_doctype_size: 64)!
	assert doc_dtd.root.children == [XMLNodeContents('abcd')]
	if _, _ := XMLDocument.from_string_with_consumed(small_dtd, max_doctype_size: 12) {
		assert false, 'expected max_doctype_size to reject oversized DOCTYPE'
	} else {
		assert err.msg() == 'XML DOCTYPE exceeds the maximum size of 12 bytes.'
	}

	// Custom entity count limit
	two_entities := '<!DOCTYPE r [<!ENTITY a "x"><!ENTITY b "y">]><r>&a;&b;</r>'
	doc_two, _ := XMLDocument.from_string_with_consumed(two_entities, max_entity_count: 2)!
	assert doc_two.root.children == [XMLNodeContents('xy')]
	three_entities := '<!DOCTYPE r [<!ENTITY a "x"><!ENTITY b "y"><!ENTITY c "z">]><r>&a;</r>'
	if _, _ := XMLDocument.from_string_with_consumed(three_entities, max_entity_count: 2) {
		assert false, 'expected max_entity_count to reject excess entity declarations'
	} else {
		assert err.msg() == 'XML DOCTYPE exceeds the maximum entity count of 2.'
	}

	// Custom entity value size limit
	if _, _ := XMLDocument.from_string_with_consumed('<!DOCTYPE r [<!ENTITY e "123456789">]><r>&e;</r>',
		max_entity_value_size: 8
	) {
		assert false, 'expected max_entity_value_size to reject oversized entity value'
	} else {
		assert err.msg() == 'XML entity "e" value exceeds the maximum size of 8 bytes.'
	}

	// Cumulative entity expansion across attributes and text nodes (normal and preserve_text)
	cum_xml := '<!DOCTYPE r [<!ENTITY e "12345678">]><r a="&e;"><x>&e;</x><y>&e;</y></r>'
	doc_exact, _ := XMLDocument.from_string_with_consumed(cum_xml, max_entity_expansion_bytes: 24)!
	assert doc_exact.root.attributes['a'] == '12345678'
	if _, _ := XMLDocument.from_string_with_consumed(cum_xml, max_entity_expansion_bytes: 23) {
		assert false, 'expected cumulative max_entity_expansion_bytes to reject expansion across attributes and elements'
	} else {
		assert err.msg() == 'XML entity expansion exceeds the maximum size of 23 bytes.'
	}
	if _, _ := XMLDocument.from_string_with_consumed(cum_xml,
		preserve_text:              true
		max_entity_expansion_bytes: 23
	) {
		assert false, 'expected cumulative max_entity_expansion_bytes to apply with preserve_text'
	} else {
		assert err.msg() == 'XML entity expansion exceeds the maximum size of 23 bytes.'
	}

	// Plain text, predefined entities, and character references cannot amplify and are not charged against max_entity_expansion_bytes.
	plain_doc, _ := XMLDocument.from_string_with_consumed('<r>&amp;&lt;&gt;&quot;&apos;&#128512;&#x4e2d;&amp;&amp;&amp;</r>',
		max_entity_expansion_bytes: 2
	)!
	assert plain_doc.root.children == [XMLNodeContents('&<>"\'😀中&&&')]

	// A DTD entity overriding a predefined entity name is still charged.
	if _, _ := XMLDocument.from_string_with_consumed('<!DOCTYPE r [<!ENTITY amp "123456">]><r>&amp;</r>',
		max_entity_expansion_bytes: 4
	) {
		assert false, 'expected DTD-overridden entity to count toward max_entity_expansion_bytes'
	} else {
		assert err.msg() == 'XML entity expansion exceeds the maximum size of 4 bytes.'
	}

	// Custom limits can also be configured via XMLDocument.from_reader_with_options.
	mut custom_reader := FullBufferReader{
		contents: '<a><b><c/></b></a>'.bytes()
	}
	if _ := XMLDocument.from_reader_with_options(mut custom_reader, max_nesting_depth: 2) {
		assert false, 'expected from_reader_with_options to enforce custom max_nesting_depth'
	} else {
		assert err.msg() == 'XML element nesting exceeds the maximum depth of 2.'
	}

	// Non-positive option values fail closed
	if _, _ := XMLDocument.from_string_with_consumed('<r/>', max_nesting_depth: 0) {
		assert false, 'expected non-positive max_nesting_depth to fail'
	} else {
		assert err.msg().contains('positive')
	}

	// Default limits reject oversized entity values on from_string and from_reader
	oversized_entity := '<!DOCTYPE r [<!ENTITY e "' + 'a'.repeat(xml_default_max_entity_value_size + 1) +
		'">]><r>&e;</r>'
	if _ := XMLDocument.from_string(oversized_entity) {
		assert false, 'expected default limit to reject oversized entity value'
	} else {
		assert err.msg().contains('exceeds the maximum size')
	}
	mut reader := FullBufferReader{
		contents: oversized_entity.bytes()
	}
	if _ := XMLDocument.from_reader(mut reader) {
		assert false, 'expected default limit to apply to XMLDocument.from_reader'
	} else {
		assert err.msg().contains('exceeds the maximum size')
	}
}

fn test_unescape_numeric_references() {
	assert unescape_text('&#9;&#10;&#13;&#32;&#x41;&#128512;')! == '\t\n\r A😀'
	for reference in ['&#0;', '&#xD800;', '&#xFFFE;', '&#x110000;', '&#;', '&#x;', '&#-1;',
		'&#999999999999999999999;'] {
		if text := unescape_text(reference) {
			assert false, 'accepted ${reference}: ${text}'
		} else {
			assert err.msg().starts_with('Invalid XML character reference: ')
		}
	}
}

const sample_document = '
<root>
	<a attr="value1">
		<b id="middle-tag" attr="value2">
			<c attr="value3">Text1</c>
			<d attr="value4">Text2</d>
			<e attr="value5">
				<f id="innermost" attr="value6">Text3</f>
				<g attr="value7">Text4</g>
				<h attr="value8">Text5</h>
			</e>
			<i attr="value9">Text6</i>
		</b>
		<j attr="value10">Text7</j>
	</a>
	<k attr="value11">Text8</k>
	<l attr="value12">Text9</l>
</root>
'

fn test_querying() ! {
	doc := XMLDocument.from_string(sample_document)!

	assert doc.root.name == 'root'
	assert doc.root.children.len == 3

	middle_tag := doc.get_element_by_id('middle-tag')?
	assert middle_tag.name == 'b'
	assert middle_tag.attributes['attr'] == 'value2'
	assert middle_tag.children.len == 4

	innermost := middle_tag.get_element_by_id('innermost')?
	assert innermost.name == 'f'
	assert innermost.attributes['attr'] == 'value6'

	for count in 1 .. 13 {
		assert doc.get_elements_by_attribute('attr', 'value${count}').len == 1
	}

	i_tags := doc.get_elements_by_tag('i')
	assert i_tags.len == 1
	assert i_tags[0].name == 'i'
	assert i_tags[0].attributes['attr'] == 'value9'
	assert i_tags[0].children.len == 1
	assert i_tags[0].children[0] as string == 'Text6'
}

fn test_dtd_entity_character_references() ! {
	source := '<!DOCTYPE r [<!ENTITY c "&#169; &#x22;">]><r a="&c;">&c;</r>'
	doc, _ := XMLDocument.from_string_with_consumed(source, max_entity_expansion_bytes: 8)!
	assert doc.root.attributes['a'] == '© "'
	assert doc.root.children[0] as string == '© "'
	assert XMLDocument.from_string(doc.str())!.root.children[0] as string == '© "'
	if _, _ := XMLDocument.from_string_with_consumed(source, max_entity_expansion_bytes: 7) {
		assert false, 'expected decoded entity bytes to count toward the expansion limit'
	}
	if _ := XMLDocument.from_string('<!DOCTYPE r [<!ENTITY c "&#0;">]><r/>') {
		assert false, 'invalid character reference in an unused declaration'
	}
}

fn test_entity_literal_boundaries() ! {
	for space in [' ', '\t', '\r', '\n'] {
		doc := XMLDocument.from_string('<!DOCTYPE r [<!ENTITY a${space}"\'x>y\'"><!ENTITY b "">]><r k="&a;!&b;"/>')!
		assert doc.root.attributes['k'] == "'x>y'!"
	}
	assert parse_error('<!DOCTYPE r [<!ENTITY a "a" extra>]><r/>') != 'parsed without an error'
}

fn test_hyphenated_dtd_element_names() ! {
	assert parse_error('<!DOCTYPE r [<!ELEMENT -bad (#PCDATA)>]><r/>').contains('hyphen')
	doc := XMLDocument.from_string('<!DOCTYPE my-root [<!ELEMENT my-root (my-child)><!ELEMENT my-child\r(#PCDATA)>]><my-root><my-child/></my-root>')!
	doc.validate()!
}

fn test_attribute_spacing_after_equals() ! {
	assert attributes_of('<r a = "a" b=\t\'b\' c=\r\n " c "/>')! == {
		'a': 'a'
		'b': 'b'
		'c': ' c '
	}
	assert parse_error('<r a=  />') != 'parsed without an error'
	assert parse_error('<r a= = "v"/>').contains('Duplicate')
}

fn test_end_tag_xml_whitespace() ! {
	source := '<root><a>ok</a \t></root\r\n>'
	doc := XMLDocument.from_string(source)!
	mut r := io.new_buffered_reader(reader: io.new_string_reader(source), cap: 1)
	assert XMLDocument.from_reader(mut r)!.root == doc.root
	for bad in ['<r></r x>', '<r></rx>', '<r></r '] {
		assert parse_error(bad) != 'parsed without an error'
	}
}

fn test_element_children_ignore_declaration_spacing() ! {
	doc := XMLDocument.from_string('<!DOCTYPE r [<!ELEMENT r ( a ,\t b )>]><r><a/><b/></r>')!
	doc.validate()!
	XMLDocument.from_string(doc.str())!.validate()!
}

fn test_predefined_entity_declarations_validate() ! {
	doc := XMLDocument.from_string('<!DOCTYPE r [<!ENTITY apos "&#39;"><!ENTITY quot "&#34;"><!ENTITY gt "&#62;">]><r>&apos;</r>')!
	doc.validate()!
	bad := XMLDocument.from_string('<!DOCTYPE r [<!ENTITY apos "other">]><r/>')!
	if _ := bad.validate() {
		assert false
	}
}

fn test_first_entity_declaration_wins() ! {
	doc := XMLDocument.from_string('<!DOCTYPE r [<!ENTITY x "first"><!ENTITY x "second">]><r a="&x;">&x;</r>')!
	assert doc.root.attributes['a'] == 'first'
	assert doc.root.children[0] as string == 'first'
	validated := doc.validate()!
	assert XMLDocument.from_string(validated.str())!.root == doc.root
}

fn test_double_escaped_predefined_entities() ! {
	doc := XMLDocument.from_string('<!DOCTYPE r [<!ENTITY amp "&#38;#38;"><!ENTITY lt "&#38;#60;">]><r a="&amp;&lt;">&lt;&amp;</r>')!
	doc.validate()!
	assert doc.root.attributes['a'] == '&<'
	assert doc.root.children[0] as string == '<&'
	assert XMLDocument.from_string(doc.str())!.root == doc.root
}

fn test_dtd_content_models() ! {
	for model in ['ANY', '(a,b*)', '(a|b)+', '(#PCDATA|a|b)*', '(a?,b?)'] {
		doc := XMLDocument.from_string('<!DOCTYPE r [<!ELEMENT r ${model}><!ELEMENT b EMPTY>]><r><a/><b/></r>')!
		doc.validate()!
		assert doc.str().contains(model.replace(',', ', '))
		XMLDocument.from_string(doc.str())!.validate()!
	}
	for model in ['EMPTY', '(a|c)+', '(ANY)'] {
		doc := XMLDocument.from_string('<!DOCTYPE r [<!ELEMENT r ${model}>]><r><b/></r>')!
		if _ := doc.validate() {
			assert false
		}
	}
}

fn test_dtd_skips_unmodeled_declarations() ! {
	doc := XMLDocument.from_string('<!DOCTYPE r [<!-- ] " --><!ATTLIST r id CDATA ">"><!NOTATION fmt SYSTEM "a>b"><!ENTITY e "ok">]><r id="1">&e;</r>')!
	assert doc.root.attributes['id'] == '1'
	assert doc.root.children[0] as string == 'ok'
}

fn test_unicode_dtd_element_names() ! {
	doc := XMLDocument.from_string('<!DOCTYPE straße [<!ELEMENT straße (猫)><!ELEMENT 猫 (#PCDATA)>]><straße><猫>x</猫></straße>')!
	assert doc.root.name == 'straße'
	doc.validate()!
	assert parse_error('<!DOCTYPE r [<!ELEMENT 猫! EMPTY>]><r/>').contains('Invalid character')
}
