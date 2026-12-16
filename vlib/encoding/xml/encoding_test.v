module xml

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
