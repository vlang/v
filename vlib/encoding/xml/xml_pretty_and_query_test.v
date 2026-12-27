module xml

fn test_doctype_pretty_str_forms() {
	system := DocumentType{
		name: 'root'
		dtd:  '"foo.dtd"'
	}
	assert system.pretty_str('') == '<!DOCTYPE root SYSTEM "foo.dtd">\n'

	external := DocumentType{
		name:        'html'
		external_id: 'PUBLIC "-//W3C//DTD"'
	}
	assert external.pretty_str('') == '<!DOCTYPE html PUBLIC "-//W3C//DTD">\n'

	elements := [DTDListItem(DTDElement{
		name:       'root'
		definition: ['#PCDATA']
	}), DTDListItem(DTDEntity{
		name:  'e'
		value: 'x'
	})]
	with_list := DocumentType{
		name: 'root'
		dtd:  DocumentTypeDefinition{
			list: elements
		}
	}
	assert with_list.pretty_str('') == '<!DOCTYPE root [\n<!ELEMENT root (#PCDATA)>\n<!ENTITY e "x">\n]>\n'

	with_external_and_list := DocumentType{
		name:        'root'
		external_id: '"id"'
		dtd:         DocumentTypeDefinition{
			list: elements
		}
	}
	assert with_external_and_list.pretty_str('') == '<!DOCTYPE root "id" [\n<!ELEMENT root (#PCDATA)>\n<!ENTITY e "x">\n]>\n'

	empty_list := DocumentType{
		name: 'root'
		dtd:  DocumentTypeDefinition{}
	}
	assert empty_list.pretty_str('') == ''
	empty_string := DocumentType{
		name: 'root'
		dtd:  ''
	}
	assert empty_string.pretty_str('') == ''
	assert []DTDListItem{}.pretty_str('') == ''
}

fn test_document_pretty_str_writes_comments() {
	doc := XMLDocument.from_string('<?xml version="1.0"?><!-- hello --><!-- world --><root/>')!
	assert doc.pretty_str('  ') == '<?xml version="1.0" encoding="UTF-8"?>\n<!-- hello -->\n<!-- world -->\n<root/>'
}

fn test_parse_attributes_with_trailing_spaces() {
	doc := XMLDocument.from_string('<root a="1" ></root>')!
	assert doc.root.name == 'root'
	assert doc.root.attributes['a'] or { '' } == '1'
}

fn test_prolog_question_mark_inside_a_value() {
	doc := XMLDocument.from_string('<?xml version="1.0" encoding="a?b"?><root/>')!
	assert doc.encoding == 'a?b'
}

fn test_query_on_a_leaf_node() {
	leaf := XMLNode{
		name: 'leaf'
	}
	assert leaf.get_element_by_id('x') == none
	assert leaf.get_elements_by_attribute('id', 'x') == []
}

// A document whose DOCTYPE carries no DTD list validates as itself.
fn test_validate_with_a_system_doctype_returns_the_document() {
	doc := XMLDocument.from_string('<!DOCTYPE root SYSTEM "root.dtd"><root/>')!
	validated := doc.validate()!
	assert validated.root.name == 'root'
}

fn test_entity_containing_double_quotes_round_trips() ! {
	doc := XMLDocument.from_string('<!DOCTYPE r [<!ENTITY e \'"x"\'>]><r k="&e;"/>')!
	assert doc.root.attributes['k'] == '"x"'
	for rendered in [doc.str(), doc.pretty_str('  ')] {
		assert XMLDocument.from_string(rendered)!.root == doc.root
	}
}
