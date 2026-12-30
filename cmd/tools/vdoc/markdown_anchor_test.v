module main

import strings
import document as doc

fn test_markdown_contents_links_use_lowercase_heading_anchors() {
	vd := VDoc{
		cfg: Config{}
	}
	mut headings := strings.new_builder(128)
	mut content := strings.new_builder(128)
	nodes := [
		doc.DocNode{
			name:    'MyStruct'
			content: 'pub struct MyStruct {}'
		},
		doc.DocNode{
			name:    'MyStruct.from_file'
			content: 'pub fn MyStruct.from_file() MyStruct'
		},
	]
	mut anchors := map[string]int{}
	vd.write_markdown_content(nodes, mut content, mut headings, 0, true, mut anchors)
	toc := headings.str()
	assert toc.contains('[MyStruct](#mystruct)')
	assert toc.contains('[MyStruct.from_file](#mystructfrom_file)')
	assert content.str().contains('[[Return to contents]](#contents)')
}
