module svg

import encoding.xml

fn test_builder_roundtrip() {
	mut d := new(200, 100)
	d.circle(50, 50, 20, fill('#f00'), stroke('black'), stroke_width(2))
	d.rect(0, 0, 10, 10)
	d.text(5, 15, 'Hi', font_size(12))
	d.set_style('.x', 'fill', 'blue')
	out := d.to_svg(WriteOptions{ minify: true })
	assert out.contains('<circle')
	assert out.contains('fill: #f00')
	assert out.contains('>Hi</text>')
	parsed := parse_svg(out) or {
		assert false
		return
	}
	assert parsed.root.children.len == 4
	assert parsed.root.children[0].tag == 'style'
	assert parsed.root.children[1].tag == 'circle'
	assert parsed.css.len == 1
}

fn test_parse_css_and_cascade() {
	doc := parse_svg('<svg xmlns="http://www.w3.org/2000/svg"><style>.a{fill:red}.b{fill:blue}</style><rect class="a b" id="r"/></svg>') or {
		assert false
		return
	}
	assert doc.css.len == 2
	r := doc.root.children[1]
	style := cascade_style(&r, doc.css)
	assert style.get('fill') == 'blue'
	r2 := parse_svg('<svg><style>#r{fill:green}</style><rect id="r"/></svg>') or {
		assert false
		return
	}
	el := r2.root.children[1]
	assert cascade_style(&el, r2.css).get('fill') == 'green'
}

fn test_cascade_specificity_per_property() {
	doc := parse_svg('<svg><style>#r { fill: red } rect { stroke: blue; stroke-width: 2 }</style><rect id="r" width="10" height="10"/></svg>') or {
		assert false
		return
	}
	el := doc.root.find('r') or {
		assert false
		return
	}
	style := cascade_style(el, doc.css)
	assert style.get('fill') == 'red'
	assert style.get('stroke') == 'blue'
	assert style.get('stroke-width') == '2'
	rev := parse_svg('<svg><style>rect { stroke: blue; stroke-width: 2 } #r { fill: red }</style><rect id="r" width="10" height="10"/></svg>') or {
		assert false
		return
	}
	el2 := rev.root.find('r') or {
		assert false
		return
	}
	style2 := cascade_style(el2, rev.css)
	assert style2.get('fill') == 'red'
	assert style2.get('stroke') == 'blue'
	assert style2.get('stroke-width') == '2'
}

fn test_gradient_stop_percentages() ! {
	doc := parse_svg('<svg><linearGradient id="g">
		<stop offset="0%" stop-color="red"/>
		<stop offset="0.25"/>
		<stop offset="50%" stop-color="lime"/>
		<stop offset="100%" stop-color="blue"/>
		<stop offset="125%"/>
	</linearGradient></svg>')!
	g := gradient_from_element(&doc.root.children[0])!
	assert g.stops.map(it.offset) == [0.0, 0.25, 0.5, 1.0, 1.0]
	assert gradient_color(g, 0.5) == rgb(0, 255, 0)
}

fn test_gradient_midpoint_is_interpolated() {
	mut g := Gradient{}
	g.stops << Stop{ offset: 0, color: rgb(255, 0, 0) }
	g.stops << Stop{ offset: 1, color: rgb(0, 0, 255) }
	mid := gradient_color(g, 0.5)
	assert mid.r > 100 && mid.r < 160
	assert mid.b > 100 && mid.b < 160
	assert mid.r == mid.b
}

fn test_group_clip_and_dash_are_inherited() {
	doc := parse_svg('<svg><defs><clipPath id="c"><circle cx="50" cy="50" r="20"/></clipPath></defs><g clip-path="url(#c)"><line x1="0" y1="0" x2="100" y2="100" stroke-dasharray="20 10" stroke="black"/></g></svg>') or {
		assert false
		return
	}
	scene := flatten_document(&doc, FlattenOptions{}) or {
		assert false
		return
	}
	assert scene.items.len == 1
	assert scene.items[0].clip_ids.len == 1
	assert scene.items[0].clip_ids[0] == 'c'
	assert scene.items[0].dash_array.len == 2
}

fn test_escape() {
	assert escape_attr('a&b"c') == 'a&amp;b&quot;c'
	assert escape_text('<x>') == '&lt;x&gt;'
}

fn test_compound_and_descendant_selectors() ! {
	doc := parse_svg('<svg><style>g .a.b {fill:red} rect .a {fill:blue}</style><g class="outer"><g><rect id="logo" class="a b"/></g></g></svg>')!
	r := doc.root.find('logo') or { return error('missing rect') }
	assert selector_matches(r, 'svg .outer rect#logo.a.b')
	assert selector_matches(r, 'g\tg rect')
	assert !selector_matches(r, 'rect .a')
	assert !selector_matches(r, 'g g g rect')
	assert !selector_matches(r, '.a.c')
	assert cascade_style(r, doc.css).get('fill') == 'red'
	ids, classes, types := specificity('g.outer rect#logo.a.b')
	assert [ids, classes, types] == [1, 3, 2]
	mut group := elem('g')
	group.add(elem('rect'))
	group.set_attr('class', 'blue')
	assert selector_matches(&group.children[0], '.blue rect')
	group.remove_attr('class')
	assert !selector_matches(&group.children[0], '.blue rect')
}

fn test_reused_subtree_has_distinct_ancestors() {
	mut left := elem('g')
	mut right := elem('g')
	left.set_attr('id', 'left')
	right.set_attr('id', 'right')
	mut group := elem('g')
	group.add(elem('rect'))
	left.add(group)
	right.add(group)
	assert selector_matches(&left.children[0].children[0], '#left rect')
	assert !selector_matches(&left.children[0].children[0], '#right rect')
	assert selector_matches(&right.children[0].children[0], '#right rect')
	assert !selector_matches(&group.children[0], '#right rect')
}

fn test_parsed_style_is_serialized_once() ! {
	src := '<svg><rect id="r" style="fill:red; stroke: blue"/></svg>'
	fast_doc := parse_svg(src)!
	xml_doc := xml.XMLDocument.from_string(src)!
	fallback_doc := document_from_root(from_xml_node(xml_doc.root))!
	mut docs := [fast_doc, fallback_doc]
	for mut doc in docs {
		for minify in [false, true] {
			out := doc.to_svg(WriteOptions{ minify: minify })
			assert out.count(' style="') == 1
			assert xml.XMLDocument.from_string(out)!.root.name == 'svg'
			reparsed := parse_svg(out)!
			assert reparsed.root.children[0].style.get('fill') == 'red'
			assert reparsed.root.children[0].style.get('stroke') == 'blue'
		}
		doc.root.children[0].style.set('fill', 'green')
		out := doc.to_svg(WriteOptions{ minify: true })
		assert out.count(' style="') == 1
		assert out.contains('style="fill: green; stroke: blue"')
		assert !out.contains('fill:red')
	}
}

fn test_serialize_raw_style_without_parsed_properties() {
	mut e := elem('rect')
	e.set_attr('style', 'fill:red')
	assert e.to_svg(WriteOptions{ minify: true }) == '<rect style="fill:red"/>'
}
