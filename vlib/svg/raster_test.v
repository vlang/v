module svg

fn test_rasterize_rect() {
	mut d := new(40, 40)
	d.rect(5, 5, 30, 30, fill('#ff0000'))
	img := d.rasterize(RasterOptions{ width: 40, height: 40, samples: 2 }) or {
		assert false
		return
	}
	assert img.pix.len == 40 * 40 * 4
	// Center pixel must be opaque red.
	i := 20 * img.stride + 20 * 4
	assert img.pix[i] == 255
	assert img.pix[i + 1] == 0
	assert img.pix[i + 2] == 0
	assert img.pix[i + 3] > 250
	// Corner must remain transparent.
	assert img.pix[3] == 0
}

fn test_rasterize_circle() {
	mut d := new(40, 40)
	d.circle(20, 20, 15, fill('#00ff00'))
	img := d.rasterize(RasterOptions{ width: 40, height: 40, samples: 2 }) or {
		assert false
		return
	}
	i := 20 * img.stride + 20 * 4
	assert img.pix[i] == 0
	assert img.pix[i + 1] == 255
	assert img.pix[i + 3] > 250
	assert img.pix[3] == 0
}

fn test_stroke_only() {
	mut d := new(40, 40)
	d.rect(10, 10, 20, 20, fill('none'), stroke('#000000'), stroke_width(2))
	img := d.rasterize(RasterOptions{ width: 40, height: 40 }) or {
		assert false
		return
	}
	edge := 20 * img.stride + 10 * 4 + 3
	center := 20 * img.stride + 20 * 4 + 3
	assert img.pix[edge] > 0
	assert img.pix[center] == 0
}

fn test_evenodd_across_subpaths() {
	doc := parse_svg('<svg width="100" height="100"><path d="M10 10 H90 V90 H10 Z M30 30 H70 V70 H30 Z" fill="#ff0000" fill-rule="evenodd"/></svg>') or {
		assert false
		return
	}
	img := doc.rasterize(RasterOptions{
		width:  100
		height: 100
	}) or {
		assert false
		return
	}
	i := 50 * img.stride + 50 * 4
	assert img.pix[i + 3] == 0
}

fn test_rasterize_uses_requested_viewport() {
	doc := parse_svg('<svg width="900" height="600" viewBox="0 0 100 100"><rect width="100" height="100" fill="#00ff00"/></svg>') or {
		assert false
		return
	}
	img := doc.rasterize(RasterOptions{ width: 50, height: 50 }) or {
		assert false
		return
	}
	assert img.pix.len == 50 * 50 * 4
	i := 25 * img.stride + 25 * 4 + 3
	assert img.pix[i] > 250
}

fn test_gradient_sampling() {
	mut g := Gradient{
		id:    'g'
		x1:    0
		y1:    0
		x2:    1
		y2:    0
		units: .object_bbox
	}
	g.stops << Stop{ offset: 0, color: rgb(0, 0, 0) }
	g.stops << Stop{ offset: 1, color: rgb(255, 255, 255) }
	c0 := gradient_color(g, 0)
	c1 := gradient_color(g, 1)
	assert c0.r == 0
	assert c1.r == 255
}

fn test_initial_fill_is_black() {
	doc := parse_svg('<svg width="10" height="10"><rect width="10" height="10"/></svg>') or {
		assert false
		return
	}
	img := doc.rasterize(RasterOptions{ width: 10, height: 10 }) or {
		assert false
		return
	}
	i := 5 * img.stride + 5 * 4
	assert img.pix[i] == 0
	assert img.pix[i + 1] == 0
	assert img.pix[i + 2] == 0
	assert img.pix[i + 3] > 250
}

fn test_explicit_fill_none_stays_transparent() {
	doc := parse_svg('<svg width="10" height="10"><rect width="10" height="10" fill="none"/></svg>') or {
		assert false
		return
	}
	img := doc.rasterize(RasterOptions{ width: 10, height: 10 }) or {
		assert false
		return
	}
	i := 5 * img.stride + 5 * 4 + 3
	assert img.pix[i] == 0
}

fn test_inherited_group_fill() {
	doc := parse_svg('<svg width="10" height="10"><g fill="red"><rect width="10" height="10"/></g></svg>') or {
		assert false
		return
	}
	scene := flatten_document(&doc, FlattenOptions{}) or {
		assert false
		return
	}
	assert scene.items.len == 1
	assert scene.items[0].fill.kind == .color
	assert scene.items[0].fill.color.r == 255
	img := doc.rasterize(RasterOptions{ width: 10, height: 10 }) or {
		assert false
		return
	}
	i := 5 * img.stride + 5 * 4
	assert img.pix[i] == 255
	assert img.pix[i + 3] > 250
}

fn test_filter_isolated_to_element() {
	doc := parse_svg('<svg width="20" height="10"><rect x="0" y="0" width="10" height="10" fill="red"/><defs><filter id="f"><feFlood flood-color="blue"/></filter></defs><rect x="10" y="0" width="10" height="10" fill="green" filter="url(#f)"/></svg>') or {
		assert false
		return
	}
	img := doc.rasterize(RasterOptions{ width: 20, height: 10 }) or {
		assert false
		return
	}
	left := 5 * img.stride + 5 * 4
	assert img.pix[left] == 255
	assert img.pix[left + 1] == 0
	assert img.pix[left + 2] == 0
	right := 5 * img.stride + 15 * 4
	assert img.pix[right + 2] == 255
	assert img.pix[right] == 0
}

fn test_pattern_reference_renders() {
	doc := parse_svg('<svg width="10" height="10"><defs><pattern id="p" width="10" height="10"><rect width="10" height="10" fill="red"/></pattern></defs><rect width="10" height="10" fill="url(#p)"/></svg>') or {
		assert false
		return
	}
	scene := flatten_document(&doc, FlattenOptions{}) or {
		assert false
		return
	}
	assert scene.items.len == 1
	assert scene.items[0].fill.kind == .reference
	assert scene.items[0].fill.ref_id == 'p'
	img := doc.rasterize(RasterOptions{ width: 10, height: 10 }) or {
		assert false
		return
	}
	i := 5 * img.stride + 5 * 4
	assert img.pix[i] == 255
	assert img.pix[i + 3] > 0
}

fn test_mask_hides_and_shows() {
	hidden := parse_svg('<svg width="10" height="10"><defs><mask id="m"><rect width="10" height="10" fill="black"/></mask></defs><rect width="10" height="10" fill="red" mask="url(#m)"/></svg>') or {
		assert false
		return
	}
	img := hidden.rasterize(RasterOptions{ width: 10, height: 10 }) or {
		assert false
		return
	}
	assert img.pix[5 * img.stride + 5 * 4 + 3] == 0
	shown := parse_svg('<svg width="10" height="10"><defs><mask id="m"><rect width="10" height="10" fill="white"/></mask></defs><rect width="10" height="10" fill="red" mask="url(#m)"/></svg>') or {
		assert false
		return
	}
	img2 := shown.rasterize(RasterOptions{ width: 10, height: 10 }) or {
		assert false
		return
	}
	i := 5 * img2.stride + 5 * 4
	assert img2.pix[i] == 255
	assert img2.pix[i + 3] > 250
}

fn test_viewbox_none_fills_viewport() {
	doc := parse_svg('<svg width="100" height="50" viewBox="0 0 10 10" preserveAspectRatio="none"><rect width="10" height="10" fill="red"/></svg>') or {
		assert false
		return
	}
	img := doc.rasterize(RasterOptions{ width: 100, height: 50 }) or {
		assert false
		return
	}
	// Far corner must be painted: independent x/y scales stretch 10x10 to 100x50.
	i := 49 * img.stride + 99 * 4
	assert img.pix[i] == 255
	assert img.pix[i + 3] > 250
}

fn test_tiny_dash_period_strokes_solid() {
	// A sub-pixel dash period used to take one step per dash and hang.
	doc := parse_svg('<svg width="10" height="10"><path d="M0 0 L10000 10000" stroke="red" stroke-dasharray="0.0000001"/></svg>') or {
		assert false
		return
	}
	img := doc.rasterize(RasterOptions{}) or {
		assert false
		return
	}
	i := 5 * img.stride + 5 * 4
	assert img.pix[i] == 255
	assert img.pix[i + 3] > 0
}

fn test_dense_dashes_on_long_path_are_bounded() {
	doc := parse_svg('<svg width="10" height="10"><path d="M0 5 L100000000 5" stroke="red" stroke-width="2" stroke-dasharray="0.5"/></svg>') or {
		assert false
		return
	}
	img := doc.rasterize(RasterOptions{}) or {
		assert false
		return
	}
	assert img.pix[5 * img.stride + 5 * 4 + 3] > 0
}

fn test_odd_dash_array_repeats_whole_list() ! {
	doc := parse_svg('<svg width="70" height="10"><path d="M0 5H70" stroke="black" stroke-width="2" stroke-dasharray="5 3 20"/></svg>')!
	img := doc.rasterize(RasterOptions{ width: 70, height: 10 })!
	// 5 3 20 becomes 5 3 20 5 3 20, with a period of 56.
	for x in [2, 10, 34, 58] {
		assert img.pix[5 * img.stride + x * 4 + 3] == 255
	}
	for x in [6, 30, 50, 62] {
		assert img.pix[5 * img.stride + x * 4 + 3] == 0
	}
}

fn test_regular_dashes_still_gap() {
	doc := parse_svg('<svg width="40" height="10"><path d="M0 5 L40 5" stroke="red" stroke-width="2" stroke-dasharray="10"/></svg>') or {
		assert false
		return
	}
	img := doc.rasterize(RasterOptions{}) or {
		assert false
		return
	}
	assert img.pix[4 * img.stride + 5 * 4 + 3] > 200
	assert img.pix[4 * img.stride + 15 * 4 + 3] == 0
}
