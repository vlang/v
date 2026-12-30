module svg

import image

fn regression_pix(img image.RGBA, x int, y int) []u8 {
	i := y * img.stride + x * 4
	return [img.pix[i], img.pix[i + 1], img.pix[i + 2], img.pix[i + 3]]
}

fn test_drop_shadow_keeps_source_and_adds_shadow() ! {
	doc := parse_svg('<svg width="100" height="100"><filter id="f"><feDropShadow dx="10" dy="10" stdDeviation="2" flood-color="black"/></filter><rect x="20" y="20" width="40" height="40" fill="red" filter="url(#f)"/></svg>')!
	img := doc.rasterize(RasterOptions{ width: 100, height: 100 })!
	orig := regression_pix(img, 22, 22)
	assert orig[0] > 200 && orig[3] > 200
	shadow := regression_pix(img, 62, 62)
	assert shadow[3] > 0 && shadow[0] < 50 && shadow[1] < 50 && shadow[2] < 50
}

fn test_filter_region_extends_beyond_shape() ! {
	doc := parse_svg('<svg width="100" height="100"><filter id="f"><feOffset dx="30" dy="0"/></filter><rect x="10" y="10" width="30" height="30" fill="red" filter="url(#f)"/></svg>')!
	img := doc.rasterize(RasterOptions{ width: 100, height: 100 })!
	p := regression_pix(img, 41, 20)
	assert p[0] > 200 && p[3] > 200
}

fn test_gaussian_blur_does_not_darken_edges() ! {
	doc := parse_svg('<svg width="100" height="100"><filter id="f"><feGaussianBlur stdDeviation="5"/></filter><rect x="20" y="20" width="60" height="60" fill="red" filter="url(#f)"/></svg>')!
	img := doc.rasterize(RasterOptions{ width: 100, height: 100 })!
	p := regression_pix(img, 20, 50)
	assert p[0] > 200
	assert p[3] > 50 && p[3] < 255
}

fn test_color_matrix_types() ! {
	matrix := parse_svg('<svg width="10" height="10"><filter id="f"><feColorMatrix type="matrix" values="0 0 0 0 0  0 0 0 0 1  0 0 0 0 0  0 0 0 1 0"/></filter><rect width="10" height="10" fill="red" filter="url(#f)"/></svg>')!
	assert regression_pix(matrix.rasterize(RasterOptions{ width: 10, height: 10 })!, 5, 5)[1] > 200
	hue := parse_svg('<svg width="10" height="10"><filter id="f"><feColorMatrix type="hueRotate" values="120"/></filter><rect width="10" height="10" fill="red" filter="url(#f)"/></svg>')!
	hp := regression_pix(hue.rasterize(RasterOptions{ width: 10, height: 10 })!, 5, 5)
	assert hp[0] == 0 && hp[1] > 50 && hp[2] == 0
	lum := parse_svg('<svg width="10" height="10"><filter id="f"><feColorMatrix type="luminanceToAlpha"/></filter><rect width="10" height="10" fill="red" filter="url(#f)"/></svg>')!
	lp := regression_pix(lum.rasterize(RasterOptions{ width: 10, height: 10 })!, 5, 5)
	assert lp[0] == 0 && lp[1] == 0 && lp[2] == 0 && lp[3] > 40 && lp[3] < 70
}

fn test_color_matrix_saturate_clamps() ! {
	doc := parse_svg('<svg width="10" height="10"><filter id="f"><feColorMatrix type="saturate" values="2"/></filter><rect width="10" height="10" fill="#c80000" filter="url(#f)"/></svg>')!
	p := regression_pix(doc.rasterize(RasterOptions{ width: 10, height: 10 })!, 5, 5)
	assert p[0] == 255 && p[1] == 0
}

fn test_blend_multiply_and_screen() ! {
	mult := parse_svg('<svg width="10" height="10"><filter id="f"><feBlend mode="multiply" in="SourceGraphic" in2="SourceGraphic"/></filter><rect width="10" height="10" fill="red" filter="url(#f)"/></svg>')!
	p := regression_pix(mult.rasterize(RasterOptions{ width: 10, height: 10 })!, 5, 5)
	assert p[0] > 200 && p[1] < 50
	screen := parse_svg('<svg width="10" height="10"><filter id="f"><feBlend mode="screen" in="SourceGraphic" in2="SourceGraphic"/></filter><rect width="10" height="10" fill="red" filter="url(#f)"/></svg>')!
	sp := regression_pix(screen.rasterize(RasterOptions{ width: 10, height: 10 })!, 5, 5)
	assert sp[0] > 200 && sp[1] < 50
}

fn test_composite_operators_change_pixels() ! {
	in_doc := parse_svg('<svg width="10" height="10"><filter id="f"><feComposite operator="in" in="SourceGraphic" in2="SourceGraphic"/></filter><rect width="10" height="10" fill="red" filter="url(#f)"/></svg>')!
	assert regression_pix(in_doc.rasterize(RasterOptions{ width: 10, height: 10 })!, 5, 5)[0] > 200
	out_doc := parse_svg('<svg width="10" height="10"><filter id="f"><feComposite operator="out" in="SourceGraphic" in2="SourceGraphic"/></filter><rect width="10" height="10" fill="red" filter="url(#f)"/></svg>')!
	assert regression_pix(out_doc.rasterize(RasterOptions{ width: 10, height: 10 })!, 5, 5)[3] == 0
	f := Filter{ primitives: [FilterPrimitive{ kind: .composite }] }
	assert filter_is_supported(f)
}

fn test_animation_inside_idless_element() ! {
	doc := parse_svg('<svg><circle r="10"><animate attributeName="r" from="10" to="20" dur="2s"/></circle></svg>')!
	fr := snapshot_at(&doc, 1.0)!
	assert fr.root.children[0].get_attr('r') == '15'
}

fn test_animate_motion_moves_target() ! {
	doc := parse_svg('<svg><rect id="r" width="1" height="1"/><animateMotion href="#r" path="M0 0L10 0" dur="2s"/></svg>')!
	fr := snapshot_at(&doc, 1.0)!
	assert fr.root.children[0].get_attr('transform').contains('translate(5')
}

fn test_set_without_dur_stays_set() ! {
	doc := parse_svg('<svg><rect id="r" fill="red"/><set href="#r" attributeName="fill" to="blue" begin="1s"/></svg>')!
	fr := snapshot_at(&doc, 5.0)!
	assert fr.root.children[0].get_attr('fill') == 'blue'
	explicit := parse_svg('<svg><rect id="r" fill="red"/><set href="#r" attributeName="fill" to="blue" begin="1s" dur="indefinite"/></svg>')!
	fr2 := snapshot_at(&explicit, 5.0)!
	assert fr2.root.children[0].get_attr('fill') == 'blue'
}

fn test_repeat_dur_repeats_and_shorter_wins() ! {
	doc := parse_svg('<svg><rect id="r" x="0"/><animate href="#r" attributeName="x" from="0" to="10" dur="2s" repeatDur="6s"/></svg>')!
	fr := snapshot_at(&doc, 5.0)!
	assert fr.root.children[0].get_attr('x') == '5'
	shorter := parse_svg('<svg><rect id="r" x="0"/><animate href="#r" attributeName="x" from="0" to="10" dur="2s" repeatCount="10" repeatDur="3s"/></svg>')!
	assert snapshot_at(&shorter, 2.5)!.root.children[0].get_attr('x') == '2.5'
	assert snapshot_at(&shorter, 5.0)!.root.children[0].get_attr('x') == '0'
}

fn test_additive_sum_transform() ! {
	doc := parse_svg('<svg><rect id="r" transform="translate(100 0)"/><animateTransform href="#r" attributeName="transform" type="rotate" from="0" to="90" dur="2s" additive="sum"/></svg>')!
	fr := snapshot_at(&doc, 1.0)!
	assert fr.root.children[0].get_attr('transform') == 'translate(100 0) rotate(45)'
}

fn test_to_only_animation_starts_from_base() ! {
	doc := parse_svg('<svg><rect id="r" x="0"/><animate href="#r" attributeName="x" to="10" dur="2s"/></svg>')!
	fr := snapshot_at(&doc, 1.0)!
	assert fr.root.children[0].get_attr('x') == '5'
}

fn test_key_splines_ease_progress() ! {
	doc := parse_svg('<svg><rect id="r" x="0"/><animate href="#r" attributeName="x" values="0;100" keyTimes="0;1" calcMode="spline" keySplines="0.9 0 1 1" dur="1s"/></svg>')!
	fr := snapshot_at(&doc, 0.5)!
	x := parse_number(fr.root.children[0].get_attr('x')) or { 999 }
	assert x < 40 && x > 0
}

fn test_css_keyframes_evaluated_by_snapshot() ! {
	doc := parse_svg('<svg><style>@keyframes k { from { opacity: 0 } to { opacity: 1 } } #r { animation: k 2s linear }</style><rect id="r"/></svg>')!
	fr := snapshot_at(&doc, 1.0)!
	assert fr.root.children[1].style.get('opacity') == '0.5'
}

fn test_keyframe_selector_lists() {
	k := parse_keyframes('@keyframes a { 50%, 100% { opacity: 1 } }')
	assert k['a'].len == 2
	assert k['a'][0].offset == 0.5
	assert k['a'][1].offset == 1.0
}

fn test_animation_overrides_inline_style() ! {
	doc := parse_svg('<svg width="10" height="10"><rect id="r" width="10" height="10" style="fill:red"/><animate href="#r" attributeName="fill" from="red" to="blue" dur="1s" fill="freeze"/></svg>')!
	fr := snapshot_at(&doc, 2.0)!
	p := regression_pix(fr.rasterize(RasterOptions{ width: 10, height: 10 })!, 5, 5)
	assert p[0] < 50 && p[2] > 200
}

fn test_flood_clips_to_pixels_overlapping_filter_region() {
	f := Filter{
		x:          0
		y:          0
		w:          1
		h:          1
		primitives: [FilterPrimitive{ kind: .flood }]
	}
	for origin in [f32(1.25), 1.0, -0.5, 3.5] {
		mut img := image.new_rgba(image.rect(0, 0, 4, 4))
		for i in 0 .. img.pix.len {
			img.pix[i] = 255
		}
		apply_filter(mut img, f, Rect{ x: origin, y: origin, w: 1, h: 1 })
		for y in 0 .. 4 {
			for x in 0 .. 4 {
				inside := x + 1 > origin && x < origin + 1 && y + 1 > origin && y < origin + 1
				expected := if inside { [u8(0), 0, 0, 255] } else { [u8(0), 0, 0, 0] }
				assert regression_pix(img, x, y) == expected, 'origin ${origin}, pixel (${x}, ${y})'
			}
		}
	}
}
