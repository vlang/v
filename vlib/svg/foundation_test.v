module svg

fn test_scan_number() {
	n := scan_number('10-20abc', 0) or {
		assert false
		return
	}
	assert n.value == 10
	assert n.consumed == 2
	n2 := scan_number('-3.5e2', 0) or {
		assert false
		return
	}
	assert n2.value == -350
	assert n2.consumed == 6
}

fn test_hsl_hue_units() ! {
	assert parse_color('hsl(120deg, 100%, 50%)')! == rgb(0, 255, 0)
	for hue in ['180', '200grad', '3.141592653589793rad', '0.5turn'] {
		assert parse_color('hsla(${hue}, 100%, 50%, 0.5)')! == rgba(0, 255, 255, 128)
	}
	if _ := parse_color('hsl(120px, 100%, 50%)') {
		assert false
	}
}

fn test_colors() {
	c := parse_color('#f00')!
	assert c.r == 255 && c.g == 0 && c.b == 0 && c.a == 255
	c2 := parse_color('rgb(10, 20, 30)')!
	assert c2.r == 10 && c2.g == 20 && c2.b == 30
	c3 := parse_color('rgba(0,0,0,0.5)')!
	assert c3.a == 128
	c4 := parse_color('rebeccapurple')!
	assert c4.r == 102 && c4.g == 51 && c4.b == 153
	c5 := parse_color('hsl(0, 100%, 50%)')!
	assert c5.r == 255 && c5.g == 0 && c5.b == 0
	assert parse_color('none')!.kind == .none
	assert parse_color('currentColor')!.kind == .current_color
}

fn test_transform() {
	t := parse_transform('translate(10,20) scale(2)')!
	assert parse_transform('translate(10,20),scale(2)')! == t
	assert parse_transform('translate(10,20) , scale(2)')! == t
	p := t.apply(vec2(1, 1))
	assert p.x == 12 && p.y == 22
	inv := t.inverse() or {
		assert false
		return
	}
	back := inv.apply(p)
	assert back.x == 1 && back.y == 1
}

fn test_transform_rejects_misplaced_commas() {
	for input in [',scale(2)', 'scale(2),', 'scale(2),,scale(3)'] {
		if _ := parse_transform(input) {
			assert false, input
		}
	}
}

fn test_length_angle_viewbox() {
	l := parse_length('50%')!
	assert l.to_px(96, 16, 200) == 100
	a := parse_angle('0.5turn')!
	assert a.to_deg() == 180
	vb := parse_viewbox('0 0 100 50')!
	m := vb.matrix_for(rect(0, 0, 200, 200), AspectRatio{})
	assert m.apply(vec2(100, 50)).x == 200
}

fn test_length_units_are_case_insensitive() {
	assert parse_length('40Q')! == Length{ val: 40, unit: .q }
	assert parse_length('10PX')! == Length{ val: 10, unit: .px }
	assert parse_length('2Em')! == Length{ val: 2, unit: .em }
}

fn test_preserve_aspect_ratio_modes() ! {
	for value in ['none', 'none meet', 'none  slice'] {
		doc := parse_svg('<svg preserveAspectRatio="${value}"/>')!
		assert doc.preserve == AspectRatio{ align: .none }
	}
	assert parse_aspect_ratio('xMidYMid  slice')!.slice
	assert parse_aspect_ratio('xMinYMin\tmeet')!.align == .xmin_ymin
	for value in ['none invalid', 'none meet slice'] {
		if _ := parse_aspect_ratio(value) {
			assert false
		}
	}
}

fn test_viewbox_none_uses_independent_scales() {
	vb := parse_viewbox('0 0 10 10')!
	m := vb.matrix_for(rect(0, 0, 100, 50), AspectRatio{ align: .none })
	end := m.apply(vec2(10, 10))
	assert end.x == 100
	assert end.y == 50
	assert m.apply(vec2(0, 0)).x == 0
}

fn test_path_parse_compact() {
	p := parse_path('M10-20A5.5.3-4 110-.1')!
	assert p.cmds.len == 2
	assert p.cmds[1].kind == .a_arc
	assert p.cmds[1].vals[0] == 5.5
	assert p.cmds[1].vals[1] == 0.3
	assert p.cmds[1].vals[5] == 0
	assert p.cmds[1].vals[6] == -0.1
}

fn test_path_implicit() {
	p := parse_path('M0 0 L10 0 10 10 0 10 Z')!
	assert p.cmds.len == 5
	assert p.cmds[4].kind == .close
}

fn test_path_moveto_repeats_become_lineto() {
	p := parse_path('M0 0 10 0 10 10z')!
	assert p.cmds.len == 4
	assert p.cmds[0].kind == .move_to
	assert p.cmds[1].kind == .line_to
	assert p.cmds[1].vals[0] == 10
	assert p.cmds[2].kind == .line_to
	assert p.cmds[3].kind == .close
	q := parse_path('m0 0 10 0 10 10z')!
	assert q.cmds.len == 4
	assert q.cmds[0].kind == .move_to
	assert q.cmds[1].kind == .line_to
	assert q.cmds[1].relative
	assert q.cmds[2].kind == .line_to
}

fn test_skew_axes_match_svg() {
	// SVG skewX(45) maps (0,10) -> (10,10); skewY(45) maps (10,0) -> (10,10).
	t := Transform.shear(45, 0)
	p := t.apply(vec2(0, 10))
	assert p.x > 9.9 && p.x < 10.1
	assert p.y > 9.9 && p.y < 10.1
	t2 := Transform.shear(0, 45)
	p2 := t2.apply(vec2(10, 0))
	assert p2.x > 9.9 && p2.x < 10.1
	assert p2.y > 9.9 && p2.y < 10.1
}

fn test_path_close_trailing_token_terminates() {
	// Regression: a token after Z used to be re-read forever.
	if p := parse_path('M0 0 Z 10 10') {
		assert p.cmds.len == 1
	}
}

fn test_path_bounds_flatten() {
	p := parse_path('M0 0 L10 0 L10 10 Z')!
	b := p.bounds()
	assert b.x == 0 && b.y == 0 && b.w == 10 && b.h == 10
	lines := p.flatten(0.1)
	assert lines.len == 1
	assert lines[0].len >= 3
}

fn test_flatten_long_straight_segments() {
	p := parse_path('M0 0L1000 0H2000V1000Z')!
	lines := p.flatten(0.1)
	assert lines[0].len == 5
	assert lines == [[vec2(0, 0), vec2(1000, 0), vec2(2000, 0), vec2(2000, 1000), vec2(0, 0)]]

	// Transform converts a line to a cubic, so its flatness also matters.
	c := parse_path('M0 0 C250 0 750 0 1000 0')!
	assert c.flatten(0.1) == [[vec2(0, 0), vec2(1000, 0)]]
	t := parse_path('M0 0 L1000 0')!.transform(Transform.identity())
	assert t.flatten(0.1) == [[vec2(0, 0), vec2(1000, 0)]]
}

fn test_flatten_retains_collinear_overshoot_and_curvature() {
	p := parse_path('M0 0 C-30 0 40 0 10 0')!
	points := p.flatten(0.1)[0]
	assert points[0] == vec2(0, 0)
	assert points.last() == vec2(10, 0)
	assert points.any(it.x < 0)
	assert points.any(it.x > 10)

	c := parse_path('M0 0 C0 100 100 100 100 0')!
	curve := c.flatten(0.1)[0]
	assert curve.len > 2
	assert curve.any(it.y >= 74.9)

	loop := parse_path('M0 0 C5 10 -5 10 0 0')!
	assert loop.flatten(0.1)[0].len > 2
}

fn test_path_bounds_excludes_unused_points() {
	line := parse_path('M10 10L20 20')!.bounds()
	assert line == rect(10, 10, 10, 10)

	quad := parse_path('M10 10 Q20 30 40 20')!.bounds()
	assert quad == rect(10, 10, 30, 20)

	cubic := parse_path('M10 20 C15 5 35 40 50 25')!.bounds()
	assert cubic == rect(10, 5, 40, 35)

	arc := parse_path('M10 20 A5 5 0 0 1 30 40')!.bounds()
	assert arc == rect(10, 20, 20, 20)

	closed := parse_path('M10 10 L30 10 L30 40 Z')!.bounds()
	assert closed == rect(10, 10, 20, 30)

	move_only := parse_path('M10 10')!.bounds()
	assert move_only == rect(10, 10, 0, 0)
}
