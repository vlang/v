module canvas

fn test_gradient_average_color_weights_each_interval() {
	// Without positions every interval has the same weight.
	avg := gradient_average_color([Color4f{1, 0, 0, 1}, Color4f{0, 0, 1, 1}], [])
	assert avg == Color4f{0.5, 0, 0.5, 1}
	// With positions the weight is half the interval length.
	weighted := gradient_average_color([
		Color4f{1, 0, 0, 1},
		Color4f{1, 0, 0, 1},
		Color4f{0, 0, 1, 1},
	], [f32(0), 0.75, 1])
	assert weighted == Color4f{0.875, 0, 0.125, 1}
}

fn test_two_point_conical_concentric_rings() {
	g := Gradient{
		colors:    [Color4f{1, 0, 0, 1}, Color4f{0, 0, 1, 1}]
		tile_mode: .repeat
	}
	center := Point{10, 20}
	r := Gradient.two_point_conical(center, 5, center, 15, g)!
	assert r.kind == .radial
	assert r.p0 == center
	assert r.radius == 10
	assert r.radial_bias == -0.5
	assert r.tile_mode == .repeat
	// A tile mode that cannot express the focal radius is rejected.
	if _ := Gradient.two_point_conical(center, 5, center, 15, Gradient{
		...g
		tile_mode: .clamp
	}) {
		assert false, 'concentric conical gradient accepted clamp'
	} else {
		assert err.msg().contains('not supported')
	}
}

fn test_two_point_conical_point_focus_is_a_radial_gradient() {
	g := Gradient{
		colors: [Color4f{1, 0, 0, 1}, Color4f{0, 0, 1, 1}]
	}
	r := Gradient.two_point_conical(Point{3, 4}, 0, Point{3, 4}, 8, g)!
	assert r.kind == .radial
	assert r.p0 == Point{3, 4}
	assert r.radius == 8
	// A negative radius is invalid.
	if _ := Gradient.two_point_conical(Point{3, 4}, -1, Point{3, 4}, 8, g) {
		assert false, 'negative gradient radius accepted'
	} else {
		assert err.msg().contains('invalid gradient radius')
	}
}

fn test_two_point_conical_nested_circles_set_a_focal_transform() {
	g := Gradient{
		colors: [Color4f{1, 0, 0, 1}, Color4f{0, 0, 1, 1}]
	}
	// The focal circle is strictly inside the outer circle.
	r := Gradient.two_point_conical(Point{0, 0}, 1, Point{0, 3}, 5, g)!
	assert r.kind == .radial
	assert r.radius == 4
	assert r.radial_focus == 0.75
	assert r.radial_bias == -0.25
	assert r.radial_unit != none
	assert !r.radial_tangent
	// A focal circle at or outside the outer circle is rejected.
	if _ := Gradient.two_point_conical(Point{0, 0}, 1, Point{0, 2}, 2, g) {
		assert false, 'focal circle outside accepted'
	} else {
		assert err.msg().contains('strictly inside')
	}
}

fn test_two_point_conical_tangent_circles() {
	g := Gradient{
		colors: [Color4f{1, 0, 0, 1}, Color4f{0, 0, 1, 1}]
	}
	// Internally tangent circles take the tangent path.
	r := Gradient.two_point_conical(Point{0, 0}, 1, Point{0, 5}, 6, Gradient{
		...g
		tile_mode: .clamp
	})!
	assert r.radial_tangent
	assert !r.radial_average
	assert r.radius == 5
	// A zero-radius focus with repeat tiling averages the color.
	r2 := Gradient.two_point_conical(Point{0, 0}, 0, Point{0, 5}, 5, Gradient{
		...g
		tile_mode: .repeat
	})!
	assert r2.radial_tangent
	assert r2.radial_average
	// Decal tiling cannot express the tangent case.
	if _ := Gradient.two_point_conical(Point{0, 0}, 1, Point{0, 5}, 6, Gradient{
		...g
		tile_mode: .decal
	}) {
		assert false, 'tangent gradient accepted decal'
	} else {
		assert err.msg().contains('unsupported tile mode')
	}
}

fn test_document_unclipped_gradient_uniforms_keeps_the_paint() {
	input := PaintUniforms{
		color:   Color4f{0.25, 0.5, 0.75, 1}
		shading: .radial_4
		matrix:  [f32(1), 0, 0, 0, 1, 0, 0, 0, 1, 0, 0, 0, 0, 0, 0, 1]!
	}
	out := document_unclipped_gradient_uniforms(input)
	assert out.clipped
	assert out.clip.radius_plus_half == [f32(1), 0]!
	assert out.clip.edge_select == [f32(1), 1, 1, 1]!
	assert out.color == input.color
	assert out.shading == input.shading
	assert out.matrix == input.matrix
}

fn test_same_gradient_uniforms_compares_every_field() {
	g := Gradient{
		colors: [Color4f{1, 0, 0, 1}, Color4f{0, 0, 1, 1}]
		p1:     Point{10, 0}
	}
	_, u := gradient_uniforms(g)!
	assert same_gradient_uniforms(u, u)
	mut changed_color := u
	changed_color.paint_color = Color4f{0, 1, 0, 1}
	assert !same_gradient_uniforms(u, changed_color)
	mut changed_stops := u
	changed_stops.colors[3] = Color4f{0, 1, 0, 1}
	assert !same_gradient_uniforms(u, changed_stops)
	mut changed_offsets := u
	changed_offsets.offsets[2] = 0.5
	assert !same_gradient_uniforms(u, changed_offsets)
}
