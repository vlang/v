module canvas

import math

fn approx(a f32, b f32) bool {
	return abs_f32(a - b) < f32(1e-4)
}

fn test_matrix_translate_and_scale() {
	t := Matrix.translate(2, -3)
	assert t.m == [f32(1), 0, 2, 0, 1, -3, 0, 0, 1]!
	assert Transform.new(t).map_rect(Rect.ltrb(0, 0, 1, 1)) == Rect.ltrb(2, -3, 3, -2)
	s := Matrix.scale(2, 3)
	assert s.m == [f32(2), 0, 0, 0, 3, 0, 0, 0, 1]!
	assert Transform.new(s).map_rect(Rect.ltrb(1, 1, 2, 2)) == Rect.ltrb(2, 3, 4, 6)
}

fn test_rect_xywh_builds_from_origin_and_size() {
	r := Rect.xywh(1, 2, 3, 4)
	assert r == Rect.ltrb(1, 2, 4, 6)
	assert r.width() == 3 && r.height() == 4
}

fn test_rrect_accessors() {
	radius := Point{5, 4}
	rr := RRect.rect_radii(Rect.ltrb(0, 0, 40, 30), [radius, radius, radius, radius]!)
	assert !rr.is_rect() && !rr.is_oval() && !rr.is_empty()
	assert rr.is_simple()
	assert rr.bounds() == Rect.ltrb(0, 0, 40, 30)
	for corner in [Corner.upper_left, .upper_right, .lower_right, .lower_left] {
		assert rr.radius(corner) == radius
	}
}

fn test_same_rrect_compares_the_rect_and_every_radius() {
	radius := Point{5, 4}
	a := RRect.rect_radii(Rect.ltrb(0, 0, 40, 30), [radius, radius, radius, radius]!)
	assert same_rrect(a, a)
	assert !same_rrect(a, RRect.rect_radii(Rect.ltrb(0, 0, 40, 31), [radius, radius, radius, radius]!))
	assert !same_rrect(a, RRect.rect_radii(Rect.ltrb(0, 0, 40, 30), [Point{6, 4}, radius, radius,
		radius]!))
}

fn test_inside_corner_tests_the_half_plane_of_each_corner() {
	// The corners of the rectangle (0, 0)-(10, 10) and one point inside it.
	inner := Point{5, 5}
	assert inside_corner(.upper_left, inner, Point{0, 0})
	assert inside_corner(.upper_right, inner, Point{10, 0})
	assert inside_corner(.lower_right, inner, Point{10, 10})
	assert inside_corner(.lower_left, inner, Point{0, 10})
	// A point past the corner's edge is outside its quadrant.
	assert !inside_corner(.upper_left, Point{-1, 5}, Point{0, 0})
	assert !inside_corner(.upper_right, Point{11, 5}, Point{10, 0})
	assert !inside_corner(.lower_right, Point{11, 5}, Point{10, 10})
	assert !inside_corner(.lower_left, Point{-1, 5}, Point{0, 10})
}

fn test_float_ulp_helpers_order_values_monotonically() {
	assert biased_bits(f32(0)) == biased_bits(f32(-0))
	assert biased_bits(f32(-1)) < biased_bits(f32(0))
	assert biased_bits(f32(0)) < biased_bits(f32(1))
	assert biased_bits(f32(1)) < biased_bits(f32(2))
	assert u32_distance(u32(3), u32(10)) == 7
	assert u32_distance(u32(10), u32(3)) == 7
	one := f32(1)
	next := math.f32_from_bits(math.f32_bits(one) + 1)
	assert almost_equal_ulps(one, one, 0)
	assert almost_equal_ulps(one, next, 1)
	assert !almost_equal_ulps(one, next, 0)
	nan := f32(math.nan())
	assert !almost_equal_ulps(nan, nan, 4)
}

fn test_path_empty_and_closed_queries() {
	mut empty := PathBuilder{}
	assert empty.detach().is_empty()
	mut moved := PathBuilder{}
	moved.move_to(1, 2)
	assert !moved.detach().is_empty()
	mut open := PathBuilder{}
	open.move_to(0, 0)
	open.line_to(4, 0)
	assert !open.detach().is_last_contour_closed()
	mut closed := PathBuilder{}
	closed.move_to(0, 0)
	closed.line_to(4, 0)
	closed.close()
	assert closed.detach().is_last_contour_closed()
}

fn test_tangent_line_returns_the_edge_direction_only_on_the_segment() {
	assert (tangent_line(Point{0, 0}, Point{10, 0}, 5, 0) or { panic('none') }) == Point{10, 0}
	assert (tangent_line(Point{0, 0}, Point{10, 10}, 5, 5) or { panic('none') }) == Point{10, 10}
	assert tangent_line(Point{0, 0}, Point{10, 0}, 20, 0) == none
	assert tangent_line(Point{0, 0}, Point{10, 0}, 5, 1) == none
}

fn path_with_fill(ft PathFillType, x f32) Path {
	mut b := PathBuilder{}
	b.move_to(0, 0)
	b.line_to(x, 0)
	b.set_fill_type(ft)
	return b.detach()
}

fn test_paths_equal_but_inversion_compares_everything_else() {
	w := path_with_fill(.winding, 4)
	e := path_with_fill(.even_odd, 4)
	assert !paths_equal_but_inversion(w, e)
	assert paths_equal_but_inversion(e, path_with_fill(.even_odd, 4))
	// The inversion of a fill rule is the only difference between these.
	assert paths_equal_but_inversion(e, path_with_fill(.inverse_even_odd, 4))
	assert paths_equal_but_inversion(w, path_with_fill(.inverse_winding, 4))
	assert !paths_equal_but_inversion(w, path_with_fill(.winding, 5))
}

fn test_hairline_is_a_zero_width_stroke() {
	assert Paint{ style: .stroke }.is_hairline()
	assert !Paint{ style: .stroke, stroke_width: 1 }.is_hairline()
	assert !Paint{ style: .fill }.is_hairline()
}

fn test_raster_matrix_skew_maps_points() {
	m := RasterMatrix.skew(0.5, 0.25)
	assert m.map_point(Point{2, 4}) == Point{4, 4.5}
}

fn test_raster_matrix_pre_scale_scales_before_the_matrix() {
	mut m := RasterMatrix.translate(1, 2)
	m.pre_scale(2, 3)
	assert m.m == [f32(2), 0, 1, 0, 3, 2, 0, 0, 1]!
	assert m.map_point(Point{1, 1}) == Point{3, 5}
	// A unit pre-scale changes nothing.
	mut n := RasterMatrix.translate(4, 5)
	n.pre_scale(1, 1)
	assert n.m == RasterMatrix.translate(4, 5).m
}

fn test_raster_matrix_concat_orders() {
	a := RasterMatrix.translate(1, 2)
	b := RasterMatrix.scale(2, 3)
	// pre_concat sets this = this * other, applying other first.
	mut pre := a
	pre.pre_concat(b)
	assert pre.m == [f32(2), 0, 1, 0, 3, 2, 0, 0, 1]!
	// post_concat sets this = other * this.
	mut post := a
	post.post_concat(b)
	assert post.m == [f32(2), 0, 2, 0, 3, 6, 0, 0, 1]!
	// concat_with returns the product and leaves the receiver alone.
	concat := a.concat_with(b)
	assert concat.m == pre.m
	assert a.m == RasterMatrix.translate(1, 2).m
}

fn test_raster_matrix_map_points_follows_the_type() {
	pts := [Point{1, 2}, Point{-1, 0.5}]
	mut identity := RasterMatrix.identity()
	assert identity.map_points(pts) == pts
	mut translate := RasterMatrix.translate(3, 4)
	assert translate.map_points(pts) == [Point{4, 6}, Point{2, 4.5}]!
	mut scale_m := RasterMatrix.scale(2, 3)
	assert scale_m.map_points(pts) == [Point{2, 6}, Point{-2, 1.5}]!
	mut affine := RasterMatrix.affine(2, 1, 5, 3, 4, 6)
	mapped := affine.map_points(pts)
	for i, p in pts {
		// The type-specific fast path agrees with the generic formula.
		assert mapped[i] == affine.map_point(p)
	}
}

fn test_raster_matrix_map_rect_follows_the_type() {
	mut translate := RasterMatrix.translate(3, 4)
	assert translate.map_rect(Rect.ltrb(1, 2, 3, 4)) == Rect.ltrb(4, 6, 6, 8)
	mut scale_m := RasterMatrix.scale(2, 3)
	assert scale_m.map_rect(Rect.ltrb(1, 2, 3, 4)) == Rect.ltrb(2, 6, 6, 12)
	// A quarter turn maps the rect to the bounds of its rotated corners.
	mut rotate := RasterMatrix.sin_cos(1, 0, 0, 0)
	assert rotate.map_rect(Rect.ltrb(0, 0, 2, 1)) == Rect.ltrb(-1, 0, 0, 2)
}

fn test_dcross_is_a_double_precision_difference_of_products() {
	assert dcross(2, 3, 1, 4) == 2.0
	assert dcross(1, 1, 1, 1) == 0
	assert dcross(2, 3, 1, 4) == -dcross(1, 4, 2, 3)
}

fn test_sk_relax_rounds_to_a_1024th() {
	assert sk_relax(0.1) == f32(102) / f32(1024)
	assert sk_relax(-0.1) == f32(-102) / f32(1024)
	assert sk_relax(0) == 0
	assert sk_relax(1) == 1
}

fn test_copysign_f32_copies_the_sign_including_negative_zero() {
	assert copysign_f32(5, -1) == -5
	assert copysign_f32(-5, 1) == 5
	assert copysign_f32(5, 1) == 5
	assert math.f32_bits(copysign_f32(5, -0.0)) == 0xc0a00000
	assert math.f32_bits(copysign_f32(5, 0.0)) == 0x40a00000
}

fn test_givens_rotation_zeros_the_y_axis() {
	for h in [Point{3, 4}, Point{5, 0}, Point{0, 5}, Point{-2, 3}, Point{2, -3}, Point{0, 0}] {
		g := givens_rotation(h)
		mapped := g.map_point(h)
		assert approx(mapped.y, 0), '${h}'
		assert approx(mapped.x, math.sqrtf(h.x * h.x + h.y * h.y)), '${h}'
	}
}
