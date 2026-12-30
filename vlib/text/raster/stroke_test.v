module raster

import math

// Stroke pins: a closed square strokes to an exact ring, open polylines pin
// caps by area, join styles by point count, and degenerate input answers
// nothing rather than an error.

fn stroke_square(x0 int, y0 int, x1 int, y1 int) ([]int, []int, []bool, []int) {
	xs := [x0, x1, x1, x0]
	ys := [y0, y0, y1, y1]
	on := [true, true, true, true]
	end := [3]
	return xs, ys, on, end
}

fn stroke_close(a f64, b f64) bool {
	return math.abs(a - b) < 1e-9
}

// stroke_options builds a full option set: StrokeOptions fields are public
// but immutable, so tests state every field instead of mutating a default.
fn stroke_options(radius f64, cap StrokeLineCap, join StrokeLineJoin, limit f64, tol f64) StrokeOptions {
	return StrokeOptions{
		radius:      radius
		line_cap:    cap
		line_join:   join
		miter_limit: limit
		tolerance:   tol
	}
}

fn test_stroke_default_options() {
	o := default_stroke_options(2.5)
	assert o.radius == 2.5
	assert o.line_cap == .butt
	assert o.line_join == .miter
	assert o.miter_limit == stroke_default_miter_limit
	assert o.tolerance == stroke_default_tolerance
}

fn test_stroke_closed_square_ring() {
	xs, ys, on, end := stroke_square(0, 0, 10, 10)
	s := stroke_outline(xs, ys, on, end, default_stroke_options(1))
	assert s.n_contours() == 2
	assert s.n_points() == 8
	x0, y0, x1, y1 := s.bbox()
	assert stroke_close(x0, -1) && stroke_close(y0, -1)
	assert stroke_close(x1, 11) && stroke_close(y1, 11)
	// Outer 12x12 minus inner 8x8: the two loops answer opposite windings.
	assert stroke_close(s.area(), 80)
}

fn test_stroke_open_line_butt_cap() {
	s := stroke_open_polyline([0.0, 10.0], [0.0, 0.0], default_stroke_options(1))
	assert s.n_contours() == 1
	assert s.n_points() == 4
	x0, y0, x1, y1 := s.bbox()
	assert stroke_close(x0, 0) && stroke_close(y0, -1)
	assert stroke_close(x1, 10) && stroke_close(y1, 1)
	assert stroke_close(s.area(), 20)
}

fn test_stroke_open_line_round_cap() {
	opt := stroke_options(1, .round, .miter, stroke_default_miter_limit,
		stroke_default_tolerance)
	s := stroke_open_polyline([0.0, 10.0], [0.0, 0.0], opt)
	x0, y0, x1, y1 := s.bbox()
	assert stroke_close(x0, -1) && stroke_close(y0, -1)
	assert stroke_close(x1, 11) && stroke_close(y1, 1)
	// The body plus two semicircles of twelve chords each.
	cap := 12.0 * 0.5 * math.sin(math.pi / 12.0)
	assert math.abs(s.area() - (20 + 2 * cap)) < 1e-6
}

fn test_stroke_open_line_square_cap() {
	opt := stroke_options(1, .square, .miter, stroke_default_miter_limit,
		stroke_default_tolerance)
	s := stroke_open_polyline([0.0, 10.0], [0.0, 0.0], opt)
	x0, y0, x1, y1 := s.bbox()
	assert stroke_close(x0, -1) && stroke_close(y0, -1)
	assert stroke_close(x1, 11) && stroke_close(y1, 1)
	assert stroke_close(s.area(), 24)
}

fn test_stroke_join_point_counts() {
	xs := [0.0, 10.0, 10.0]
	ys := [0.0, 0.0, 10.0]
	limit := stroke_default_miter_limit
	tol := stroke_default_tolerance
	miter := stroke_open_polyline(xs, ys, stroke_options(1, .butt, .miter, limit, tol))
	bevel := stroke_open_polyline(xs, ys, stroke_options(1, .butt, .bevel, limit, tol))
	round := stroke_open_polyline(xs, ys, stroke_options(1, .butt, .round, limit, tol))
	// One join point for a miter, two for a bevel cut, a quarter arc
	// (six chords) for round.
	assert miter.n_points() == 6
	assert bevel.n_points() == 7
	assert round.n_points() == 12
	mx0, _, mx1, _ := miter.bbox()
	bx0, _, bx1, _ := bevel.bbox()
	assert stroke_close(mx0, bx0) && stroke_close(mx1, bx1)
}

fn test_stroke_miter_limit_falls_back() {
	xs := [0.0, 10.0, 0.0]
	ys := [0.0, 0.0, 1.0]
	sharp := default_stroke_options(1)
	// The miter reaches about twenty radii past the corner, over the
	// default limit of four.
	assert stroke_open_polyline(xs, ys, sharp).n_points() == 7
	generous := stroke_options(1, .butt, .miter, 1000, stroke_default_tolerance)
	assert stroke_open_polyline(xs, ys, generous).n_points() == 6
	zero := stroke_options(1, .butt, .miter, 0, stroke_default_tolerance)
	assert stroke_open_polyline(xs, ys, zero).n_points() == 7
}

fn test_stroke_dot_loops() {
	xs := [5]
	ys := [5]
	on := [true]
	end := [0]
	circle := stroke_outline(xs, ys, on, end, default_stroke_options(2))
	assert circle.n_contours() == 1
	assert circle.n_points() == 12
	square_opt := stroke_options(2, .square, .miter, stroke_default_miter_limit,
		stroke_default_tolerance)
	square := stroke_outline(xs, ys, on, end, square_opt)
	assert square.n_points() == 4
	x0, y0, x1, y1 := square.bbox()
	assert stroke_close(x0, 3) && stroke_close(y0, 3)
	assert stroke_close(x1, 7) && stroke_close(y1, 7)
	// A square cap with a round join still draws the circle.
	round_join := stroke_options(2, .square, .round, stroke_default_miter_limit,
		stroke_default_tolerance)
	assert stroke_outline(xs, ys, on, end, round_join).n_points() == 12
}

fn test_stroke_outline_degenerate() {
	xs := [0, 10]
	ys := [0, 10]
	on := [true, true]
	end := [1]
	assert stroke_outline(xs, ys, on, end, default_stroke_options(0)).n_points() == 0
	assert stroke_outline(xs, ys, on, end, default_stroke_options(-1)).n_points() == 0
	assert stroke_outline([0, 10], [0], [true, true], [1], default_stroke_options(1)).n_points() == 0
	assert stroke_outline([]int{}, []int{}, []bool{}, []int{}, default_stroke_options(1)).n_points() == 0
	// An end index past the point arrays is skipped, not an error.
	assert stroke_outline(xs, ys, on, [5], default_stroke_options(1)).n_points() == 0
	// A contour whose start runs past its end is skipped too.
	assert stroke_outline(xs, ys, on, [0, 0], default_stroke_options(1)).n_contours() == 1
	empty := StrokedOutline{}
	x0, y0, x1, y1 := empty.bbox()
	assert x0 == 0 && y0 == 0 && x1 == 0 && y1 == 0
	assert empty.area() == 0
}

fn test_stroke_two_point_contour() {
	s := stroke_outline([0, 10], [0, 0], [true, true], [1], default_stroke_options(1))
	assert s.n_contours() == 1
	assert s.n_points() == 4
	assert stroke_close(s.area(), 20)
	// Consecutive duplicates clean down to the same two-point line.
	d := stroke_outline([0, 0, 0, 10], [0, 0, 0, 0], [true, true, true, true], [3],
		default_stroke_options(1))
	assert d.n_points() == 4
	assert stroke_close(d.area(), 20)
}

fn test_stroke_multiple_contours() {
	xs := [0, 4, 4, 0, 10, 14, 14, 10]
	ys := [0, 0, 4, 4, 0, 0, 4, 4]
	on := [true, true, true, true, true, true, true, true]
	s := stroke_outline(xs, ys, on, [3, 7], default_stroke_options(0.5))
	assert s.n_contours() == 4
	// Each square answers two four-point loops, so each end index closes a
	// loop rather than a whole contour.
	assert s.end_pts == [3, 7, 11, 15]
	assert s.n_points() == 16
}

fn test_stroke_flattens_quadratic() {
	xs := [0, 10, 0]
	ys := [0, 0, 10]
	on := [true, false, true]
	opt := default_stroke_options(1)
	s := stroke_outline(xs, ys, on, [2], opt)
	assert s.n_contours() == 2
	assert s.n_points() > 8
	x0, y0, x1, y1 := s.bbox()
	// The polygon stays in the control hull (x 0..5, y 0..10) and a miter
	// reaches at most miter_limit radii past it.
	assert x0 >= -4.01 && x1 <= 9.01
	assert y0 >= -4.01 && y1 <= 14.01
	assert s.area() > 0
	// Tolerance at or below zero takes the default, so it matches tol 1.
	zero_tol := stroke_options(1, .butt, .miter, stroke_default_miter_limit, 0)
	assert stroke_outline(xs, ys, on, [2], zero_tol).n_points() == s.n_points()
}

fn test_stroke_all_off_curve_contour() {
	xs := [0, 10, 10]
	ys := [0, 0, 10]
	on := [false, false, false]
	s := stroke_outline(xs, ys, on, [2], default_stroke_options(0.5))
	// Implied on-curve midpoints turn the three off-curve points into a
	// hexagon; consecutive off-curve pairs then flatten as quadratics, so
	// the two loops hold sixteen points. (The stale-current-point walk
	// used to flatten the second and third curves from the first
	// on-curve point, which subdivided less and answered fourteen.)
	assert s.n_contours() == 2
	assert s.n_points() == 16
}

fn test_stroke_open_polyline_degenerate() {
	assert stroke_open_polyline([]f64{}, []f64{}, default_stroke_options(1)).n_points() == 0
	assert stroke_open_polyline([0.0], [0.0, 1.0], default_stroke_options(1)).n_points() == 0
	assert stroke_open_polyline([0.0, 1.0], [0.0], default_stroke_options(1)).n_points() == 0
	assert stroke_open_polyline([0.0, 1.0], [0.0, 1.0], default_stroke_options(0)).n_points() == 0
	dot := stroke_open_polyline([3.0], [4.0], default_stroke_options(1))
	assert dot.n_contours() == 1
	assert dot.n_points() == 12
	dup := stroke_open_polyline([0.0, 0.0, 10.0], [0.0, 0.0, 0.0], default_stroke_options(1))
	assert dup.n_points() == 4
	assert stroke_close(dup.area(), 20)
}

fn test_stroke_closed_square_clockwise() {
	xs := [0, 0, 10, 10]
	ys := [0, 10, 10, 0]
	on := [true, true, true, true]
	s := stroke_outline(xs, ys, on, [3], default_stroke_options(1))
	assert s.n_contours() == 2
	x0, y0, x1, y1 := s.bbox()
	assert stroke_close(x0, -1) && stroke_close(y0, -1)
	assert stroke_close(x1, 11) && stroke_close(y1, 11)
	// Orientation does not change the ring.
	assert stroke_close(s.area(), 80)
	round := stroke_options(1, .butt, .round, stroke_default_miter_limit,
		stroke_default_tolerance)
	assert stroke_outline(xs, ys, on, [3], round).n_points() > 8
}

fn test_stroke_closed_square_collinear_point() {
	// A point in the middle of an edge keeps the same box and ring.
	xs := [0, 5, 10, 10, 0]
	ys := [0, 0, 0, 10, 10]
	on := [true, true, true, true, true]
	s := stroke_outline(xs, ys, on, [4], default_stroke_options(1))
	assert s.n_contours() == 2
	assert stroke_close(s.area(), 80)
	x0, _, x1, _ := s.bbox()
	assert stroke_close(x0, -1) && stroke_close(x1, 11)
}

fn test_stroke_right_turn_polyline() {
	xs := [0.0, 10.0, 10.0]
	ys := [0.0, 0.0, -10.0]
	s := stroke_open_polyline(xs, ys, default_stroke_options(1))
	assert s.n_contours() == 1
	assert s.n_points() == 6
	x0, y0, x1, y1 := s.bbox()
	assert stroke_close(x0, 0) && stroke_close(x1, 11)
	assert stroke_close(y0, -10) && stroke_close(y1, 1)
}

fn test_stroke_flatten_closed_contour_tracks_current_point() {
	// A(on) B(off) C(on) D(off) E(on) F(off) -> A. The first two curves
	// have their control on the chord, so they flatten to single points:
	// the walk must answer A, C, E in order. Re-flattening the second
	// curve from A instead of C inserts points between C and E.
	xs := [0, 10, 20, 20, 20, 0]
	ys := [0, 0, 0, 10, 20, 20]
	on := [true, false, true, false, true, false]
	poly := flatten_closed_contour(xs, ys, on, 0, 5, 1.0)
	assert poly.len >= 3
	assert poly[0].x == 0 && poly[0].y == 0
	assert poly[1].x == 20 && poly[1].y == 0
	assert poly[2].x == 20 && poly[2].y == 20
	// A line before the first curve must move the current point too:
	// A(on) C(on) D(off) E(on) F(off) -> A.
	poly2 := flatten_closed_contour([0, 20, 20, 20, 0], [0, 0, 10, 20, 20],
		[true, true, false, true, false], 0, 4, 1.0)
	assert poly2.len >= 3
	assert poly2[1].x == 20 && poly2[1].y == 0
	assert poly2[2].x == 20 && poly2[2].y == 20
	// Every flattened point stays in the control hull.
	for p in poly {
		assert p.x >= -1e-9 && p.x <= 20 + 1e-9
		assert p.y >= -1e-9 && p.y <= 20 + 1e-9
	}
	// The stroked ring of the first contour stays within the hull plus
	// a miter's overshoot; the stale-current-point walk spiked to x=24.7.
	s := stroke_outline(xs, ys, on, [5], default_stroke_options(1))
	x0, y0, x1, y1 := s.bbox()
	assert x0 >= -2.01 && y0 >= -2.01 && x1 <= 22.01 && y1 <= 22.01
}

fn test_stroke_round_join_wraps_arc() {
	xs, ys, on, end := stroke_square(0, 0, 10, 10)
	round := stroke_options(1, .butt, .round, stroke_default_miter_limit,
		stroke_default_tolerance)
	s := stroke_outline(xs, ys, on, end, round)
	assert s.n_contours() == 2
	assert s.n_points() > 8
	// Rounding the inner side removes the corner, so the ring gains area.
	assert s.area() > 80
}
