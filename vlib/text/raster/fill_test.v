module raster

// Hand-computed fill pins: axis-aligned shapes have exact coverage, curves
// have areas that can be integrated on paper, and the box of every shape is
// checked against the same arithmetic.

// rect_ops builds one closed rectangle contour with lines only.
fn rect_ops(x0 f64, y0 f64, x1 f64, y1 f64) []OutlineOp {
	return [
		OutlineOp{
			kind: .move_to
			pts:  [x0, y0]
		},
		OutlineOp{
			kind: .line_to
			pts:  [x1, y0]
		},
		OutlineOp{
			kind: .line_to
			pts:  [x1, y1]
		},
		OutlineOp{
			kind: .line_to
			pts:  [x0, y1]
		},
		OutlineOp{
			kind: .close_path
			pts:  []
		},
	]
}

// area_of answers the bitmap's ink in pixels: the coverage sum over 255.
fn area_of(b GlyphBitmap) f64 {
	mut sum := 0.0
	for v in b.coverage {
		sum += f64(v)
	}
	return sum / 255.0
}

fn test_fill_rectangle_exact() {
	b := fill_outline(rect_ops(0, 0, 4, 3), .nonzero, 0)
	assert b.width == 4
	assert b.height == 3
	assert b.left == 0
	assert b.top == 0
	assert b.coverage.len == 12
	for v in b.coverage {
		assert v == 255
	}
	assert area_of(b) == 12.0
}

fn test_fill_rectangle_offset_box() {
	// A rectangle at negative coordinates: the box reports the ink's
	// distance left of and above the origin, and the bitmap stays 4x3.
	b := fill_outline(rect_ops(-2, -1, 2, 2), .nonzero, 0)
	assert b.width == 4
	assert b.height == 3
	assert b.left == 2
	assert b.top == 1
	for v in b.coverage {
		assert v == 255
	}
}

fn test_fill_rectangle_implicit_close() {
	// The same rectangle without close_path: the final contour closes
	// implicitly, as every outline contour does.
	ops := [
		OutlineOp{
			kind: .move_to
			pts:  [0.0, 0.0]
		},
		OutlineOp{
			kind: .line_to
			pts:  [4.0, 0.0]
		},
		OutlineOp{
			kind: .line_to
			pts:  [4.0, 3.0]
		},
		OutlineOp{
			kind: .line_to
			pts:  [0.0, 3.0]
		},
	]
	b := fill_outline(ops, .nonzero, 0)
	assert b.width == 4 && b.height == 3
	for v in b.coverage {
		assert v == 255
	}
}

fn test_fill_triangle() {
	// Right triangle (0,0), (4,0), (0,4): at row y the span runs from x=0 to
	// x=4-y, so a column's coverage is the integral of min(4-y, c+1)-c over
	// the row. That gives 1 for fully crossed columns and 0.5 for the column
	// the hypotenuse cuts in half.
	ops := [
		OutlineOp{
			kind: .move_to
			pts:  [0.0, 0.0]
		},
		OutlineOp{
			kind: .line_to
			pts:  [4.0, 0.0]
		},
		OutlineOp{
			kind: .line_to
			pts:  [0.0, 4.0]
		},
		OutlineOp{
			kind: .close_path
			pts:  []
		},
	]
	b := fill_outline(ops, .nonzero, 0)
	assert b.width == 4 && b.height == 4
	want := [
		u8(255),
		255,
		255,
		128,
		255,
		255,
		128,
		0,
		255,
		128,
		0,
		0,
		128,
		0,
		0,
		0,
	]
	assert b.coverage == want
	// The triangle is half its 4x4 box; pixel coverage rounds to 1/255,
	// so the sum lands within one rounding step per half-covered pixel.
	assert area_of(b) > 7.99 && area_of(b) < 8.01
}

fn test_fill_quad_arch() {
	// y(t) = 8t(1-t) under x(t) = 4t: the area under the parabola is
	// integral y dx = 16/3, and its peak is y=2 at t=0.5.
	ops := [
		OutlineOp{
			kind: .move_to
			pts:  [0.0, 0.0]
		},
		OutlineOp{
			kind: .quad_to
			pts:  [2.0, 4.0, 4.0, 0.0]
		},
		OutlineOp{
			kind: .close_path
			pts:  []
		},
	]
	b := fill_outline(ops, .nonzero, 0.001)
	assert b.width == 4
	assert b.height == 2
	assert b.left == 0 && b.top == 0
	// Chords sit under the curve and coverage rounds to 1/255, so the
	// polygon area is the parabola's minus a small flattening deficit.
	assert (area_of(b) - 16.0 / 3.0) < 0.05
	assert (16.0 / 3.0 - area_of(b)) < 0.05
	// The shape is symmetric about x=2, column by column.
	for x in 0 .. 2 {
		for y in 0 .. b.height {
			assert b.ink(x, y) == b.ink(b.width - 1 - x, y)
		}
	}
}

fn test_fill_cubic_arch() {
	// Controls (0,4) and (4,4) to (4,0): y(t) = 12t(1-t) and
	// x(t) = 12(1-t)t^2 + 4t^3, so the area is
	// integral y dx = 288 * integral t^2(1-t)^2 dt = 288 * 4/120 = 9.6.
	// The peak is y = 3 at t = 0.5.
	ops := [
		OutlineOp{
			kind: .move_to
			pts:  [0.0, 0.0]
		},
		OutlineOp{
			kind: .cubic_to
			pts:  [0.0, 4.0, 4.0, 4.0, 4.0, 0.0]
		},
		OutlineOp{
			kind: .close_path
			pts:  []
		},
	]
	b := fill_outline(ops, .nonzero, 0.001)
	assert b.width == 4
	assert b.height == 3
	assert b.left == 0 && b.top == 0
	assert (area_of(b) - 9.6) < 0.05
	assert (9.6 - area_of(b)) < 0.05
	for x in 0 .. 2 {
		for y in 0 .. b.height {
			assert b.ink(x, y) == b.ink(b.width - 1 - x, y)
		}
	}
}

fn test_fill_rules_differ_on_same_winding() {
	// Two nested squares wound the same way: nonzero paints the inner one
	// solid, even-odd punches it out. Both agree on the outer ring.
	mut ops := rect_ops(0, 0, 4, 4)
	ops << rect_ops(1, 1, 3, 3)
	nz := fill_outline(ops, .nonzero, 0)
	eo := fill_outline(ops, .even_odd, 0)
	assert nz.width == 4 && nz.height == 4
	assert nz.ink(2, 2) == 255
	assert eo.ink(2, 2) == 0
	assert nz.ink(0, 0) == 255
	assert eo.ink(0, 0) == 255
}

fn test_fill_rules_agree_on_opposite_winding() {
	// Winding the inner square the other way makes it a hole under
	// nonzero, matching even-odd.
	mut ops := rect_ops(0, 0, 4, 4)
	ops << [
		OutlineOp{
			kind: .move_to
			pts:  [1.0, 1.0]
		},
		OutlineOp{
			kind: .line_to
			pts:  [1.0, 3.0]
		},
		OutlineOp{
			kind: .line_to
			pts:  [3.0, 3.0]
		},
		OutlineOp{
			kind: .line_to
			pts:  [3.0, 1.0]
		},
		OutlineOp{
			kind: .close_path
			pts:  []
		},
	]
	nz := fill_outline(ops, .nonzero, 0)
	eo := fill_outline(ops, .even_odd, 0)
	assert nz.ink(2, 2) == 0
	assert eo.ink(2, 2) == 0
	assert nz.ink(0, 0) == 255 && eo.ink(0, 0) == 255
}

fn test_outline_box_matches_fill_box() {
	shapes := [
		rect_ops(0, 0, 4, 3),
		rect_ops(-2.5, -1.25, 1.5, 2.75),
		[
			OutlineOp{
				kind: .move_to
				pts:  [0.0, 0.0]
			},
			OutlineOp{
				kind: .quad_to
				pts:  [2.0, 4.0, 4.0, 0.0]
			},
			OutlineOp{
				kind: .close_path
				pts:  []
			},
		],
	]
	for ops in shapes {
		box := outline_box(ops, 0.001)
		fill := fill_outline(ops, .nonzero, 0.001)
		assert box.width == fill.width
		assert box.height == fill.height
		assert box.left == fill.left
		assert box.top == fill.top
	}
}

fn test_fill_empty() {
	b := fill_outline([]OutlineOp{}, .nonzero, 0)
	assert b.is_empty()
	assert b.coverage.len == 0
	// A two-point contour is a line: it encloses no area, so it has no box
	// and no ink.
	line := [
		OutlineOp{
			kind: .move_to
			pts:  [0.0, 0.0]
		},
		OutlineOp{
			kind: .line_to
			pts:  [4.0, 4.0]
		},
		OutlineOp{
			kind: .close_path
			pts:  []
		},
	]
	assert outline_box(line, 0).is_empty()
	assert fill_outline(line, .nonzero, 0).is_empty()
}
