module raster

import math

// Fill edge pins: corrupt points drop their edges instead of poisoning a
// row, flat and degenerate curves enclose nothing, and self-intersecting
// outlines agree between the two fill rules.

fn fill_edge_rect_ops() []OutlineOp {
	return [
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
		OutlineOp{
			kind: .close_path
			pts:  []
		},
	]
}

fn fill_edge_area(b GlyphBitmap) f64 {
	mut sum := 0.0
	for v in b.coverage {
		sum += f64(v)
	}
	return sum / 255.0
}

fn test_fill_non_finite_points_dropped() {
	clean := fill_outline(fill_edge_rect_ops(), .nonzero, 0)
	mut ops := fill_edge_rect_ops()
	// Bad points between two copies of the same vertex: the two edges that
	// touch them drop, the real edge from the vertex survives.
	ops.insert(4, OutlineOp{
		kind: .line_to
		pts:  [math.nan(), 1.0]
	})
	ops.insert(5, OutlineOp{
		kind: .line_to
		pts:  [math.inf(1), -math.inf(1)]
	})
	ops.insert(6, OutlineOp{
		kind: .line_to
		pts:  [0.0, 3.0]
	})
	dirty := fill_outline(ops, .nonzero, 0)
	assert dirty.width == clean.width && dirty.height == clean.height
	assert dirty.left == clean.left && dirty.top == clean.top
	assert dirty.coverage == clean.coverage
}

fn test_fill_flat_contour_has_no_box() {
	// Three collinear points enclose no height, so the box is empty.
	ops := [
		OutlineOp{
			kind: .move_to
			pts:  [0.0, 2.0]
		},
		OutlineOp{
			kind: .line_to
			pts:  [4.0, 2.0]
		},
		OutlineOp{
			kind: .line_to
			pts:  [2.0, 2.0]
		},
		OutlineOp{
			kind: .close_path
			pts:  []
		},
	]
	b := fill_outline(ops, .nonzero, 0)
	assert b.is_empty()
	assert b.coverage.len == 0
}

fn test_fill_degenerate_quad_encloses_nothing() {
	// A quadratic whose endpoints coincide runs out along its control line
	// and back: the chord is zero length, the flattener falls back to the
	// control distance, and the up and down edges cancel exactly.
	ops := [
		OutlineOp{
			kind: .move_to
			pts:  [0.0, 0.0]
		},
		OutlineOp{
			kind: .quad_to
			pts:  [10.0, 10.0, 0.0, 0.0]
		},
		OutlineOp{
			kind: .close_path
			pts:  []
		},
	]
	b := fill_outline(ops, .nonzero, 0.001)
	assert b.width == 5 && b.height == 5
	assert b.coverage_sum() == 0
}

fn test_fill_degenerate_cubic_encloses_nothing() {
	ops := [
		OutlineOp{
			kind: .move_to
			pts:  [0.0, 0.0]
		},
		OutlineOp{
			kind: .cubic_to
			pts:  [5.0, 5.0, 5.0, 5.0, 0.0, 0.0]
		},
		OutlineOp{
			kind: .close_path
			pts:  []
		},
	]
	b := fill_outline(ops, .nonzero, 0.001)
	assert b.width == 4 && b.height == 4
	assert b.coverage_sum() == 0
}

fn test_fill_bowtie_rules() {
	// Self-intersecting quad: two lobes, each enclosed once, so both rules
	// paint the same fifty pixels of area.
	ops := [
		OutlineOp{
			kind: .move_to
			pts:  [0.0, 0.0]
		},
		OutlineOp{
			kind: .line_to
			pts:  [10.0, 10.0]
		},
		OutlineOp{
			kind: .line_to
			pts:  [0.0, 10.0]
		},
		OutlineOp{
			kind: .line_to
			pts:  [10.0, 0.0]
		},
		OutlineOp{
			kind: .close_path
			pts:  []
		},
	]
	nz := fill_outline(ops, .nonzero, 0)
	eo := fill_outline(ops, .even_odd, 0)
	assert math.abs(fill_edge_area(nz) - 50) < 0.1
	assert math.abs(fill_edge_area(eo) - 50) < 0.1
}

fn test_fill_bowtie_split_agrees() {
	// The diagonals cross inside a scanline, so the nonzero path has to
	// split the slice at the edge-edge intersection; the split answer must
	// match even-odd, which needs no split.
	ops := [
		OutlineOp{
			kind: .move_to
			pts:  [0.0, 0.0]
		},
		OutlineOp{
			kind: .line_to
			pts:  [10.0, 10.0]
		},
		OutlineOp{
			kind: .line_to
			pts:  [0.0, 10.0]
		},
		OutlineOp{
			kind: .line_to
			pts:  [10.0, 1.0]
		},
		OutlineOp{
			kind: .close_path
			pts:  []
		},
	]
	nz := fill_outline(ops, .nonzero, 0)
	eo := fill_outline(ops, .even_odd, 0)
	assert math.abs(fill_edge_area(nz) - fill_edge_area(eo)) < 0.1
}
