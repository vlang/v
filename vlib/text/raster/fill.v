module raster

import math

// Scanline fill: outline commands in, anti-aliased coverage out.
//
// The outline fill this module ports is the one in vlib/x/ttf/render_bmp.v:
// glyph contours are walked into line segments, each scanline collects the
// x crossings those segments make, and the crossings pair into spans that
// paint the row. That file rasterizes hard-edged spans; here the same span
// structure is integrated exactly instead. For one span the left and right
// edges move linearly across the row, so the covered width of every pixel
// column is piecewise linear in y and its integral over the row is exact
// (a trapezoid per piece). The result is 8-bit coverage with no
// supersampling: one pass over the edges per row, and the answer for a
// rectangle is exactly 255, not a sampled approximation.
//
// Curves flatten adaptively before the walk: a quadratic subdivides while
// its control sits farther than the tolerance from the chord, a cubic while
// either control does. The flattened polyline never overshoots the curve,
// and both the box and the fill use the same flattening, so measuring and
// drawing always agree on the box.

// FillRule selects how overlapping contours combine into ink.
pub enum FillRule {
	// nonzero paints where the signed winding is not zero: a hole needs its
	// contour wound opposite to the one around it. This is the TrueType rule
	// and what stb_truetype used.
	nonzero
	// even_odd paints where an odd number of contours enclose a point:
	// orientation does not matter, every other overlap becomes a hole.
	even_odd
}

// OutlineOpKind is one path command of an outline contour.
pub enum OutlineOpKind {
	move_to
	line_to
	quad_to
	cubic_to
	close_path
}

// OutlineOp is one absolute path command of an outline, in bitmap space: x
// grows right, y grows down, and one unit is one pixel. A contour starts at
// move_to and is closed by close_path or by the next move_to. pts holds x,y
// pairs: one point for move_to and line_to, control then endpoint for
// quad_to, two controls then endpoint for cubic_to, and nothing for
// close_path. A caller converts its own outline units and y convention
// before handing ops here; this module has no font tables in it.
pub struct OutlineOp {
pub:
	kind OutlineOpKind
	pts  []f64
}

// free_outline_ops releases ops and the points of each op. Call it once the
// fill or the box is done with a list the caller built; without a garbage
// collector nothing else would.
@[manualfree]
pub fn free_outline_ops(mut ops []OutlineOp) {
	for mut op in ops {
		unsafe { op.pts.free() }
	}
	unsafe { ops.free() }
}

// fill_default_tolerance is the flattening error cap in pixels: the same
// 0.05 the CFF2 fill uses, an order of magnitude below one coverage step at
// the sizes a glyph is drawn.
pub const fill_default_tolerance = 0.05

// FPoint is one flattened outline point in bitmap space.
struct FPoint {
	x f64
	y f64
}

// fill_finite reports whether v can take part in arithmetic: no NaN and no
// infinity. A corrupt outline drops its edges instead of poisoning a row.
fn fill_finite(v f64) bool {
	return v == v && v < 1e300 && v > -1e300
}

// fill_flatten_quad appends p2's subdivision to out: one chord when the
// control sits within tol of it, four quarters of recursion otherwise. The
// depth cap terminates hostile curves.
fn fill_flatten_quad(p0 FPoint, p1 FPoint, p2 FPoint, tol f64, depth int, mut out []FPoint) {
	dx := p2.x - p0.x
	dy := p2.y - p0.y
	denom := math.sqrt(dx * dx + dy * dy)
	mut dist := 0.0
	if denom < 1e-12 {
		dx1 := p1.x - p0.x
		dy1 := p1.y - p0.y
		dist = math.sqrt(dx1 * dx1 + dy1 * dy1)
	} else {
		dist = math.abs((p1.x - p0.x) * dy - (p1.y - p0.y) * dx) / denom
	}
	if dist <= tol || depth >= 12 {
		out << p2
		return
	}
	q0 := FPoint{ x: (p0.x + p1.x) / 2.0, y: (p0.y + p1.y) / 2.0 }
	q1 := FPoint{ x: (p1.x + p2.x) / 2.0, y: (p1.y + p2.y) / 2.0 }
	mid := FPoint{ x: (q0.x + q1.x) / 2.0, y: (q0.y + q1.y) / 2.0 }
	fill_flatten_quad(p0, q0, mid, tol, depth + 1, mut out)
	fill_flatten_quad(mid, q1, p2, tol, depth + 1, mut out)
}

// fill_flatten_cubic appends p3's subdivision to out: one chord when both
// controls sit within tol of it, two halves of recursion otherwise. Same
// criterion as the CFF2 flattener, one degree up from the quadratic.
fn fill_flatten_cubic(p0 FPoint, p1 FPoint, p2 FPoint, p3 FPoint, tol f64, depth int, mut out []FPoint) {
	dx := p3.x - p0.x
	dy := p3.y - p0.y
	len2 := dx * dx + dy * dy
	mut d := 0.0
	if len2 == 0.0 {
		dx1 := p1.x - p0.x
		dy1 := p1.y - p0.y
		dx2 := p2.x - p0.x
		dy2 := p2.y - p0.y
		d = math.sqrt(math.max(dx1 * dx1 + dy1 * dy1, dx2 * dx2 + dy2 * dy2))
	} else {
		length := math.sqrt(len2)
		c1 := math.abs((p1.x - p0.x) * dy - (p1.y - p0.y) * dx) / length
		c2 := math.abs((p2.x - p0.x) * dy - (p2.y - p0.y) * dx) / length
		d = math.max(c1, c2)
	}
	if depth >= 12 || d <= tol {
		out << p3
		return
	}
	mx1 := (p0.x + p1.x) / 2.0
	my1 := (p0.y + p1.y) / 2.0
	mx2 := (p1.x + p2.x) / 2.0
	my2 := (p1.y + p2.y) / 2.0
	mx3 := (p2.x + p3.x) / 2.0
	my3 := (p2.y + p3.y) / 2.0
	ax := (mx1 + mx2) / 2.0
	ay := (my1 + my2) / 2.0
	bx := (mx2 + mx3) / 2.0
	by := (my2 + my3) / 2.0
	cx := (ax + bx) / 2.0
	cy := (ay + by) / 2.0
	fill_flatten_cubic(p0, FPoint{ x: mx1, y: my1 }, FPoint{ x: ax, y: ay },
		FPoint{ x: cx, y: cy }, tol, depth + 1, mut out)
	fill_flatten_cubic(FPoint{ x: cx, y: cy }, FPoint{ x: bx, y: by },
		FPoint{ x: mx3, y: my3 }, p3, tol, depth + 1, mut out)
}

// flatten_ops walks the commands into closed polygons of flattened points.
// Contours under three points enclose no area and are dropped; an unclosed
// final contour is closed implicitly, because an outline contour always is.
@[manualfree]
fn flatten_ops(ops []OutlineOp, tol f64) [][]FPoint {
	// Both lists grow by an unknown count, and neither is sliced: marking
	// them unshared lets a grown buffer be released without a garbage
	// collector.
	mut polys := [][]FPoint{}
	mut cur := new_fill_contour()
	unsafe { polys.flags.set(.noslices) }
	// Indexed: under -ownership `for op in ops` deep-copies every op.
	for oi in 0 .. ops.len {
		op := ops[oi]
		match op.kind {
			.move_to {
				if cur.len >= 3 {
					polys << cur
				} else {
					unsafe { cur.free() }
				}
				cur = new_fill_contour()
				if op.pts.len >= 2 {
					cur << FPoint{ x: op.pts[0], y: op.pts[1] }
				}
			}
			.line_to {
				if op.pts.len >= 2 {
					cur << FPoint{ x: op.pts[0], y: op.pts[1] }
				}
			}
			.quad_to {
				if op.pts.len >= 4 && cur.len > 0 {
					p0 := cur[cur.len - 1]
					ctrl := FPoint{ x: op.pts[0], y: op.pts[1] }
					end := FPoint{ x: op.pts[2], y: op.pts[3] }
					fill_flatten_quad(p0, ctrl, end, tol, 0, mut cur)
				}
			}
			.cubic_to {
				if op.pts.len >= 6 && cur.len > 0 {
					p0 := cur[cur.len - 1]
					c1 := FPoint{ x: op.pts[0], y: op.pts[1] }
					c2 := FPoint{ x: op.pts[2], y: op.pts[3] }
					end := FPoint{ x: op.pts[4], y: op.pts[5] }
					fill_flatten_cubic(p0, c1, c2, end, tol, 0, mut cur)
				}
			}
			.close_path {
				if cur.len >= 3 {
					polys << cur
				} else {
					unsafe { cur.free() }
				}
				cur = new_fill_contour()
			}
		}
	}
	if cur.len >= 3 {
		polys << cur
	} else {
		unsafe { cur.free() }
	}
	return polys
}

// new_fill_contour answers an empty contour whose buffer may be released
// when it grows.
fn new_fill_contour() []FPoint {
	mut cur := []FPoint{cap: 16}
	unsafe { cur.flags.set(.noslices) }
	return cur
}

// box_of_polys answers the ink box of flattened polygons in the module's
// pen-relative convention: left is how far the ink reaches left of the
// origin and top how far above it, width and height are pixel counts.
// Coverageless, like the box_only answer it backs.
fn box_of_polys(polys [][]FPoint) GlyphBitmap {
	mut first := true
	mut xmin := 0.0
	mut xmax := 0.0
	mut ymin := 0.0
	mut ymax := 0.0
	for pi in 0 .. polys.len {
		for p in polys[pi] {
			if !fill_finite(p.x) || !fill_finite(p.y) {
				continue
			}
			if first {
				xmin = p.x
				xmax = p.x
				ymin = p.y
				ymax = p.y
				first = false
				continue
			}
			if p.x < xmin {
				xmin = p.x
			}
			if p.x > xmax {
				xmax = p.x
			}
			if p.y < ymin {
				ymin = p.y
			}
			if p.y > ymax {
				ymax = p.y
			}
		}
	}
	if first {
		return GlyphBitmap{}
	}
	ix0 := int(math.floor(xmin))
	ix1 := int(math.ceil(xmax))
	iy0 := int(math.floor(ymin))
	iy1 := int(math.ceil(ymax))
	w := ix1 - ix0
	h := iy1 - iy0
	// A corrupt or absurd box must not turn into a huge allocation; the same
	// 4096 cap the font module applies to a glyph box.
	if w <= 0 || h <= 0 || w > 4096 || h > 4096 {
		return GlyphBitmap{}
	}
	return GlyphBitmap{
		width:  w
		height: h
		left:   -ix0
		top:    -iy0
	}
}

// outline_box reports an outline's ink box without filling it: the same
// flattening and the same floor/ceil the fill uses, so the two never
// disagree on where the ink starts. tolerance at or below zero takes
// fill_default_tolerance.
@[manualfree]
pub fn outline_box(ops []OutlineOp, tolerance f64) GlyphBitmap {
	tol := if tolerance > 0 { tolerance } else { fill_default_tolerance }
	mut polys := flatten_ops(ops, tol)
	box := box_of_polys(polys)
	free_polys(mut polys)
	return box
}

// free_polys releases the polygons flatten_ops answered. The fill keeps no
// reference to them, and a build without a garbage collector would leak them.
@[manualfree]
fn free_polys(mut polys [][]FPoint) {
	for mut poly in polys {
		unsafe { poly.free() }
	}
	unsafe { polys.free() }
}

// FillEdge is one non-horizontal contour segment, top to bottom in bitmap
// space, with dir +1 when the contour ran downwards and -1 upwards.
struct FillEdge {
	x0  f64
	y0  f64
	x1  f64
	y1  f64
	dir int
}

// FillPiece is one edge's piece within a scanline, in row-local y: the edge
// runs from x0 at ya to x1 at yb, with 0 <= ya < yb <= 1. An edge that starts
// or ends inside the row produces a piece shorter than the row.
struct FillPiece {
	x0  f64
	x1  f64
	ya  f64
	yb  f64
	dir int
}

// x_at answers the piece's x at row-local y.
fn (p FillPiece) x_at(y f64) f64 {
	d := p.yb - p.ya
	if math.abs(d) < 1e-12 {
		return p.x0
	}
	return p.x0 + (p.x1 - p.x0) * (y - p.ya) / d
}

// FillCross is one active edge crossing of a scanline slice: x at the slice
// top and bottom, plus the edge direction for the winding rule.
struct FillCross {
	xa  f64
	xb  f64
	dir int
}

// fill_push_break records where the line a..b equals x, when that happens
// strictly inside the span, and answers the new count. Endpoints are already
// in the list and duplicates only cost a zero-length piece.
fn fill_push_break(mut ts [6]f64, n int, a f64, b f64, x f64) int {
	d := b - a
	if math.abs(d) < 1e-12 {
		return n
	}
	t := (x - a) / d
	if t > 1e-9 && t < 1.0 - 1e-9 {
		ts[n] = t
		return n + 1
	}
	return n
}

// fill_span adds one scanline slice's exact per-column areas. The slice runs
// from local y ya to yb; its left edge goes from la to lb across it and its
// right edge from ra to rb. Both are linear in y, so for each column the
// covered width is piecewise linear with breaks exactly where an edge crosses
// a column boundary, and integrating each piece as a trapezoid is exact. A
// span whose edges cross clamps to zero width, the right answer for the
// degenerate region between them.
fn fill_span(mut area []f64, la f64, lb f64, ra f64, rb f64, ya f64, yb f64) {
	if area.len == 0 {
		return
	}
	h := yb - ya
	if h <= 0 {
		return
	}
	lo := math.min(math.min(la, lb), math.min(ra, rb))
	hi := math.max(math.max(la, lb), math.max(ra, rb))
	if !fill_finite(lo) || !fill_finite(hi) {
		return
	}
	mut c0 := int(math.floor(lo))
	mut c1 := int(math.floor(hi))
	if c0 < 0 {
		c0 = 0
	}
	if c1 > area.len - 1 {
		c1 = area.len - 1
	}
	for c in c0 .. c1 + 1 {
		cl := f64(c)
		cr := f64(c + 1)
		// Two endpoints and at most four breaks: a fixed array keeps the per
		// column work free of heap allocations.
		mut ts := [6]f64{}
		ts[1] = 1.0
		mut n := 2
		n = fill_push_break(mut ts, n, la, lb, cl)
		n = fill_push_break(mut ts, n, la, lb, cr)
		n = fill_push_break(mut ts, n, ra, rb, cl)
		n = fill_push_break(mut ts, n, ra, rb, cr)
		for i in 1 .. n {
			v := ts[i]
			mut j := i - 1
			for j >= 0 && ts[j] > v {
				ts[j + 1] = ts[j]
				j--
			}
			ts[j + 1] = v
		}
		mut acc := 0.0
		for k in 0 .. n - 1 {
			t0 := ts[k]
			t1 := ts[k + 1]
			if t1 - t0 < 1e-12 {
				continue
			}
			l0 := la + (lb - la) * t0
			l1 := la + (lb - la) * t1
			r0 := ra + (rb - ra) * t0
			r1 := ra + (rb - ra) * t1
			o0 := math.max(0.0, math.min(r0, cr) - math.max(l0, cl))
			o1 := math.max(0.0, math.min(r1, cr) - math.max(l1, cl))
			acc += (o0 + o1) * 0.5 * (t1 - t0)
		}
		area[c] += acc * h
	}
}

// fill_cross_sort orders crossings by their x at the slice midpoint. The
// midpoint, not the slice top: at a vertex where two edges meet, both
// crossings coincide at the boundary and only the order inside the slice
// says which is which. Insertion sort because a slice holds a handful of
// crossings, and the order must be deterministic for equal x.
fn fill_cross_sort(mut cs []FillCross) {
	for i in 1 .. cs.len {
		cur := cs[i]
		mut j := i - 1
		for j >= 0 && cs[j].xa + cs[j].xb > cur.xa + cur.xb {
			cs[j + 1] = cs[j]
			j--
		}
		cs[j + 1] = cur
	}
}

// fill_slice paints one y slice of a row in which the edge set is constant.
// For nonzero, the slice is first split at any edge-edge crossing: the
// winding pairing is only valid while the x order of the edges holds, and two
// edges swapping inside the slice would integrate a span across the swap
// (over- or under-counting the region between them). After the split each
// half has a fixed order, so the paired spans are exact trapezoids. depth
// caps the splitting so coincident or numerically noisy edges terminate.
// Even-odd needs no split: its total span width is invariant under swapping
// adjacent crossings.
@[manualfree]
fn fill_slice(mut area []f64, pieces []FillPiece, rule FillRule, u0 f64, u1 f64, depth int) {
	if u1 - u0 < 1e-12 {
		return
	}
	mut cs := []FillCross{cap: pieces.len}
	defer {
		unsafe { cs.free() }
	}
	for p in pieces {
		if p.ya <= u0 + 1e-9 && p.yb >= u1 - 1e-9 {
			cs << FillCross{
				xa:  p.x_at(u0)
				xb:  p.x_at(u1)
				dir: p.dir
			}
		}
	}
	if cs.len < 2 {
		return
	}
	if rule == .nonzero && depth < 24 {
		mut split := -1.0
		for i in 0 .. cs.len - 1 {
			for j in i + 1 .. cs.len {
				den := (cs[i].xb - cs[i].xa) - (cs[j].xb - cs[j].xa)
				if math.abs(den) < 1e-12 {
					continue
				}
				t := (cs[j].xa - cs[i].xa) / den
				if t > 1e-9 && t < 1.0 - 1e-9 {
					split = u0 + (u1 - u0) * t
					break
				}
			}
			if split > 0 {
				break
			}
		}
		if split > 0 {
			fill_slice(mut area, pieces, rule, u0, split, depth + 1)
			fill_slice(mut area, pieces, rule, split, u1, depth + 1)
			return
		}
	}
	fill_cross_sort(mut cs)
	if rule == .even_odd {
		mut i := 0
		for i + 1 < cs.len {
			fill_span(mut area, cs[i].xa, cs[i].xb, cs[i + 1].xa, cs[i + 1].xb, u0, u1)
			i += 2
		}
		return
	}
	mut winding := 0
	mut start := -1
	for i, c in cs {
		prev := winding
		winding += c.dir
		if prev == 0 && winding != 0 {
			start = i
		} else if prev != 0 && winding == 0 && start >= 0 {
			fill_span(mut area, cs[start].xa, cs[start].xb, cs[i].xa, cs[i].xb, u0, u1)
			start = -1
		}
	}
}

// fill_pieces_row paints one scanline from its edge pieces into area, which
// the caller has zeroed. The row splits at every y where a piece starts or
// ends, so each slice sees a constant active set; fill_slice then does the
// per-slice winding work.
@[manualfree]
fn fill_pieces_row(mut area []f64, pieces []FillPiece, rule FillRule) {
	if pieces.len == 0 {
		return
	}
	mut ys := []f64{cap: pieces.len * 2 + 2}
	ys << 0.0
	ys << 1.0
	for p in pieces {
		ys << p.ya
		ys << p.yb
	}
	ys.sort()
	mut ev := []f64{cap: ys.len}
	for y in ys {
		if ev.len == 0 || y - ev[ev.len - 1] > 1e-9 {
			ev << y
		}
	}
	for k in 0 .. ev.len - 1 {
		fill_slice(mut area, pieces, rule, ev[k], ev[k + 1], 0)
	}
	unsafe {
		ys.free()
		ev.free()
	}
}

// fill_outline rasterizes closed contours into an 8-bit coverage bitmap.
// Points are in bitmap space (x right, y down); rule selects how overlaps
// combine and tolerance caps the curve flattening error in pixels (at or
// below zero takes fill_default_tolerance). The returned GlyphBitmap carries
// coverage plus the pen-relative box: left is how far the ink reaches left of
// the origin, top how far above it. An outline with no area answers an empty
// bitmap.
@[manualfree]
pub fn fill_outline(ops []OutlineOp, rule FillRule, tolerance f64) GlyphBitmap {
	tol := if tolerance > 0 { tolerance } else { fill_default_tolerance }
	mut polys := flatten_ops(ops, tol)
	box := box_of_polys(polys)
	if box.is_empty() {
		free_polys(mut polys)
		return GlyphBitmap{}
	}
	ox := f64(-box.left)
	oy := f64(-box.top)
	mut n_edges := 0
	for pi in 0 .. polys.len {
		n_edges += polys[pi].len
	}
	mut edges := []FillEdge{cap: n_edges}
	for pi in 0 .. polys.len {
		poly := polys[pi]
		n := poly.len
		for i in 0 .. n {
			a := poly[i]
			b := poly[(i + 1) % n]
			if !fill_finite(a.x) || !fill_finite(a.y) || !fill_finite(b.x)
				|| !fill_finite(b.y) {
				continue
			}
			if a.y == b.y {
				continue
			}
			if a.y < b.y {
				edges << FillEdge{
					x0:  a.x - ox
					y0:  a.y - oy
					x1:  b.x - ox
					y1:  b.y - oy
					dir: 1
				}
			} else {
				edges << FillEdge{
					x0:  b.x - ox
					y0:  b.y - oy
					x1:  a.x - ox
					y1:  a.y - oy
					dir: -1
				}
			}
		}
	}
	free_polys(mut polys)
	mut cov := []u8{len: box.width * box.height}
	if edges.len > 0 {
		mut area := []f64{len: box.width}
		// A row holds at most one piece per edge, so pieces never grows.
		mut pieces := []FillPiece{cap: edges.len}
		for row in 0 .. box.height {
			y0 := f64(row)
			y1 := y0 + 1.0
			pieces.clear()
			for e in edges {
				if e.y0 >= y1 || e.y1 <= y0 {
					continue
				}
				// Row-local y range of the edge, and x at those two heights.
				ya := math.max(0.0, e.y0 - y0)
				yb := math.min(1.0, e.y1 - y0)
				if yb <= ya {
					continue
				}
				dy := e.y1 - e.y0
				slope := (e.x1 - e.x0) / dy
				pieces << FillPiece{
					x0:  e.x0 + slope * (y0 + ya - e.y0)
					x1:  e.x0 + slope * (y0 + yb - e.y0)
					ya:  ya
					yb:  yb
					dir: e.dir
				}
			}
			if pieces.len == 0 {
				continue
			}
			fill_pieces_row(mut area, pieces, rule)
			base := row * box.width
			for x in 0 .. box.width {
				v := area[x]
				if v > 0 {
					mut q := int(v * 255.0 + 0.5)
					if q < 0 {
						q = 0
					} else if q > 255 {
						q = 255
					}
					cov[base + x] = u8(q)
				}
				area[x] = 0.0
			}
		}
		unsafe {
			area.free()
			pieces.free()
		}
	}
	unsafe { edges.free() }
	return GlyphBitmap{
		coverage: cov
		width:    box.width
		height:   box.height
		left:     box.left
		top:      box.top
	}
}
