// Internal autohinter: grid-fitting simple glyf outlines, not a wrapper.
//
// font/hint.v answers the first grid-fit question — round every scaled point
// onto the grid, then snap the resulting bitmap's coverage. This file answers
// the deeper one: which points should move together, and where should they
// land? It reads the on-curve runs of a TrueType outline, turns horizontal
// runs into y levels and vertical runs into x levels, pairs overlapping
// levels into stems, and builds one monotone piecewise-linear remap per axis.
// Every point of the outline — including off-curve controls — goes through
// that remap, so curves stay curves and a fit cannot invert a contour.
//
// The anchors are the same ones a blue-zone hinter uses, taken from the face
// rather than guessed: the baseline at zero, x-height and cap-height from
// OS/2 when the font states them. A flat edge within zone_tolerance_px of an
// anchor snaps to it exactly. A stem keeps its rounded pixel width: the pair
// moves symmetrically when no anchor holds it, or one edge holds while the
// other takes up the width change. Levels with no anchor or stem land on the
// integer grid. The monotone clamp then guarantees no two levels collapse.
//
// Blue zones are script-agnostic here: a Latin cap will hit the cap zone, an
// Arabic letter whose flat top sits at x-height will hit the x-height zone,
// and a glyph with no flat edge near either zone keeps just its stem and grid
// fit. Nothing is keyed on a Unicode range, because the face's own metrics
// are the authority and an Arabic face may have no OS/2 zones at all.
//
// The fit is pure and deterministic: it reads the outline and the face's
// metrics, keeps no state between calls, and uses no randomness, time, or
// global tables. A caller that wants to see the mechanism turned off can pass
// no_snap_auto_hint_options, whose fit is exactly the scaled input outline;
// that is the break-fix control, not a second hinter.
//
// autohint_rasterize fills the fitted outline with a fixed 16-subrow scanline
// integrator, so measure (autohint_box) and draw read the same geometry. It
// never trims edges: a glyph with area keeps at least one covered pixel, which
// is what "no dropped ink" means at 12 px as much as at 32 px. The reference
// leg is tools/hintref.py (FreeType native and autohinter point dumps): the
// pins in autohint_test.v compare snapped levels with its hinted coordinates
// and the unfit fit with its unhinted ones.
module font

import text.raster
import math

// AutoHintKind records why a level landed where it did. It is part of the
// returned report, so a caller can pin a baseline snap without guessing from
// coordinates alone.
pub enum AutoHintKind {
	kind_none
	kind_baseline
	kind_x_height
	kind_cap_height
	kind_stem
	kind_grid
}

// AutoHintOptions is the whole configuration of the fitter. Every field is a
// value, not a global: two callers can fit with different options in either
// order and neither changes the other's outline. The defaults are measured
// against the corpus pins; the tolerances are deliberately in pixels, since
// a blue zone is a distance on the raster, not in design units.
pub struct AutoHintOptions {
pub mut:
	baseline_snap         bool = true
	blue_snap             bool = true
	stem_snap             bool = true
	grid_levels           bool = true
	stem_min_px           f64  = 0.6
	stem_max_px           f64  = 5.0
	zone_tolerance_px     f64  = 1.0
	baseline_tolerance_px f64  = 0.5
	level_tolerance_px    f64  = 0.25
	min_gap_px            f64  = 0.35
	subrows               int  = 16
}

// default_auto_hint_options answers the measured fit: baseline, blue zones,
// stems and every remaining level on the grid.
pub fn default_auto_hint_options() AutoHintOptions {
	return AutoHintOptions{}
}

// no_snap_auto_hint_options answers the neutered fitter: every remap is the
// identity, so the fitted outline is exactly the scaled outline. It is the
// break-fix control — a pin that still passes with these options proves
// nothing about the hinter.
pub fn no_snap_auto_hint_options() AutoHintOptions {
	return AutoHintOptions{
		baseline_snap: false
		blue_snap:     false
		stem_snap:     false
		grid_levels:   false
	}
}

// no_stem_snap_auto_hint_options keeps the zones and the grid but not the
// stem pairing, the narrowest control for showing that a stem edge moved.
pub fn no_stem_snap_auto_hint_options() AutoHintOptions {
	mut opt := default_auto_hint_options()
	opt.stem_snap = false
	return opt
}

// AutoHintLevel is one horizontal or vertical feature of the outline, before
// and after the fit. lo_px/hi_px are its extent along the other axis, which
// is how overlapping levels are recognised as the two sides of a stem.
pub struct AutoHintLevel {
pub mut:
	old_px   f64
	new_px   f64
	lo_px    f64
	hi_px    f64
	segments int
	kind     AutoHintKind
}

// AutoHintStem is a pair of levels with overlapping extents whose distance
// was rounded to a whole pixel width. The indices refer to the report's level
// array, so a caller can see exactly which edges were paired.
pub struct AutoHintStem {
pub mut:
	bottom    int
	top       int
	old_width f64
	new_width f64
}

// AutoHintedOutline is one glyph's fitted outline in pixel space, y positive
// up, with the original on-curve flags and contour ends. The coordinates are
// fractional where a curve needs them and exact integers at snapped levels.
@[heap]
pub struct AutoHintedOutline {
pub mut:
	xs       []f64
	ys       []f64
	on_curve []bool
	end_pts  []int
	scale    f64
	upm      int
	x_levels []AutoHintLevel
	y_levels []AutoHintLevel
	stems    []AutoHintStem
}

// is_empty reports whether the face had an outline to fit.
pub fn (o &AutoHintedOutline) is_empty() bool {
	return o.xs.len == 0
}

// n_points answers how many fitted points the outline carries.
pub fn (o &AutoHintedOutline) n_points() int {
	return o.xs.len
}

// n_contours answers how many contours the outline carries.
pub fn (o &AutoHintedOutline) n_contours() int {
	return o.end_pts.len
}

// bounds answers the inclusive fitted-point bounds in pixels, before curve
// flattening. The rasterizer widens to whole pixels for the ink box.
pub fn (o &AutoHintedOutline) bounds() (f64, f64, f64, f64) {
	if o.is_empty() {
		return 0, 0, 0, 0
	}
	mut xmin := o.xs[0]
	mut xmax := o.xs[0]
	mut ymin := o.ys[0]
	mut ymax := o.ys[0]
	for i in 1 .. o.xs.len {
		if o.xs[i] < xmin {
			xmin = o.xs[i]
		}
		if o.xs[i] > xmax {
			xmax = o.xs[i]
		}
		if o.ys[i] < ymin {
			ymin = o.ys[i]
		}
		if o.ys[i] > ymax {
			ymax = o.ys[i]
		}
	}
	return xmin, ymin, xmax, ymax
}

// AutoSegment is one on-curve run, or the implied midpoint between two
// consecutive off-curve points, at one coordinate along the fitted axis.
struct AutoSegment {
	coord f64
	lo    f64
	hi    f64
}

// AutoCluster accumulates segments before they become a level. The centre
// is a running mean, so a run made of several nearly equal edges is not
// biased towards whichever one the font stored first.
struct AutoCluster {
mut:
	coord f64
	lo    f64
	hi    f64
	count int
}

// autohint_fit grid-fits one glyph. Horizontal on-curve runs become y levels;
// vertical runs become x levels. Both levels sets are snapped, then used as
// the knots of a monotone piecewise-linear map applied to every point.
pub fn (f &Face) autohint_fit(gid u16, em_px f64, opt AutoHintOptions) AutoHintedOutline {
	if em_px <= 0 || f.units_per_em_f <= 0 || opt.subrows < 1 {
		return AutoHintedOutline{}
	}
	outline := f.glyph_outline(gid) or { return AutoHintedOutline{} }
	if outline.xs.len == 0 {
		return AutoHintedOutline{}
	}
	scale := em_px / f.units_per_em_f
	mut fit := AutoHintedOutline{
		scale:    scale
		upm:      f.units_per_em
		on_curve: outline.on_curve.clone()
		end_pts:  outline.end_pts.clone()
	}
	mut y_levels := auto_detect_levels(outline.ys, outline.xs, outline.on_curve, outline.end_pts, scale,
		opt.level_tolerance_px)
	mut x_levels := auto_detect_levels(outline.xs, outline.ys, outline.on_curve, outline.end_pts, scale,
		opt.level_tolerance_px)
	mut stems := auto_detect_stems(y_levels, opt)
	mut x_stems := auto_detect_stems(x_levels, opt)
	if opt.baseline_snap {
		auto_snap_baseline(mut y_levels, opt.baseline_tolerance_px)
	}
	if opt.blue_snap {
		auto_snap_blue_zones(mut y_levels, f, scale, opt.zone_tolerance_px)
	}
	auto_snap_stems(mut y_levels, mut stems, opt)
	auto_snap_stems(mut x_levels, mut x_stems, opt)
	if opt.grid_levels {
		auto_grid_levels(mut y_levels)
		auto_grid_levels(mut x_levels)
	}
	auto_clamp_levels(mut y_levels, opt.min_gap_px)
	auto_clamp_levels(mut x_levels, opt.min_gap_px)
	for stem in stems {
		mut fitted := stem
		fitted.new_width = y_levels[stem.top].new_px - y_levels[stem.bottom].new_px
		fit.stems << fitted
	}
	for stem in x_stems {
		mut fitted := stem
		fitted.new_width = x_levels[stem.top].new_px - x_levels[stem.bottom].new_px
		fit.stems << fitted
	}
	fit.y_levels = y_levels
	fit.x_levels = x_levels
	for i in 0 .. outline.xs.len {
		fit.xs << auto_remap(f64(outline.xs[i]) * scale, x_levels)
		fit.ys << auto_remap(f64(outline.ys[i]) * scale, y_levels)
	}
	return fit
}

// auto_detect_levels collects constant-coordinate runs from every contour.
// The constant and extent arrays are swapped for the y and x axes; the same
// reader serves both, which is why the tangents of quadratic curves are
// included as well as straight on-curve runs.
fn auto_detect_levels(constant []int, extent []int, on_curve []bool, end_pts []int, scale f64, tol_px f64) []AutoHintLevel {
	mut segs := []AutoSegment{}
	mut start := 0
	for end in end_pts {
		n := end - start + 1
		if n >= 2 && end < constant.len {
			for k in 0 .. n {
				i := start + k
				j := start + (k + 1) % n
				ci := f64(constant[i]) * scale
				cj := f64(constant[j]) * scale
				if math.abs(ci - cj) > tol_px {
					continue
				}
				ei := f64(extent[i]) * scale
				ej := f64(extent[j]) * scale
				lo := math.min(ei, ej)
				hi := math.max(ei, ej)
				segs << AutoSegment{
					coord: (ci + cj) / 2.0
					lo:    lo
					hi:    hi
				}
			}
		}
		start = end + 1
	}
	// A stable insertion sort keeps the clusters independent of the glyph's
	// point order when two runs have exactly the same coordinate.
	for i in 1 .. segs.len {
		s := segs[i]
		mut j := i - 1
		for j >= 0 && segs[j].coord > s.coord {
			segs[j + 1] = segs[j]
			j--
		}
		segs[j + 1] = s
	}
	mut out := []AutoHintLevel{}
	mut cluster := AutoCluster{}
	for s in segs {
		if cluster.count > 0 && s.coord - cluster.coord > tol_px {
			out << auto_level_from_cluster(cluster)
			cluster = AutoCluster{}
		}
		if cluster.count == 0 {
			cluster = AutoCluster{
				coord: s.coord
				lo:    s.lo
				hi:    s.hi
				count: 1
			}
		} else {
			cluster.coord = (cluster.coord * f64(cluster.count) + s.coord) / f64(cluster.count + 1)
			cluster.count++
			cluster.lo = math.min(cluster.lo, s.lo)
			cluster.hi = math.max(cluster.hi, s.hi)
		}
	}
	if cluster.count > 0 {
		out << auto_level_from_cluster(cluster)
	}
	return out
}

fn auto_level_from_cluster(c AutoCluster) AutoHintLevel {
	return AutoHintLevel{
		old_px:   c.coord
		new_px:   c.coord
		lo_px:    c.lo
		hi_px:    c.hi
		segments: c.count
	}
}

// auto_detect_stems pairs the nearest overlapping levels into stems, lowest
// first. A level belongs to at most one stem: letting one edge serve two
// widths would make the remap depend on the order the pairs were visited.
fn auto_detect_stems(levels []AutoHintLevel, opt AutoHintOptions) []AutoHintStem {
	mut used := []bool{len: levels.len}
	mut out := []AutoHintStem{}
	for i in 0 .. levels.len {
		if used[i] {
			continue
		}
		for j in i + 1 .. levels.len {
			// Only neighbouring levels can be the two edges of one stem;
			// pairing across an intervening level would fold the remap.
			if j != i + 1 || used[j] {
				break
			}
			gap := levels[j].old_px - levels[i].old_px
			if gap < opt.stem_min_px || gap > opt.stem_max_px {
				continue
			}
			overlap := math.min(levels[i].hi_px, levels[j].hi_px) - math.max(levels[i].lo_px, levels[j].lo_px)
			shorter := math.min(levels[i].hi_px - levels[i].lo_px, levels[j].hi_px - levels[j].lo_px)
			if overlap <= 0 || overlap < 0.25 * shorter {
				continue
			}
			out << AutoHintStem{
				bottom:    i
				top:       j
				old_width: gap
				new_width: gap
			}
			used[i] = true
			used[j] = true
			break
		}
	}
	return out
}

// auto_snap_baseline moves the lowest level to zero when it is already near
// the baseline. A descender's bottom is far below zero and is not a baseline.
fn auto_snap_baseline(mut levels []AutoHintLevel, tolerance f64) {
	if levels.len == 0 {
		return
	}
	mut lowest := 0
	for i in 1 .. levels.len {
		if levels[i].old_px < levels[lowest].old_px {
			lowest = i
		}
	}
	if math.abs(levels[lowest].old_px) <= tolerance {
		levels[lowest].new_px = 0
		levels[lowest].kind = .kind_baseline
	}
}

// auto_snap_blue_zones snaps flat edges to OS/2's x-height and cap-height,
// rounded to whole pixels. The face states these in design units; no fixed
// fraction of the em is substituted when a face omits them.
fn auto_snap_blue_zones(mut levels []AutoHintLevel, f &Face, scale f64, tolerance f64) {
	if f.cap_height <= 0 || f.x_height <= 0 {
		return
	}
	cap_px := f64(var_ot_round(f.cap_height * scale))
	x_px := f64(var_ot_round(f.x_height * scale))
	if math.abs(cap_px - x_px) < 1.0 {
		return
	}
	for i in 0 .. levels.len {
		if levels[i].kind != .kind_none {
			continue
		}
		if math.abs(levels[i].old_px - x_px) <= tolerance {
			levels[i].new_px = x_px
			levels[i].kind = .kind_x_height
		} else if math.abs(levels[i].old_px - cap_px) <= tolerance {
			levels[i].new_px = cap_px
			levels[i].kind = .kind_cap_height
		}
	}
}

// auto_snap_stems rounds every stem width to a whole pixel and moves the
// pair symmetrically unless an anchor already holds one or both edges. The
// width is at least one pixel, so a hairline stem cannot snap itself away.
fn auto_snap_stems(mut levels []AutoHintLevel, mut stems []AutoHintStem, opt AutoHintOptions) {
	if !opt.stem_snap {
		return
	}
	for si in 0 .. stems.len {
		bottom := stems[si].bottom
		top := stems[si].top
		if bottom >= levels.len || top >= levels.len {
			continue
		}
		width := math.max(1.0, math.round(stems[si].old_width))
		bottom_kind := levels[bottom].kind
		top_kind := levels[top].kind
		if bottom_kind != .kind_none && top_kind != .kind_none {
			stems[si].new_width = levels[top].new_px - levels[bottom].new_px
			continue
		}
		if top_kind != .kind_none {
			levels[bottom].new_px = levels[top].new_px - width
			levels[bottom].kind = .kind_stem
		} else if bottom_kind != .kind_none {
			levels[top].new_px = levels[bottom].new_px + width
			levels[top].kind = .kind_stem
		} else {
			centre := (levels[bottom].old_px + levels[top].old_px) / 2.0
			rounded := math.round(centre + width / 2.0)
			levels[top].new_px = rounded
			levels[bottom].new_px = rounded - width
			levels[top].kind = .kind_stem
			levels[bottom].kind = .kind_stem
		}
		stems[si].new_width = width
	}
}

// auto_grid_levels lands every unanchored level on the integer grid. A grid
// snap is a kind of its own, distinct from a stem snap, so the report says
// which mechanism moved an edge.
fn auto_grid_levels(mut levels []AutoHintLevel) {
	for i in 0 .. levels.len {
		if levels[i].kind == .kind_none {
			levels[i].new_px = f64(var_ot_round(levels[i].old_px))
			levels[i].kind = .kind_grid
		}
	}
}

// auto_clamp_levels keeps the remap monotone: no level may overtake its
// neighbour or land closer than min_gap_px. Without this, two zone snaps a
// pixel apart could fold a contour inside out.
fn auto_clamp_levels(mut levels []AutoHintLevel, min_gap f64) {
	for i in 1 .. levels.len {
		limit := levels[i - 1].new_px + min_gap
		if levels[i].new_px < limit {
			levels[i].new_px = limit
		}
	}
}

// auto_remap interpolates between the fitted levels. Outside the first and
// last knot it translates by the end delta instead of extrapolating a slope,
// so a glyph with no levels at all is still placed correctly.
fn auto_remap(coord f64, levels []AutoHintLevel) f64 {
	if levels.len == 0 {
		return coord
	}
	// A neutered control is exactly the input, not the input plus the
	// round-off an interpolation would introduce.
	mut identity := true
	for level in levels {
		if level.old_px != level.new_px {
			identity = false
			break
		}
	}
	if identity {
		return coord
	}
	if coord <= levels[0].old_px {
		return coord - levels[0].old_px + levels[0].new_px
	}
	last := levels.len - 1
	if coord >= levels[last].old_px {
		return coord - levels[last].old_px + levels[last].new_px
	}
	for i in 0 .. last {
		a := levels[i]
		b := levels[i + 1]
		if coord <= b.old_px {
			span := b.old_px - a.old_px
			if span <= 0 {
				return a.new_px
			}
			t := (coord - a.old_px) / span
			return a.new_px + t * (b.new_px - a.new_px)
		}
	}
	return levels[last].new_px
}

// autohint_box measures the fitted ink without filling it. The box is the
// whole-pixel envelope of the flattened outline, in stb's left/top convention
// (positive left is how far the ink reaches left of the pen, positive top how
// far above the baseline), and it carries no coverage. It answers the zero
// offset; a caller drawing at a quarter-pixel shift moves the box with the
// ink, exactly as it would for rasterize_glyph.
pub fn (f &Face) autohint_box(gid u16, em_px f64, opt AutoHintOptions) raster.GlyphBitmap {
	fit := f.autohint_fit(gid, em_px, opt)
	bounds := auto_ink_bounds(fit)
	if bounds.w <= 0 || bounds.h <= 0 || bounds.w > 4096 || bounds.h > 4096 {
		return raster.GlyphBitmap{}
	}
	return raster.GlyphBitmap{
		width:  bounds.w
		height: bounds.h
		left:   -bounds.x0
		top:    bounds.y1
	}
}

// AutoInkBounds is the whole-pixel envelope of a flattened fitted outline.
struct AutoInkBounds {
	x0 int
	y0 int
	x1 int
	y1 int
	w  int
	h  int
}

// auto_ink_bounds walks the polygons of a fit and rounds their extremes out
// to whole pixels. It shares the flattener with the rasterizer so measure and
// draw cannot disagree about which pixels the outline touches.
fn auto_ink_bounds(fit AutoHintedOutline) AutoInkBounds {
	if fit.is_empty() {
		return AutoInkBounds{}
	}
	polys := auto_flatten(fit)
	mut xmin := math.inf(1)
	mut xmax := -math.inf(1)
	mut ymin := math.inf(1)
	mut ymax := -math.inf(1)
	for poly in polys {
		for i in 0 .. poly.len / 2 {
			x := poly[i * 2]
			y := poly[i * 2 + 1]
			xmin = math.min(xmin, x)
			xmax = math.max(xmax, x)
			ymin = math.min(ymin, y)
			ymax = math.max(ymax, y)
		}
	}
	if xmin > xmax || ymin > ymax {
		return AutoInkBounds{}
	}
	x0 := int(math.floor(xmin))
	y0 := int(math.floor(ymin))
	x1 := int(math.ceil(xmax))
	y1 := int(math.ceil(ymax))
	return AutoInkBounds{
		x0: x0
		y0: y0
		x1: x1
		y1: y1
		w:  x1 - x0
		h:  y1 - y0
	}
}

// autohint_rasterize fills the fitted outline into a bitmap. sub_x/sub_y are
// quarter-pixel pen offsets, the same convention rasterize_glyph uses. A
// fixed subrow count and a fixed traversal order make the coverage byte-for-
// byte repeatable; there is no early trim, so an outlined glyph never loses
// all of its ink to the snap.
pub fn (f &Face) autohint_rasterize(gid u16, em_px f64, sub_x i32, sub_y i32, opt AutoHintOptions) raster.GlyphBitmap {
	mut fit := f.autohint_fit(gid, em_px, opt)
	if fit.is_empty() {
		return raster.GlyphBitmap{}
	}
	dx := f64(sub_x) / 4.0
	dy := f64(sub_y) / 4.0
	if dx != 0 || dy != 0 {
		for i in 0 .. fit.xs.len {
			fit.xs[i] += dx
		}
		for i in 0 .. fit.ys.len {
			fit.ys[i] += dy
		}
	}
	bounds := auto_ink_bounds(fit)
	if bounds.w <= 0 || bounds.h <= 0 || bounds.w > 4096 || bounds.h > 4096 {
		return raster.GlyphBitmap{}
	}
	polys := auto_flatten(fit)
	mut edges := []AutoEdge{}
	for poly in polys {
		auto_edges_from_poly(poly, mut edges)
	}
	if edges.len == 0 {
		return raster.GlyphBitmap{}
	}
	subrows := if opt.subrows < 1 { 1 } else { opt.subrows }
	mut area := []f64{len: bounds.w * bounds.h}
	step := 1.0 / f64(subrows)
	for pixel_row in 0 .. bounds.h {
		for subrow in 0 .. subrows {
			sample_y := f64(bounds.y1) - f64(pixel_row) - f64(subrow) * step - step / 2.0
			crossings := auto_crossings(edges, sample_y)
			mut winding := 0
			mut span_start := 0.0
			for crossing in crossings {
				if winding == 0 {
					span_start = crossing.x
				}
				winding += crossing.dir
				if winding == 0 {
					auto_add_span(mut area, bounds, pixel_row, span_start, crossing.x)
				}
			}
		}
	}
	mut coverage := []u8{len: area.len}
	for i, v in area {
		coverage[i] = u8(var_ot_round(v * step * 255.0))
	}
	return raster.GlyphBitmap{
		coverage: coverage
		width:    bounds.w
		height:   bounds.h
		left:     -bounds.x0
		top:      bounds.y1
	}
}

// AutoEdge is one polygon edge in pixel space, y positive up.
struct AutoEdge {
	x0 f64
	y0 f64
	x1 f64
	y1 f64
}

// AutoCrossing is where an edge meets a scanline; dir is +1 going up and -1
// going down, which makes the nonzero winding rule possible.
struct AutoCrossing {
	x   f64
	dir int
}

fn auto_edges_from_poly(poly []f64, mut edges []AutoEdge) {
	n := poly.len / 2
	if n < 3 {
		return
	}
	for i in 0 .. n {
		j := (i + 1) % n
		x0 := poly[i * 2]
		y0 := poly[i * 2 + 1]
		x1 := poly[j * 2]
		y1 := poly[j * 2 + 1]
		if y0 == y1 {
			continue
		}
		edges << AutoEdge{
			x0: x0
			y0: y0
			x1: x1
			y1: y1
		}
	}
}

// auto_crossings returns the scanline's intersections sorted by x. The
// half-open y test counts a vertex's upward edge and not its downward one,
// so a scanline through a vertex does not double-count the crossing.
fn auto_crossings(edges []AutoEdge, y f64) []AutoCrossing {
	mut out := []AutoCrossing{}
	for edge in edges {
		lo := math.min(edge.y0, edge.y1)
		hi := math.max(edge.y0, edge.y1)
		if y < lo || y >= hi {
			continue
		}
		t := (y - edge.y0) / (edge.y1 - edge.y0)
		out << AutoCrossing{
			x:   edge.x0 + t * (edge.x1 - edge.x0)
			dir: if edge.y1 > edge.y0 { 1 } else { -1 }
		}
	}
	for i in 1 .. out.len {
		c := out[i]
		mut j := i - 1
		for j >= 0 && out[j].x > c.x {
			out[j + 1] = out[j]
			j--
		}
		out[j + 1] = c
	}
	return out
}

// auto_add_span lays one covered scanline span across the pixel columns,
// accumulating the overlap length so subrow samples average to coverage.
fn auto_add_span(mut area []f64, bounds AutoInkBounds, row int, x0 f64, x1 f64) {
	lo := math.max(x0, f64(bounds.x0))
	hi := math.min(x1, f64(bounds.x1))
	if hi <= lo {
		return
	}
	for x := int(math.floor(lo)); x < int(math.ceil(hi)); x++ {
		left := math.max(lo, f64(x))
		right := math.min(hi, f64(x + 1))
		if right > left {
			area[row * bounds.w + x - bounds.x0] += right - left
		}
	}
}

// auto_flatten converts every contour into one closed polygon, splitting
// quadratic segments until the control point is within a quarter pixel of the
// chord. The point list is in pixel space and shares no state with the face.
fn auto_flatten(fit AutoHintedOutline) [][]f64 {
	mut out := [][]f64{}
	mut start := 0
	for end in fit.end_pts {
		n := end - start + 1
		if n >= 3 && end < fit.xs.len {
			out << auto_flatten_contour(fit, start, n)
		}
		start = end + 1
	}
	return out
}

fn auto_flatten_contour(fit AutoHintedOutline, start int, n int) []f64 {
	mut poly := []f64{}
	mut first := -1
	if fit.on_curve[start] {
		first = start
	} else if fit.on_curve[start + n - 1] {
		first = start + n - 1
	} else {
		// Both ends off-curve: the contour starts at their implied midpoint.
		a := start + n - 1
		b := start
		poly << (fit.xs[a] + fit.xs[b]) / 2.0
		poly << (fit.ys[a] + fit.ys[b]) / 2.0
	}
	mut last_x := 0.0
	mut last_y := 0.0
	if first >= 0 {
		last_x = fit.xs[first]
		last_y = fit.ys[first]
		poly << last_x
		poly << last_y
	}
	mut off_x := 0.0
	mut off_y := 0.0
	mut has_off := false
	begin := if first >= 0 { (first - start + 1) % n } else { 0 }
	for k in 0 .. n {
		idx := start + (begin + k) % n
		px := fit.xs[idx]
		py := fit.ys[idx]
		if fit.on_curve[idx] {
			if has_off {
				auto_append_quad(mut poly, last_x, last_y, off_x, off_y, px, py)
				has_off = false
			} else if poly.len >= 2 && (px != last_x || py != last_y) {
				poly << px
				poly << py
			}
			last_x = px
			last_y = py
			continue
		}
		if has_off {
			mid_x := (off_x + px) / 2.0
			mid_y := (off_y + py) / 2.0
			auto_append_quad(mut poly, last_x, last_y, off_x, off_y, mid_x, mid_y)
			last_x = mid_x
			last_y = mid_y
		}
		off_x = px
		off_y = py
		has_off = true
	}
	if has_off {
		close_x := poly[0]
		close_y := poly[1]
		auto_append_quad(mut poly, last_x, last_y, off_x, off_y, close_x, close_y)
	} else if poly.len >= 2 && (poly[0] != last_x || poly[1] != last_y) {
		poly << poly[0]
		poly << poly[1]
	}
	return poly
}

fn auto_append_quad(mut poly []f64, x0 f64, y0 f64, cx f64, cy f64, x2 f64, y2 f64) {
	auto_split_quad(mut poly, x0, y0, cx, cy, x2, y2, 0)
}

fn auto_split_quad(mut poly []f64, x0 f64, y0 f64, cx f64, cy f64, x2 f64, y2 f64, depth int) {
	dx := x2 - x0
	dy := y2 - y0
	mut flat := false
	if dx == 0 && dy == 0 {
		flat = true
	} else {
		distance := math.abs(dx * (cy - y0) - dy * (cx - x0)) / math.sqrt(dx * dx + dy * dy)
		flat = distance <= 0.25
	}
	if flat || depth >= 10 {
		poly << x2
		poly << y2
		return
	}
	q0x := (x0 + cx) / 2.0
	q0y := (y0 + cy) / 2.0
	q1x := (cx + x2) / 2.0
	q1y := (cy + y2) / 2.0
	mx := (q0x + q1x) / 2.0
	my := (q0y + q1y) / 2.0
	auto_split_quad(mut poly, x0, y0, q0x, q0y, mx, my, depth + 1)
	auto_split_quad(mut poly, mx, my, q1x, q1y, x2, y2, depth + 1)
}
