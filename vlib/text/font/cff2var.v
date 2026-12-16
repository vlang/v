// CFF2 VarStore → gvar conversion (14.6). `cff2_to_gvar` turns a variable
// 'OTTO' face with CFF2 outlines into a TrueType-outline sfnt that stays
// variable: the default cubic outlines go through the same cu2qu fitter as
// `cff_to_glyf` (with a fixed piece count, see below), and the CFF2 blend
// deltas are recovered as gvar tuples over
// the VarStore's own variation regions. fvar, avar, HVAR, MVAR, cmap and every
// other non-outline table are carried across verbatim, so the new face keeps
// the same design space and named instances as the source.
//
// The recovery is deliberately indirect. A CFF2 charstring blends its operands
// with the scalar of every region in the ItemVariationData it names; a gvar
// tuple applies its delta with the same tent scalar. The two scalar functions
// are identical (`hvar_region_scalar` and `var_tuple_scalar` are the same
// formula), so a set of tuples whose regions span the VarStore reproduces the
// CFF2 blend at every normalized coordinate. We evaluate the CFF2 outline at a
// few probe coordinates, fit quadratics there, subtract the default outline,
// and solve for the per-region deltas. Region functions can be linearly
// dependent (Source Sans 3's third region is 0.5999755859375 * region 0 +
// region 1), so the solver works on a maximal independent basis; redundant
// regions' contributions fold into the basis tuples. Peaks are used as the
// first probes because their scalars are near 1, which keeps the solve away
// from the small, rounding-dominated differences near the default.
//
// cu2qu normally re-picks the number of quadratics per cubic at every
// instance, which would leave two instances with different point counts and
// no delta to carry between them. This conversion fixes one count per cubic —
// the largest count the one-unit fitter needs at the default, the region peaks
// and the named instances — and uses that same fitter at every coordinate.
// It keeps the point correspondence gvar needs at the cost of a few extra
// points on curves that only the heavier instances needed.
//
// Refusals are explicit: no VarStore, a VarStore whose axes do not match fvar,
// a multi-axis store, a region that crosses zero or has a zero peak, a
// VarData that names an unknown region, a glyph whose curve count changes
// between the default and a probe, and deltas that do not fit gvar's
// i16/short-offset shapes. Those cases need a different representation, not a
// guess here.
module font

import math

// CvProbe is one normalized coordinate vector and the scalars of the basis
// regions at it. With a single axis the vector has one element.
struct CvProbe {
	coords []f64
	vals   []f64
}

// CvGlyphDelta is one glyph's per-point deltas, one pair per basis region.
// The four phantom points are always zero: CFF2 carries no width, so hmtx and
// HVAR stay authoritative for advances.
struct CvGlyphDelta {
	dx [][]i16
	dy [][]i16
}

// CvTuple is one emitted gvar tuple: its region's peak and, when the region's
// edges differ from the tent a simple tuple implies, its explicit start/end.
struct CvTuple {
	peak         []i16
	start        []i16
	end          []i16
	intermediate bool
}

// cff2_to_gvar converts a variable CFF2 face into a TrueType-outline sfnt with
// a real gvar table. Glyph ids, the fvar design space and every non-outline
// table are preserved; maxp becomes 1.0 and head's loca format follows the
// rebuilt glyf. The result still reports variable through fvar/gvar.
pub fn cff2_to_gvar(font_bytes []u8) ![]u8 {
	sfnt := parse_sfnt(font_bytes) or { return err }
	if sfnt.has(tag_glyf) || sfnt.has(tag_loca) {
		return error('cff2var: the font already has TrueType outlines')
	}
	if !sfnt.has(tag_cff2) {
		return error('cff2var: the font has no CFF2 outlines to convert')
	}
	if !sfnt.has(tag_fvar) {
		return error('cff2var: the font has no fvar table, so gvar would have no axes')
	}
	face := new_face(font_bytes) or { return err }
	axes := face.read_variable_axes()
	if axes.len == 0 {
		return error('cff2var: fvar carries no usable axes')
	}
	c := parse_cff2(sfnt.table_data(tag_cff2)) or { return err }
	if !c.has_var_store {
		return error('cff2var: the CFF2 table has no VarStore, so there are no deltas to emit')
	}
	store := c.var_store
	if store.axis_count == 0 {
		return error('cff2var: the VarStore declares zero axes')
	}
	if store.axis_count != axes.len {
		return error('cff2var: the VarStore spans ${store.axis_count} axes but fvar declares ${axes.len}')
	}
	// The probe grid and the point solve below are written for one axis. A
	// multi-axis store needs a joint basis over the product space; refusing
	// it here is safer than emitting tuples whose scalars drift off-design.
	if store.axis_count != 1 {
		return error('cff2var: unsupported VarStore with ${store.axis_count} axes; only single-axis stores are converted')
	}
	if store.regions.len == 0 {
		return error('cff2var: the VarStore declares no regions')
	}
	for ri, reg in store.regions {
		if reg.len != store.axis_count {
			return error('cff2var: region ${ri} has ${reg.len} axis triples, want ${store.axis_count}')
		}
		t := reg[0]
		if t.start > t.peak || t.peak > t.end {
			return error('cff2var: region ${ri} has start ${t.start} > peak ${t.peak} or peak > end ${t.end}')
		}
		if t.start < 0.0 && t.end > 0.0 {
			return error('cff2var: region ${ri} crosses zero, which a gvar tuple cannot represent')
		}
		if t.peak == 0.0 {
			return error('cff2var: region ${ri} has a zero peak and contributes nothing')
		}
	}
	for di, data in store.datas {
		for ridx in data.region_indexes {
			if ridx < 0 || ridx >= store.regions.len {
				return error('cff2var: VarData ${di} names region ${ridx}, outside the ${store.regions.len} regions')
			}
		}
	}

	num := face.num_glyphs
	if num < 1 || num > 0xffff {
		return error('cff2var: glyph count ${num} is outside 1..65535')
	}
	if c.num_charstrings != num {
		return error('cff2var: ${c.num_charstrings} charstrings for ${num} glyphs')
	}

	grid := cv_grid(store)
	basis := cv_basis(store, grid) or { return err }
	if basis.len == 0 {
		return error('cff2var: every VarStore region is inert; no gvar tuples to emit')
	}
	probes := cv_probes(store, basis, grid) or { return err }
	mut pmat := [][]f64{}
	for p in probes {
		pmat << p.vals.clone()
	}
	// cv_probes has already proved pmat full rank; the length check here keeps
	// the inverse's quadratic work bounded by the basis size.
	if pmat.len != basis.len {
		return error('cff2var: probe matrix has ${pmat.len} rows for ${basis.len} basis regions')
	}
	inverse := cv_invert(pmat) or { return err }

	// Named instances are extra coordinates for choosing the quadratic counts:
	// a curve may need a third piece at wght 500 even though both basis peaks
	// settle for two. Solving still uses only the independent basis peaks.
	mut n_coords := [][]f64{}
	for p in probes {
		n_coords << p.coords
	}
	for coords in cv_named_coords(sfnt.table_data(tag_fvar), sfnt.table_data(tag_avar), axes) {
		n_coords << coords
	}

	mut defaults := []GlyfOutline{len: num, init: GlyfOutline{}}
	mut glyphs := [][]u8{len: num, init: []u8{}}
	mut plan := [][]int{len: num, init: []int{}}
	for gid in 0 .. num {
		base := c.outline(gid) or { return err }
		mut ns := cv_curve_counts(&base) or { return err }
		for coords in n_coords {
			oi := c.outline_instanced(gid, coords) or { return err }
			ni := cv_curve_counts(&oi) or { return err }
			if ni.len != ns.len {
				return error('cff2var: gid ${gid} changes its curve count between the default and a named instance')
			}
			for k, n in ni {
				if n > ns[k] {
					ns[k] = n
				}
			}
		}
		q := cv_compatible_quad(&base, ns) or { return err }
		defaults[gid] = q
		glyphs[gid] = write_simple_glyph(&q) or { return err }
		plan[gid] = ns
	}

	mut deltas := []CvGlyphDelta{len: num, init: CvGlyphDelta{}}
	for gid in 0 .. num {
		npts := defaults[gid].xs.len
		mut dx := [][]i16{}
		mut dy := [][]i16{}
		for _ in 0 .. basis.len {
			dx << []i16{len: npts + 4, init: 0}
			dy << []i16{len: npts + 4, init: 0}
		}
		if npts > 0 {
			mut px := []f64{len: basis.len * npts, init: 0.0}
			mut py := []f64{len: basis.len * npts, init: 0.0}
			for pi, probe in probes {
				oi := c.outline_instanced(gid, probe.coords) or { return err }
				qi := cv_compatible_quad(&oi, plan[gid]) or { return err }
				if qi.xs.len != npts || qi.end_pts != defaults[gid].end_pts {
					return error('cff2var: gid ${gid} keeps ${qi.xs.len} points at probe ${pi} but ${npts} at the default')
				}
				for k in 0 .. npts {
					px[pi * npts + k] = f64(qi.xs[k] - defaults[gid].xs[k])
					py[pi * npts + k] = f64(qi.ys[k] - defaults[gid].ys[k])
				}
			}
			for k in 0 .. npts {
				for b in 0 .. basis.len {
					mut sx := 0.0
					mut sy := 0.0
					for pi in 0 .. basis.len {
						coef := inverse[b * basis.len + pi]
						sx += coef * px[pi * npts + k]
						sy += coef * py[pi * npts + k]
					}
					vx := hvar_ot_round(sx)
					vy := hvar_ot_round(sy)
					if vx < -32768 || vx > 32767 || vy < -32768 || vy > 32767 {
						return error('cff2var: gid ${gid} point ${k} delta (${vx}, ${vy}) does not fit an i16')
					}
					dx[b][k] = i16(vx)
					dy[b][k] = i16(vy)
				}
			}
		}
		deltas[gid] = CvGlyphDelta{ dx: dx, dy: dy }
	}

	new_glyf, new_loca, long := build_glyf_loca(glyphs) or { return err }
	new_gvar := cv_build_gvar(store, basis, deltas) or { return err }

	mut head := sfnt.table_data(tag_head).clone()
	if head.len < 52 {
		return error('cff2var: head is shorter than 52 bytes')
	}
	// indexToLocFormat is a big-endian i16 at head+50: the flag lives in the
	// low byte, not the high one.
	head[50] = u8(0)
	head[51] = if long { u8(1) } else { u8(0) }
	new_maxp := build_maxp(num) or { return err }

	mut b := new_builder(sfnt_version_truetype)
	for tag in sfnt.tables.keys() {
		if tag == tag_cff2 || tag == tag_glyf || tag == tag_loca || tag == tag_gvar || tag == tag_head || tag == tag_maxp {
			continue
		}
		b.set(tag, sfnt.table_data(tag)) or { return err }
	}
	b.set(tag_head, head) or { return err }
	b.set(tag_maxp, new_maxp) or { return err }
	b.set(tag_glyf, new_glyf) or { return err }
	b.set(tag_loca, new_loca) or { return err }
	b.set(tag_gvar, new_gvar) or { return err }
	return b.build()
}

// cv_curve_counts answers the quadratic count cu2qu would pick for each cubic
// of an outline, in op order. The counts are later raised to the maximum seen
// over the default, the variation peaks and the named instances, which gives
// every instance the same glyf point set: without that, a curve that needs one
// more quadratic at a heavier weight has no per-point delta map back to the
// default outline.
fn cv_curve_counts(out &CffOutline) ![]int {
	mut ns := []int{}
	mut cur := CqVec{0.0, 0.0}
	for op in out.ops {
		if op.kind == .move_to || op.kind == .line_to {
			if op.pts.len == 2 {
				cur = CqVec{op.pts[0], op.pts[1]}
			}
			continue
		}
		if op.kind != .curve_to {
			continue
		}
		if op.pts.len != 6 {
			ns << 2
			continue
		}
		c := [cur, CqVec{op.pts[0], op.pts[1]}, CqVec{op.pts[2], op.pts[3]},
			CqVec{op.pts[4], op.pts[5]}]
		mut n := 2
		if spline := cq_curve_to_quad(c, 1.0) {
			n = spline.len - 2
		}
		if n < 1 {
			n = 1
		}
		// cu2qu accepts only the smallest n that fits; a larger n may fail
		// its refinement test. Grow n until the fit itself succeeds, so the
		// fixed count used at every instance is known to be a good fit here.
		for n <= 32 {
			if cq_approx_spline(c, n, 1.0) != none {
				break
			}
			n++
		}
		if n > 32 {
			return error('cff2var: no quadratic fit in 32 pieces for a cubic')
		}
		ns << n
		cur = c[3]
	}
	return ns
}

// cv_fixed_spline asks fontTools' fitter for an n-piece quadratic spline of
// the cubic within one design unit. The count n is fixed for every instance,
// so the glyf point order is stable; the fitter's own refinement test (which
// cv_curve_counts has already satisfied for this cubic) keeps the curve close
// to the CFF2 path. glyf does not store implied on-curve midpoints between
// consecutive off-curve controls, so those are inserted here explicitly.
fn cv_fixed_spline(c []CqVec, n int) !([]CqVec, []bool) {
	spline := cq_approx_spline(c, n, 1.0) or {
		return error('cff2var: no ${n}-piece quadratic fit within one unit')
	}
	mut pts := []CqVec{cap: 2 * n + 1}
	mut ons := []bool{cap: 2 * n + 1}
	pts << spline[0]
	ons << true
	for i in 1 .. spline.len - 1 {
		pts << spline[i]
		ons << false
		if i + 1 < spline.len - 1 {
			pts << cq_scale(cq_add(spline[i], spline[i + 1]), 0.5)
			ons << true
		}
	}
	pts << spline[spline.len - 1]
	ons << true
	return pts, ons
}

// cv_close_contour records a contour end without discarding a repeated last
// point. cubic_to_quad drops one to please glyf's pen, but whether two rounded
// points compare equal can change with the instance; dropping here would make
// the point count, and therefore every gvar delta index, move with it.
fn cv_close_contour(pts []CqVec, ons []bool, ends []int, start int) ([]CqVec, []bool, []int) {
	mut e := ends.clone()
	if pts.len > start {
		e << pts.len - 1
	}
	return pts, ons, e
}

// cv_compatible_quad is cubic_to_quad with a fixed quadratic count per cubic,
// using cu2qu's own n-piece fit. Unlike subdividing an adaptive fit, this keeps
// the same point-to-curve correspondence at every instance.
fn cv_compatible_quad(out &CffOutline, ns []int) !GlyfOutline {
	mut pts := []CqVec{}
	mut ons := []bool{}
	mut ends := []int{}
	mut cur := CqVec{0.0, 0.0}
	mut start := -1
	mut ci := 0
	for op in out.ops {
		match op.kind {
			.move_to {
				if start >= 0 {
					pts, ons, ends = cv_close_contour(pts, ons, ends, start)
					start = -1
				}
				if op.pts.len != 2 {
					return error('cff2var: move_to has ${op.pts.len} values, want 2')
				}
				cur = CqVec{op.pts[0], op.pts[1]}
				pts << cur
				ons << true
				start = pts.len - 1
			}
			.line_to {
				if start < 0 || op.pts.len != 2 {
					return error('cff2var: line_to outside a contour or with ${op.pts.len} values')
				}
				cur = CqVec{op.pts[0], op.pts[1]}
				pts << cur
				ons << true
			}
			.curve_to {
				if start < 0 || op.pts.len != 6 {
					return error('cff2var: curve_to outside a contour or with ${op.pts.len} values')
				}
				if ci >= ns.len {
					return error('cff2var: more curves than the saved quadratic counts')
				}
				target := ns[ci]
				ci++
				c := [
					cur,
					CqVec{op.pts[0], op.pts[1]},
					CqVec{op.pts[2], op.pts[3]},
					CqVec{op.pts[4], op.pts[5]},
				]
				sp, sp_on := cv_fixed_spline(c, target) or { return err }
				for i in 1 .. sp.len {
					pts << sp[i]
					ons << sp_on[i]
				}
				cur = sp[sp.len - 1]
			}
			.close_path {
				if start >= 0 {
					pts, ons, ends = cv_close_contour(pts, ons, ends, start)
					start = -1
				}
			}
		}
	}
	if start >= 0 {
		pts, ons, ends = cv_close_contour(pts, ons, ends, start)
	}
	mut g := GlyfOutline{ end_pts: ends }
	for p in pts {
		g.xs << var_ot_round(p.x)
		g.ys << var_ot_round(p.y)
	}
	g.on_curve = ons
	return g
}

// cv_named_coords answers the avar-warped blend coordinates of every named
// fvar instance. They are extra places to check cu2qu segmentation: a curve
// can need another quadratic at a named weight that neither region peak uses.
fn cv_named_coords(fvar []u8, avar []u8, axes []VariableAxis) [][]f64 {
	mut out := [][]f64{}
	if fvar.len < 16 || axes.len == 0 {
		return out
	}
	r := new_reader(fvar)
	axis_count := int(r.u16_at(8))
	inst_count := int(r.u16_at(12))
	inst_size := int(r.u16_at(14))
	if axis_count != axes.len || inst_size < 2 + axis_count * 4 {
		return out
	}
	mut at := int(r.u16_at(4)) + axis_count * 20
	for _ in 0 .. inst_count {
		if !r.has(at, inst_size) {
			break
		}
		mut coords := []f64{len: axis_count, init: 0.0}
		for a in 0 .. axis_count {
			coords[a] = f64(r.i32_at(at + 2 + a * 4)) / 65536.0
		}
		blended := var_blend_coords(axes, avar, coords) or { return out }
		out << blended
		at += inst_size
	}
	return out
}

// cv_grid answers the normalized coordinates at which region scalar functions
// are sampled to find a basis. Breakpoints (start, peak, end) and the
// midpoints between them cover every linear piece of a tent; -1, 0 and 1 are
// always present so an inert region is seen as such.
fn cv_grid(store HvarVarStore) []f64 {
	mut vals := []f64{}
	vals << -1.0
	vals << 0.0
	vals << 1.0
	for reg in store.regions {
		vals << reg[0].start
		vals << reg[0].peak
		vals << reg[0].end
	}
	vals.sort()
	mut uniq := []f64{}
	for v in vals {
		if uniq.len == 0 || math.abs(v - uniq[uniq.len - 1]) > 1e-9 {
			uniq << v
		}
	}
	mut grid := []f64{}
	for i, v in uniq {
		grid << v
		if i + 1 < uniq.len {
			grid << (v + uniq[i + 1]) / 2.0
		}
	}
	return grid
}

// cv_basis answers the indices of a maximal linearly independent set of region
// scalar functions. A region already spanned by the current basis is dropped;
// its contribution will be folded into the basis tuples by the point solve.
fn cv_basis(store HvarVarStore, grid []f64) ![]int {
	mut vecs := [][]f64{len: store.regions.len, init: []f64{}}
	for r in 0 .. store.regions.len {
		mut v := []f64{len: grid.len, init: 0.0}
		for gi, x in grid {
			v[gi] = hvar_region_scalar(store.regions[r], [x])
		}
		vecs[r] = v
	}
	mut basis := []int{}
	for r in 0 .. store.regions.len {
		mut trial := [][]f64{cap: basis.len + 1}
		for b in basis {
			trial << vecs[b]
		}
		trial << vecs[r]
		if cv_rank(trial, grid.len) == basis.len + 1 {
			basis << r
		}
	}
	return basis
}

// cv_rank is the row rank of rows truncated to cols columns, computed by
// Gaussian elimination with a fixed tolerance. The scalar values are O(1), so
// a 1e-9 pivot floor separates real independence from F2DOT14 round-off.
fn cv_rank(rows [][]f64, cols int) int {
	mut m := []f64{len: rows.len * cols, init: 0.0}
	for i, row in rows {
		for j in 0 .. cols {
			m[i * cols + j] = row[j]
		}
	}
	mut rank := 0
	for col in 0 .. cols {
		mut pivot := -1
		mut best := 1e-9
		for r in rank .. rows.len {
			v := math.abs(m[r * cols + col])
			if v > best {
				best = v
				pivot = r
			}
		}
		if pivot < 0 {
			continue
		}
		for j in 0 .. cols {
			tmp := m[rank * cols + j]
			m[rank * cols + j] = m[pivot * cols + j]
			m[pivot * cols + j] = tmp
		}
		pv := m[rank * cols + col]
		for j in 0 .. cols {
			m[rank * cols + j] /= pv
		}
		for r in 0 .. rows.len {
			if r == rank {
				continue
			}
			f := m[r * cols + col]
			if math.abs(f) < 1e-12 {
				continue
			}
			for j in 0 .. cols {
				m[r * cols + j] -= f * m[rank * cols + j]
			}
		}
		rank++
	}
	return rank
}

// cv_probes answers one coordinate vector per basis region whose basis-scalar
// row is independent of the others. Region peaks are tried first: a peak has
// scalar 1 for its own region and usually 0 for the rest, which is both
// well-conditioned and where the CFF2 deltas are largest. Grid points fill in
// when two regions share a peak.
fn cv_probes(store HvarVarStore, basis []int, grid []f64) ![]CvProbe {
	mut cands := [][]f64{}
	for b in basis {
		cands << [store.regions[b][0].peak]
	}
	for x in grid {
		cands << [x]
	}
	mut probes := []CvProbe{}
	for cand in cands {
		mut vals := []f64{len: basis.len, init: 0.0}
		for bi, r in basis {
			vals[bi] = hvar_region_scalar(store.regions[r], cand)
		}
		mut trial := [][]f64{cap: probes.len + 1}
		for p in probes {
			trial << p.vals
		}
		trial << vals
		if cv_rank(trial, basis.len) == probes.len + 1 {
			probes << CvProbe{ coords: cand, vals: vals }
			if probes.len == basis.len {
				break
			}
		}
	}
	if probes.len != basis.len {
		return error('cff2var: found only ${probes.len} independent probes for ${basis.len} basis regions')
	}
	return probes
}

// cv_invert inverts a square matrix by Gauss-Jordan elimination. The caller
// has already proved it full rank; a singular answer here means the probe
// rows were accepted with a tolerance that hid a dependency.
fn cv_invert(mat [][]f64) ![]f64 {
	n := mat.len
	mut a := []f64{len: n * 2 * n, init: 0.0}
	for i in 0 .. n {
		for j in 0 .. n {
			a[i * 2 * n + j] = mat[i][j]
			a[i * 2 * n + n + j] = if i == j { 1.0 } else { 0.0 }
		}
	}
	for col in 0 .. n {
		mut pivot := -1
		mut best := 1e-9
		for r in col .. n {
			v := math.abs(a[r * 2 * n + col])
			if v > best {
				best = v
				pivot = r
			}
		}
		if pivot < 0 {
			return error('cff2var: the variation probe matrix is singular')
		}
		for j in 0 .. 2 * n {
			tmp := a[col * 2 * n + j]
			a[col * 2 * n + j] = a[pivot * 2 * n + j]
			a[pivot * 2 * n + j] = tmp
		}
		pv := a[col * 2 * n + col]
		for j in 0 .. 2 * n {
			a[col * 2 * n + j] /= pv
		}
		for r in 0 .. n {
			if r == col {
				continue
			}
			f := a[r * 2 * n + col]
			if math.abs(f) < 1e-12 {
				continue
			}
			for j in 0 .. 2 * n {
				a[r * 2 * n + j] -= f * a[col * 2 * n + j]
			}
		}
	}
	mut out := []f64{len: n * n, init: 0.0}
	for i in 0 .. n {
		for j in 0 .. n {
			out[i * n + j] = a[i * 2 * n + n + j]
		}
	}
	return out
}

// cv_build_gvar writes the gvar table: short offsets, no shared tuples, one
// embedded tuple per basis region with a nonzero delta. A region whose edges
// differ from the tent a peak implies uses gvar's intermediate flag so the
// engine's scalar matches the CFF2 region scalar exactly. Deltas are packed in
// 64-value runs with the same narrowest-encoding rule as build_gvar.
fn cv_build_gvar(store HvarVarStore, basis []int, deltas []CvGlyphDelta) ![]u8 {
	if basis.len > 0x0fff {
		return error('cff2var: ${basis.len} tuples do not fit a gvar tupleIndex')
	}
	mut tuples := []CvTuple{len: basis.len, init: CvTuple{}}
	for bi, r in basis {
		mut peak := []i16{len: store.axis_count, init: 0}
		mut start := []i16{len: store.axis_count, init: 0}
		mut end := []i16{len: store.axis_count, init: 0}
		mut intermediate := false
		for a in 0 .. store.axis_count {
			t := store.regions[r][a]
			peak[a] = gvar_f2dot14(t.peak) or { return err }
			start[a] = gvar_f2dot14(t.start) or { return err }
			end[a] = gvar_f2dot14(t.end) or { return err }
			want_start := if t.peak < 0.0 { t.peak } else { 0.0 }
			want_end := if t.peak > 0.0 { t.peak } else { 0.0 }
			if math.abs(t.start - want_start) > 1e-9 || math.abs(t.end - want_end) > 1e-9 {
				intermediate = true
			}
		}
		tuples[bi] = CvTuple{
			peak:         peak
			start:        start
			end:          end
			intermediate: intermediate
		}
	}

	mut data := []u8{}
	mut offsets := []int{cap: deltas.len + 1}
	offsets << 0
	for glyph in deltas {
		mut used := []int{}
		for bi in 0 .. basis.len {
			for v in glyph.dx[bi] {
				if v != 0 {
					used << bi
					break
				}
			}
			if bi in used {
				continue
			}
			for v in glyph.dy[bi] {
				if v != 0 {
					used << bi
					break
				}
			}
		}
		if used.len > 0 {
			mut aux_at := 4
			for bi in used {
				aux_at += 4 + store.axis_count * 2
				if tuples[bi].intermediate {
					aux_at += store.axis_count * 4
				}
			}
			if aux_at > 0xffff {
				return error('cff2var: glyph aux offset ${aux_at} does not fit u16')
			}
			mut packed_x := [][]u8{len: used.len, init: []u8{}}
			mut packed_y := [][]u8{len: used.len, init: []u8{}}
			for i, bi in used {
				packed_x[i] = cv_pack_deltas(glyph.dx[bi])
				packed_y[i] = cv_pack_deltas(glyph.dy[bi])
			}
			count := 0x8000 | used.len // shared all-points run precedes the tuples
			cv_w16(mut data, u16(count))
			cv_w16(mut data, u16(aux_at))
			for i, bi in used {
				size := packed_x[i].len + packed_y[i].len
				if size > 0xffff {
					return error('cff2var: tuple ${bi} delta size ${size} does not fit u16')
				}
				cv_w16(mut data, u16(size))
				mut idx := 0x8000 | bi
				if tuples[bi].intermediate {
					idx |= 0x4000
				}
				cv_w16(mut data, u16(idx))
				for v in tuples[bi].peak {
					cv_w16(mut data, u16(v))
				}
				if tuples[bi].intermediate {
					for v in tuples[bi].start {
						cv_w16(mut data, u16(v))
					}
					for v in tuples[bi].end {
						cv_w16(mut data, u16(v))
					}
				}
			}
			data << u8(0) // shared point run: all points, including the phantoms
			for i in 0 .. used.len {
				data << packed_x[i]
				data << packed_y[i]
			}
			if data.len % 2 != 0 {
				data << u8(0)
			}
		}
		offsets << data.len
	}
	// Short offsets store half the byte offset, so anything past 0x1fffe
	// promotes the whole table to 32-bit offsets. The engine's reader accepts
	// both forms and reads long offsets as byte counts.
	long := data.len > 0x1fffe
	if data.len > 0xffffffff {
		return error('cff2var: gvar data is too large for 32-bit offsets')
	}
	stride := if long { 4 } else { 2 }
	data_base := 20 + stride * (deltas.len + 1)
	mut out := []u8{len: data_base + data.len, init: 0}
	cv_put16(mut out, 0, u16(1)) // majorVersion
	cv_put16(mut out, 4, u16(store.axis_count))
	cv_put32(mut out, 8, u32(data_base)) // sharedTuplesOffset; sharedTupleCount is 0
	cv_put16(mut out, 12, u16(deltas.len))
	cv_put16(mut out, 14, u16(if long { 1 } else { 0 })) // flags: bit 0 selects long offsets
	cv_put32(mut out, 16, u32(data_base))
	for i, off in offsets {
		if long {
			cv_put32(mut out, 20 + i * 4, u32(off))
		} else {
			cv_put16(mut out, 20 + i * 2, u16(off / 2))
		}
	}
	for i, byte_val in data {
		out[data_base + i] = byte_val
	}
	return out
}

// cv_pack_deltas mirrors gvar_pack_deltas: 64-value runs, each choosing zero
// fill, signed bytes or signed words, with the run length minus one in the low
// six bits of the header.
fn cv_pack_deltas(vals []i16) []u8 {
	mut out := []u8{}
	mut i := 0
	for i < vals.len {
		n := imin(64, vals.len - i)
		mut all_zero := true
		mut all_byte := true
		for v in vals[i..i + n] {
			if v != 0 {
				all_zero = false
			}
			if v < -128 || v > 127 {
				all_byte = false
			}
		}
		if all_zero {
			out << u8(0x80 | u8(n - 1))
		} else if all_byte {
			out << u8(n - 1)
			for v in vals[i..i + n] {
				mut x := i64(v)
				if x < 0 {
					x += 256
				}
				out << u8(x & 0xff)
			}
		} else {
			out << u8(0x40 | u8(n - 1))
			for v in vals[i..i + n] {
				mut x := i64(v)
				if x < 0 {
					x += 65536
				}
				out << u8((x >> 8) & 0xff)
				out << u8(x & 0xff)
			}
		}
		i += n
	}
	return out
}

// cv_w16 and cv_w32 append big-endian fields to a growing byte slice.
fn cv_w16(mut out []u8, v u16) {
	out << u8((v >> 8) & 0xff)
	out << u8(v & 0xff)
}

fn cv_w32(mut out []u8, v u32) {
	out << u8((v >> 24) & 0xff)
	out << u8((v >> 16) & 0xff)
	out << u8((v >> 8) & 0xff)
	out << u8(v & 0xff)
}

// cv_put16 and cv_put32 patch a preallocated header at a fixed offset.
fn cv_put16(mut out []u8, off int, v u16) {
	out[off] = u8((v >> 8) & 0xff)
	out[off + 1] = u8(v & 0xff)
}

fn cv_put32(mut out []u8, off int, v u32) {
	out[off] = u8((v >> 24) & 0xff)
	out[off + 1] = u8((v >> 16) & 0xff)
	out[off + 2] = u8((v >> 8) & 0xff)
	out[off + 3] = u8(v & 0xff)
}
