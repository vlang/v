module layout

// Text geometry: hit testing, carets and selection rectangles.
//
// A laid-out line is glyphs in visual order, ready to draw. An editor needs
// the other direction: a point on the page back to a character, a character
// to a caret position, and a character range to the rectangles a highlight
// covers. That is what this module answers, in line coordinates: x from the
// line's left edge, y down from the baseline, so a caret bar at the answered
// x runs from -line.ascent to line.descent.
//
// Carets live *between* characters and are numbered 0..n in logical order:
// caret 0 is before the first character, caret n after the last. A click
// maps to the nearest such boundary; a boundary inside one glyph's advance
// box goes to whichever half the point falls in. There are no caret
// positions inside a ligature or a combining sequence: a boundary between two
// glyphs reporting the same cluster is not a stop, and a caret naming a
// covered character snaps to the nearest boundary spanning it. That is a
// deliberate restriction, not a gap: splitting a fused glyph would draw a
// caret through ink that belongs to two characters at once.
//
// Bidi rides one stored bit per glyph: the embedding direction of the run
// the glyph was shaped in, stamped where runs are shaped and carried
// through every transform untouched. Two adjacent visual glyphs inside one
// run name their shared boundary unambiguously, in either direction; a
// boundary where runs meet — the two flags differing — ends two runs and
// names both ends. Cluster arithmetic alone cannot do this: reordering puts
// non-adjacent clusters next to each other with either sign, so a seam and
// a fusion look identical without the flag.

// Hit is where a point in line coordinates lands.
//
// index and trailing name the logical caret the way Pango does: the caret
// goes before character index when trailing is false, after it when true.
// x and y are where to draw it: (x, 0) on a horizontal line, (0, y) down a
// vertical column.
pub struct Hit {
pub:
	// index is the input rune index the caret belongs to.
	index int
	// trailing says the caret goes after index rather than before it.
	trailing bool
	// x and y are the caret point in line coordinates.
	x f64
	y f64
}

// SelectionRect is one highlighted box in line coordinates: x left, y top
// (at -line.ascent), w width, h line.ascent + line.descent. A range crossing
// a bidi run boundary answers one rect per visual run, in visual order; an
// empty range answers no rects.
pub struct SelectionRect {
pub:
	x f64
	y f64
	w f64
	h f64
}

// CaretStop is one visual slot boundary: the axis coordinate where two
// glyphs meet (or the line's edge), one logical caret it is a stop for, and
// the cluster span it touches for snapping positions no stop names.
// Interior boundaries — two glyphs of one cluster — carry at -1 and are
// never stops. A bidi seam carries two stops at one coordinate, one per
// side, because the boundary ends two runs at once.
struct CaretStop {
	pos f64
	at  int
	lo  int
	hi  int
}

// caret_stops walks the line's visual boundaries in order: slot 0 at the
// first glyph's edge, slot i at glyph i's edge, slot n past the last glyph.
// A boundary between glyphs of clusters a and b (a != b) inside one run is
// a stop at max(a, b): the caret before the later character, whichever
// direction reads later. A boundary where runs meet — the two glyphs'
// run flags differing — ends two runs and names both ends: after the left
// glyph (a + 1) and the near edge of the right one, strong side first. The
// line ends read their own glyph's flag: a right-to-left edge counts from
// the other side, the way the paragraph direction counts it.
fn (line &Line) caret_stops() []CaretStop {
	n := line.glyphs.len
	if n == 0 {
		return [
			CaretStop{
				pos: 0
				at:  0
				lo:  0
				hi:  -1
			},
		]
	}
	ltr_para := line.paragraph_level & 1 == 0
	clusters := line.glyph_clusters()
	mut out := []CaretStop{cap: n + 2}
	for s in 0 .. n + 1 {
		at := line.axis_at(s)
		if s == 0 {
			c0 := clusters[0]
			pos := if line.glyphs[0].rtl { c0 + 1 } else { c0 }
			out << CaretStop{
				pos: at
				at:  pos
				lo:  c0
				hi:  c0
			}
		} else if s == n {
			cl := clusters[n - 1]
			pos := if line.glyphs[n - 1].rtl { cl } else { cl + 1 }
			out << CaretStop{
				pos: at
				at:  pos
				lo:  cl
				hi:  cl
			}
		} else {
			a := clusters[s - 1]
			b := clusters[s]
			if a == b {
				out << CaretStop{
					pos: at
					at:  -1
					lo:  a
					hi:  a
				}
			} else if line.glyphs[s - 1].rtl != line.glyphs[s].rtl {
				right := if line.glyphs[s].rtl { b + 1 } else { b }
				lo := if a < b { a } else { b }
				hi := if a > b { a } else { b }
				if ltr_para {
					out << CaretStop{
						pos: at
						at:  a + 1
						lo:  lo
						hi:  hi
					}
					out << CaretStop{
						pos: at
						at:  right
						lo:  lo
						hi:  hi
					}
				} else {
					out << CaretStop{
						pos: at
						at:  right
						lo:  lo
						hi:  hi
					}
					out << CaretStop{
						pos: at
						at:  a + 1
						lo:  lo
						hi:  hi
					}
				}
			} else {
				lo := if a < b { a } else { b }
				hi := if a > b { a } else { b }
				out << CaretStop{
					pos: at
					at:  hi
					lo:  lo
					hi:  hi
				}
			}
		}
	}
	return out
}

// glyph_clusters answers every glyph's input index in visual order.
fn (line &Line) glyph_clusters() []int {
	mut out := []int{cap: line.glyphs.len}
	for g in line.glyphs {
		out << g.cluster
	}
	return out
}

// axis_at answers the slot coordinate: glyph s's edge, or past the last
// glyph for s == n. Horizontal lines read x, vertical columns read y.
fn (line &Line) axis_at(s int) f64 {
	if line.vertical {
		if s < line.glyphs.len {
			return line.glyphs[s].y
		}
		g := line.glyphs[line.glyphs.len - 1]
		return g.y + g.advance
	}
	if s < line.glyphs.len {
		return line.glyphs[s].x
	}
	g := line.glyphs[line.glyphs.len - 1]
	return g.x + g.advance
}

// hit_test maps a point in line coordinates to the nearest logical caret.
//
// The point is located along the line's axis — x for a horizontal line, y
// for a vertical column — and the cross axis is ignored, so a click above
// the ascender or below the descender still names the closest caret rather
// than nothing. Every point maps somewhere: there is no failure to report,
// which is why this returns a Hit rather than an optional.
//
// At a bidi seam the two sides name different carets at one coordinate;
// the side the point approaches from wins, and an exact hit leans with
// the paragraph direction.
pub fn (line &Line) hit_test(x f64, y f64) Hit {
	stops := line.caret_stops()
	p := if line.vertical { y } else { x }
	mut slot := stops.len - 1
	mut from_left := false
	if p < stops[0].pos {
		slot = 0
		from_left = true
	} else {
		for i in 0 .. line.glyphs.len {
			g := line.glyphs[i]
			start := line.axis_at(i)
			end := start + g.advance
			// A zero-advance glyph never contains a point: its span is
			// empty, so a click on a mark names the base it sits on.
			if p >= start && p < end {
				mid := start + g.advance / 2
				if p < mid {
					slot = line.slot_at(i, stops)
					from_left = false
				} else {
					slot = line.slot_at(i + 1, stops)
					from_left = true
				}
				break
			}
		}
	}
	return line.hit_at_slot(stops, slot, p, from_left)
}

// slot_at maps a visual slot number to its index in the stops list. Seams
// carry two stops at one coordinate, so a slot number is not a list index.
fn (line &Line) slot_at(s int, stops []CaretStop) int {
	if s >= line.glyphs.len {
		return stops.len - 1
	}
	want := line.axis_at(s)
	for i, st in stops {
		if st.pos == want {
			return i
		}
	}
	return stops.len - 1
}

// hit_at_slot names the caret of one stop-list entry. A seam carries two
// stops at one coordinate; the side the point approaches from wins — from
// the left names the left run's end, from the right the right run's near
// edge — and an exact hit leans with the paragraph direction.
fn (line &Line) hit_at_slot(stops []CaretStop, slot int, p f64, from_left bool) Hit {
	mut at_slot := slot
	// An interior boundary — two glyphs of one cluster — is not a caret:
	// fall to the nearest real stop, ties to the earlier edge.
	if stops[at_slot].at < 0 {
		mut best := -1
		mut best_d := f64(1e18)
		for j, st in stops {
			if st.at < 0 {
				continue
			}
			mut d := st.pos - p
			if d < 0 {
				d = -d
			}
			if d < best_d {
				best_d = d
				best = j
			}
		}
		if best >= 0 {
			at_slot = best
		}
	}
	mut first := at_slot
	for first > 0 && stops[first - 1].pos == stops[at_slot].pos && stops[first - 1].at >= 0
		&& stops[at_slot].at >= 0 {
		first--
	}
	mut last := at_slot
	for last + 1 < stops.len && stops[last + 1].pos == stops[at_slot].pos
		&& stops[last + 1].at >= 0 && stops[at_slot].at >= 0 {
		last++
	}
	mut pos := stops[at_slot].at
	if last > first {
		if stops[at_slot].pos == p {
			pos = if line.paragraph_level & 1 == 0 { stops[first].at } else { stops[last].at }
		} else if from_left {
			pos = stops[first].at
		} else {
			pos = stops[last].at
		}
	}
	if line.vertical {
		if pos <= 0 {
			return Hit{
				index:    0
				trailing: false
				x:        0
				y:        stops[at_slot].pos
			}
		}
		return Hit{
			index:    pos - 1
			trailing: true
			x:        0
			y:        stops[at_slot].pos
		}
	}
	if pos <= 0 {
		return Hit{
			index:    0
			trailing: false
			x:        stops[at_slot].pos
			y:        0
		}
	}
	return Hit{
		index:    pos - 1
		trailing: true
		x:        stops[at_slot].pos
		y:        0
	}
}

// caret_xy answers where to draw the caret for logical position pos: (x, 0)
// on a horizontal line, (0, y) down a vertical column. The bar itself runs
// from -line.ascent to line.descent; only its axis position is answered
// here because the cross extent is the line's, not the character's.
//
// A position no stop names — inside a ligature, or beside an invisible
// character — snaps to the narrowest boundary spanning it; a position past
// either end clamps to that end. Snapping is reported by position alone:
// the answer is still the coordinate to draw at.
pub fn (line &Line) caret_xy(pos int) (f64, f64) {
	stops := line.caret_stops()
	for s in stops {
		if s.at == pos {
			if line.vertical {
				return 0, s.pos
			}
			return s.pos, 0
		}
	}
	mut best := -1
	mut best_width := 0
	for i, s in stops {
		if s.at >= 0 && pos >= s.lo && pos <= s.hi {
			w := s.hi - s.lo
			if best < 0 || w < best_width {
				best = i
				best_width = w
			}
		}
	}
	if best >= 0 {
		if line.vertical {
			return 0, stops[best].pos
		}
		return stops[best].pos, 0
	}
	if pos < 0 {
		if line.vertical {
			return 0, stops[0].pos
		}
		return stops[0].pos, 0
	}
	// Past the end clamps to the furthest stop, which is the line edge the
	// text ends at in either direction.
	mut last := stops[stops.len - 1]
	for s in stops {
		if s.at > last.at {
			last = s
		}
	}
	if line.vertical {
		return 0, last.pos
	}
	return last.pos, 0
}

// selection_rects answers the highlight boxes for the half-open logical
// range [start, end): one rectangle per contiguous visual run, in visual
// order. A reversed range is normalized, an empty one answers nothing, and a
// range touching only part of a ligature highlights the whole glyph —
// carets do not split fusions, and neither does this.
pub fn (line &Line) selection_rects(start int, end int) []SelectionRect {
	mut lo := start
	mut hi := end
	if lo > hi {
		lo, hi = hi, lo
	}
	if lo == hi {
		return []SelectionRect{}
	}
	mut out := []SelectionRect{}
	mut run_start := -1
	mut run_end := -1
	for i, g in line.glyphs {
		if g.cluster >= lo && g.cluster < hi {
			if run_start < 0 {
				run_start = i
			}
			run_end = i
		} else if run_start >= 0 {
			out << line.selection_rect(run_start, run_end)
			run_start = -1
			run_end = -1
		}
	}
	if run_start >= 0 {
		out << line.selection_rect(run_start, run_end)
	}
	return out
}

// selection_rect boxes one contiguous visual run of selected glyphs, from
// the run's first edge to its last. The cross axis spans the line: the full
// ink height for a horizontal line, the column width for a vertical one.
fn (line &Line) selection_rect(from int, to int) SelectionRect {
	if line.vertical {
		mut low := line.glyphs[from].y
		mut high := low
		for i in from .. to + 1 {
			g := line.glyphs[i]
			if g.y < low {
				low = g.y
			}
			reach := g.y + g.advance
			if reach > high {
				high = reach
			}
		}
		return SelectionRect{
			x: 0
			y: low
			w: line.width
			h: high - low
		}
	}
	mut x0 := line.glyphs[from].x
	mut x1 := x0
	for i in from .. to + 1 {
		g := line.glyphs[i]
		if g.x < x0 {
			x0 = g.x
		}
		reach := g.x + g.advance
		if reach > x1 {
			x1 = reach
		}
	}
	return SelectionRect{
		x: x0
		y: -line.ascent
		w: x1 - x0
		h: line.ascent + line.descent
	}
}
