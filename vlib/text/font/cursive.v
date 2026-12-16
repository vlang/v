module font

// CursiveStep is one adjacent pair a cursive attachment joins.
//
// dx and dy are the design-unit displacement from the previous glyph's exit
// anchor to the current glyph's entry anchor. Moving the current glyph by that
// displacement is the whole cursive convention: the two ends coincide, so the
// stroke is continuous whatever the advances either side say. The run index at
// is the current glyph's place in the run the steps were asked about.
pub struct CursiveStep {
pub:
	at   int
	dx   i32
	dy   i32
	prev u16
	cur  u16
}

// CursiveGlyph is a glyph as the cursive pass sees it: its gid and where it has
// been placed. x and y are in the same units the caller scales anchors into,
// the way a positioned line holds its glyphs.
pub struct CursiveGlyph {
pub mut:
	gid u16
	x   f64
	y   f64
}

// CursiveEnds holds the two records a join needs, from one cursive rule: the
// previous glyph's exit and the current glyph's entry. Both have to exist. A
// glyph with only an entry is a word's first letter, one with only an exit is
// its last, and neither forms a join by itself.
struct CursiveEnds {
	prev EntryExit
	cur  EntryExit
}

// cursive_ends reads the two ends from one rule. A rule that does not cover a
// glyph answers nothing, which is the same answer the reader gives for a glyph
// the font says nothing about joining.
fn cursive_ends(rule &Cursive, prev_gid u16, cur_gid u16) ?CursiveEnds {
	prev := rule.offset_for(prev_gid) or { return none }
	cur := rule.offset_for(cur_gid) or { return none }
	if !prev.exit.exists || !cur.entry.exists {
		return none
	}
	return CursiveEnds{ prev: prev, cur: cur }
}

// cursive_step answers the join between two glyph ids under a script's curs
// feature. The lookups are tried in feature order and the first rule that
// covers both glyphs with the two ends a join needs wins, the same way
// cursive_anchors picks the first rule that names a glyph.
pub fn (g &Gpos) cursive_step(prev_gid u16, cur_gid u16, script string, lang string) ?CursiveStep {
	return g.cursive_step_in(prev_gid, cur_gid, g.lookups_for_lang(script, lang, 'curs'))
}

// cursive_step_in is cursive_step with the resolved lookup list threaded
// through, so a whole run resolves it once.
fn (g &Gpos) cursive_step_in(prev_gid u16, cur_gid u16, lookups []u16) ?CursiveStep {
	for li in lookups {
		if li >= g.lookups.len {
			continue
		}
		for rule in g.lookups[li].cursives {
			if ends := cursive_ends(rule, prev_gid, cur_gid) {
				return CursiveStep{
					at:   1
					dx:   ends.prev.exit.x - ends.cur.entry.x
					dy:   ends.prev.exit.y - ends.cur.entry.y
					prev: prev_gid
					cur:  cur_gid
				}
			}
		}
	}
	return none
}

// cursive_steps walks a run in logical order and answers every join the
// font's curs feature asks for. A glyph is reported once per pair it closes:
// the current glyph of one pair can be the previous glyph of the next, which
// is what makes a chain of letters continuous rather than a set of isolated
// pairs. Pairs the font gives no two ends for are absent, so a font with no
// cursive rule leaves the run alone.
pub fn (g &Gpos) cursive_steps(gids []u16, script string, lang string) []CursiveStep {
	// One lookup resolution for the run, not one per adjacent pair: the
	// script/language walk and seen-set rebuild cost the same on pair 500 as
	// on pair 1, and a font with no curs feature still pays it at every pair.
	lookups := g.lookups_for_lang(script, lang, 'curs')
	mut out := []CursiveStep{}
	for i in 1 .. gids.len {
		if step := g.cursive_step_in(gids[i - 1], gids[i], lookups) {
			out << CursiveStep{
				at:   i
				dx:   step.dx
				dy:   step.dy
				prev: step.prev
				cur:  step.cur
			}
		}
	}
	return out
}

// apply_cursive places each joined glyph so its entry anchor lands on the
// previous glyph's exit anchor. It is the same shape as mark attachment: find
// the two anchors, take their difference, scale it into line units and set the
// glyph's position from the glyph before it rather than from the pen. y is
// positive upwards in the font and downwards on a line, so the displacement
// is subtracted there. The count returned is the number of glyphs moved,
// which lets a caller tell a font that attached nothing from a zero anchor.
pub fn apply_cursive(g &Gpos, mut glyphs []CursiveGlyph, script string, lang string, scale f64) int {
	mut gids := []u16{cap: glyphs.len}
	for glyph in glyphs {
		gids << glyph.gid
	}
	steps := g.cursive_steps(gids, script, lang)
	mut attached := 0
	for step in steps {
		if step.at <= 0 || step.at >= glyphs.len {
			continue
		}
		prev := glyphs[step.at - 1]
		glyphs[step.at].x = prev.x + f64(step.dx) * scale
		glyphs[step.at].y = prev.y - f64(step.dy) * scale
		attached++
	}
	return attached
}
