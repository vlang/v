module shape

import text.font
import text.ucd

// Arabic joining, the shaping pass that gives each letter the shape it takes in its
// surroundings.
//
// This is the algorithm of UAX#53 in its presentation form form: a letter's shape
// depends on whether it connects to the letter before it and to the letter after it, and
// there are four shapes to choose between. The codepoints those shapes map to come from
// the Unicode presentation forms.
//
// The output is shaped codepoints, not glyph indices. Mapping them to glyphs is the font
// layer's job, because the codepoint is what a font's cmap and its OpenType tables both
// key on.
//
// The presentation forms are only half the story, and a shaped glyph therefore carries two
// things: the form codepoint, and the base characters it was made from. A font that carries
// the forms maps the codepoint directly, but most modern Arabic fonts do not: they carry the
// base letters and put the four shapes in a GSUB table, so the form codepoint is .notdef
// there. Keeping the base characters lets the font layer draw the letter anyway, and keeping
// the form lets it hand the right shape to the OpenType pass afterwards.

// The two controls that override what the letters around them would otherwise do.
pub const zero_width_non_joiner = rune(0x200C)
pub const zero_width_joiner = rune(0x200D)

// ShapedGlyph is one letter after joining, and the characters it stands for.
//
// The fields split into two groups because they are written at two different times. What the letter
// is — its codepoints, its shape, its script — is decided before the glyph exists and is read-only
// afterwards. What the engine learns while walking the run, which includes where the letter starts and
// whether a selector followed it, is filled in afterwards and is mutable so that it can be.
pub struct ShapedGlyph {
pub:
	// cps is the presentation form, or the base character when the UCD has no
	// presentation form for this shape. It is one codepoint, except for a lam-alef
	// ligature.
	cps []rune
	// base is the character or characters cps was made from, unchanged. It is what the
	// font layer draws when no font carries cps, which is the usual case for a font that
	// keeps its shapes in a GSUB table rather than in the cmap.
	base []rune
	// form is the shape the joining algorithm chose. It is meaningful even when neither
	// cps nor base can be drawn as itself, because a caller driving a font's positional
	// feature table needs to know the shape rather than the codepoint.
	form font.JoiningForm
	// script is the script tag of the letter, which is what selects the script a font
	// resolves its positional features under. A font may offer 'fina' for more than one
	// script, and the rules differ.
	script string
pub mut:
	// start and end index the run of input characters this glyph covers, which is more
	// than one for a lam-alef ligature.
	start int
	end   int
	// is_mark marks a combining mark. A mark is drawn at the position of the letter it
	// follows and adds no advance of its own, so the layout pass has to know which
	// glyphs to place without moving the pen and to draw last so they land on top.
	is_mark bool
	// selectors are the variation selectors written immediately after this glyph's character, in
	// order. They are not glyphs and are never drawn; they are carried because the font lookup that
	// follows needs them, and because there is nowhere else for them to be.
	//
	// They used to be dropped here. A variation selector has combining class zero and joining type
	// Transparent, which is exactly the shape of an invisible format character, so attach_marks
	// treated it as one and gave it no glyph. That is right for a ZWNJ and wrong for U+FE0F, which
	// changes which glyph the character in front of it draws as: a heart with the selector draws as
	// an emoji and without it draws as text, and the two are different glyphs with different
	// outlines and usually different widths.
	selectors []rune
}

// ShapedRun is a whole run of text after joining, in logical order. Reordering it is the
// bidirectional pass's job, not this one's.
pub struct ShapedRun {
pub mut:
	glyphs []ShapedGlyph
}

// Shaper holds the presentation form tables. Like the normalizer it is immutable once
// built and shared.
pub struct Shaper {
pub:
	// forms maps a base codepoint and a shape to a presentation form, sorted by
	// codepoint then shape.
	forms []FormEntry
	// ligatures maps a lam and an alef to a ligature form, sorted by the pair then the
	// shape.
	ligatures []LigatureEntry
}

// FormEntry is one presentation form of a single codepoint.
pub struct FormEntry {
pub:
	cp    u32
	form  u16
	glyph u32
}

// LigatureEntry is one presentation form of a lam followed by an alef.
pub struct LigatureEntry {
pub:
	first  u32
	second u32
	form   u16
	glyph  u32
}

// new_shaper decodes the generated tables.
pub fn new_shaper() &Shaper {
	return &Shaper{
		forms:     parse_form_entries(ucd.arabic_form_map_data)
		ligatures: parse_ligature_entries(ucd.arabic_ligature_map_data)
	}
}

// is_ascii_joining reports whether every character is printable ASCII or tab.
// That is exactly the range over which the joining walk has nothing to decide:
// no joining type takes a shape, no codepoint has a presentation form, and no
// character is a mark or a joining control. A non-ASCII codepoint or a C0
// control other than tab takes the full walk.
fn is_ascii_joining(cps []rune) bool {
	for cp in cps {
		if cp < 32 {
			if cp != `\t` {
				return false
			}
		} else if cp >= 127 {
			return false
		}
	}
	return true
}

// shape_arabic runs the joining algorithm over a run of text in logical order and returns
// the shaped glyphs in the same order. Reordering the result is the bidirectional pass's
// job, not this one's.
//
// The text is expected to be canonically decomposed first: the algorithm keys on
// joining types, and a precomposed character is a different codepoint with a different
// one.
pub fn (s &Shaper) shape_arabic(p &ucd.Properties, cps []rune) ShapedRun {
	mut out := ShapedRun{ glyphs: []ShapedGlyph{cap: cps.len} }
	if cps.len == 0 {
		return out
	}

	// The ASCII fast path. Printable ASCII and tab carry no joining type, no
	// presentation form, no lam-alef pair, no ZWNJ or ZWJ, no variation selector
	// and no combining mark, so compute_joins and the classification walk below
	// can only produce one isolated, unmarked glyph per character. The generated
	// tables answer Latn for ASCII letters and Zyyy for every other ASCII
	// character, which is what the walk would write too. Anything outside that
	// range — where R/AL, marks and the joining controls live — takes the full walk.
	if is_ascii_joining(cps) {
		for i, cp in cps {
			script := if (cp >= `A` && cp <= `Z`) || (cp >= `a` && cp <= `z`) {
				'Latn'
			} else {
				'Zyyy'
			}
			out.glyphs << ShapedGlyph{
				cps:    [cp]
				base:   [cp]
				form:   font.JoiningForm.isolated
				script: script
				start:  i
				end:    i + 1
			}
		}
		return out
	}

	// Joining type is asked roughly four times per character in the walk below,
	// and every answer is a binary search over the UCD range table. Ask it once
	// per character here and carry a dense per-run table through the walk: the
	// other questions become array reads. Pure lookup, so the answers are exact.
	mut types := []ucd.JoiningType{len: cps.len}
	for i, cp in cps {
		types[i] = p.joining_type_of(cp)
	}

	// The decision for a letter needs the nearest non-transparent letter on each side,
	// since combining marks are transparent for joining: they attach to the letter they
	// follow without coming between it and the next letter.
	//
	// ZWNJ and ZWJ are not transparent. ZWNJ breaks the join, and ZWJ forces one, so
	// both have to be seen by the scan.
	mut join_prev := []bool{len: cps.len, init: false}
	mut join_next := []bool{len: cps.len, init: false}
	compute_joins(cps, mut join_prev, mut join_next, types)

	mut i := 0
	for i < cps.len {
		cp := cps[i]
		jt := types[i]
		// A lam followed by an alef is one glyph, not two.
		//
		// The ligature's shape comes from the join on the lam's own left, which is the
		// only side the pair can connect on: the alef is right joining, so it takes no
		// join of its own and the pair is never medial. That is why the form is asked
		// for from the lam's join alone rather than from a pair of them.
		if cp == 0x0644 && i + 1 < cps.len && types[i + 1] == .r {
			form := if join_prev[i] { font.JoiningForm.final } else { font.JoiningForm.isolated }
			glyph := s.find_ligature(0x0644, u32(cps[i + 1]), u16(form))
			if glyph != 0 {
				// The pair covers the lam and the alef. Any mark after the alef belongs to
				// the ligature, and becomes a glyph of its own.
				//
				// Nothing carries past the alef: it is right joining, so it never
				// connects to the letter that follows it, and the fused form is final
				// or isolated, neither of which connects forward either. The lam's
				// forward join ends inside the ligature. Measured against HarfBuzz on
				// Amiri's سلام: the meem after the pair is isolated (base gid 85),
				// not final, and handing the join on is what wrongly gave it U+FEE2.
				out.glyphs << ShapedGlyph{
					cps:    [rune(glyph)]
					base:   [cps[i], cps[i + 1]]
					form:   form
					script: p.script_tag_of(cps[i])
					start:  i
					end:    i + 2
				}
				mut out_ref := &out
				i = attach_marks(p, cps, i + 2, mut out_ref, types)
				continue
			}
		}

		// A non-joiner is a control rather than a character: it holds a connection
		// open by preventing one, and it is never drawn. It is dropped from the run
		// entirely, and the letters it sat between keep their own shapes.
		if cp == zero_width_non_joiner {
			i++
			continue
		}

		// A variation selector with nothing in front of it has no glyph to select. It reaches here
		// only when the run begins with one or a non-joining character separates it from its base, and
		// the honest answer is to drop it rather than draw .notdef in its place: a selector is a
		// request about another character, and a request about nothing is not a character.
		if p.is_variation_selector(cp) {
			i++
			continue
		}

		// Anything else that cannot connect to either side is passed through as itself:
		// a space, a mark on its own, a letter that is not part of a word. A mark that
		// lands here has no letter to attach to, so it is still positioned as one.
		//
		// It still collects what follows it, which is the part that was missing. This branch used to
		// step over the character and continue, so nothing after a non-joining letter was ever
		// attached to it: not its marks and not its variation selectors. For Arabic that never showed,
		// because every Arabic letter has a joining type that takes a shape and so falls through to
		// the branch below. For a script whose letters are transparent — Myanmar, Thai, Lao — every
		// letter took this branch and every mark after one was silently dropped, which for a script
		// that stacks its vowels means the text drew without them.
		if !jt.takes_a_shape() {
			mut form := font.JoiningForm.isolated
			// A pre-base matra leading its run takes the initial form: the
			// reorder put it first because it draws before its base, and
			// fonts file its pre-base allograph under `init` (Bengali E to
			// uni09C7.init through lookup 57, which HarfBuzz applies). A
			// matra anywhere else keeps the isolated form, which is why
			// nomoste's E draws the cmap glyph while ke's does not. The
			// first glyph pushed is the test rather than index zero, so a
			// leading control that drew nothing does not promote the matra
			// behind it.
			if out.glyphs.len == 0 && is_indic_pre_base_matra(cp) {
				form = font.JoiningForm.initial
			}
			out.glyphs << ShapedGlyph{
				cps:     [cp]
				base:    [cp]
				form:    form
				script:  p.script_tag_of(cp)
				start:   i
				end:     i + 1
				is_mark: p.combining_class_of(cp) != 0
			}
			mut out_ref := &out
			i = attach_marks(p, cps, i + 1, mut out_ref, types)
			continue
		}

		form := form_for(join_prev[i], join_next[i])
		// The lam of a lam-alef pair that had no ligature form still needs a shape, and
		// so does a tatweel, which is a join causing character rather than a letter.
		form_cp := s.find_form(cp, u16(form))
		out.glyphs << ShapedGlyph{
			cps:    if form_cp != 0 { [rune(form_cp)] } else { [cp] }
			base:   [cp]
			form:   form
			script: p.script_tag_of(cp)
			start:  i
			end:    i + 1
		}
		mut out_ref := &out
		i = attach_marks(p, cps, i + 1, mut out_ref, types)
	}
	return out
}

// is_indic_pre_base_matra reports whether a codepoint is a dependent vowel
// that draws before its base: the Left and Visual_Order_Left positional
// kinds, which are the ones the syllable machine moves. A run-initial one
// takes the initial joining form, because the font files its pre-base
// allograph under `init` and HarfBuzz applies it there and nowhere else.
fn is_indic_pre_base_matra(cp rune) bool {
	if indic_syllabic_of(indic_syllabic_ranges(), cp) != .vowel_dependent {
		return false
	}
	p := indic_positional_of(indic_positional_ranges(), cp)
	return p == .left || p == .visual_order_left
}

// attach_marks appends the combining marks that follow position from as glyphs of their own
// and returns the index just past them.
//
// A mark is its own glyph rather than part of the letter's, because it is its own
// codepoint and has to reach the font's cmap: a letter's glyph can only name one
// codepoint, so a mark folded into it would be lost at the font lookup and never drawn.
// The mark still costs no advance and still sits where the letter is, so the layout pass
// places it from is_mark.
pub fn attach_marks(p &ucd.Properties, cps []rune, from int, mut out &ShapedRun, types []ucd.JoiningType) int {
	mut i := from
	mut selectors := []rune{}
	for i < cps.len {
		// Transparent is the joining type that covers a mark, and it is what decided
		// where the letter's run of characters stopped, so the two agree on the boundary.
		if !types[i].is_transparent() {
			break
		}
		// A variation selector belongs to the character in front of it and is not drawn at all, so
		// it gets no glyph — but unlike a ZWNJ it is not invisible, and throwing it away is how
		// every emoji in a text came out as its text presentation. It is collected here and handed
		// to the letter instead.
		//
		// Collected rather than attached afterwards because by this point the letter has already been
		// pushed, and reaching back for it would mean a second pass over the run to find it.
		if p.is_variation_selector(cps[i]) {
			selectors << cps[i]
			i++
			continue
		}
		// A transparent invisible format character such as ZWSP belongs to
		// the letter it follows and is not drawn at all, so it gets no
		// glyph. The test is the Format general category, not a zero
		// combining class: Indic vowel signs like U+09C1 are transparent
		// with class zero and must still draw, and gating on the class
		// ate every one of them (the ku matra vanished before this fix).
		// The one casualty is U+1E94B, a spacing mark that now rides as a
		// mark with no advance; it is recorded rather than fixed, because
		// telling it apart needs a general-category table this pass does
		// not carry.
		if ucd.is_format_char(ucd.format_ranges(), cps[i]) {
			i++
			continue
		}
		// A mark takes its base's script rather than reporting Inherited: the font
		// chain resolves per-script sets by it, and a mark answering Zinh falls
		// through to the general font. The base is the glyph just pushed — a
		// previous mark of the same stack when they pile up, which already
		// carries the base's script, or the letter itself. A leading mark has
		// no base, so it keeps its own tag and resolves the way it always did.
		mut script := p.script_tag_of(cps[i])
		if out.glyphs.len > 0 {
			script = out.glyphs[out.glyphs.len - 1].script
		}
		out.glyphs << ShapedGlyph{
			cps:       [cps[i]]
			base:      [cps[i]]
			form:      .isolated
			script:    script
			start:     i
			end:       i + 1
			is_mark:   true
			selectors: selectors.clone()
		}
		selectors = []rune{}
		i++
	}
	// Any selector left over belonged to the last letter, which is this loop's own glyph. A run that
	// ends in a selector with no letter after it puts it on whatever the last glyph was, which is the
	// only reading available and the one the text meant.
	if selectors.len > 0 && out.glyphs.len > 0 {
		out.glyphs[out.glyphs.len - 1].selectors << selectors
	}
	return i
}

// form_for picks the shape from the two join decisions.
pub fn form_for(join_prev bool, join_next bool) font.JoiningForm {
	if join_prev && join_next {
		return .medial
	}
	if join_prev {
		return .final
	}
	if join_next {
		return .initial
	}
	return .isolated
}

// compute_joins fills in whether each character connects to the one before it and to the
// one after it.
pub fn compute_joins(cps []rune, mut join_prev []bool, mut join_next []bool, types []ucd.JoiningType) {
	// The previous non-transparent index for each position, so a mark does not hide the
	// letter in front of it.
	mut prev_letter := []int{len: cps.len, init: -1}
	mut last := -1
	for i in 0 .. cps.len {
		prev_letter[i] = last
		if !types[i].is_transparent() {
			last = i
		}
	}

	for i in 0 .. cps.len {
		cp := cps[i]

		// A joiner forces a connection on both sides and a non-joiner prevents one on
		// both. Neither is a letter, so neither is passed to connect as one: instead the
		// two letters it sits between are looked up and the control decides for them.
		if cp == zero_width_joiner || cp == zero_width_non_joiner {
			before := prev_letter[i]
			after := next_letter(cps, i, types)
			if before >= 0 && after >= 0 {
				// A control only ever has marks between it and the letters on either
				// side, because prev_letter and next_letter both skip transparents.
				connect(cps, before, after, mut join_prev, mut join_next, types)
			}
			continue
		}

		before := prev_letter[i]
		if before >= 0 {
			connect(cps, before, i, mut join_prev, mut join_next, types)
		}
		after := next_letter(cps, i, types)
		if after >= 0 {
			connect(cps, i, after, mut join_prev, mut join_next, types)
		}
	}
}

// connect decides the join between two letters that face each other. The two may have
// controls between them, and a control there overrides what the letters would do.
pub fn connect(cps []rune, left int, right int, mut join_prev []bool, mut join_next []bool, types []ucd.JoiningType) {
	// The letters have to face each other: a right joining letter connects only to what
	// comes before it, and a left joining letter only to what comes after.
	mut allowed := types[left].joins_to_next()
		&& types[right].joins_to_previous()

	// A control between the two overrides what the letters would do. A non-joiner wins
	// over a joiner, so a pair of them in either order leaves the letters apart.
	for k in left + 1 .. right {
		if cps[k] == zero_width_non_joiner {
			allowed = false
			break
		}
		if cps[k] == zero_width_joiner {
			allowed = true
		}
	}
	if !allowed {
		return
	}
	join_next[left] = true
	join_prev[right] = true
}

// next_letter returns the index of the nearest non-transparent character after i.
pub fn next_letter(cps []rune, i int, types []ucd.JoiningType) int {
	for k in i + 1 .. cps.len {
		if !types[k].is_transparent() {
			return k
		}
	}
	return -1
}

// find_form returns the presentation form of a base in a shape, or 0 when there is none.
pub fn (s &Shaper) find_form(cp rune, form u16) u32 {
	f := s.forms
	mut lo := 0
	mut hi := f.len
	for lo < hi {
		mid := (lo + hi) >> 1
		if f[mid].cp < u32(cp) {
			lo = mid + 1
		} else {
			hi = mid
		}
	}
	for i := lo; i < f.len && f[i].cp == u32(cp); i++ {
		if f[i].form == form {
			return f[i].glyph
		}
	}
	return 0
}

// find_ligature returns the ligature form of a lam and an alef, or 0 when there is none.
pub fn (s &Shaper) find_ligature(first u32, second u32, form u16) u32 {
	l := s.ligatures
	mut lo := 0
	mut hi := l.len
	for lo < hi {
		mid := (lo + hi) >> 1
		if l[mid].first < first || (l[mid].first == first && l[mid].second < second) {
			lo = mid + 1
		} else {
			hi = mid
		}
	}
	for i := lo; i < l.len && l[i].first == first && l[i].second == second; i++ {
		if l[i].form == form {
			return l[i].glyph
		}
	}
	return 0
}

// parse_form_entries decodes the "cp form glyph" table.
pub fn parse_form_entries(data string) []FormEntry {
	mut out := []FormEntry{}
	for line in data.split_into_lines() {
		s := line.trim_space()
		if s == '' {
			continue
		}
		fields := split_on_spaces(s)
		if fields.len < 3 {
			continue
		}
		out << FormEntry{
			cp:    ucd.hex_value(fields[0])
			form:  u16(ucd.dec_value(fields[1]))
			glyph: ucd.hex_value(fields[2])
		}
	}
	return out
}

// parse_ligature_entries decodes the "first second form glyph" table.
pub fn parse_ligature_entries(data string) []LigatureEntry {
	mut out := []LigatureEntry{}
	for line in data.split_into_lines() {
		s := line.trim_space()
		if s == '' {
			continue
		}
		fields := split_on_spaces(s)
		if fields.len < 4 {
			continue
		}
		out << LigatureEntry{
			first:  ucd.hex_value(fields[0])
			second: ucd.hex_value(fields[1])
			form:   u16(ucd.dec_value(fields[2]))
			glyph:  ucd.hex_value(fields[3])
		}
	}
	return out
}

// split_on_spaces splits on spaces, dropping the empty fields a double space or a
// trailing one would leave behind.
pub fn split_on_spaces(s string) []string {
	mut out := []string{}
	for f in s.split(' ') {
		if f != '' {
			out << f
		}
	}
	return out
}
