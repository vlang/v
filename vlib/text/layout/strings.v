module layout

import text.shape

// String entry points over the rune-indexed pipeline.
//
// Every layout call in this module takes `[]rune` and reports clusters as
// indices into that slice. A caller holding a V string would otherwise call
// `text.runes()` at every site and convert every answer back to bytes by
// hand, and the two conversions would drift apart the day one site decoded
// differently. These wrappers decode once, through the same `runes()` call,
// and `byte_offset_of_rune` is the way back.
//
// Decoding rule: exactly `text.runes()`. Valid UTF-8 decodes to itself; each
// invalid byte decodes to one U+FFFD, the way the language decodes it, and
// never fails or panics. An empty string lays out an empty line. Clusters on
// the returned line are rune indices into `text.runes()`, so index `i` starts
// at byte `byte_offset_of_rune(text, i)` and runs to the offset of `i + 1`.

// layout_paragraph_str lays out text, the string form of layout_paragraph.
// No discretionary features are applied. Use layout_paragraph_str_with to ask
// for any.
pub fn layout_paragraph_str(ctx &shape.Context, text string, base_dir shape.Direction, fs &shape.FontSet,
	em_px f64) Line {
	return layout_paragraph(ctx, text.runes(), base_dir, fs, em_px)
}

// layout_paragraph_str_with lays out text, the string form of
// layout_paragraph_with.
pub fn layout_paragraph_str_with(ctx &shape.Context, text string, base_dir shape.Direction, fs &shape.FontSet,
	em_px f64, options &LayoutOptions) Line {
	return layout_paragraph_with(ctx, text.runes(), base_dir, fs, em_px, options)
}

// layout_paragraph_profiled_str lays out text, the string form of
// layout_paragraph_profiled.
pub fn layout_paragraph_profiled_str(ctx &shape.Context, text string, base_dir shape.Direction, fs &shape.FontSet,
	em_px f64, options &LayoutOptions, mut prof Profiler) Line {
	return layout_paragraph_profiled(ctx, text.runes(), base_dir, fs, em_px, options, mut
		prof)
}

// wrap_paragraph_str wraps text to max_width, the string form of
// wrap_paragraph.
pub fn wrap_paragraph_str(ctx &shape.Context, text string, base_dir shape.Direction, fs &shape.FontSet,
	em_px f64, max_width f64) []WrappedLine {
	return wrap_paragraph(ctx, text.runes(), base_dir, fs, em_px, max_width)
}

// wrap_paragraph_str_with wraps text to max_width, the string form of
// wrap_paragraph_with.
pub fn wrap_paragraph_str_with(ctx &shape.Context, text string, base_dir shape.Direction, fs &shape.FontSet,
	em_px f64, max_width f64, options &LayoutOptions) []WrappedLine {
	return wrap_paragraph_with(ctx, text.runes(), base_dir, fs, em_px, max_width, options)
}

// wrap_paragraph_str_with_policy wraps text to max_width under policy, the
// string form of wrap_paragraph_with_policy.
pub fn wrap_paragraph_str_with_policy(ctx &shape.Context, text string, base_dir shape.Direction, fs &shape.FontSet,
	em_px f64, max_width f64, options &LayoutOptions, policy BreakPolicy) []WrappedLine {
	return wrap_paragraph_with_policy(ctx, text.runes(), base_dir, fs, em_px, max_width, options,
		policy)
}

// ellipsize_line_str ellipsizes text to max_width, the string form of
// ellipsize_line.
pub fn ellipsize_line_str(ctx &shape.Context, text string, base_dir shape.Direction, fs &shape.FontSet,
	em_px f64, max_width f64, options &LayoutOptions, mode EllipsizeMode) Line {
	return ellipsize_line(ctx, text.runes(), base_dir, fs, em_px, max_width, options, mode)
}

// measure_paragraph_str measures text, the string form of measure_paragraph.
// No discretionary features are applied. Use measure_paragraph_str_with to
// measure with the same options the line is drawn with.
pub fn measure_paragraph_str(ctx &shape.Context, text string, base_dir shape.Direction, fs &shape.FontSet,
	em_px f64) TextMetrics {
	return measure_paragraph(ctx, text.runes(), base_dir, fs, em_px)
}

// measure_paragraph_str_with measures text, the string form of
// measure_paragraph_with.
pub fn measure_paragraph_str_with(ctx &shape.Context, text string, base_dir shape.Direction, fs &shape.FontSet,
	em_px f64, options &LayoutOptions) TextMetrics {
	return measure_paragraph_with(ctx, text.runes(), base_dir, fs, em_px, options)
}

// break_opportunities_str returns the break positions of text, the string
// form of break_opportunities.
pub fn break_opportunities_str(ctx &shape.Context, text string, mandatory_first bool) []BreakOpportunity {
	return break_opportunities(ctx, text.runes(), mandatory_first)
}

// byte_offset_of_rune answers the byte offset in text where rune idx starts.
//
// The index counts runes the way `text.runes()` numbers them, which is also
// how clusters number them, so a hit test, a caret or a selection edge lands
// back on the source bytes through this call. Index `runes().len` — one past
// the last rune — answers `text.len`, which is where a selection ending at
// the text end stops. Any other out-of-range index answers -1 rather than a
// clamped offset, because a clamped answer would silently move a caret to a
// character the caller did not name.
//
// The walk below matches the language's own decoder rune for rune: one rune
// per valid sequence, one U+FFFD per invalid byte with no consumption past
// it, and codepoints past U+10FFFF refused the way the language refuses
// them. `strings_test.v` holds the adversarial battery that pins the two
// together.
pub fn byte_offset_of_rune(text string, idx int) int {
	if idx < 0 {
		return -1
	}
	mut off := 0
	mut i := 0
	for off < text.len {
		if i == idx {
			return off
		}
		off += utf8_rune_len_at(text, off)
		i++
	}
	if i == idx {
		return off
	}
	return -1
}

// utf8_rune_len_at is the byte length of the rune starting at off: the valid
// length when the bytes there decode, else one byte. The invalid cases each
// answer one because the language decodes each invalid byte to one U+FFFD and
// resynchronizes at the next byte — a two-byte answer here would skip a byte
// the decoder counts, and every offset after it would be wrong.
fn utf8_rune_len_at(text string, off int) int {
	b0 := text[off]
	// ASCII, including NUL, is one byte.
	if b0 & 0x80 == 0 {
		return 1
	}
	// Continuation bytes never start a rune.
	if b0 & 0xC0 == 0x80 {
		return 1
	}
	// Two-byte sequences: C0 and C1 are overlong and never valid.
	if b0 & 0xE0 == 0xC0 {
		if b0 < 0xC2 {
			return 1
		}
		if off + 1 < text.len && text[off + 1] & 0xC0 == 0x80 {
			return 2
		}
		return 1
	}
	// Three-byte sequences. E0 needs A0-BF second (else overlong) and ED
	// needs 80-9F second (else a surrogate, which the language refuses);
	// anything else takes two continuations.
	if b0 & 0xF0 == 0xE0 {
		if off + 2 >= text.len {
			return 1
		}
		b1 := text[off + 1]
		b2 := text[off + 2]
		if b1 & 0xC0 != 0x80 || b2 & 0xC0 != 0x80 {
			return 1
		}
		if b0 == 0xE0 && b1 < 0xA0 {
			return 1
		}
		if b0 == 0xED && b1 > 0x9F {
			return 1
		}
		return 3
	}
	// Four-byte sequences, capped at U+10FFFF: F0 needs 90-BF second
	// (else overlong), F4 needs 80-8F second (else past the maximum), and
	// F5-F7 never start a rune at all.
	if b0 & 0xF8 == 0xF0 {
		if b0 > 0xF4 {
			return 1
		}
		if off + 3 >= text.len {
			return 1
		}
		b1 := text[off + 1]
		b2 := text[off + 2]
		b3 := text[off + 3]
		if b1 & 0xC0 != 0x80 || b2 & 0xC0 != 0x80 || b3 & 0xC0 != 0x80 {
			return 1
		}
		if b0 == 0xF0 && b1 < 0x90 {
			return 1
		}
		if b0 == 0xF4 && b1 > 0x8F {
			return 1
		}
		return 4
	}
	return 1
}
