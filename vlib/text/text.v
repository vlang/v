module text

import text.layout
import text.shape

// text is the small facade over the HarfAra modules that a drawing backend
// needs: it owns loaded fonts, lays text out, wraps it, and measures it.
//
// It deliberately exposes only the common path. Anything unusual - fallback
// chains, script overrides, vertical text, hit testing, rasterization - goes
// through text.shape and text.layout directly, and text.easy is the one-shot
// API for callers that do not want to own a TextSystem at all.

// TextStyle is everything the facade needs to lay one run of text out.
pub struct TextStyle {
pub mut:
	// font_path is the font file to load, or one already loaded into the
	// TextSystem.
	font_path string
	// size is the em square in points. Zero or negative is an error.
	size f32 = 16.0
	// dpi is the resolution the points are rendered at. Zero or negative is
	// an error.
	dpi f32 = 96.0
	// line_height is the baseline-to-baseline distance in pixels. Zero takes
	// the font's own.
	line_height f64
	// letter_spacing is added to every letter's advance, in pixels.
	letter_spacing f64
	// word_spacing is added to every space's advance, in pixels.
	word_spacing f64
	// align is where a line sits in the width it was given.
	align layout.Align
	// wrap_width is the width wrapped lines fit into. Zero lays out one line,
	// and is also the alignment target of a single line.
	wrap_width f64
}

// em_px is the em square the style resolves to, in pixels: size points at
// dpi resolution. Callers rasterizing glyphs need it, because a glyph's
// rasterized bitmap is sized in the same pixels the line was laid out in.
pub fn (s TextStyle) em_px() !f64 {
	if s.size <= 0 || s.dpi <= 0 {
		return error('text: size and dpi must both be positive, got size=${s.size} dpi=${s.dpi}')
	}
	return f64(s.size) * f64(s.dpi) / 72.0
}

// Line is one laid out line of text: the positioned glyphs and the metrics
// needed to draw or stack them.
pub struct Line {
pub:
	// text is the source text this line covers.
	text string
	// glyphs are the drawable glyphs in visual order. Each glyph carries the
	// font it was found in, which is what a caller rasterizes with.
	glyphs []shape.Glyph
	// width is the total advance of the line in pixels.
	width f64
	// height is the column length in vertical mode, and zero horizontally.
	height f64
	// ascent and descent are the ink extent above and below the baseline.
	ascent  f64
	descent f64
	// line_height is the baseline-to-baseline distance in pixels.
	line_height f64
}

// Metrics is what a caller needs to know about text before drawing any of it.
pub struct Metrics {
pub:
	// width is the text on one line with no break taken.
	width f64
	// height is the ink extent of that line.
	height f64
	// ascent and descent are the ink extent above and below the baseline.
	ascent  f64
	descent f64
	// line_height is the baseline-to-baseline distance in pixels.
	line_height f64
	// min_content_width is the narrowest the text can be without a glyph
	// breaking out of it.
	min_content_width f64
	// max_content_width is the same number as width, kept under the name the
	// layout module uses.
	max_content_width f64
}

// TextSystem owns the fonts a caller lays text out with. One font per path is
// loaded once and reused; the system is not thread safe.
pub struct TextSystem {
mut:
	ctx   &shape.Context
	fonts map[string]&shape.Font
}

// new_text_system returns an empty system with a fresh shaping context.
pub fn new_text_system() &TextSystem {
	return &TextSystem{
		ctx:   shape.new_context()
		fonts: map[string]&shape.Font{}
	}
}

// load_font loads the font file at path, or returns it when it is already
// loaded. The system keeps it alive for as long as the system lives.
pub fn (mut ts TextSystem) load_font(path string) !&shape.Font {
	if path == '' {
		return error('text: empty font path')
	}
	if path in ts.fonts {
		return ts.fonts[path] or {
			return error('text: font not loaded: ${path}')
		}
	}
	f := shape.load_font_file(path) or {
		return error('text: cannot load font "${path}": ${err}')
	}
	ts.fonts[path] = f
	return f
}

// load_font_data loads a font already held in memory under key, or returns it
// when that key is already loaded. The key is only a name: two different fonts
// must not share one.
pub fn (mut ts TextSystem) load_font_data(key string, data []u8) !&shape.Font {
	if key == '' {
		return error('text: empty font key')
	}
	if key in ts.fonts {
		return ts.fonts[key] or {
			return error('text: font not loaded: ${key}')
		}
	}
	f := shape.load_font_bytes(data) or {
		return error('text: cannot parse font "${key}": ${err}')
	}
	ts.fonts[key] = f
	return f
}

// font_set_for resolves the style's font into the chain the layout passes
// take. It loads the font on first use.
fn (mut ts TextSystem) font_set_for(style TextStyle) !&shape.FontSet {
	f := ts.load_font(style.font_path) or { return err }
	return shape.new_font_set_of(f)
}

// options_for maps the facade's style onto the layout module's options.
fn options_for(style TextStyle) layout.LayoutOptions {
	return layout.LayoutOptions{
		line_height:    style.line_height
		letter_spacing: style.letter_spacing
		word_spacing:   style.word_spacing
		align:          style.align
		align_width:    style.wrap_width
	}
}

// line_of copies a layout line into the facade's line, keeping the source
// text the caller gave.
fn line_of(s string, l layout.Line) Line {
	return Line{
		text:        s
		glyphs:      l.glyphs
		width:       l.width
		height:      l.height
		ascent:      l.ascent
		descent:     l.descent
		line_height: l.line_height
	}
}

// layout lays text out on one line. Direction is read from the first strong
// character. Nothing is wrapped: use wrap for that.
pub fn (mut ts TextSystem) layout(s string, style TextStyle) !Line {
	em := style.em_px() or { return err }
	fs := ts.font_set_for(style) or { return err }
	options := options_for(style)
	line := layout.layout_paragraph_str_with(ts.ctx, s, .auto, fs, em, &options)
	return line_of(s, line)
}

// wrap lays text out into as many lines as it takes to fit
// TextStyle.wrap_width. A width of zero or less is one unwrapped line. Each
// returned line carries the slice of text it covers.
pub fn (mut ts TextSystem) wrap(s string, style TextStyle) ![]Line {
	if style.wrap_width <= 0 {
		line := ts.layout(s, style) or { return err }
		return [line]
	}
	em := style.em_px() or { return err }
	fs := ts.font_set_for(style) or { return err }
	options := options_for(style)
	cps := s.runes()
	mut lines := []Line{}
	for wrapped in layout.wrap_paragraph_str_with(ts.ctx, s, .auto, fs, em, style.wrap_width,
		&options) {
		lines << line_of(cps[wrapped.from..wrapped.to].string(), wrapped.line)
	}
	return lines
}

// measure reports the metrics of text without keeping the laid out glyphs.
pub fn (mut ts TextSystem) measure(s string, style TextStyle) !Metrics {
	em := style.em_px() or { return err }
	fs := ts.font_set_for(style) or { return err }
	options := options_for(style)
	m := layout.measure_paragraph_str_with(ts.ctx, s, .auto, fs, em, &options)
	return Metrics{
		width:             m.max_content_width
		height:            m.ascent + m.descent
		ascent:            m.ascent
		descent:           m.descent
		line_height:       m.line_height
		min_content_width: m.min_content_width
		max_content_width: m.max_content_width
	}
}
