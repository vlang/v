module canvas

import os
import text.font
import text.shape

// Typeface owns a loaded font face. Parsing, shaping and rasterization are
// pure V through text.shape and text.font, so a face works on every platform.
// Drawing and cleanup must run serially on the drawing thread.
@[heap]
pub struct Typeface {
pub:
	id u32
mut:
	font             &shape.Font = unsafe { nil }
	has_color_glyphs bool
}

struct TypefaceIds {
mut:
	next u32 = 1
}

const typeface_ids = &TypefaceIds{}

fn (t &Typeface) is_live() bool {
	return t.font != unsafe { nil }
}

fn new_typeface(f &shape.Font) &Typeface {
	mut ids := unsafe { typeface_ids }
	id := ids.next
	ids.next++
	sfnt := f.face.sfnt
	return &Typeface{
		id:               id
		font:             f
		has_color_glyphs: sfnt.has(font.tag_colr) || sfnt.has(font.tag_cbdt)
			|| sfnt.has(font.tag_sbix)
	}
}

// Typeface.from_data loads the first face of TrueType/OpenType font data.
// The face owns a copy of the bytes; the caller can release or reuse its array.
pub fn Typeface.from_data(data []u8) !&Typeface {
	if data.len == 0 {
		return error('gg.canvas: empty font data')
	}
	f := shape.load_font_bytes(data.clone()) or {
		return error('gg.canvas: cannot load the font data: ${err}')
	}
	return new_typeface(f)
}

// Typeface.from_file loads the first face of a font file.
pub fn Typeface.from_file(path string) !&Typeface {
	data := os.read_bytes(path)!
	return Typeface.from_data(data)
}

// Typeface.from_ct_font wraps a CoreText CTFont. The pure V text backend has
// no CoreText interop, so this is unsupported on every platform: load the
// font file or its data instead.
pub fn Typeface.from_ct_font(ct_font voidptr) !&Typeface {
	return error('gg.canvas: CTFont wrapping requires macOS CoreText, which the pure V text backend does not use')
}

// free releases this face and its cached strikes. It is idempotent; drawing
// and cleanup must be serial, and drawing after free fails.
pub fn (mut t Typeface) free() {
	if t.font == unsafe { nil } {
		return
	}
	release_typeface_strikes(t.id)
	t.font = unsafe { nil }
}
