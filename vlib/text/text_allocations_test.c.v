// vtest vflags: -gc none -d track_heap -nocache
module text

import text.layout
import text.shape
import text.ucd

#include "@VEXEROOT/vlib/text/testdata/text_heap_tracking.h"

fn C.text_heap_start()
fn C.text_heap_stop() int
fn C.text_heap_allocation_count() int
fn C.text_heap_keep(system voidptr)

const allocations_font_path = @VMODROOT + '/examples/assets/fonts/RobotoMono-Regular.ttf'

// Without a garbage collector, rasterizing and measuring a glyph must release
// every block it allocates on the way, except the coverage it hands back.
@[manualfree]
fn test_rasterize_and_box_release_their_scratch() {
	mut ts := new_text_system()
	C.text_heap_keep(ts)
	f := ts.load_font(allocations_font_path) or { panic(err) }
	gid := f.face.glyph_index(`g`)
	assert gid != 0
	// The first call fills the font's caches; they live as long as the font.
	mut warm := f.face.rasterize_glyph(gid, 16.0, 0, 0)
	unsafe { warm.coverage.free() }
	C.text_heap_start()
	for sub in 0 .. 4 {
		mut bm := f.face.rasterize_glyph(gid, 16.0, i32(sub), i32(sub))
		assert bm.width > 0 && bm.height > 0
		unsafe { bm.coverage.free() }
		box := f.face.box_only(gid, 16.0)
		assert box.width > 0
	}
	allocated := C.text_heap_allocation_count()
	live := C.text_heap_stop()
	assert allocated > 0
	assert live == 0, '${live} of ${allocated} blocks leaked'
}

// Laying out a line releases its shaping scratch: the blocks still live after
// the caller frees the line are a few cached strings, not per-glyph buffers.
@[manualfree]
fn test_layout_releases_its_scratch() {
	mut ts := new_text_system()
	C.text_heap_keep(ts)
	style := TextStyle{
		font_path: allocations_font_path
		size:      16.0
		dpi:       96.0
	}
	mut warm := ts.layout('hello world, kmscon terminal', style) or { panic(err) }
	unsafe {
		warm.glyphs.free()
		warm.text.free()
	}
	C.text_heap_start()
	mut line := ts.layout('hello world, kmscon terminal', style) or { panic(err) }
	assert line.glyphs.len == 28
	unsafe {
		line.glyphs.free()
		line.text.free()
	}
	allocated := C.text_heap_allocation_count()
	live := C.text_heap_stop()
	// Before the scratch was released one such line left about 1700 blocks.
	assert live < 64, '${live} of ${allocated} blocks leaked'
}

// Breaking a line must not decode the East Asian width table again: that takes
// more than one block for each of its rows, whatever the text.
@[manualfree]
fn test_breaking_a_line_does_not_decode_the_east_asian_table() {
	rows := ucd.east_asian_ranges().len
	assert rows > 1000
	ctx := shape.new_context()
	C.text_heap_keep(ctx)
	cps := 'hello world'.runes()
	C.text_heap_start()
	ops := layout.break_opportunities(ctx, cps, true)
	allocated := C.text_heap_allocation_count()
	C.text_heap_stop()
	assert ops.len == 2
	assert allocated < rows, '${allocated} blocks for a table of ${rows} rows'
}
