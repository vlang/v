// vtest vflags: -ownership -gc none -d track_heap -nocache
import text
import text.shape

#include "@VEXEROOT/vlib/text/testdata/text_heap_tracking.h"

fn C.text_heap_start()
fn C.text_heap_stop() int
fn C.text_heap_allocation_count() int
fn C.text_heap_keep(system voidptr)

const ownership_font_path = @VMODROOT + '/examples/assets/fonts/RobotoMono-Regular.ttf'

// rasterize_and_measure drops each bitmap at its scope exit.
fn rasterize_and_measure(f &shape.Font, gid u16) int {
	mut width := 0
	for sub in 0 .. 4 {
		bm := f.face.rasterize_glyph(gid, 16.0, i32(sub), i32(sub))
		width += bm.width
		box := f.face.box_only(gid, 16.0)
		width += box.width
	}
	return width
}

// Under -ownership the standard library keeps V's value semantics, so with
// -gc none nothing frees what it allocates unless it does so itself. Reading a
// glyph outline must not copy the font tables either: that copied the whole
// glyf table for every glyph.
fn test_rasterize_and_box_release_their_scratch_under_ownership() {
	mut ts := text.new_text_system()
	C.text_heap_keep(ts)
	f := ts.load_font(ownership_font_path) or { panic(err) }
	gid := f.face.glyph_index(`g`)
	assert gid != 0
	assert rasterize_and_measure(f, gid) > 0
	C.text_heap_start()
	assert rasterize_and_measure(f, gid) > 0
	allocated := C.text_heap_allocation_count()
	live := C.text_heap_stop()
	assert allocated > 0
	assert live == 0, '${live} of ${allocated} blocks leaked'
}

// layout_once drops the line, its glyphs and its text at its scope exit.
fn layout_once(mut ts text.TextSystem) int {
	style := text.TextStyle{
		font_path: ownership_font_path
		size:      16.0
		dpi:       96.0
	}
	line := ts.layout('hello world, kmscon terminal', style) or { panic(err) }
	return line.glyphs.len
}

fn test_layout_releases_its_scratch_under_ownership() {
	mut ts := text.new_text_system()
	C.text_heap_keep(ts)
	assert layout_once(mut ts) == 28
	C.text_heap_start()
	assert layout_once(mut ts) == 28
	allocated := C.text_heap_allocation_count()
	live := C.text_heap_stop()
	// Before the scratch was released one such line left about 3000 blocks.
	assert live < 64, '${live} of ${allocated} blocks leaked'
}
