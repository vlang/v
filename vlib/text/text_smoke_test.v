module text

import math
import os

// test_font_path is the repository's bundled monospaced font: the smoke test
// needs one real file, not a fixture invented for it.
const test_font_path = @VMODROOT + '/examples/assets/fonts/RobotoMono-Regular.ttf'

fn smoke_font_path() string {
	assert os.is_file(test_font_path), 'missing test font ${test_font_path}'
	return test_font_path
}

fn test_layout_and_measure_of_hello() {
	mut ts := new_text_system()
	style := TextStyle{
		font_path: smoke_font_path()
		size:      16.0
		dpi:       96.0
	}
	f := ts.load_font(style.font_path) or {
		assert false, 'load_font failed: ${err}'
		return
	}
	assert f.num_glyphs() > 0

	line := ts.layout('hello', style) or {
		assert false, 'layout failed: ${err}'
		return
	}
	assert line.text == 'hello'
	assert line.glyphs.len == 5
	assert line.width > 0
	assert line.ascent > 0
	assert line.descent > 0
	for g in line.glyphs {
		assert g.gid != 0, 'missing glyph for a letter of hello'
		assert g.advance > 0
	}

	metrics := ts.measure('hello', style) or {
		assert false, 'measure failed: ${err}'
		return
	}
	assert math.abs(metrics.max_content_width - line.width) < 0.001
	assert metrics.min_content_width > 0
	assert metrics.min_content_width <= metrics.max_content_width
	assert metrics.ascent > 0
	assert metrics.height > 0
}

fn test_wrap_breaks_hello_world() {
	mut ts := new_text_system()
	style := TextStyle{
		font_path:  smoke_font_path()
		size:       16.0
		dpi:        96.0
		wrap_width: 80.0
	}
	lines := ts.wrap('hello world', style) or {
		assert false, 'wrap failed: ${err}'
		return
	}
	assert lines.len > 1
	for l in lines {
		assert l.glyphs.len > 0
		assert l.width <= 80.001
	}
}
