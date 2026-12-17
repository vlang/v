module layout

import text.shape

// Log-attribute pins: the per-boundary flags an editor reads, over plain text,
// a combining sequence and a newline.

fn logattr_context() &shape.Context {
	return shape.new_context()
}

// logattr_cps builds runes from code points so the source stays ASCII.
fn logattr_cps(values []int) []rune {
	mut out := []rune{cap: values.len}
	for v in values {
		out << rune(v)
	}
	return out
}

fn test_log_attrs_text() {
	// "hi there!"
	attrs := log_attrs(logattr_context(), logattr_cps([0x68, 0x69, 0x20, 0x74, 0x68, 0x65, 0x72,
		0x65, 0x21]))
	assert attrs.len == 10
	// Word runs: "hi" [0,2), space, "there" [3,8), "!".
	assert attrs[0].is_word_start
	assert !attrs[2].is_word_start
	assert attrs[3].is_word_start
	assert attrs[2].is_word_end
	assert attrs[8].is_word_end
	assert !attrs[8].is_word_start
	// The space is white, the end of text is not a character.
	assert attrs[2].is_white
	assert !attrs[9].is_white
	// A space is a line-break opportunity; the end of text is one too.
	assert attrs[3].is_line_break
	assert attrs[9].is_line_break
	assert !attrs[9].is_mandatory_break
	// ASCII graphemes: every boundary is a cursor position.
	for a in attrs {
		assert a.is_char_break == a.is_cursor_position
	}
	// Sentences: the start and the end.
	assert attrs[0].is_sentence_boundary
	assert attrs[9].is_sentence_boundary
	// Backspace deletes the cluster ending here: one ASCII character, and
	// nothing at the start.
	assert attrs[0].backspace_deletes == 0
	assert attrs[1].backspace_deletes == 1
	assert attrs[9].backspace_deletes == 1
}

fn test_log_attrs_combining_mark() {
	// a, combining acute, b
	attrs := log_attrs(logattr_context(), logattr_cps([0x61, 0x301, 0x62]))
	assert attrs.len == 4
	// No cursor between a base and its mark.
	assert !attrs[1].is_char_break
	assert attrs[2].is_char_break
	// Backspace at the boundary after the mark consumes both.
	assert attrs[2].backspace_deletes == 2
}

fn test_log_attrs_newline() {
	// a, newline, b
	attrs := log_attrs(logattr_context(), logattr_cps([0x61, 0x0A, 0x62]))
	assert attrs.len == 4
	assert attrs[1].is_white
	assert attrs[2].is_mandatory_break
	assert attrs[2].is_line_break
}
