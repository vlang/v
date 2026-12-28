module datatypes

// GapBuffer is a mutable text buffer stored as a contiguous byte array with a
// movable gap at the cursor position. Inserting k bytes takes amortized O(k)
// time (O(1) per byte). Deleting bytes at the cursor takes O(1) time, while
// moving the cursor takes O(distance moved). Positions are byte offsets
// matching V string indexing.
pub struct GapBuffer {
mut:
	buf  []u8
	gap  int // cursor position: number of text bytes before the gap
	glen int // number of unused bytes in the gap
}

// new_gap_buffer creates a GapBuffer containing a copy of initial with the
// cursor at the end of the text.
pub fn new_gap_buffer(initial string) GapBuffer {
	initial_len := initial.len
	capacity := if initial_len == 0 { 16 } else { initial_len * 2 }
	mut buf := []u8{len: capacity}
	for i, b in initial.bytes() {
		buf[i] = b
	}
	return GapBuffer{
		buf:  buf
		gap:  initial_len
		glen: capacity - initial_len
	}
}

// len returns the number of text bytes stored in the buffer, excluding the gap.
pub fn (g &GapBuffer) len() int {
	return g.buf.len - g.glen
}

// is_empty reports whether the buffer holds no text bytes.
pub fn (g &GapBuffer) is_empty() bool {
	return g.len() == 0
}

// cursor returns the current cursor byte position in [0, len()].
pub fn (g &GapBuffer) cursor() int {
	return g.gap
}

// move_cursor moves the cursor to byte position pos. It errors when pos is
// outside [0, len()].
pub fn (mut g GapBuffer) move_cursor(pos int) ! {
	total := g.len()
	if pos < 0 || pos > total {
		return error('datatypes: GapBuffer cursor position ${pos} is out of bounds for length ${total}')
	}
	for g.gap > pos {
		g.gap--
		g.buf[g.gap + g.glen] = g.buf[g.gap]
	}
	for g.gap < pos {
		g.buf[g.gap] = g.buf[g.gap + g.glen]
		g.gap++
	}
}

// grow enlarges the backing array so that at least need bytes fit in the gap.
fn (mut g GapBuffer) grow(need int) {
	text_len := g.len()
	mut new_capacity := if g.buf.len == 0 { 16 } else { g.buf.len * 2 }
	if new_capacity < text_len + need + 1 {
		new_capacity = text_len + need + 1
	}
	new_glen := new_capacity - text_len
	mut next := []u8{len: new_capacity}
	for i in 0 .. g.gap {
		next[i] = g.buf[i]
	}
	tail_start := g.gap + g.glen
	tail_len := g.buf.len - tail_start
	for i in 0 .. tail_len {
		next[g.gap + new_glen + i] = g.buf[tail_start + i]
	}
	g.buf = next
	g.glen = new_glen
}

// insert inserts text at the cursor and advances the cursor past the inserted
// bytes.
pub fn (mut g GapBuffer) insert(text string) {
	if text.len == 0 {
		return
	}
	if g.glen < text.len {
		g.grow(text.len)
	}
	for i, b in text.bytes() {
		g.buf[g.gap + i] = b
	}
	g.gap += text.len
	g.glen -= text.len
}

// delete removes count bytes after the cursor. It errors when count is negative
// or exceeds the number of bytes between the cursor and the end of the text.
pub fn (mut g GapBuffer) delete(count int) ! {
	total := g.len()
	if count < 0 || count > total - g.gap {
		return error('datatypes: GapBuffer delete range [${g.gap}, ${g.gap + count}) is out of bounds for length ${total}')
	}
	if count == 0 {
		return
	}
	g.glen += count
}

// backspace removes count bytes before the cursor and moves the cursor left. It
// errors when count is negative or exceeds the current cursor position.
pub fn (mut g GapBuffer) backspace(count int) ! {
	if count < 0 || count > g.gap {
		return error('datatypes: GapBuffer backspace range [${g.gap - count}, ${g.gap}) is out of bounds for cursor position ${g.gap}')
	}
	if count == 0 {
		return
	}
	g.gap -= count
	g.glen += count
}

// to_string returns the buffer contents as a contiguous string.
pub fn (g &GapBuffer) to_string() string {
	text_len := g.len()
	if text_len == 0 {
		return ''
	}
	mut result := []u8{len: text_len}
	for i in 0 .. g.gap {
		result[i] = g.buf[i]
	}
	tail_start := g.gap + g.glen
	tail_len := text_len - g.gap
	for i in 0 .. tail_len {
		result[g.gap + i] = g.buf[tail_start + i]
	}
	return result.bytestr()
}
