module parser

// TmplCursor is a forward-only byte cursor over one template source. All template
// parsers share it so line, column and line starts are computed in one place.
pub struct TmplCursor {
pub:
	path string
	src  string
pub mut:
	pos            int
	line           int = 1
	col            int = 1
	line_start_pos int
}

// new_tmpl_cursor creates a cursor at the beginning of `src`.
pub fn new_tmpl_cursor(path string, src string) TmplCursor {
	return TmplCursor{
		path: path
		src:  src
	}
}

// eof reports whether the cursor is at the end of the source.
@[inline]
pub fn (c &TmplCursor) eof() bool {
	return c.pos >= c.src.len
}

// len returns the source length in bytes.
@[inline]
pub fn (c &TmplCursor) len() int {
	return c.src.len
}

// peek returns the current byte, or 0 at EOF.
@[inline]
pub fn (c &TmplCursor) peek() u8 {
	if c.pos >= c.src.len {
		return 0
	}
	return c.src[c.pos]
}

// peek_at returns the byte at `c.pos + offset`, or 0 outside the source.
@[inline]
pub fn (c &TmplCursor) peek_at(offset int) u8 {
	idx := c.pos + offset
	if idx < 0 || idx >= c.src.len {
		return 0
	}
	return c.src[idx]
}

// starts_with reports whether the source at the cursor begins with `s`.
@[inline]
pub fn (c &TmplCursor) starts_with(s string) bool {
	if s.len == 0 {
		return true
	}
	if c.pos + s.len > c.src.len {
		return false
	}
	return c.src[c.pos..c.pos + s.len] == s
}

// at_line_start reports whether the cursor is at the first byte of a line.
@[inline]
pub fn (c &TmplCursor) at_line_start() bool {
	return c.pos == c.line_start_pos
}

// line_start returns the byte offset of the current line's first byte.
@[inline]
pub fn (c &TmplCursor) line_start() int {
	return c.line_start_pos
}

// only_hspace_before_on_line reports whether everything between the start of the
// current line and the cursor is horizontal whitespace. This is how line-based
// directives recognize their leading indentation.
pub fn (c &TmplCursor) only_hspace_before_on_line() bool {
	for i in c.line_start_pos .. c.pos {
		ch := c.src[i]
		if ch != ` ` && ch != `\t` && ch != `\r` {
			return false
		}
	}
	return true
}

// advance moves the cursor forward by `n` bytes, updating line/column tracking.
// Positions beyond the end of the source are clamped.
pub fn (mut c TmplCursor) advance(n int) {
	if n <= 0 || c.pos >= c.src.len {
		return
	}
	mut target := c.pos + n
	if target > c.src.len {
		target = c.src.len
	}
	for c.pos < target {
		ch := c.src[c.pos]
		c.pos++
		if ch == `\n` {
			c.line++
			c.col = 1
			c.line_start_pos = c.pos
		} else {
			c.col++
		}
	}
}

// advance_to moves the cursor to an absolute byte offset, clamping to the source bounds.
pub fn (mut c TmplCursor) advance_to(target int) {
	mut clamped := target
	if clamped < 0 {
		clamped = 0
	}
	if clamped > c.src.len {
		clamped = c.src.len
	}
	if clamped > c.pos {
		c.advance(clamped - c.pos)
	}
}
