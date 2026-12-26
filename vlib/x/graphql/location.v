module graphql

struct SourceLocation {
pub:
	line   i64 = 1
	column i64 = 1
}

// getLocation takes a Source and a UTF-8 character offset,
// and returns the corresponding line and column as a SourceLocation.
pub fn get_location(source Source, position int) !SourceLocation {
	mut last_line_start := 0
	mut line := 1
	body := source.body
	mut i := 0

	// Scan line terminators (`\r\n`, `\n`, `\r`) to find the last line start
	// before `position`. V's `regex` engine does not reliably match all three
	// alternates, so the byte offsets are computed directly.
	for i < body.len && i < position {
		if body[i] == `\r` {
			if i + 1 < position && i + 1 < body.len && body[i + 1] == `\n` {
				i += 2
			} else {
				i++
			}
		} else if body[i] == `\n` {
			i++
		} else {
			i++
			continue
		}
		last_line_start = i
		line++
	}

	return SourceLocation{
		line:   line
		column: position + 1 - last_line_start
	}
}
