module parser

// TypedHtmlSegmentKind distinguishes how a byte range of a typed `$html` line is
// emitted: normal text (where `@include(...)` calls are expanded), raw element content
// (where directives and `@include` are literal), or an HTML comment (fully literal).
enum TypedHtmlSegmentKind {
	text
	raw
	comment
}

struct TypedHtmlSegment {
	kind  TypedHtmlSegmentKind
	start int
	end   int
}

enum TypedHtmlDirectiveKind {
	if_
	for_
	else_
	end_
	brace_close
}

struct TypedHtmlDirective {
	kind  TypedHtmlDirectiveKind
	start int
mut:
	header              string
	inline_body         string
	inline_body_pos     int = -1
	has_inline_body     bool
	opens_brace_block   bool
	closes_inline_block bool
}

enum TypedHtmlLineKind {
	content
	directive
	skip
}

struct TypedHtmlLinePlan {
	path string
	line int
	text string
mut:
	kind      TypedHtmlLineKind
	segments  []TypedHtmlSegment
	directive TypedHtmlDirective
}

struct TypedHtmlParseResult {
mut:
	lines       []TypedHtmlLinePlan
	diagnostics []TemplateDiagnostic
}

enum TypedHtmlParseState {
	html
	comment
	raw_script
	raw_style
	raw_textarea
}

struct TypedHtmlTag {
	name         string
	end          int
	closing      bool
	self_closing bool
}

struct TypedHtmlDirectiveMatch {
	kind     TypedHtmlDirectiveKind
	name_len int
}

enum TypedHtmlBlockKind {
	brace
	keyword
}

struct TypedHtmlOpenBlock {
	kind  TypedHtmlBlockKind
	line  int
	start int
	end   int
	name  string
}

fn typed_html_offset_in_opaque(plan TypedHtmlLinePlan, offset int) bool {
	for seg in plan.segments {
		if offset >= seg.start && offset < seg.end {
			return seg.kind != .text
		}
	}
	return false
}

fn typed_html_line_starts(raw_lines []string) []int {
	mut starts := []int{cap: raw_lines.len}
	mut off := 0
	for i, line in raw_lines {
		starts << off
		off += line.len
		if i + 1 < raw_lines.len {
			off++
		}
	}
	return starts
}

fn typed_html_add_segment(mut plans []TypedHtmlLinePlan, raw_lines []string, starts []int, start int, end int, kind TypedHtmlSegmentKind) {
	if end <= start || plans.len == 0 {
		return
	}
	mut lo := 0
	mut hi := starts.len
	for lo + 1 < hi {
		mid := (lo + hi) / 2
		if starts[mid] <= start {
			lo = mid
		} else {
			hi = mid
		}
	}
	mut line_idx := lo
	mut cur := start
	for line_idx < plans.len && cur < end {
		line_content_end := starts[line_idx] + raw_lines[line_idx].len
		seg_end := if end < line_content_end { end } else { line_content_end }
		if seg_end > cur {
			plans[line_idx].segments << TypedHtmlSegment{
				kind:  kind
				start: cur - starts[line_idx]
				end:   seg_end - starts[line_idx]
			}
		}
		if seg_end >= end || line_idx + 1 >= starts.len {
			break
		}
		line_idx++
		cur = starts[line_idx]
	}
}

fn typed_html_is_raw_tag(name string) bool {
	return name == 'script' || name == 'style' || name == 'textarea'
}

fn typed_html_raw_state(name string) TypedHtmlParseState {
	return match name {
		'script' { .raw_script }
		'style' { .raw_style }
		else { .raw_textarea }
	}
}

fn typed_html_raw_name(state TypedHtmlParseState) string {
	return match state {
		.raw_script { 'script' }
		.raw_style { 'style' }
		else { 'textarea' }
	}
}

fn typed_html_segment_kind_for_state(state TypedHtmlParseState) TypedHtmlSegmentKind {
	return match state {
		.html { TypedHtmlSegmentKind.text }
		.comment { TypedHtmlSegmentKind.comment }
		else { TypedHtmlSegmentKind.raw }
	}
}

fn typed_html_starts_with_ignore_case(src string, pos int, s string) bool {
	if pos < 0 || pos + s.len > src.len {
		return false
	}
	for i in 0 .. s.len {
		mut a := src[pos + i]
		mut b := s[i]
		if a >= `A` && a <= `Z` {
			a += 32
		}
		if b >= `A` && b <= `Z` {
			b += 32
		}
		if a != b {
			return false
		}
	}
	return true
}

fn scan_typed_html_tag_at(src string, start int) ?TypedHtmlTag {
	if start < 0 || start >= src.len || src[start] != `<` {
		return none
	}
	mut i := start + 1
	mut closing := false
	if i < src.len && src[i] == `/` {
		closing = true
		i++
	}
	name_start := i
	if i >= src.len || !src[i].is_letter() {
		return none
	}
	for i < src.len {
		ch := src[i]
		if (ch >= `a` && ch <= `z`) || (ch >= `A` && ch <= `Z`) || (ch >= `0` && ch <= `9`)
			|| ch == `-` || ch == `_` || ch == `:` {
			i++
		} else {
			break
		}
	}
	name := src[name_start..i].to_lower_ascii()
	mut quote := u8(0)
	for i < src.len {
		ch := src[i]
		if ch == `@` && i + 1 < src.len && src[i + 1] == `{` {
			bal := find_tmpl_balanced_end(src, i + 1, `{`, `}`)
			if bal > i {
				i = bal
				continue
			}
		}
		if quote != 0 {
			if ch == quote {
				quote = 0
			}
			i++
			continue
		}
		if ch in [`'`, `"`, `\``] {
			quote = ch
			i++
			continue
		}
		if ch == `>` {
			mut self_closing := false
			mut j := i - 1
			for j > start && (src[j] == ` ` || src[j] == `\t` || src[j] == `\r` || src[j] == `\n`) {
				j--
			}
			if j >= start && src[j] == `/` {
				self_closing = true
			}
			return TypedHtmlTag{
				name:         name
				end:          i + 1
				closing:      closing
				self_closing: self_closing
			}
		}
		i++
	}
	return none
}

fn is_typed_html_directive_start(src string, pos int, last_markup_end int, simple_text bool) bool {
	if pos <= 0 {
		return true
	}
	if simple_text {
		return !is_tmpl_ident_part(src[pos - 1])
	}
	mut i := pos - 1
	for i >= 0 && src[i] in [` `, `\t`, `\r`] {
		i--
	}
	if i < 0 || src[i] == `\n` {
		return true
	}
	// A directive may follow a closed tag or an interpolation on the same line
	// (`</script>@if ...`, `@{x}@if ...`), but not ordinary text such as `hello @for`
	// or a literal `>`/`}` in text (`a > @if`). `last_markup_end` is the byte offset
	// right after the last scanned tag/comment/interpolation end.
	if last_markup_end <= 0 || last_markup_end > pos {
		return false
	}
	for j in last_markup_end .. pos {
		if src[j] !in [` `, `\t`, `\r`] {
			return false
		}
	}
	return true
}

fn is_typed_html_directive_end(src string, pos int) bool {
	if pos >= src.len {
		return true
	}
	return src[pos] in [` `, `\t`, `\r`, `\n`, `(`, `{`]
}

fn match_typed_html_directive(src string, pos int, last_markup_end int, simple_text bool) ?TypedHtmlDirectiveMatch {
	if pos < 0 || pos >= src.len || src[pos] != `@` {
		return none
	}
	if !is_typed_html_directive_start(src, pos, last_markup_end, simple_text) {
		return none
	}
	if src[pos..].starts_with('@endif') && is_typed_html_directive_end(src, pos + 6) {
		return TypedHtmlDirectiveMatch{ kind: .end_, name_len: 6 }
	}
	if src[pos..].starts_with('@endfor') && is_typed_html_directive_end(src, pos + 7) {
		return TypedHtmlDirectiveMatch{ kind: .end_, name_len: 7 }
	}
	if src[pos..].starts_with('@else') && is_typed_html_directive_end(src, pos + 5) {
		return TypedHtmlDirectiveMatch{ kind: .else_, name_len: 5 }
	}
	if src[pos..].starts_with('@end') && is_typed_html_directive_end(src, pos + 4) {
		return TypedHtmlDirectiveMatch{ kind: .end_, name_len: 4 }
	}
	if src[pos..].starts_with('@for') && is_typed_html_directive_end(src, pos + 4) {
		return TypedHtmlDirectiveMatch{ kind: .for_, name_len: 4 }
	}
	if src[pos..].starts_with('@if') && is_typed_html_directive_end(src, pos + 3) {
		return TypedHtmlDirectiveMatch{ kind: .if_, name_len: 3 }
	}
	return none
}

fn typed_html_directive_header_word(prefix string) string {
	mut end := prefix.len
	for end > 0 && prefix[end - 1].is_space() {
		end--
	}
	mut start := end
	for start > 0 && is_tmpl_ident_part(prefix[start - 1]) {
		start--
	}
	return prefix[start..end]
}

fn typed_html_directive_header_is_complete(prefix string) bool {
	trimmed := prefix.trim_space()
	if trimmed.len == 0 {
		return false
	}
	for op in ['==', '!=', '<=', '>=', '&&', '||', '+=', '-=', '*=', '/=', '%=', '<<', '>>', '&^'] {
		if trimmed.ends_with(op) {
			return false
		}
	}
	last := trimmed[trimmed.len - 1]
	if last in [`=`, `+`, `-`, `*`, `/`, `%`, `<`, `>`, `!`, `&`, `|`, `^`, `~`, `?`, `:`, `,`,
		`.`] {
		return false
	}
	word := typed_html_directive_header_word(trimmed)
	return word !in ['in', 'is', 'as', 'or', 'and', 'not']
}

fn typed_html_inline_body_open(line string, start int, end int, allow_empty_header bool) int {
	mut paren_depth := 0
	mut bracket_depth := 0
	mut quote := u8(0)
	mut i := start
	for i < end {
		ch := line[i]
		if quote != 0 {
			if ch == `\\` {
				i += 2
				continue
			}
			if ch == quote {
				quote = 0
			}
			i++
			continue
		}
		if ch in [`'`, `"`, `\``] {
			quote = ch
			i++
			continue
		}
		if ch == `(` {
			paren_depth++
			i++
			continue
		}
		if ch == `)` {
			if paren_depth > 0 {
				paren_depth--
			}
			i++
			continue
		}
		if ch == `[` {
			bracket_depth++
			i++
			continue
		}
		if ch == `]` {
			if bracket_depth > 0 {
				bracket_depth--
			}
			i++
			continue
		}
		if ch == `{` && paren_depth == 0 && bracket_depth == 0 {
			if i == start && allow_empty_header {
				return i
			}
			prefix := line[start..i].trim_space()
			has_space_before := i > start && line[i - 1].is_space()
			if has_space_before && typed_html_directive_header_is_complete(prefix) {
				return i
			}
			close := find_tmpl_balanced_end(line, i, `{`, `}`)
			if close < 0 || close > end {
				return -1
			}
			i = close
			continue
		}
		i++
	}
	return -1
}

fn parse_typed_html_directive(line string, rel_pos int, m TypedHtmlDirectiveMatch) TypedHtmlDirective {
	raw_tail := line[rel_pos + m.name_len..]
	trimmed := raw_tail.trim_space()
	mut directive := TypedHtmlDirective{
		kind:  m.kind
		start: rel_pos
	}
	if trimmed.len == 0 {
		if m.kind == .else_ {
			directive.header = 'else'
		}
		return directive
	}
	lead := raw_tail.index(trimmed) or { 0 }
	tail_start := rel_pos + m.name_len + lead
	tail_end := tail_start + trimmed.len
	mut header := trimmed
	if trimmed.ends_with('{') {
		header = line[tail_start..tail_end - 1].trim_space()
		directive.opens_brace_block = true
	} else if trimmed.ends_with('}') {
		open_pos := typed_html_inline_body_open(line, tail_start, tail_end, m.kind == .else_)
		if open_pos >= 0 {
			header = line[tail_start..open_pos].trim_space()
			body_raw := line[open_pos + 1..tail_end - 1]
			directive.inline_body = body_raw.trim_space()
			body_lead := if directive.inline_body.len > 0 {
				body_raw.index(directive.inline_body) or { 0 }
			} else {
				0
			}
			directive.inline_body_pos = open_pos + 1 + body_lead
			directive.has_inline_body = open_pos + 1 < tail_end - 1
			directive.opens_brace_block = true
			directive.closes_inline_block = true
		}
	}
	if m.kind == .else_ {
		directive.header = if header.len == 0 { 'else' } else { 'else ${header}' }
	} else if m.kind == .if_ || m.kind == .for_ {
		directive.header = header
	}
	return directive
}

// parse_typed_html_lines scans the full template source once with TmplCursor and
// returns one plan per original source line. Raw elements, comments, multiline opening
// tags and directives are resolved in source order, so a directive after raw content on
// the same line is recognized without re-scanning the line in codegen.
fn typed_html_inline_add_segment(mut segments []TypedHtmlSegment, start int, end int, kind TypedHtmlSegmentKind) {
	if end > start {
		segments << TypedHtmlSegment{
			kind:  kind
			start: start
			end:   end
		}
	}
}

// typed_html_inline_body_segments classifies one-line inline directive bodies into text,
// comment and raw-text segments, matching the full-line parser for comments and raw
// elements while keeping directives inside the body literal.
fn typed_html_inline_body_segments(body string, simple_text bool) []TypedHtmlSegment {
	mut segments := []TypedHtmlSegment{}
	if body.len == 0 {
		return segments
	}
	if simple_text {
		segments << TypedHtmlSegment{
			kind:  .text
			start: 0
			end:   body.len
		}
		return segments
	}
	mut c := new_tmpl_cursor('', body)
	mut state := TypedHtmlParseState.html
	mut seg_start := 0
	mut raw_name := ''
	for !c.eof() {
		match state {
			.html {
				ch := c.peek()
				if ch == `<` {
					if c.starts_with('<!--') {
						typed_html_inline_add_segment(mut segments, seg_start, c.pos, .text)
						seg_start = c.pos
						state = .comment
						c.advance(4)
						continue
					}
					if tag := scan_typed_html_tag_at(body, c.pos) {
						if !tag.closing && !tag.self_closing && typed_html_is_raw_tag(tag.name) {
							typed_html_inline_add_segment(mut segments, seg_start, tag.end, .text)
							raw_name = tag.name
							c.advance_to(tag.end)
							seg_start = c.pos
							state = typed_html_raw_state(tag.name)
							continue
						}
						c.advance_to(tag.end)
						continue
					}
					c.advance(1)
					continue
				}
				if ch == `@` {
					if c.peek_at(1) == `@` {
						c.advance(2)
						continue
					}
					if c.peek_at(1) == `{` {
						bal := find_tmpl_balanced_end(body, c.pos + 1, `{`, `}`)
						if bal > c.pos {
							c.advance_to(bal)
							continue
						}
						c.advance(1)
						continue
					}
					if c.peek_at(1) == `(` {
						bal := find_tmpl_balanced_end(body, c.pos + 1, `(`, `)`)
						if bal > c.pos {
							c.advance_to(bal)
							continue
						}
						c.advance(1)
						continue
					}
					if c.starts_with('@include(') {
						bal := find_tmpl_balanced_end(body, c.pos + 8, `(`, `)`)
						if bal > c.pos {
							c.advance_to(bal)
							continue
						}
						c.advance(1)
						continue
					}
					c.advance(1)
					continue
				}
				c.advance(1)
			}
			.comment {
				if c.starts_with('-->') {
					c.advance(3)
					typed_html_inline_add_segment(mut segments, seg_start, c.pos, .comment)
					seg_start = c.pos
					state = .html
					continue
				}
				c.advance(1)
			}
			else {
				if c.peek() == `@` && c.peek_at(1) == `@` {
					c.advance(2)
					continue
				}
				if c.peek() == `@` && c.peek_at(1) == `{` {
					bal := find_tmpl_balanced_end(body, c.pos + 1, `{`, `}`)
					if bal > c.pos {
						c.advance_to(bal)
						continue
					}
					c.advance(1)
					continue
				}
				if c.peek() == `<` && c.peek_at(1) == `/` {
					if typed_html_starts_with_ignore_case(body, c.pos, '</${raw_name}') {
						after := c.pos + 2 + raw_name.len
						if after < body.len && (body[after] == `>` || body[after] == ` `
							|| body[after] == `\t` || body[after] == `\r`
							|| body[after] == `\n` || body[after] == `/`) {
							if tag := scan_typed_html_tag_at(body, c.pos) {
								c.advance_to(tag.end)
								typed_html_inline_add_segment(mut segments, seg_start, c.pos,
									.raw)
								seg_start = c.pos
								state = .html
								continue
							}
						}
					}
				}
				c.advance(1)
			}
		}
	}
	if seg_start < c.pos {
		segments << TypedHtmlSegment{
			kind:  typed_html_segment_kind_for_state(state)
			start: seg_start
			end:   c.pos
		}
	}
	return segments
}

fn parse_typed_html_lines(path string, raw_lines []string, skip_lines map[int]bool, simple_text bool) TypedHtmlParseResult {
	mut result := TypedHtmlParseResult{}
	if raw_lines.len == 0 {
		return result
	}
	source := raw_lines.join('\n')
	starts := typed_html_line_starts(raw_lines)
	mut plans := []TypedHtmlLinePlan{cap: raw_lines.len}
	for i, line in raw_lines {
		plans << TypedHtmlLinePlan{
			path: path
			line: i + 1
			text: line
		}
	}
	mut c := new_tmpl_cursor(path, source)
	mut state := TypedHtmlParseState.html
	mut seg_start := 0
	mut last_markup_end := -1
	mut block_stack := []TypedHtmlOpenBlock{}
	last_tag_close := source.last_index('>') or { -1 }
	mut raw_open_start := 0
	mut raw_open_end := 0
	mut raw_open_line := 0
	mut raw_name := ''
	mut comment_open_start := 0
	mut comment_open_line := 0
	for !c.eof() {
		line_idx := c.line - 1
		if line_idx < 0 || line_idx >= raw_lines.len {
			break
		}
		if c.at_line_start() {
			line_start := starts[line_idx]
			line_end := line_start + raw_lines[line_idx].len
			trimmed := raw_lines[line_idx].trim_space()
			if (line_idx + 1) in skip_lines {
				plans[line_idx].kind = .skip
				seg_start = line_end
				if line_end < source.len && source[line_end] == `\n` {
					c.advance_to(line_end + 1)
					seg_start = c.pos
				} else {
					c.advance_to(line_end)
					seg_start = c.pos
				}
				continue
			}
			if state == .html && is_template_import_line(trimmed)
				&& is_css_style_import(trimmed) {
				// CSS `@import` is literal text; tag-like text inside it must not
				// change the raw-text/comment state of the following lines.
				c.advance_to(line_end)
				continue
			}
			if state == .html && is_template_params_line(trimmed) {
				plans[line_idx].kind = .skip
				seg_start = line_end
				if line_end < source.len && source[line_end] == `\n` {
					c.advance_to(line_end + 1)
					seg_start = c.pos
				} else {
					c.advance_to(line_end)
					seg_start = c.pos
				}
				continue
			}
			if state == .html && block_stack.len > 0 && block_stack.last().kind == .brace
				&& trimmed == '}' && c.only_hspace_before_on_line() {
				// The leading indentation before the closing brace is structural, not
				// output, matching the line-based directive behavior.
				typed_html_add_segment(mut plans, raw_lines, starts, seg_start, line_start, .text)
				plans[line_idx].kind = .directive
				plans[line_idx].directive = TypedHtmlDirective{
					kind: .brace_close
				}
				block_stack.pop()
				seg_start = line_end
				if line_end < source.len && source[line_end] == `\n` {
					c.advance_to(line_end + 1)
					seg_start = c.pos
				} else {
					c.advance_to(line_end)
					seg_start = c.pos
				}
				continue
			}
		}
		match state {
			.html {
				ch := c.peek()
				if !simple_text && ch == `<` {
					if c.starts_with('<!--') {
						typed_html_add_segment(mut plans, raw_lines, starts, seg_start, c.pos, .text)
						seg_start = c.pos
						comment_open_start = c.pos
						comment_open_line = c.line
						state = .comment
						c.advance(4)
						continue
					}
					mut probe := c.pos + 1
					if probe < source.len && source[probe] == `/` {
						probe++
					}
					is_tag_start := probe < source.len && source[probe].is_letter()
					if is_tag_start && c.pos < last_tag_close {
						if tag := scan_typed_html_tag_at(source, c.pos) {
							if !tag.closing && !tag.self_closing && typed_html_is_raw_tag(tag.name) {
								typed_html_add_segment(mut plans, raw_lines, starts, seg_start,
									tag.end, .text)
								raw_open_start = c.pos
								raw_open_end = tag.end
								raw_open_line = c.line
								raw_name = tag.name
								c.advance_to(tag.end)
								last_markup_end = c.pos
								state = typed_html_raw_state(tag.name)
								seg_start = c.pos
								continue
							}
							c.advance_to(tag.end)
							last_markup_end = c.pos
							continue
						}
					}
					c.advance(1)
					continue
				}
				if ch == `@` {
					if c.peek_at(1) == `@` {
						c.advance(2)
						continue
					}
					if c.peek_at(1) == `{` {
						bal := find_tmpl_balanced_end(source, c.pos + 1, `{`, `}`)
						if bal > c.pos {
							c.advance_to(bal)
							last_markup_end = c.pos
							continue
						}
						c.advance(1)
						continue
					}
					if c.peek_at(1) == `(` {
						bal := find_tmpl_balanced_end(source, c.pos + 1, `(`, `)`)
						if bal > c.pos {
							c.advance_to(bal)
							continue
						}
						c.advance(1)
						continue
					}
					if c.starts_with('@include(') {
						bal := find_tmpl_balanced_end(source, c.pos + 8, `(`, `)`)
						if bal > c.pos {
							c.advance_to(bal)
							last_markup_end = c.pos
							continue
						}
						c.advance(1)
						continue
					}
					if m := match_typed_html_directive(source, c.pos, last_markup_end, simple_text) {
						line_start := starts[line_idx]
						line_end := line_start + raw_lines[line_idx].len
						rel_pos := c.pos - line_start
						mut d := parse_typed_html_directive(raw_lines[line_idx], rel_pos, m)
						if d.kind == .end_ {
							after_keyword := c.pos + m.name_len
							if after_keyword < line_end {
								trailing := source[after_keyword..line_end]
								trimmed_trailing := trailing.trim_space()
								if trimmed_trailing.len > 0 {
									leading := trailing.index(trimmed_trailing) or { 0 }
									keyword := source[c.pos..after_keyword]
									result.diagnostics << TemplateDiagnostic{
										path:    path
										line:    line_idx + 1
										start:   rel_pos + m.name_len + leading
										end:     line_end - line_start
										message: 'unexpected text after `${keyword}`; put content on the next line'
									}
								}
							}
						}
						mut invalid_directive := false
						if (d.kind == .if_ || d.kind == .for_) && d.header.trim_space().len == 0 {
							directive_name := if d.kind == .if_ { '@if' } else { '@for' }
							result.diagnostics << TemplateDiagnostic{
								path:    path
								line:    line_idx + 1
								start:   rel_pos
								end:     rel_pos + m.name_len
								message: '`${directive_name}` requires a condition'
							}
							invalid_directive = true
						} else if d.kind == .end_ && block_stack.len == 0 {
							result.diagnostics << TemplateDiagnostic{
								path:    path
								line:    line_idx + 1
								start:   rel_pos
								end:     rel_pos + m.name_len
								message: '`@end` without a matching `@if` or `@for` block'
							}
							invalid_directive = true
						} else if d.kind == .else_ && (block_stack.len == 0
							|| block_stack.last().name != '@if') {
							result.diagnostics << TemplateDiagnostic{
								path:    path
								line:    line_idx + 1
								start:   rel_pos
								end:     rel_pos + m.name_len
								message: '`@else` without a matching `@if` block'
							}
							invalid_directive = true
						}
						if invalid_directive {
							// Keep the generated V balanced: an invalid directive is rendered
							// literally while the diagnostic above reports the error.
							typed_html_add_segment(mut plans, raw_lines, starts, seg_start, line_end,
								.text)
							plans[line_idx].kind = .content
						} else {
							typed_html_add_segment(mut plans, raw_lines, starts, seg_start, c.pos,
								.text)
							plans[line_idx].kind = .directive
							plans[line_idx].directive = d
							match d.kind {
								.if_, .for_ {
									if !d.closes_inline_block {
										block_kind := if d.opens_brace_block {
											TypedHtmlBlockKind.brace
										} else {
											TypedHtmlBlockKind.keyword
										}
										block_stack << TypedHtmlOpenBlock{
											kind:  block_kind
											line:  line_idx + 1
											start: rel_pos
											end:   rel_pos + m.name_len
											name:  if d.kind == .if_ { '@if' } else { '@for' }
										}
									}
								}
								.else_ {
									if d.closes_inline_block {
										block_stack.pop()
									} else if d.opens_brace_block && block_stack.len > 0 {
										top := block_stack.last()
										block_stack[block_stack.len - 1] = TypedHtmlOpenBlock{
											...top
											kind: .brace
										}
									}
								}
								.end_ {
									block_stack.pop()
								}
								.brace_close {}
							}
						}
						seg_start = line_end
						if line_end < source.len && source[line_end] == `\n` {
							c.advance_to(line_end + 1)
							seg_start = c.pos
						} else {
							c.advance_to(line_end)
							seg_start = c.pos
						}
						continue
					}
					c.advance(1)
					continue
				}
				c.advance(1)
			}
			.comment {
				if c.starts_with('-->') {
					c.advance(3)
					last_markup_end = c.pos
					typed_html_add_segment(mut plans, raw_lines, starts, seg_start, c.pos,
						.comment)
					seg_start = c.pos
					state = .html
					continue
				}
				c.advance(1)
			}
			else {
				if c.peek() == `@` && c.peek_at(1) == `@` {
					c.advance(2)
					continue
				}
				if c.peek() == `@` && c.peek_at(1) == `{` {
					bal := find_tmpl_balanced_end(source, c.pos + 1, `{`, `}`)
					if bal > c.pos {
						c.advance_to(bal)
						last_markup_end = c.pos
						continue
					}
					c.advance(1)
					continue
				}
				if c.peek() == `<` && c.peek_at(1) == `/` {
					name := typed_html_raw_name(state)
					if typed_html_starts_with_ignore_case(source, c.pos, '</${name}') {
						after := c.pos + 2 + name.len
						if after < source.len && (source[after] == `>` || source[after] == ` `
							|| source[after] == `\t` || source[after] == `\r`
							|| source[after] == `\n` || source[after] == `/`) {
							if c.pos < last_tag_close {
								if tag := scan_typed_html_tag_at(source, c.pos) {
									c.advance_to(tag.end)
									last_markup_end = c.pos
									typed_html_add_segment(mut plans, raw_lines, starts, seg_start,
										c.pos, .raw)
									seg_start = c.pos
									state = .html
									continue
								}
							}
						}
					}
				}
				c.advance(1)
			}
		}
	}
	if seg_start < c.pos {
		seg_kind := typed_html_segment_kind_for_state(state)
		typed_html_add_segment(mut plans, raw_lines, starts, seg_start, c.pos, seg_kind)
	}
	if state != .html && state != .comment {
		open_line_start := starts[raw_open_line - 1]
		open_line_end := open_line_start + raw_lines[raw_open_line - 1].len
		end := if raw_open_end < open_line_end { raw_open_end } else { open_line_end }
		result.diagnostics << TemplateDiagnostic{
			path:    path
			line:    raw_open_line
			start:   raw_open_start - open_line_start
			end:     end - open_line_start
			message: 'unclosed `<${raw_name}>` element; expected `</${raw_name}>` before end of template'
		}
	}
	if state == .comment && comment_open_line > 0 {
		open_line_start := starts[comment_open_line - 1]
		open_line_end := open_line_start + raw_lines[comment_open_line - 1].len
		open_end := comment_open_start + 4
		end := if open_end < open_line_end { open_end } else { open_line_end }
		result.diagnostics << TemplateDiagnostic{
			path:    path
			line:    comment_open_line
			start:   comment_open_start - open_line_start
			end:     end - open_line_start
			message: 'unclosed HTML comment; expected `-->` before end of template'
		}
	}
	for block in block_stack {
		expected := if block.kind == .brace { '`}`' } else { '`@end`' }
		result.diagnostics << TemplateDiagnostic{
			path:    path
			line:    block.line
			start:   block.start
			end:     block.end
			message: 'unclosed `${block.name}` block; expected ${expected} before end of template'
		}
	}
	result.lines = plans
	return result
}
