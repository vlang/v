// Template engine for v3, ported from vlib/v/parser/tmpl.v (v1).
//
// `compile_template_file` reads a `.html` (or other) template and compiles it to
// V source that accumulates the rendered output into a string builder variable.
// Unlike v1 — which emits a standalone `veb_tmpl_<fn>() string` function and
// inlines its body at cgen time — v3 has no closures and no block-expressions, so
// the generated statements are spliced directly into the handler body at parse
// time (see `expand_veb_template_stmt`). To avoid needing an `import strings` in
// the user's file, the builder is a plain `[]string` of output pieces, joined once
// at the end, rather than a `strings.Builder`. Appending to a `string` with `+=`
// copied everything rendered so far on every write, which made rendering
// quadratic in the size of the output (for example a long `@for` table).
module parser

import os
import strings
import v.flat
import v.scanner
import v.token
import v.util

enum TmplState {
	simple // no special interpretation of tags
	html   // default, only when the template extension is .html
	css    // <style>
	js     // <script>
}

// TmplMode selects how a template is rendered and what the generated value is.
enum TmplMode {
	text // $tmpl:     no escaping, returns string
	veb  // $veb.html: @{} escaped, ${} raw, returns veb.Result
	html // $html:     @{} escaped, ${} literal, returns <alias>.Html
}

fn (mut state TmplState) update(line string) {
	trimmed_line := line.trim_space()
	if is_html_open_tag('style', line) {
		state = .css
	} else if trimmed_line == '</style>' {
		state = .html
	} else if is_html_open_tag('script', line) {
		state = .js
	} else if trimmed_line == '</script>' {
		state = .html
	}
}

// is_html_open_tag checks for an HTML open tag `<name attr="x" >`.
fn is_html_open_tag(name string, s string) bool {
	trimmed_line := s.trim_space()
	mut len := trimmed_line.len
	if len < name.len {
		return false
	}
	mut sub := trimmed_line[0..1]
	if sub != '<' {
		return false
	}
	sub = trimmed_line[len - 1..len]
	if sub != '>' {
		return false
	}
	sub = trimmed_line[len - 2..len - 1]
	if sub == '/' {
		return false
	}
	sub = trimmed_line[1..len - 1]
	if sub.contains_any('<>') {
		return false
	}
	if sub == name {
		return true
	} else {
		len = name.len
		if sub.len <= len {
			return false
		}
		if sub[..len + 1] != '${name} ' {
			return false
		}
		return true
	}
}

const tmpl_literal_dollar_marker = '__V3_TMPL_LITERAL_DOLLAR__'

fn is_tmpl_ident_start(c u8) bool {
	return c.is_letter() || c == `_`
}

fn is_tmpl_ident_part(c u8) bool {
	return c.is_letter() || c.is_digit() || c == `_`
}

// The position of `directive` in `line`, where it is spelled as a directive and
// not merely as the start of a longer `@name` interpolation.
//
// `line.contains('@for')` also matches `@form_method`, so a line interpolating a
// variable whose name begins with a directive's was compiled as that directive's
// header (issue #28433). `@if `, `@js ` and `@css ` are spelled with a trailing
// space and never had the problem.
//
// `aliases` are the spellings that may follow the directive and still be it:
// TEMPLATES.md documents `@endif` and `@endfor` as closing a block exactly as
// `@end` does, so a plain word-boundary rule would reject two documented forms
// that `examples/veb/todo` uses.
fn tmpl_directive_pos(line string, directive string, aliases []string) ?int {
	mut start := 0
	for {
		pos := line.index_after(directive, start) or { return none }
		end := pos + directive.len
		if end == line.len || !is_tmpl_ident_part(line[end]) {
			return pos
		}
		for alias in aliases {
			after := end + alias.len
			if line[end..].starts_with(alias)
				&& (after == line.len || !is_tmpl_ident_part(line[after])) {
				return pos
			}
		}
		start = pos + 1
	}
	return none
}

fn has_tmpl_directive(line string, directive string, aliases []string) bool {
	tmpl_directive_pos(line, directive, aliases) or { return false }
	return true
}

fn find_tmpl_balanced_end(line string, start int, open u8, close u8) int {
	if start >= line.len || line[start] != open {
		return -1
	}
	mut depth := 0
	mut i := start
	mut quote := u8(0)
	for i < line.len {
		ch := line[i]
		if ch == `\\` {
			i += 2
			continue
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
		if ch == open {
			depth++
		} else if ch == close {
			depth--
			if depth == 0 {
				return i + 1
			}
		}
		i++
	}
	return -1
}

fn find_tmpl_complex_at_expr_end(line string, start int) int {
	mut i := start
	if i >= line.len || !is_tmpl_ident_start(line[i]) {
		return -1
	}
	i++
	for i < line.len && is_tmpl_ident_part(line[i]) {
		i++
	}
	mut has_complex_suffix := false
	for i + 1 < line.len && line[i] == `.` && is_tmpl_ident_start(line[i + 1]) {
		i += 2
		has_complex_suffix = true
		for i < line.len && is_tmpl_ident_part(line[i]) {
			i++
		}
	}
	for i < line.len {
		if line[i] == `[` {
			expr_end := find_tmpl_balanced_end(line, i, `[`, `]`)
			if expr_end == -1 {
				return -1
			}
			i = expr_end
			has_complex_suffix = true
			continue
		}
		if line[i] == `(` {
			expr_end := find_tmpl_balanced_end(line, i, `(`, `)`)
			if expr_end == -1 {
				return -1
			}
			i = expr_end
			has_complex_suffix = true
			continue
		}
		if i + 1 < line.len && line[i] == `.` && is_tmpl_ident_start(line[i + 1]) {
			i += 2
			for i < line.len && is_tmpl_ident_part(line[i]) {
				i++
			}
			continue
		}
		break
	}
	if !has_complex_suffix {
		return -1
	}
	return i
}

// rewrite_complex_template_at_expressions rewrites `@expr.field`, `@expr(args)`,
// `@expr[idx]` and `@(expr)` into the explicit `@{expr}` interpolation form.
fn rewrite_complex_template_at_expressions(line string) string {
	mut b := strings.new_builder(line.len + 8)
	mut i := 0
	for i < line.len {
		if line[i] != `@` {
			b.write_u8(line[i])
			i++
			continue
		}
		if i > 0 && line[i - 1] == `\\` {
			b.write_u8(`@`)
			i++
			continue
		}
		if i + 1 >= line.len {
			b.write_u8(`@`)
			i++
			continue
		}
		next := line[i + 1]
		if next == `@` {
			b.write_string('@@')
			i += 2
			continue
		}
		if next == `{` {
			b.write_u8(`@`)
			i++
			continue
		}
		if next == `(` {
			expr_end := find_tmpl_balanced_end(line, i + 1, `(`, `)`)
			if expr_end != -1 && expr_end > i + 2 {
				b.write_string('@{')
				b.write_string(line[i + 2..expr_end - 1])
				b.write_u8(`}`)
				i = expr_end
				continue
			}
			b.write_u8(`@`)
			i++
			continue
		}
		expr_end := find_tmpl_complex_at_expr_end(line, i + 1)
		if expr_end != -1 {
			b.write_string('@{')
			b.write_string(line[i + 1..expr_end])
			b.write_u8(`}`)
			i = expr_end
			continue
		}
		b.write_u8(`@`)
		i++
	}
	return b.str()
}

fn escape_bare_tmpl_dollar_interpolations(line string) string {
	mut sb := strings.new_builder(line.len)
	mut i := 0
	for i < line.len {
		if i + 1 < line.len && ((line[i] == `@` && line[i + 1] == `{`)
			|| (line[i] == `$` && line[i + 1] == `{`)) {
			expr_end := find_tmpl_balanced_end(line, i + 1, `{`, `}`)
			if expr_end != -1 {
				sb.write_string(line[i..expr_end])
				i = expr_end
				continue
			}
		}
		if line[i] == `$` && i + 1 < line.len && is_tmpl_ident_start(line[i + 1]) {
			sb.write_string(tmpl_literal_dollar_marker)
			i++
			continue
		}
		sb.write_u8(line[i])
		i++
	}
	return sb.str()
}

// tmpl_escape_control_byte returns the V string escape for a control byte that has no
// shorter named escape.
fn tmpl_escape_control_byte(ch u8) string {
	return '\\x' + ch.hex()
}

// write_tmpl_escaped_literal_byte writes one literal byte as V string literal content.
// All control bytes are escaped so a template byte can never corrupt generated V source.
fn write_tmpl_escaped_literal_byte(mut sb strings.Builder, ch u8, escape_dollar bool) {
	match ch {
		`\\` {
			sb.write_string('\\\\')
		}
		`'` {
			sb.write_string("\\'")
		}
		`$` {
			if escape_dollar {
				sb.write_string(r'\$')
			} else {
				sb.write_u8(ch)
			}
		}
		`\n` {
			sb.write_string(r'\n')
		}
		`\r` {
			sb.write_string(r'\r')
		}
		`\t` {
			sb.write_string(r'\t')
		}
		else {
			if ch < 0x20 || ch == 0x7f {
				sb.write_string(tmpl_escape_control_byte(ch))
			} else {
				sb.write_u8(ch)
			}
		}
	}
}

// escape_tmpl_literal_text escapes literal template text for a single-quoted V string.
fn escape_tmpl_literal_text(text string, escape_dollar bool) string {
	mut sb := strings.new_builder(text.len + 8)
	for ch in text.bytes() {
		write_tmpl_escaped_literal_byte(mut sb, ch, escape_dollar)
	}
	return sb.str()
}

// escape_tmpl_comment_line prepares an HTML-comment template line for literal emission into a
// generated V string literal. `@`-interpolations are not expanded (a comment is text), but a
// bare `$name` would still be a V interpolation, so it is marked literal before the line is
// escaped. The literal-dollar marker is finalized to `\$` after the backslash escaping so its
// backslash is not doubled. `$html` comments are fully literal; `$tmpl`/`$veb.html` keep the
// legacy behavior.
fn escape_tmpl_comment_line(line string, mode TmplMode) string {
	if mode == .html {
		// Comments are literal: no interpolation and no `$$` escape. Escaping every dollar
		// keeps `<!-- ${name} -->` from resolving a variable in the generated V string.
		return escape_tmpl_literal_text(line, true)
	}
	marked := escape_bare_tmpl_dollar_interpolations(line)
	return escape_tmpl_literal_text(marked, false).replace(tmpl_literal_dollar_marker, r'\$')
}

// escape_tmpl_css_line prepares one line inside <style> for the generated V string literal.
fn escape_tmpl_css_line(line string) string {
	transformed := line.replace(r'.$', r'.@')
	return escape_tmpl_literal_text(transformed, true)
}

// tmpl_interp_format_split splits an `@{expr:fmt}` interpolation body at its
// top-level format-specifier `:` (a `:` outside quotes and any `()[]{}` nesting),
// returning `(expr, fmt)`. Returns none when there is no format specifier.
fn tmpl_interp_format_split(content string) ?(string, string) {
	mut depth := 0
	mut in_sq := false
	mut in_dq := false
	mut i := 0
	for i < content.len {
		ch := content[i]
		if ch == `\\` {
			i += 2
			continue
		}
		if in_sq {
			if ch == `'` {
				in_sq = false
			}
			i++
			continue
		}
		if in_dq {
			if ch == `"` {
				in_dq = false
			}
			i++
			continue
		}
		match ch {
			`'` {
				in_sq = true
			}
			`"` {
				in_dq = true
			}
			`(`, `[`, `{` {
				depth++
			}
			`)`, `]`, `}` {
				depth--
			}
			`:` {
				if depth == 0 {
					return content[..i], content[i + 1..]
				}
			}
			else {}
		}
		i++
	}
	return none
}

// tmpl_format_is_string_safe reports whether a `${expr:fmt}` format specifier can be
// applied to `veb.filter_html`'s string result. Width/precision/flags and the string
// specifier `s` are safe; a numeric/float/char specifier implies a non-string value
// (which v1 does not escape), so those are left unescaped and unwrapped instead.
fn tmpl_format_is_string_safe(fmt string) bool {
	for c in fmt {
		if c in [`b`, `c`, `d`, `o`, `x`, `X`, `e`, `E`, `f`, `F`, `g`, `G`, `p`] {
			return false
		}
	}
	return true
}

// tmpl_write_escaped_interpolation emits an escaped `${...}` interpolation in the generated
// V code, routing the value through `helper` (`veb.filter_html` or `<alias>.filter`). A format specifier is
// preserved: it stays outside the helper call for string-safe formats
// (`helper(expr):fmt`), and numeric/typed formats are emitted unescaped to match v1,
// which only filters string interpolations.
fn tmpl_write_escaped_interpolation(mut sb strings.Builder, content string, helper string) {
	if expr, fmt := tmpl_interp_format_split(content) {
		if tmpl_format_is_string_safe(fmt) {
			sb.write_string('\${${helper}(')
			sb.write_string(expr)
			sb.write_string('):')
			sb.write_string(fmt)
			sb.write_u8(`}`)
		} else {
			sb.write_string('\${')
			sb.write_string(content)
			sb.write_u8(`}`)
		}
		return
	}
	sb.write_string('\${${helper}(')
	sb.write_string(content)
	sb.write_string(')}')
}

// tmpl_line_content transforms one template line into the CONTENT of a single
// `<bname>_parts << '<content>'` write (escaping quotes/backslashes and turning `@{expr}`
// / `@ident` into `${expr}` interpolation). It does not include the wrapper. In
// `.veb` mode only `@`-interpolations are routed through `helper`; in `.html` mode
// `@{expr}` is routed through `helper` and `${...}`/`$` are literal text. `.text` mode
// leaves both raw.
fn tmpl_line_content(line string, mode TmplMode, helper string) string {
	mut spans := []TemplateInterpolationSpan{}
	return tmpl_line_content_with_spans(line, mode, helper, 0, false, mut spans)
}

// tmpl_html_line_content_with_spans renders `$html` template text and records the span
// of each generated interpolation in `spans`.
fn tmpl_html_line_content_with_spans(line string, helper string, base_offset int, mut spans []TemplateInterpolationSpan) string {
	return tmpl_line_content_with_spans(line, .html, helper, base_offset, true, mut spans)
}

fn tmpl_line_content_with_spans(line string, mode TmplMode, helper string, base_offset int, collect_spans bool, mut spans []TemplateInterpolationSpan) string {
	mut rewritten_line := line
	if mode != .html {
		// `$html` has no veb `@expr(...)` interpolation syntax: leave `@` text as
		// written. `@include(...)` calls are expanded before line content rendering.
		rewritten_line = rewrite_complex_template_at_expressions(rewritten_line)
		rewritten_line = escape_bare_tmpl_dollar_interpolations(rewritten_line)
	}
	mut sb := strings.new_builder(rewritten_line.len + 16)
	mut i := 0
	for i < rewritten_line.len {
		ch := rewritten_line[i]
		if ch in [`$`, `@`] && i + 1 < rewritten_line.len && rewritten_line[i + 1] == `{` {
			// Interpolation bodies are V expressions. Preserve their strings and escapes
			// before escaping the surrounding literal template text.
			expr_end := find_tmpl_balanced_end(rewritten_line, i + 1, `{`, `}`)
			if expr_end != -1 {
				if mode == .html {
					if ch == `@` {
						generated_start := sb.len
						tmpl_write_escaped_interpolation(mut sb, rewritten_line[i + 2..expr_end - 1],
							helper)
						generated_end := sb.len
						if collect_spans {
							mut template_start := i + 2
							mut template_end := expr_end - 1
							for template_start < template_end
								&& rewritten_line[template_start].is_space() {
								template_start++
							}
							for template_end > template_start
								&& rewritten_line[template_end - 1].is_space() {
								template_end--
							}
							if template_start < template_end {
								spans << TemplateInterpolationSpan{
									generated_start: generated_start
									generated_end:   generated_end
									template_start:  base_offset + template_start
									template_end:    base_offset + template_end
								}
							}
						}
						i = expr_end
						continue
					}
					// `${...}` is literal text in `$html`; the `$` branch below escapes it.
				} else {
					escaped := if mode == .veb { ch == `@` } else { false }
					if escaped {
						tmpl_write_escaped_interpolation(mut sb, rewritten_line[i + 2..expr_end - 1],
							helper)
					} else {
						sb.write_u8(`$`)
						sb.write_string(rewritten_line[i + 1..expr_end])
					}
					i = expr_end
					continue
				}
			}
		}
		match ch {
			`\\` {
				sb.write_string('\\\\')
				i++
				continue
			}
			`'` {
				sb.write_string("\\'")
				i++
				continue
			}
			`@` {
				if i + 1 < rewritten_line.len && rewritten_line[i + 1] == `@` {
					sb.write_u8(`@`)
					i += 2
					continue
				}
				if i + 1 < rewritten_line.len {
					next := rewritten_line[i + 1]
					if next == `{` {
						if mode == .html {
							sb.write_u8(`@`)
							i++
							continue
						}
						sb.write_u8(`$`)
						i++
						continue
					}
					if is_tmpl_ident_start(next) {
						mut end := i + 2
						for end < rewritten_line.len && is_tmpl_ident_part(rewritten_line[end]) {
							end++
						}
						if mode == .html {
							// Bare `@name` is veb shorthand, not `$html` syntax.
							sb.write_u8(`@`)
							i++
							continue
						}
						if mode != .text {
							// A bare `@ident` has no format specifier (it stops at the
							// first non-identifier char), so wrap it directly.
							sb.write_string('\${${helper}(')
							sb.write_string(rewritten_line[i + 1..end])
							sb.write_string(')}')
						} else {
							sb.write_string('\${')
							sb.write_string(rewritten_line[i + 1..end])
							sb.write_u8(`}`)
						}
						i = end
						continue
					}
				}
				sb.write_u8(`@`)
				i++
				continue
			}
			`$` {
				if mode == .html {
					// `$` is always literal in `$html`; escape it for the generated V string.
					sb.write_string(r'\$')
					i++
					continue
				}
				if i + 1 < rewritten_line.len && rewritten_line[i + 1] == `$` {
					// Legacy `$tmpl`/`$veb.html` behavior.
					sb.write_string(r'\@')
					i += 2
					continue
				}
			}
			else {
				if ch < 0x20 || ch == 0x7f {
					match ch {
						`\n` {
							sb.write_string(r'\n')
						}
						`\r` {
							sb.write_string(r'\r')
						}
						`\t` {
							sb.write_string(r'\t')
						}
						else {
							sb.write_string(tmpl_escape_control_byte(ch))
						}
					}
					i++
					continue
				}
			}
		}
		sb.write_u8(ch)
		i++
	}
	mut rline := sb.str()
	rline = normalize_keyword_template_interpolations(rline)
	// A bare literal `$` in the template becomes `\$` inside the generated string
	// literal so it is not treated as interpolation.
	rline = rline.replace(tmpl_literal_dollar_marker, r'\$')
	return rline
}

fn normalize_keyword_template_interpolations(line string) string {
	mut sb := strings.new_builder(line.len)
	mut i := 0
	for i < line.len {
		ch := line[i]
		if ch == `$` && i > 0 && line[i - 1] == `\\` {
			sb.write_u8(ch)
			i++
			continue
		}
		if ch == `$` && i + 1 < line.len && (line[i + 1].is_letter() || line[i + 1] == `_`) {
			mut j := i + 1
			for j < line.len && (line[j].is_letter() || line[j].is_digit() || line[j] == `_`) {
				j++
			}
			name := line[i + 1..j]
			if tmpl_name_is_keyword(name) {
				sb.write_string('\${@${name}}')
				i = j
				continue
			}
		}
		sb.write_u8(ch)
		i++
	}
	return sb.str()
}

fn tmpl_name_is_keyword(name string) bool {
	return name in ['if', 'else', 'for', 'in', 'match', 'fn', 'return', 'mut', 'or', 'is', 'as',
		'type', 'struct', 'enum', 'interface', 'module', 'import', 'pub', 'const', 'true', 'false',
		'none', 'go', 'spawn', 'defer', 'unsafe', 'assert', 'break', 'continue', 'map', 'chan',
		'select', 'lock', 'rlock', 'shared', 'atomic', 'asm', 'goto', 'union']
}

struct TmplControlLine {
	header              string
	inline_body         string
	inline_body_pos     int // offset of `inline_body` in the original line, -1 when absent
	prefix              string
	has_inline_body     bool
	opens_brace_block   bool
	closes_inline_block bool
}

struct TemplateControlSourceMap {
	generated        string
	inline_plain     string
	inline_mode      string
	column_delta     int
	directive_offset int
	inline_body_pos  int
	has_inline_body  bool
}

fn tmpl_trimmed_tail(line string, start int) (string, int) {
	raw := line[start..]
	trimmed := raw.trim_space()
	if trimmed.len == 0 {
		return '', line.len
	}
	lead := raw.index(trimmed) or { 0 }
	return trimmed, start + lead
}

fn parse_tmpl_control_line(line string, directive string) TmplControlLine {
	pos := tmpl_directive_pos(line, directive, []) or { return TmplControlLine{ inline_body_pos: -1 } }
	remainder, remainder_pos := tmpl_trimmed_tail(line, pos + directive.len)
	if remainder.len == 0 {
		return TmplControlLine{
			prefix:          line[..pos]
			inline_body_pos: -1
		}
	}
	if remainder.ends_with('{') {
		return TmplControlLine{
			header:            remainder[..remainder.len - 1].trim_space()
			prefix:            line[..pos]
			inline_body_pos:   -1
			opens_brace_block: true
		}
	}
	if !remainder.ends_with('}') {
		return TmplControlLine{
			header:          remainder
			prefix:          line[..pos]
			inline_body_pos: -1
		}
	}
	close_pos := remainder.last_index('}') or {
		return TmplControlLine{
			header:          remainder
			prefix:          line[..pos]
			inline_body_pos: -1
		}
	}
	open_pos := remainder.index('{') or {
		return TmplControlLine{
			header:          remainder
			prefix:          line[..pos]
			inline_body_pos: -1
		}
	}
	body_raw := remainder[open_pos + 1..close_pos]
	inline_body := body_raw.trim_space()
	body_lead := if inline_body.len > 0 { body_raw.index(inline_body) or { 0 } } else { 0 }
	return TmplControlLine{
		header:              remainder[..open_pos].trim_space()
		inline_body:         inline_body
		inline_body_pos:     remainder_pos + open_pos + 1 + body_lead
		prefix:              line[..pos]
		has_inline_body:     open_pos + 1 < close_pos
		opens_brace_block:   true
		closes_inline_block: true
	}
}

fn parse_tmpl_else_line(line string) TmplControlLine {
	pos := tmpl_directive_pos(line, '@else', []) or { return TmplControlLine{ inline_body_pos: -1 } }
	remainder, remainder_pos := tmpl_trimmed_tail(line, pos + '@else'.len)
	if remainder.len == 0 {
		return TmplControlLine{
			header:          'else'
			prefix:          line[..pos]
			inline_body_pos: -1
		}
	}
	if remainder.ends_with('{') {
		suffix := remainder[..remainder.len - 1].trim_space()
		return TmplControlLine{
			header:            if suffix.len == 0 { 'else' } else { 'else ${suffix}' }
			prefix:            line[..pos]
			inline_body_pos:   -1
			opens_brace_block: true
		}
	}
	if !remainder.ends_with('}') {
		return TmplControlLine{
			header:          if remainder.len == 0 { 'else' } else { 'else ${remainder}' }
			prefix:          line[..pos]
			inline_body_pos: -1
		}
	}
	close_pos := remainder.last_index('}') or {
		return TmplControlLine{
			header:          if remainder.len == 0 { 'else' } else { 'else ${remainder}' }
			prefix:          line[..pos]
			inline_body_pos: -1
		}
	}
	open_pos := remainder.index('{') or {
		return TmplControlLine{
			header:          if remainder.len == 0 { 'else' } else { 'else ${remainder}' }
			prefix:          line[..pos]
			inline_body_pos: -1
		}
	}
	suffix := remainder[..open_pos].trim_space()
	body_raw := remainder[open_pos + 1..close_pos]
	inline_body := body_raw.trim_space()
	body_lead := if inline_body.len > 0 { body_raw.index(inline_body) or { 0 } } else { 0 }
	return TmplControlLine{
		header:              if suffix.len == 0 { 'else' } else { 'else ${suffix}' }
		inline_body:         inline_body
		inline_body_pos:     remainder_pos + open_pos + 1 + body_lead
		prefix:              line[..pos]
		has_inline_body:     open_pos + 1 < close_pos
		opens_brace_block:   true
		closes_inline_block: true
	}
}

fn template_control_source_map(line string, mode TmplMode, helper string) ?TemplateControlSourceMap {
	if pos := line.index('@if ') {
		control := parse_tmpl_control_line(line, '@if')
		inline_source := control.prefix + control.inline_body
		return TemplateControlSourceMap{
			generated:        'if ${control.header} {'
			inline_plain:     if control.has_inline_body {
				tmpl_line_content(inline_source, .text, '')
			} else {
				''
			}
			inline_mode:      if control.has_inline_body {
				tmpl_line_content(inline_source, mode, helper)
			} else {
				''
			}
			column_delta:     pos + 1
			directive_offset: pos
			inline_body_pos:  control.inline_body_pos
			has_inline_body:  control.has_inline_body
		}
	}
	if pos := tmpl_directive_pos(line, '@for', []) {
		control := parse_tmpl_control_line(line, '@for')
		inline_source := control.prefix + control.inline_body
		return TemplateControlSourceMap{
			generated:        'for ${control.header} {'
			inline_plain:     if control.has_inline_body {
				tmpl_line_content(inline_source, .text, '')
			} else {
				''
			}
			inline_mode:      if control.has_inline_body {
				tmpl_line_content(inline_source, mode, helper)
			} else {
				''
			}
			column_delta:     pos + 1
			directive_offset: pos
			inline_body_pos:  control.inline_body_pos
			has_inline_body:  control.has_inline_body
		}
	}
	if pos := tmpl_directive_pos(line, '@else', []) {
		control := parse_tmpl_else_line(line)
		inline_source := control.prefix + control.inline_body
		return TemplateControlSourceMap{
			generated:        '} ${control.header} {'
			inline_plain:     if control.has_inline_body {
				tmpl_line_content(inline_source, .text, '')
			} else {
				''
			}
			inline_mode:      if control.has_inline_body {
				tmpl_line_content(inline_source, mode, helper)
			} else {
				''
			}
			column_delta:     pos - 1
			directive_offset: pos
			inline_body_pos:  control.inline_body_pos
			has_inline_body:  control.has_inline_body
		}
	}
	return none
}

enum TmplBraceBlockKind {
	control
	div
	span
}

struct TemplateSourceLine {
	text string
	path string
	line int
mut:
	state TmplState
}

// TemplateInterpolationSpan maps a generated V interpolation in a rendered template line
// back to the expression range in the template source line.
struct TemplateInterpolationSpan {
	generated_start int
	generated_end   int
	template_start  int
	template_end    int
}

struct TemplateLineMapping {
	is_control                bool
	control_column_delta      int
	interpolation_skip_offset int
	spans                     []TemplateInterpolationSpan
	span_generated_offset     int
	template_offset           int
	use_explicit_spans        bool
}

// TemplateRequest records a typed template needed by a parsed file. Requests are merged
// across parallel workers and emitted once per unique (real template path, mode) after
// parsing, before the checker runs.
struct TemplateRequest {
	path    string
	mode    TmplMode
	fn_name string
}

struct TemplateDiagnostic {
	path    string
	line    int
	start   int
	end     int
	message string
}

struct RegisteredTemplateSource {
	file  &token.File
	lines []string
	id    int
}

// nearest_templates_root walks up from `start_dir` to the closest ancestor directory named
// `templates` (inclusive), or returns none. veb keeps shared partials at that root, so a nested
// template can `@include` them by bare name (`templates/pages/x.html` → `templates/header.html`).
fn nearest_templates_root(start_dir string) ?string {
	mut d := start_dir
	for d.len > 0 {
		if os.base(d) == 'templates' {
			return d
		}
		parent := os.dir(d)
		if parent == d {
			break
		}
		d = parent
	}
	return none
}

// process_tmpl_includes recursively resolves `@include 'file'` directives into
// the list of lines they expand to. `dir` is the directory of the including file.
// A referenced partial that cannot be opened records a diagnostic instead of being
// silently dropped, so a missing/misspelled include fails the compile rather than
// rendering a page without its required partials.
fn (mut p Parser) process_tmpl_includes(source_line TemplateSourceLine, mut seen map[string]bool) []TemplateSourceLine {
	dir := os.dir(source_line.path)
	line := source_line.text
	include_pos := line.index('@include ') or { return [] }
	mut quote_pos := include_pos + '@include '.len
	for quote_pos < line.len && line[quote_pos].is_space() {
		quote_pos++
	}
	if quote_pos >= line.len || (line[quote_pos] != `'` && line[quote_pos] != `"`) {
		p.pending_template_diagnostics << TemplateDiagnostic{
			path:    source_line.path
			line:    source_line.line
			start:   quote_pos
			end:     line.len
			message: 'path for @include must be quoted with \' or "'
		}
		return []
	}
	quote := line[quote_pos]
	mut end_pos := quote_pos + 1
	for end_pos < line.len && line[end_pos] != quote {
		end_pos++
	}
	if end_pos >= line.len {
		p.pending_template_diagnostics << TemplateDiagnostic{
			path:    source_line.path
			line:    source_line.line
			start:   quote_pos
			end:     line.len
			message: 'path for @include must be quoted with \' or "'
		}
		return []
	}
	mut file_name := line[quote_pos + 1..end_pos]
	mut file_ext := os.file_ext(file_name)
	if file_ext == '' {
		file_ext = '.html'
	}
	file_name = file_name.trim_string_right(file_ext)
	mut file_path := os.join_path_single(dir, '${file_name}${file_ext}')
	if os.exists(file_path) {
		file_path = os.real_path(file_path)
	} else if root := nearest_templates_root(dir) {
		// v1 fallback: a nested template (`templates/pages/index.html`) that `@include`s a shared
		// partial by bare name resolves it against the containing `templates/` root
		// (`templates/header.html`), not only the including file's own directory.
		root_path := os.join_path_single(root, '${file_name}${file_ext}')
		if os.exists(root_path) {
			file_path = os.real_path(root_path)
		}
	}
	if file_path in seen {
		// The file is on the current include stack: a circular include. Report it and
		// stop expanding, rather than silently dropping the include line. (A partial
		// already fully expanded and popped is NOT in `seen`, so the same partial may
		// legitimately be included more than once.)
		p.pending_template_diagnostics << TemplateDiagnostic{
			path:    source_line.path
			line:    source_line.line
			start:   include_pos
			end:     quote_pos
			message: 'A recursive call is being made on template ${file_name}'
		}
		return []
	}
	content := os.read_lines(file_path) or {
		p.pending_template_diagnostics << TemplateDiagnostic{
			path:    source_line.path
			line:    source_line.line
			start:   quote_pos
			end:     end_pos + 1
			message: 'veb template include `${file_name}${file_ext}` could not be opened (${file_path})'
		}
		return []
	}
	p.add_node(flat.veb_template_input_node(file_path))
	// Mark this file as on the current recursion stack while its own includes are
	// resolved, then pop it so a later sibling include of the same file still expands.
	seen[file_path] = true
	mut out := []TemplateSourceLine{}
	for line_index, l in content {
		if l.contains('@include ') {
			out << p.process_tmpl_includes(TemplateSourceLine{
				text: l
				path: file_path
				line: line_index + 1
			}, mut seen)
		} else {
			out << TemplateSourceLine{
				text: l
				path: file_path
				line: line_index + 1
			}
		}
	}
	seen.delete(file_path)
	return out
}

fn (p &Parser) veb_context_name() string {
	return if p.cur_veb_ctx_name.len > 0 { p.cur_veb_ctx_name } else { 'ctx' }
}

// expand_veb_tr_shorthand rewrites veb's translation shorthand on an HTML template text
// line, mirroring v1: `%key` becomes an interpolation of `veb.tr(ctx.lang.str(), "key")`
// and `%raw key` an interpolation of `veb.raw(veb.tr(ctx.lang.str(), "key"))`. A `%` not
// followed by a valid key (letters/`_`) is left untouched. The result uses the template's
// own `@{...}` interpolation syntax so tmpl_line_content renders it like any other value
// (a non-raw key is HTML-escaped; `veb.raw` yields RawHtml, emitted verbatim).
fn expand_veb_tr_shorthand(line string, ctx_name string) string {
	mut out := line
	mut search_start := 0
	for {
		pos := out.index_after('%', search_start) or { break }
		is_raw := pos + 4 < out.len && out[pos..pos + 5] == '%raw '
		if is_raw {
			mut end := pos + 5
			for end < out.len && (out[end].is_letter() || out[end] == `_`) {
				end++
			}
			key := out[pos + 5..end]
			if key.len > 0 {
				// Splice only the `%raw key` marker that was just scanned (range pos..end)
				// rather than `replace`-ing every occurrence of it on the line: a global
				// replace would also rewrite a longer key that has this one as a prefix
				// (`%raw title` inside `%raw title_long`) before it is scanned as its own
				// key. Advance past the inserted interpolation so scanning resumes after it.
				replacement := '@{veb.raw(veb.tr(${ctx_name}.lang.str(), "${key}"))}'
				out = out[..pos] + replacement + out[end..]
				search_start = pos + replacement.len
			} else {
				search_start = pos + 1
			}
		} else if pos + 1 < out.len && out[pos + 1].is_letter() {
			mut end := pos + 1
			for end < out.len && (out[end].is_letter() || out[end] == `_`) {
				end++
			}
			key := out[pos + 1..end]
			// Splice only the `%key` marker just scanned (range pos..end), not every
			// occurrence on the line: a global replace of `%title` would also corrupt a
			// later `%title_long` (a key with `title` as its prefix), turning it into the
			// `title` interpolation followed by a stray `_long` before it can be scanned.
			replacement := '@{veb.tr(${ctx_name}.lang.str(), "${key}")}'
			out = out[..pos] + replacement + out[end..]
			search_start = pos + replacement.len
		} else {
			search_start = pos + 1
		}
	}
	return out
}

// TemplateOutput describes how a compiled template body emits its static text.
// `parts` collects string chunks and joins them; a future `writer` mode can instead
// write each chunk to an `io.Writer`, which is why the shape lives behind one struct.
struct TemplateOutput {
	str_start string
	str_end   string
	init      string
	finish    string
}

// parts_template_output is the current output shape: collect chunks in `<bname>_parts`,
// then bind `bname` to their join.
fn parts_template_output(bname string) TemplateOutput {
	parts_name := '${bname}_parts'
	return TemplateOutput{
		str_start: "\t${parts_name} << '"
		str_end:   "'\n"
		init:      'mut ${parts_name} := []string{}'
		finish:    "${bname} := ${parts_name}.join('')"
	}
}

// compile_template_file compiles the template at `template_file` into V source
// that collects the rendered pieces in `<bname>_parts` and then declares
// `bname := <bname>_parts.join('')`.
// After the returned source runs, `bname` holds the rendered output. `mode` selects the
// escaping rule and `helper` is the function that escapes a value (`veb.filter_html` or
// `<alias>.filter`).
fn (mut p Parser) compile_template_file(template_file string, bname string, mode TmplMode, helper string, header TemplateHeader, preloaded_lines []string) (string, []TemplateSourceLine) {
	if mode == .html {
		return p.compile_html_template_file(template_file, bname, mode, helper, header,
			preloaded_lines)
	}
	// Legacy `$tmpl`/`$veb.html` compilation starts with a clean diagnostic set.
	p.pending_template_diagnostics.clear()
	raw_lines := if preloaded_lines.len > 0 {
		preloaded_lines
	} else {
		os.read_lines(template_file) or {
			p.record_diagnostic('reading from template ${template_file} failed', p.tok_pos)
			return "mut ${bname} := ''\n", []TemplateSourceLine{}
		}
	}
	root_path := os.real_path(template_file)
	p.add_node(flat.veb_template_input_node(root_path))
	mut lines := []TemplateSourceLine{cap: raw_lines.len}
	for line_index, line in raw_lines {
		lines << TemplateSourceLine{
			text: line
			path: root_path
			line: line_index + 1
		}
	}
	output := parts_template_output(bname)
	tmpl_str_start := output.str_start
	tmpl_str_end := output.str_end
	mut source := strings.new_builder(1024)
	source.writeln(output.init)
	source.write_string(tmpl_str_start)

	mut state := TmplState.simple
	if os.file_ext(template_file).to_lower_ascii() == '.html' {
		state = .html
	}
	mut in_html_comment := false
	mut brace_block_kinds := []TmplBraceBlockKind{}
	mut seen_includes := map[string]bool{}
	seen_includes[root_path] = true
	for i := 0; i < lines.len; i++ {
		mut line := lines[i].text
		mut trimmed_line := line.trim_space()
		if state != .simple {
			state.update(line)
		}
		lines[i].state = state
		// HTML comments: emit literally, no @-interpolation.
		if state == .html {
			if in_html_comment {
				if line.contains('-->') {
					in_html_comment = false
				}
				source.writeln(escape_tmpl_comment_line(line, mode))
				continue
			}
			if line.contains('<!--') {
				if !line.contains('-->') {
					in_html_comment = true
				}
				source.writeln(escape_tmpl_comment_line(line, mode))
				continue
			}
		}
		if line.contains('@include ') {
			resolved := p.process_tmpl_includes(lines[i], mut seen_includes)
			lines.delete(i)
			for resolved_line in resolved.reverse() {
				lines.insert(i, resolved_line)
			}
			i--
			continue
		}
		// Keep an invalid keyword interpolation parseable here. The template parser
		// reports both compatibility diagnostics after registering the template's
		// real source file, avoiding an unbounded recovery loop in the generated V.
		if state != .css && trimmed_line.starts_with('@import ') {
			literal_line := line.replace_once('@import', '@@import')
			source.writeln(tmpl_line_content(literal_line, mode, helper))
			continue
		}
		if trimmed_line == '}' && brace_block_kinds.len > 0 && brace_block_kinds.last() == .control {
			source.writeln(tmpl_str_end)
			source.writeln('}')
			source.write_string(tmpl_str_start)
			brace_block_kinds.delete_last()
			continue
		}
		if line.contains('@if ') {
			control := parse_tmpl_control_line(line, '@if')
			source.writeln(tmpl_str_end)
			source.writeln('if ${control.header} {')
			source.write_string(tmpl_str_start)
			if control.has_inline_body {
				source.writeln(tmpl_line_content(control.prefix + control.inline_body, mode, helper))
			}
			if control.closes_inline_block {
				source.writeln(tmpl_str_end)
				source.writeln('}')
				source.write_string(tmpl_str_start)
			} else if control.opens_brace_block {
				brace_block_kinds << .control
			}
			continue
		}
		if has_tmpl_directive(line, '@end', ['if', 'for']) {
			source.writeln(tmpl_str_end)
			source.writeln('}')
			source.write_string(tmpl_str_start)
			if brace_block_kinds.len > 0 && brace_block_kinds.last() == .control {
				brace_block_kinds.delete_last()
			}
			continue
		}
		if has_tmpl_directive(line, '@else', []) {
			control := parse_tmpl_else_line(line)
			source.writeln(tmpl_str_end)
			source.writeln('} ${control.header} {')
			source.write_string(tmpl_str_start)
			if control.has_inline_body {
				source.writeln(tmpl_line_content(control.prefix + control.inline_body, mode, helper))
			}
			if control.closes_inline_block {
				source.writeln(tmpl_str_end)
				source.writeln('}')
				source.write_string(tmpl_str_start)
				if brace_block_kinds.len > 0 && brace_block_kinds.last() == .control {
					brace_block_kinds.delete_last()
				}
			}
			continue
		}
		if has_tmpl_directive(line, '@for', []) {
			control := parse_tmpl_control_line(line, '@for')
			source.writeln(tmpl_str_end)
			source.writeln('for ${control.header} {')
			source.write_string(tmpl_str_start)
			if control.has_inline_body {
				source.writeln(tmpl_line_content(control.prefix + control.inline_body, mode, helper))
			}
			if control.closes_inline_block {
				source.writeln(tmpl_str_end)
				source.writeln('}')
				source.write_string(tmpl_str_start)
			} else if control.opens_brace_block {
				brace_block_kinds << .control
			}
			continue
		}
		if state == .simple {
			source.writeln(tmpl_line_content(line, mode, helper))
			continue
		}
		if state != .simple {
			if line.contains('@js ') {
				pos := line.index('@js') or { continue }
				source.write_string('<script src="')
				source.write_string(line[pos + 5..line.len - 1])
				source.writeln('"></script>')
				continue
			}
			if line.contains('@css ') {
				pos := line.index('@css') or { continue }
				source.write_string('<link href="')
				source.write_string(line[pos + 6..line.len - 1])
				source.writeln('" rel="stylesheet" type="text/css">')
				continue
			}
		}
		match state {
			.html {
				// `.class {`, `#id {` and `span.class {` are veb's tag sugar.
				line_t := line.trim_space()
				if line_t.starts_with('span.') && line.ends_with('{') {
					class := line.find_between('span.', '{').trim_space()
					source.writeln('<span class="${class}">')
					brace_block_kinds << .span
					continue
				} else if line_t.starts_with('.') && line.ends_with('{') {
					class := line.find_between('.', '{').trim_space()
					source.writeln('<div class="${class}">')
					brace_block_kinds << .div
					continue
				} else if line_t.starts_with('#') && line.ends_with('{') {
					class := line.find_between('#', '{').trim_space()
					source.writeln('<div id="${class}">')
					brace_block_kinds << .div
					continue
				} else if line_t == '}' {
					if brace_block_kinds.len > 0 && brace_block_kinds.last() == .span {
						source.writeln('</span>')
						brace_block_kinds.delete_last()
					} else {
						source.writeln('</div>')
						if brace_block_kinds.len > 0 && brace_block_kinds.last() == .div {
							brace_block_kinds.delete_last()
						}
					}
					continue
				}
			}
			.js {
				source.writeln(tmpl_line_content(line, mode, helper))
				continue
			}
			.css {
				source.writeln(escape_tmpl_css_line(line))
				continue
			}
			else {}
		}
		// Only HTML text lines reach here (simple/js/css states are emitted and continue
		// above). `%key` / `%raw key` is veb's translation shorthand.
		line_to_render := expand_veb_tr_shorthand(line, p.veb_context_name())
		source.writeln(tmpl_line_content(line_to_render, mode, helper))
	}
	source.writeln(tmpl_str_end)
	source.writeln(output.finish)
	if 'gcboehm' !in p.prefs.user_defines && 'vgc' !in p.prefs.user_defines
		&& 'autofree' !in p.prefs.user_defines {
		// join copies the bytes. Free only the array storage since chunks can be borrowed.
		source.writeln('unsafe { (&array(&${bname}_parts)).free() }')
	}
	return source.str(), lines
}

// parse_template_expr consumes a `$tmpl('path')`, `$veb.html([...])` or `$html('path')`
// call (the leading `$` is already consumed) and returns a `.veb_template` placeholder
// node whose `value` is the resolved template file path and whose `typ` is 'tmpl',
// 'veb' (yields a veb.Result) or 'html' (yields a trusted Html).
fn (mut p Parser) parse_template_expr(mode TmplMode) flat.NodeId {
	call_start := int_max(0, p.span_start() - 1)
	mut helper := ''
	mut missing_import := false
	if mode == .veb {
		missing_import = p.check_imports && !p.imported_module_names['veb']
		if missing_import {
			p.record_diagnostic_span('`\$veb` cannot be used without importing veb',
				call_start, call_start + 4)
		}
	} else if mode == .html {
		helper = p.template_module_alias()
		if helper.len == 0 {
			missing_import = true
			if p.check_imports {
				p.record_diagnostic_span('`\$html` cannot be used without importing x.templating.html',
					call_start, call_start + 5)
			}
		} else {
			// The generated `<alias>.filter(...)` / `<alias>.raw(...)` nodes are parsed
			// into the separate `<veb-template>` file, so the checker's same-file scan
			// cannot see them. Record the qualifier the way a skipped comptime branch is
			// recorded, or the import is reported as unused.
			p.a.comptime_skipped_qualifiers[flat.comptime_skipped_decl_key(p.cur_file,
				helper)] = true
		}
	}
	if mode == .veb {
		p.next() // skip `veb`
		p.check(.dot)
		// Only `$veb.html(...)` lowers to a template. A mistyped or unrelated
		// selector such as `$veb.htm()` / `$veb.foo()` must not silently render
		// the handler template; fall back to the unknown-comptime handling
		// (consume to the statement end and yield an empty string literal).
		if p.tok != .name || p.lit != 'html' {
			for p.tok != .semicolon && p.tok != .eof {
				p.next()
			}
			return p.add_val_id(5, '')
		}
		p.next() // skip `html`
	} else {
		p.next() // skip `tmpl` or `html`
	}
	mut arg := ''
	// `$tmpl(...)` / `$veb.html(...)` / `$html(...)` are call expressions; the `(...)`
	// is what invokes the template. Without it there is no call to lower, so a bare
	// `$veb.html` (no parentheses) must NOT fall through and resolve its empty argument
	// to the valid no-arg handler-template lookup — that would render the handler
	// template for an invalid comptime expression instead of diagnosing it. Require the
	// call syntax and, when it is absent, fall back to the unknown-comptime handling
	// (consume to the statement end and yield an empty string literal), exactly like
	// `$veb.htm()` above.
	if p.tok != .lpar {
		for p.tok != .semicolon && p.tok != .eof {
			p.next()
		}
		return p.add_val_id(5, '')
	}
	p.next() // skip `(`
	mut had_arg := false
	mut arg_pos := token.Pos{}
	mut args_src := ''
	mut args_span_start := 0
	mut args_span_end := 0
	if p.tok != .rpar && p.tok != .eof && p.tok != .semicolon {
		// The path may be a compile-time expression (a `const`, a local binding
		// with a literal value, or a `+` concatenation of those), not just a raw
		// string token — e.g. `const p = 'x.html'; $tmpl(p)`. Parse and resolve it.
		had_arg = true
		arg_id := p.expr(.lowest)
		arg_pos = p.a.node(arg_id).pos
		arg = p.resolve_tmpl_path_arg(arg_id)
	}
	if p.tok == .comma {
		// Capture the remaining arguments verbatim. The typed-template call is re-parsed
		// as an ordinary V call, so trailing struct literals (`title: ...`) and V's
		// `@[params]` defaults are handled by the normal parser, not by `tmpl.v`.
		args_start := p.tok_pos + 1
		args_span_start = p.tok_pos
		mut depth := 0
		mut args_end := args_start
		for p.tok != .eof && p.tok != .semicolon {
			if p.tok == .lpar {
				depth++
			}
			if p.tok == .rpar {
				if depth == 0 {
					args_end = p.tok_pos
					break
				}
				depth--
			}
			p.next()
		}
		args_span_end = args_end
		if args_end > args_start {
			args_src = p.s.src[args_start..args_end]
		}
	}
	for p.tok != .rpar && p.tok != .eof && p.tok != .semicolon {
		p.next()
	}
	if p.tok == .rpar {
		p.next()
	}
	if p.in_generated_template {
		call := match mode {
			.veb { '\$veb.html' }
			.html { '\$html' }
			.text { '\$tmpl' }
		}
		message := if mode == .html {
			'`${call}` cannot be used inside a template body; use `@include` for typed partials'
		} else {
			'`${call}` cannot be used inside a template body; use `@include` or call it from the handler'
		}
		p.record_diagnostic(message, call_start)
		return p.add_val_id(5, '')
	}
	// An argument that is present but not a compile-time string (`$veb.html(runtime_path)`) is an
	// unsupported dynamic path. Its unresolved '' must NOT reuse the no-arg sentinel, which
	// resolve_veb_template_path treats as the handler-template lookup — that would silently render
	// the wrong file for a valid-looking explicit selection. Record an error rather than returning
	// a bare empty literal: in a plain string context (`x := $tmpl(runtime_path)`) no
	// `.veb_template` node remains, so nothing else would diagnose it and the code would compile
	// and render '' instead of reporting the unsupported dynamic path. The empty literal is still
	// returned so parsing can continue past the recorded error.
	if had_arg && arg.len == 0 {
		call := match mode {
			.veb { '\$veb.html' }
			.html { '\$html' }
			.text { '\$tmpl' }
		}
		p.record_diagnostic('${call}() template path must be a compile-time string (a string literal, `const`, or a `+` of those); dynamic paths are not supported', p.tok_pos)
		return p.add_val_id(5, '')
	}
	if missing_import {
		return p.add_val_id(5, '')
	}
	mut path := ''
	mut base_dir := ''
	if mode == .html {
		base_dir = os.dir(os.real_path(p.cur_file))
		path = resolve_html_template_path_in(base_dir, arg) or { '' }
	} else {
		path = p.resolve_veb_template_path(mode == .veb, arg)
	}
	if path.len == 0 || !os.is_file(path) {
		mut message := match mode {
			.veb { 'veb HTML template "${path}" not found' }
			.html { 'HTML template "${arg}" not found' }
			.text { 'template file "${arg}" not found' }
		}
		if mode == .html {
			ext := html_template_missing_extension(base_dir, arg)
			if ext.len > 0 {
				message += '; the path must include the file extension, did you mean "${arg}${ext}"?'
			}
		}
		if had_arg && arg_pos.end >= arg_pos.offset {
			p.record_diagnostic_span(message, arg_pos.offset, arg_pos.end)
		} else {
			p.record_diagnostic(message, call_start)
		}
		return p.add_val_id(5, '')
	}
	p.has_veb_template = true
	// Only `$html` has typed templates; `$tmpl`/`$veb.html` keep their legacy
	// untyped behavior and do not consume `@params`.
	if mode == .html {
		params := p.template_params_cached(path)
		if params.text.len == 0 && args_src.trim_space().len > 0 {
			if !p.report_misplaced_params_diagnostics(path) {
				message := '`\$html` template "${arg}" has no `@params`; extra arguments are not supported'
				if args_span_end > args_span_start {
					p.record_diagnostic_span(message, args_span_start, args_span_end)
				} else {
					p.record_diagnostic(message, p.tok_pos)
				}
			}
			return p.add_val_id(5, '')
		}
		if p.prefs.is_fmt {
			// vfmt keeps the directive and its argument list verbatim. Lowering to the
			// generated function call here would rewrite `$html('x', a)` into a call to
			// a compiler-private function that does not exist in the source.
			end := clamp_source_offset(p.prev_tok_end, p.s.src.len)
			source := p.s.src[call_start..end]
			id := p.a.add_node(flat.Node{
				kind:  .ident
				value: source
				typ:   flat.source_type_id('__v_formatter_raw')
				pos:   token.new_span(p.cur_file_id, call_start, end)
			})
			p.a.formatter_sources[int(id)] = source
			return id
		}
		// Every `$html` template is a function: without `@params` it is a zero-argument
		// function and cannot see the caller's locals.
		return p.parse_typed_template_call(path, args_src, args_span_start + 1, call_start)
	}
	typ := match mode {
		.veb { 'veb' }
		.html { 'html' }
		.text { 'tmpl' }
	}
	return p.add_node(flat.Node{
		kind:  .veb_template
		value: path
		typ:   flat.source_type_id(typ)
		pos:   p.span_to(call_start)
	})
}

// resolve_tmpl_path_arg resolves a `$tmpl(expr)` / `$veb.html(expr)` path argument
// to a compile-time string, mirroring v1's `resolve_tmpl_path_expr` for the forms the
// template tests rely on: string literals, `const`/local bindings whose value is a
// known compile-time string, parenthesised forms, and `+` concatenations of those.
// Returns '' when the argument is not a resolvable compile-time string.
fn (p &Parser) resolve_tmpl_path_arg(id flat.NodeId) string {
	if int(id) < 0 || int(id) >= p.a.nodes.len {
		return ''
	}
	node := p.a.nodes[int(id)]
	if node.kind == .infix && node.op == .plus && node.children_count == 2 {
		left := p.resolve_tmpl_path_arg(p.a.children[int(node.children_start)])
		right := p.resolve_tmpl_path_arg(p.a.children[int(node.children_start) + 1])
		if left.len == 0 || right.len == 0 {
			return ''
		}
		return left + right
	}
	// comptime_node_value handles string literals, parenthesised forms, and idents
	// bound to a `const` or local with a known compile-time value; it returns the
	// value in quoted comptime form, so unwrap it back to the raw path string.
	if value := p.comptime_node_value(id) {
		return comptime_cond_value(value)
	}
	return ''
}

// resolve_veb_template_path mirrors v1's lookup: an argument-less `$veb.html()`
// looks for the handler's template next to the source file and then under
// `templates/`; an explicit path (from `$tmpl(path)` or `$veb.html('x.html')`) is
// resolved relative to the source file, then `templates/`. Like v1, a handler name
// with underscores also maps to a nested subpath, so `controller_get_all_task`
// resolves `controller/get/all/task.html` in addition to the flat filename.
fn (p &Parser) resolve_veb_template_path(is_html bool, arg string) string {
	dir := os.dir(os.real_path(p.cur_file))
	vmod_dir := util.nearest_vmod_root(dir)
	if is_html && arg.len == 0 {
		fn_name := p.cur_fn.all_after_last('.')
		split_name := fn_name.split('_').join(os.path_separator)
		mut candidates := [
			os.join_path_single(dir, '${split_name}.html'),
			os.join_path_single(dir, '${fn_name}.html'),
			os.join_path(dir, 'templates', '${split_name}.html'),
			os.join_path(dir, 'templates', '${fn_name}.html'),
		]
		// A handler in a module subdirectory keeps its templates under the module
		// root's `templates/` (next to `v.mod`); include those before failing.
		if root := vmod_dir {
			if root != dir {
				candidates << os.join_path(root, 'templates', '${split_name}.html')
				candidates << os.join_path(root, 'templates', '${fn_name}.html')
			}
		}
		for c in candidates {
			if os.exists(c) {
				return c
			}
		}
		return candidates[0]
	}
	if os.is_abs_path(arg) {
		return arg
	}
	direct := os.join_path_single(dir, arg)
	if os.exists(direct) {
		return direct
	}
	in_templates := os.join_path(dir, 'templates', arg)
	if os.exists(in_templates) {
		return in_templates
	}
	// Fall back to the nearest `v.mod` root: routes kept in subdirectories reference
	// templates at `<module>/<arg>` (e.g. `$veb.html('templates/user.html')`) or
	// `<module>/templates/<arg>`, which are not reachable relative to the source dir.
	if root := vmod_dir {
		if root != dir {
			vmod_direct := os.join_path_single(root, arg)
			if os.exists(vmod_direct) {
				return vmod_direct
			}
			vmod_templates := os.join_path(root, 'templates', arg)
			if os.exists(vmod_templates) {
				return vmod_templates
			}
		}
	}
	return direct
}

// TemplateParserState captures the parser's scanner and token state so a generated
// source buffer can be parsed without disturbing the file currently being parsed.
struct TemplateParserState {
	s                     scanner.Scanner
	file_id               int
	tok                   token.Token
	lit                   string
	tok_pos               int
	tok_end               int
	prev_tok_end          int
	peek_tok              token.Token
	peek_lit              string
	peek_pos              int
	peek_end              int
	has_peek              bool
	in_generated_template bool
}

fn (p &Parser) save_template_parser_state() TemplateParserState {
	return TemplateParserState{
		s:                     p.s
		file_id:               p.cur_file_id
		tok:                   p.tok
		lit:                   p.lit
		tok_pos:               p.tok_pos
		tok_end:               p.tok_end
		prev_tok_end:          p.prev_tok_end
		peek_tok:              p.peek_tok
		peek_lit:              p.peek_lit
		peek_pos:              p.peek_pos
		peek_end:              p.peek_end
		has_peek:              p.has_peek
		in_generated_template: p.in_generated_template
	}
}

fn (mut p Parser) restore_template_parser_state(state TemplateParserState) {
	p.s = state.s
	p.cur_file_id = state.file_id
	p.tok = state.tok
	p.lit = state.lit
	p.tok_pos = state.tok_pos
	p.tok_end = state.tok_end
	p.prev_tok_end = state.prev_tok_end
	p.peek_tok = state.peek_tok
	p.peek_lit = state.peek_lit
	p.peek_pos = state.peek_pos
	p.peek_end = state.peek_end
	p.has_peek = state.has_peek
	p.in_generated_template = state.in_generated_template
}

// begin_generated_source registers `src` as a generated file named `name`, points the
// scanner at it, and returns the file plus the node/diagnostic marks that
// remap_template_source needs. The caller saves the parser state before calling it.
fn (mut p Parser) begin_generated_source(src string, name string, call_pos token.Pos) (&token.File, string, int, int) {
	// The AST owns every source buffer so zero-copy token views stay valid.
	p.a.source_buffers << src
	stable_src := p.a.source_buffers.last()
	first_node := p.a.nodes.len
	first_diagnostic := p.diagnostics.len
	mut file_set := token.FileSet.new()
	mut file := file_set.add_file(name, stable_src.len)
	file.index_lines(stable_src)
	generated_file_id := p.next_file_id
	p.next_file_id++
	p.a.source_files[generated_file_id] = file
	p.a.template_call_sites[generated_file_id] = token.new_pos(call_pos.id, call_pos.offset)
	p.s = scanner.new_scanner(p.prefs, .normal)
	p.s.init(file, stable_src)
	p.cur_file_id = generated_file_id
	p.in_generated_template = true
	p.has_peek = false
	p.next()
	return file, stable_src, first_node, first_diagnostic
}

// parse_stmts_from_source parses `src` as a statement sequence using a temporary
// sub-scanner, returning the parsed statement node ids. The parser's scanner and
// token state are saved and restored around the call.
fn (mut p Parser) parse_stmts_from_source(src string, template_path string, call_pos token.Pos, source_lines []TemplateSourceLine, mode TmplMode, helper string) []flat.NodeId {
	saved := p.save_template_parser_state()
	file, stable_src, first_node, first_diagnostic := p.begin_generated_source(src,
		'<veb-template>', call_pos)
	// Isolate any bindings the re-parsed builder declares (e.g. its `mut <builder> := ''`)
	// so they do not leak into the enclosing function's local-binding scope.
	p.begin_local_binding_scope()
	mut ids := []flat.NodeId{}
	for p.tok != .eof {
		if p.tok == .semicolon {
			p.next()
			continue
		}
		id := p.stmt()
		if int(id) >= 0 {
			ids << id
		}
	}
	p.end_local_binding_scope()
	p.remap_template_source(first_node, first_diagnostic, file, stable_src, template_path, call_pos, source_lines, mode, helper, none, false)
	p.restore_template_parser_state(saved)
	return ids
}

// parse_top_level_from_source parses `src` as top-level declarations using a temporary
// sub-scanner, returning the parsed node ids. It is the file-scope counterpart of
// parse_stmts_from_source, used to append generated typed-template functions.
// `signature`, when present, maps the generated `fn ...(...)` line back to the template's
// `@params` line.
fn (mut p Parser) parse_top_level_from_source(src string, template_path string, call_pos token.Pos, source_lines []TemplateSourceLine, mode TmplMode, helper string, signature ?TemplateSignature, typed_template bool) []flat.NodeId {
	saved := p.save_template_parser_state()
	file, stable_src, first_node, first_diagnostic := p.begin_generated_source(src,
		'<template-fn>', call_pos)
	mut ids := []flat.NodeId{}
	for p.tok != .eof {
		if p.tok == .semicolon {
			p.next()
			continue
		}
		id := p.top_level_stmt()
		if int(id) >= 0 {
			ids << id
		}
	}
	p.remap_template_source(first_node, first_diagnostic, file, stable_src, template_path, call_pos, source_lines, mode, helper, signature, typed_template)
	p.restore_template_parser_state(saved)
	return ids
}

fn compare_template_diagnostics(a &TemplateDiagnostic, b &TemplateDiagnostic) int {
	if a.path != b.path {
		return if a.path < b.path { -1 } else { 1 }
	}
	if a.line != b.line {
		return if a.line < b.line { -1 } else { 1 }
	}
	if a.start != b.start {
		return if a.start < b.start { -1 } else { 1 }
	}
	if a.end != b.end {
		return if a.end < b.end { -1 } else { 1 }
	}
	if a.message != b.message {
		return if a.message < b.message { -1 } else { 1 }
	}
	return 0
}

fn compare_parser_diagnostics(a &Diagnostic, b &Diagnostic) int {
	if a.file != b.file {
		return if a.file < b.file { -1 } else { 1 }
	}
	if a.line != b.line {
		return if a.line < b.line { -1 } else { 1 }
	}
	if a.column != b.column {
		return if a.column < b.column { -1 } else { 1 }
	}
	if a.message != b.message {
		return if a.message < b.message { -1 } else { 1 }
	}
	return 0
}

fn (mut p Parser) remap_template_source(first_node int, first_diagnostic int, generated_file &token.File, generated_source string, template_path string, call_pos token.Pos, expanded_source_lines []TemplateSourceLine, mode TmplMode, helper string, signature ?TemplateSignature, typed_template bool) {
	root_path := os.real_path(template_path)
	mut source_lines := expanded_source_lines.clone()
	// Typed templates own their source mapping: an empty body (header-only template) must
	// stay empty instead of re-adding the header lines and duplicating `@params`.
	if source_lines.len == 0 && !typed_template {
		root_lines := os.read_lines(root_path) or { return }
		for line_index, line in root_lines {
			source_lines << TemplateSourceLine{
				text: line
				path: root_path
				line: line_index + 1
			}
		}
	}
	mut action := p.template_action_name()
	if sig := signature {
		if sig.action.len > 0 {
			action = sig.action
		}
	}
	mut source_paths := [root_path]
	for source_line in source_lines {
		if source_line.path !in source_paths {
			source_paths << source_line.path
		}
	}
	mut registered_sources := map[string]RegisteredTemplateSource{}
	for path in source_paths {
		if typed_template {
			if registered := p.typed_template_sources[path] {
				registered_sources[path] = registered
				continue
			}
		}
		source := os.read_file(path) or { continue }
		mut template_file_set := token.FileSet.new()
		mut template_file := template_file_set.add_file(path, source.len)
		template_file.index_lines(source)
		template_id := p.next_file_id
		p.next_file_id++
		p.a.source_files[template_id] = template_file
		if !typed_template {
			p.a.template_call_sites[template_id] = token.new_pos(call_pos.id, call_pos.offset)
			p.a.template_actions[template_id] = action
		}
		registered := RegisteredTemplateSource{
			file:  template_file
			lines: source.split_into_lines()
			id:    template_id
		}
		if typed_template {
			p.typed_template_sources[path] = registered
		}
		registered_sources[path] = registered
	}

	generated_lines := generated_source.split_into_lines()
	// The `@params` line is a signature, not output, so it is not part of the rendered
	// body. Append it after the body lines to map the generated `fn ...(...)` line back to
	// it: an error in the parameter list (a default value, an unknown type) then points at
	// the template instead of at the generated function.
	mut signature_index := -1
	if sig := signature {
		if registered := registered_sources[sig.path] {
			if sig.line > 0 && sig.line <= registered.lines.len {
				signature_index = source_lines.len
				source_lines << TemplateSourceLine{
					text: registered.lines[sig.line - 1]
					path: sig.path
					line: sig.line
				}
			}
		}
	}
	mut source_line_map := []int{len: generated_lines.len, init: -1}
	mut direct_map := []bool{len: generated_lines.len}
	mut control_map := []bool{len: generated_lines.len}
	mut control_column_delta := []int{len: generated_lines.len}
	mut interpolation_skip_offset := []int{len: generated_lines.len, init: -1}
	mut line_spans := [][]TemplateInterpolationSpan{len: generated_lines.len}
	mut line_span_offset := []int{len: generated_lines.len}
	mut line_template_offset := []int{len: generated_lines.len}
	mut line_use_spans := []bool{len: generated_lines.len}
	// Each template line is rendered once. The search below compares a template
	// line with every generated line until one matches, and rendering it again
	// for each comparison made remapping quadratic in the template's length.
	context_name := p.veb_context_name()
	mut rendered_plain := []string{cap: source_lines.len}
	mut rendered_mode := []string{cap: source_lines.len}
	mut rendered_spans := [][]TemplateInterpolationSpan{cap: source_lines.len}
	mut inline_spans := [][]TemplateInterpolationSpan{cap: source_lines.len}
	mut controls := []TemplateControlSourceMap{cap: source_lines.len}
	mut has_control := []bool{cap: source_lines.len}
	if mode == .html {
		simple_text := !is_html_template_path(template_path)
		html_plans := p.typed_html_plans_for_remap(root_path, source_lines, simple_text)
		for idx, source_line in source_lines {
			if idx >= html_plans.len {
				rendered_plain << ''
				rendered_mode << ''
				rendered_spans << []TemplateInterpolationSpan{}
				inline_spans << []TemplateInterpolationSpan{}
				controls << TemplateControlSourceMap{}
				has_control << false
				continue
			}
			plan := TypedHtmlLinePlan{
				...html_plans[idx]
				path: source_line.path
				line: source_line.line
			}
			if plan.kind == .content {
				rendered_plain << p.render_typed_html_segments(plan, .text, '', simple_text,
					false)
				mut content_spans := []TemplateInterpolationSpan{}
				rendered_mode << p.render_typed_html_segments_with_spans(plan, helper, simple_text,
					false, mut content_spans)
				rendered_spans << content_spans
				inline_spans << []TemplateInterpolationSpan{}
				controls << TemplateControlSourceMap{}
				has_control << false
				continue
			}
			prefix_plain := p.render_typed_html_segments(plan, .text, '', simple_text, false)
			mut prefix_spans := []TemplateInterpolationSpan{}
			prefix_mode := p.render_typed_html_segments_with_spans(plan, helper, simple_text,
				false, mut prefix_spans)
			rendered_plain << prefix_plain
			rendered_mode << prefix_mode
			rendered_spans << prefix_spans
			d := plan.directive
			mut in_spans := []TemplateInterpolationSpan{}
			if plan.kind == .directive && d.kind in [.if_, .for_, .else_] {
				mut inline_plain := ''
				mut inline_mode := ''
				if d.has_inline_body {
					offset := if d.inline_body_pos >= 0 { d.inline_body_pos } else { 0 }
					inline_plan := TypedHtmlLinePlan{
						path:     source_line.path
						line:     source_line.line
						text:     d.inline_body
						segments: typed_html_inline_body_segments(d.inline_body, simple_text)
					}
					inline_plain = p.render_typed_html_segments(inline_plan, .text, '',
						simple_text, false)
					inline_mode = p.render_html_inline_body(d.inline_body, source_line.path,
						source_line.line, helper, simple_text, false, offset, true, mut in_spans)
				}
				generated := match d.kind {
					.if_ { 'if ${d.header} {' }
					.for_ { 'for ${d.header} {' }
					else { '} ${d.header} {' }
				}
				column_delta := if d.kind == .else_ { d.start - 1 } else { d.start + 1 }
				controls << TemplateControlSourceMap{
					generated:        generated
					inline_plain:     inline_plain
					inline_mode:      inline_mode
					column_delta:     column_delta
					directive_offset: d.start
					inline_body_pos:  d.inline_body_pos
					has_inline_body:  d.has_inline_body
				}
				has_control << true
			} else if plan.kind == .directive {
				controls << TemplateControlSourceMap{
					generated:        '}'
					directive_offset: d.start
				}
				has_control << true
			} else {
				controls << TemplateControlSourceMap{}
				has_control << false
			}
			inline_spans << in_spans
		}
	} else {
		for source_line in source_lines {
			expanded_template_line := expand_veb_tr_shorthand(source_line.text, context_name)
			rendered_plain << tmpl_line_content(expanded_template_line, .text, '')
			rendered_mode << tmpl_line_content(expanded_template_line, mode, helper)
			rendered_spans << []TemplateInterpolationSpan{}
			inline_spans << []TemplateInterpolationSpan{}
			if control := template_control_source_map(source_line.text, mode, helper) {
				controls << control
				has_control << true
			} else {
				controls << TemplateControlSourceMap{}
				has_control << false
			}
		}
	}
	mut template_search_start := 0
	for generated_index, generated_line in generated_lines {
		for template_index in template_search_start .. source_lines.len {
			plain := rendered_plain[template_index]
			mode_rendered := rendered_mode[template_index]
			matches_content := (plain.len > 0 && generated_line.contains(plain))
				|| (mode_rendered.len > 0 && generated_line.contains(mode_rendered))
			mut matches_control := false
			mut matches_inline_body := false
			mut column_delta := 0
			mut directive_offset := -1
			mut control_has_inline_body := false
			mut matched_inline_plain := ''
			mut matched_inline_mode := ''
			mut matched_inline_template_offset := 0
			if has_control[template_index] {
				control := controls[template_index]
				matches_control = generated_line.trim_space() == control.generated
				matches_inline_body = control.has_inline_body && ((control.inline_plain.len > 0
					&& generated_line.contains(control.inline_plain))
					|| (control.inline_mode.len > 0
						&& generated_line.contains(control.inline_mode)))
				column_delta = control.column_delta
				directive_offset = control.directive_offset
				control_has_inline_body = control.has_inline_body
				matched_inline_plain = control.inline_plain
				matched_inline_mode = control.inline_mode
				matched_inline_template_offset = if control.inline_body_pos >= 0 {
					control.inline_body_pos
				} else {
					0
				}
			}
			if matches_content || matches_control || matches_inline_body {
				source_line_map[generated_index] = template_index
				direct_map[generated_index] = true
				control_map[generated_index] = matches_control
				control_column_delta[generated_index] = column_delta
				if matches_inline_body {
					interpolation_skip_offset[generated_index] = directive_offset
				}
				if mode == .html {
					mut selected_spans := []TemplateInterpolationSpan{}
					mut selected_offset := 0
					mut selected_template_offset := 0
					mut selected := false
					if matches_inline_body {
						if matched_inline_mode.len > 0 {
							if idx := generated_line.index(matched_inline_mode) {
								selected_spans = inline_spans[template_index]
								selected_offset = idx
								selected_template_offset = matched_inline_template_offset
								selected = true
							}
						}
						if !selected && matched_inline_plain.len > 0 {
							if idx := generated_line.index(matched_inline_plain) {
								selected_spans = inline_spans[template_index]
								selected_offset = idx
								selected_template_offset = matched_inline_template_offset
								selected = true
							}
						}
					}
					if !selected && matches_content {
						if mode_rendered.len > 0 {
							if idx := generated_line.index(mode_rendered) {
								selected_spans = rendered_spans[template_index]
								selected_offset = idx
								selected = true
							}
						}
						if !selected && plain.len > 0 {
							if idx := generated_line.index(plain) {
								selected_spans = rendered_spans[template_index]
								selected_offset = idx
								selected = true
							}
						}
					}
					line_spans[generated_index] = selected_spans
					line_span_offset[generated_index] = selected_offset
					line_template_offset[generated_index] = selected_template_offset
					line_use_spans[generated_index] = selected
				}
				template_search_start = if (matches_control && control_has_inline_body)
					|| (matches_content && has_control[template_index]) {
					template_index
				} else {
					template_index + 1
				}
				break
			}
		}
	}
	mut map_first_line_to_root := false
	mut signature_mapped := false
	if sig := signature {
		if signature_index >= 0 {
			source_line_map[0] = signature_index
			direct_map[0] = true
			// Reuse the control-line column shift: the parameter text starts at a different
			// column in the generated signature than in the `@params` line.
			control_map[0] = true
			control_column_delta[0] = sig.template_column - sig.generated_column
			signature_mapped = true
		}
	}
	if !signature_mapped && typed_template {
		// A template without `@params` still needs its generated `fn` declaration to
		// belong to the template source file, not the caller: downstream passes use
		// the declaration position to pick the function's module and import context.
		// Use the template file root rather than the first content line so the
		// declaration span never covers unrelated template text.
		map_first_line_to_root = true
	}
	// A generated line that matches no template line has no template location. For `$html`
	// such a line is compiler-produced (the `_ = <fn>(...)` wrapper of a typed call, or an
	// expanded `@include`), so its diagnostics point at the call site instead of at the
	// synthetic `<veb-template>`/`<template-fn>` file, which means nothing to a user.
	user_call_pos := if mode == .html { p.template_user_call_site(call_pos) } else { call_pos }
	for index in first_node .. p.a.nodes.len {
		node := p.a.nodes[index]
		generated_position := generated_file.position(node.pos)
		line_index := generated_position.line - 1
		if line_index < 0 || line_index >= source_line_map.len || !direct_map[line_index] {
			if map_first_line_to_root && line_index == 0 {
				if root_registered := registered_sources[root_path] {
					p.a.nodes[index] = flat.Node{
						...node
						pos: token.new_pos(root_registered.id, 0)
					}
					continue
				}
			}
			if mode == .html && user_call_pos.is_valid() {
				p.a.nodes[index] = flat.Node{
					...node
					pos: template_call_span(user_call_pos, node.pos.end - node.pos.offset)
				}
			}
			continue
		}
		source_line := source_lines[source_line_map[line_index]]
		registered := registered_sources[source_line.path] or { continue }
		mapping := TemplateLineMapping{
			is_control:                control_map[line_index]
			control_column_delta:      control_column_delta[line_index]
			interpolation_skip_offset: interpolation_skip_offset[line_index]
			spans:                     line_spans[line_index]
			span_generated_offset:     line_span_offset[line_index]
			template_offset:           line_template_offset[line_index]
			use_explicit_spans:        line_use_spans[line_index]
		}
		mapped := template_mapped_pos(registered.file, registered.lines, source_line.line, generated_lines[line_index], generated_position.column, node.pos.end - node.pos.offset, registered.id, mode == .html, mapping)
		p.a.nodes[index] = flat.Node{
			...node
			pos: mapped
		}
	}
	for index in first_diagnostic .. p.diagnostics.len {
		diagnostic := p.diagnostics[index]
		generated_position := generated_file.position(diagnostic.pos)
		line_index := generated_position.line - 1
		if line_index < 0 || line_index >= source_line_map.len || !direct_map[line_index] {
			if mode == .html && user_call_pos.is_valid() {
				p.diagnostics[index] = p.template_call_site_diagnostic(diagnostic,
					user_call_pos)
			}
			continue
		}
		source_line := source_lines[source_line_map[line_index]]
		registered := registered_sources[source_line.path] or { continue }
		mapping := TemplateLineMapping{
			is_control:                control_map[line_index]
			control_column_delta:      control_column_delta[line_index]
			interpolation_skip_offset: interpolation_skip_offset[line_index]
			spans:                     line_spans[line_index]
			span_generated_offset:     line_span_offset[line_index]
			template_offset:           line_template_offset[line_index]
			use_explicit_spans:        line_use_spans[line_index]
		}
		mapped := template_mapped_pos(registered.file, registered.lines, source_line.line, generated_lines[line_index], generated_position.column, diagnostic.pos.end - diagnostic.pos.offset, registered.id, mode == .html, mapping)
		p.diagnostics[index] = Diagnostic{
			...diagnostic
			file:   source_line.path
			pos:    mapped
			line:   source_line.line
			column: generated_position.column
		}
	}
	for source_line in source_lines {
		line := source_line.text
		trimmed := line.trim_space()
		if source_line.state == .css || !trimmed.starts_with('@import ') {
			continue
		}
		// `$html` owns `@import` in its header parser: header imports are consumed
		// before compilation, misplaced V imports are diagnosed there, and CSS
		// `@import` stays literal text. Do not report the old V-import errors too.
		if mode == .html && is_template_import_line(trimmed) {
			continue
		}
		registered := registered_sources[source_line.path] or { continue }
		line_start := registered.file.line_start(source_line.line)
		pos := token.new_pos(registered.id, line_start + line.len).with_reported_column(30)
		messages := [
			'invalid expression: unexpected keyword `import`',
			'expression does not return a value (veb action: ${action})',
		]
		for message in messages {
			already_reported := p.diagnostics.any(it.file == source_line.path
				&& it.line == source_line.line && it.message == message)
			if already_reported {
				continue
			}
			p.append_diagnostic(Diagnostic{
				file:    source_line.path
				pos:     pos
				line:    source_line.line
				column:  30
				message: message
			})
		}
	}
	if typed_template {
		// Parse-time diagnostics (unclosed raw elements, comments, blocks) are collected
		// before the per-line render pass. Sort them together with render diagnostics so
		// errors are reported in source order.
		p.pending_template_diagnostics.sort_with_compare(compare_template_diagnostics)
	}
	mut diagnostic_sources := map[string]RegisteredTemplateSource{}
	for diagnostic in p.pending_template_diagnostics {
		// Typed template diagnostics share the registered template source file. Legacy
		// template diagnostics keep their own diagnostic-only file id so they do not gain
		// a template call-stack note that existing legacy fixtures do not expect.
		if typed_template {
			if existing := registered_sources[diagnostic.path] {
				p.append_template_source_diagnostic(existing, diagnostic.path, diagnostic.line,
					diagnostic.start, diagnostic.end, diagnostic.message)
				continue
			}
		}
		registered := diagnostic_sources[diagnostic.path] or {
			source := os.read_file(diagnostic.path) or { continue }
			mut diagnostic_file_set := token.FileSet.new()
			mut diagnostic_file := diagnostic_file_set.add_file(diagnostic.path, source.len)
			diagnostic_file.index_lines(source)
			diagnostic_id := p.next_file_id
			p.next_file_id++
			p.a.source_files[diagnostic_id] = diagnostic_file
			created := RegisteredTemplateSource{
				file:  diagnostic_file
				lines: source.split_into_lines()
				id:    diagnostic_id
			}
			diagnostic_sources[diagnostic.path] = created
			created
		}
		p.append_template_source_diagnostic(registered, diagnostic.path, diagnostic.line,
			diagnostic.start, diagnostic.end, diagnostic.message)
	}
	p.pending_template_diagnostics.clear()
}

fn (p &Parser) template_action_name() string {
	short := p.cur_fn.all_after_last('.')
	if short == 'main' {
		module_name := if p.cur_module.len > 0 { p.cur_module } else { 'main' }
		return '${module_name}__main'
	}
	return short
}

fn template_mapped_pos(template_file &token.File, template_lines []string, line int, generated_line string, generated_column int, generated_len int, template_id int, html_mode bool, mapping TemplateLineMapping) token.Pos {
	if line <= 0 || line > template_lines.len {
		return token.new_pos(template_id, 0)
	}
	raw_line := template_lines[line - 1]
	mut column := int_max(1, generated_column)
	mut span_start := column - 1
	mut span_len := int_max(1, generated_len)
	if mapping.is_control {
		column = int_max(1, generated_column + mapping.control_column_delta)
		span_start = column - 1
	} else if html_mode && mapping.use_explicit_spans {
		relative_column := generated_column - 1 - mapping.span_generated_offset
		mut mapped := false
		for span in mapping.spans {
			if relative_column >= span.generated_start && relative_column < span.generated_end {
				column = span.template_start + 1
				span_start = span.template_start
				span_len = int_max(1, span.template_end - span.template_start)
				mapped = true
				break
			}
		}
		if !mapped {
			raw_column := mapping.template_offset + int_max(0, relative_column)
			column = int_max(1, raw_column + 1)
			span_start = int_min(raw_column, int_max(0, raw_line.len - 1))
			span_len = 1
		}
	} else {
		interpolation_index := generated_template_interpolation_index(generated_line, generated_column)
		if at := template_interpolation_offset(raw_line, interpolation_index,
			mapping.interpolation_skip_offset, html_mode) {
			if expr_start, expr_end := template_interpolation_expr_span(raw_line, at) {
				column = expr_start + 2
				span_start = expr_start
				span_len = expr_end - expr_start
			}
		}
	}
	line_start := template_file.line_start(line)
	start := line_start + int_min(span_start, raw_line.len)
	return token.new_span(template_id, start, start + span_len).with_reported_column(column)
}

fn template_dollar_is_escaped(line string, pos int) bool {
	mut backslashes := 0
	mut i := pos - 1
	for i >= 0 && line[i] == `\\` {
		backslashes++
		i--
	}
	return backslashes % 2 == 1
}

fn generated_template_interpolation_index(line string, column int) int {
	mut index := 0
	mut found := false
	target := int_max(0, column - 1)
	for i := 0; i + 1 < line.len && i <= target; i++ {
		if line[i] == `$` && line[i + 1] == `{` && !template_dollar_is_escaped(line, i) {
			if found {
				index++
			} else {
				found = true
			}
		}
	}
	return index
}

fn template_interpolation_offset(line string, wanted int, skip_offset int, html_mode bool) ?int {
	mut index := 0
	mut i := 0
	for i + 1 < line.len {
		if html_mode {
			if line[i] != `@` {
				i++
				continue
			}
			if i == skip_offset {
				i += 2
				continue
			}
			next := line[i + 1]
			if next == `@` {
				i += 2
				continue
			}
			is_call := next == `i` && line[i..].starts_with('@include(')
			if next != `{` && !is_call {
				i++
				continue
			}
			if index == wanted {
				return i
			}
			index++
			if next == `{` {
				end := find_tmpl_balanced_end(line, i + 1, `{`, `}`)
				i = if end > i { end } else { i + 1 }
			} else {
				end := find_tmpl_balanced_end(line, i + '@include'.len, `(`, `)`)
				i = if end > i { end } else { i + 1 }
			}
			continue
		}
		is_at_interpolation := line[i] == `@`
		is_dollar_interpolation := line[i] == `$` && line[i + 1] == `{`
		if !is_at_interpolation && !is_dollar_interpolation {
			i++
			continue
		}
		if is_at_interpolation && i == skip_offset {
			i += 2
			continue
		}
		next := line[i + 1]
		if is_at_interpolation && next == `@` {
			i += 2
			continue
		}
		if is_dollar_interpolation || next == `{` || next == `(` || is_tmpl_ident_start(next) {
			if index == wanted {
				return i
			}
			index++
		}
		i++
	}
	return none
}

fn template_interpolation_expr_span(line string, at int) ?(int, int) {
	if at < 0 || at + 1 >= line.len || (line[at] != `@` && line[at] != `$`) {
		return none
	}
	next := line[at + 1]
	if line[at] == `$` && next != `{` {
		return none
	}
	mut start := at + 1
	mut end := start
	if next == `{` || next == `(` {
		close := if next == `{` { `}` } else { `)` }
		balanced_end := find_tmpl_balanced_end(line, at + 1, next, close)
		if balanced_end == -1 {
			return none
		}
		start = at + 2
		end = balanced_end - 1
	} else if is_tmpl_ident_start(next) {
		complex_end := find_tmpl_complex_at_expr_end(line, at + 1)
		if complex_end != -1 {
			end = complex_end
		} else {
			end = at + 2
			for end < line.len && is_tmpl_ident_part(line[end]) {
				end++
			}
		}
	} else {
		return none
	}
	for start < end && line[start].is_space() {
		start++
	}
	for end > start && line[end - 1].is_space() {
		end--
	}
	if start == end {
		return none
	}
	return start, end
}

// expand_veb_template_stmt lowers a statement whose value is a `.veb_template`
// placeholder into inline builder statements: `return $veb.html()` becomes
// `<writes>; <b> := <b>_parts.join(''); return <context>.html(<b>)`, and `x := $tmpl(p)`
// becomes `<writes>; <b> := <b>_parts.join(''); x := <b>`. Returns none for any other statement.
fn (mut p Parser) expand_veb_template_stmt(stmt_id flat.NodeId) ?[]flat.NodeId {
	if !p.has_veb_template {
		return none
	}
	if int(stmt_id) < 0 || int(stmt_id) >= p.a.nodes.len {
		return none
	}
	node := p.a.nodes[int(stmt_id)]
	if node.kind == .return_stmt && node.children_count == 1 {
		child_id := p.a.child(&node, 0)
		child := p.a.nodes[int(child_id)]
		if child.kind == .veb_template {
			bname, mut src, source_lines, mode, helper := p.veb_template_builder_source(child)
			src += '\nreturn ${p.template_value_expr(child, bname)}\n'
			ids := p.parse_stmts_from_source(src, child.value, child.pos, source_lines, mode, helper)
			if ids.len > 0 {
				last := p.a.node(ids.last())
				if last.kind == .return_stmt && last.children_count == 1 {
					value_id := p.a.child(last, 0)
					value := p.a.nodes[int(value_id)]
					p.a.nodes[int(value_id)] = flat.Node{
						...value
						pos: child.pos
					}
				}
			}
			return ids
		}
	}
	// Only a plain `:=` / `=` binding is re-emitted here (both carry op `.assign`); a
	// compound assignment like `html += $tmpl(...)` must keep its operator, so it falls
	// through to the general path below, which rewrites the RHS in place and leaves the
	// original assign node (and its `+=`) intact instead of overwriting with `=`.
	if node.kind in [.decl_assign, .assign] && node.children_count == 2 && node.op == .assign {
		rhs_id := p.a.child(&node, 1)
		rhs := p.a.nodes[int(rhs_id)]
		lhs_id := p.a.child(&node, 0)
		lhs := p.a.nodes[int(lhs_id)]
		// Only a plain identifier target can be re-emitted from `lhs.value`; a selector
		// (`page.body`) or index (`items[i]`) LHS would lose its receiver, so those fall
		// through to the general path, which keeps the original assignment node intact.
		if rhs.kind == .veb_template && lhs.kind == .ident {
			bind_op := if node.kind == .decl_assign { ':=' } else { '=' }
			// `mut x := $tmpl(...)` records its mutability on the decl_assign node
			// (see mark_node_mut); re-emit `mut` so the reparsed binding is not
			// lowered as an immutable local and reject later mutation of `x`.
			mut_prefix := if node.kind == .decl_assign && node.is_mut { 'mut ' } else { '' }
			bname, mut src, source_lines, mode, helper := p.veb_template_builder_source(rhs)
			value_expr := p.template_value_expr(rhs, bname)
			src += '\n${mut_prefix}${lhs.value} ${bind_op} ${value_expr}\n'
			return p.parse_stmts_from_source(src, rhs.value, rhs.pos, source_lines, mode, helper)
		}
	}
	// A declaration's LHS name is not in scope during its own initializer, so hide the
	// binding(s) while the RHS template is lowered below: otherwise `render := ok &&
	// $tmpl('row.txt')` (whose template calls a same-named top-level helper via `@{render(row)}`)
	// treats the variable being declared as an in-scope function-valued local, and
	// collect_template_free_idents captures it into the IIFE — breaking valid shadowing of the
	// top-level helper. Restore afterwards; the binding is real for the statements that follow.
	mut hidden_lhs := map[string]int{}
	if node.kind == .decl_assign {
		lhs_slots, _ := decl_assign_lhs_rhs_slots(node)
		for i in lhs_slots {
			lhs_child := p.a.nodes[int(p.a.child(&node, i))]
			if lhs_child.kind == .ident && lhs_child.value.len > 0 {
				c := p.local_binding_counts[lhs_child.value] or { 0 }
				if c > 0 {
					hidden_lhs[lhs_child.value] = c
					p.local_binding_counts.delete(lhs_child.value)
				}
			}
		}
	}
	defer {
		for name, c in hidden_lhs {
			p.local_binding_counts[name] = c
		}
	}
	// A template in a short-circuited condition operand cannot be hoisted (that would
	// evaluate it unconditionally); render it in place with an inline closure first, so
	// it runs only when the guard allows. The hoist collection below skips those
	// operands, so this is what keeps their placeholders from leaking.
	p.replace_short_circuit_templates(stmt_id)
	// A template inside an expression-bodied lambda (`rows.map(|r| $tmpl('row.txt'))`) is neither
	// hoistable (it renders when the lambda runs) nor re-expanded via parse_block_body, so lower
	// it in place here; the hoist collection below skips lambda bodies, so this prevents leaks.
	p.inline_lambda_body_templates(stmt_id)
	// General case: a `$tmpl(...)` / `$veb.html()` used as a subexpression (e.g.
	// `ctx.html($tmpl('x.html'))`, `bump() + $tmpl('x.html')`, `f(bump(), $tmpl('x.html'))`).
	// Render each placeholder in place as an immediately-invoked closure rather than
	// hoisting its builder to the front of the statement: hoisting would run the template
	// before earlier side-effecting operands, so an interpolation reading state those
	// operands change would see stale values and the template's own side effects would move
	// ahead of expressions meant to run first. The IIFE keeps every template at its original
	// evaluation position, and no `.veb_template` node leaks past the parser.
	mut tmpl_ids := []flat.NodeId{}
	p.collect_veb_template_node_ids(stmt_id, mut tmpl_ids)
	if tmpl_ids.len == 0 {
		return none
	}
	for tid in tmpl_ids {
		tnode := p.a.nodes[int(tid)]
		repl := p.veb_template_iife_replacement(tnode) or { return none }
		p.a.nodes[int(tid)] = p.a.nodes[int(repl)]
	}
	return [stmt_id]
}

// veb_template_no_descend_kinds are the scope boundaries the hoist collector and the
// short-circuit pass never reach into from the enclosing statement: nested function bodies
// (`fn_literal`/`lambda_expr`/`fn_decl`) and separately-parsed blocks (`block`). A template in a
// `fn_literal`/`fn_decl`/`block` body is expanded where that body is parsed (parse_block_body); a
// template in a `lambda_expr` body cannot be hoisted (it must render when the lambda runs) and is
// instead lowered in place by inline_lambda_body_templates. Constructs with an unconditional
// header/source but conditional/scoped bodies — `if_expr`/`match_stmt` (control expression),
// `for_stmt` (loop header) and `or_expr` (guarded source expression) — are NOT listed here; they
// are special-cased so their header runs are descended into while their bodies/or-blocks are left
// to be parsed on their own.
const veb_template_no_descend_kinds = [flat.NodeKind.fn_literal, .lambda_expr, .fn_decl, .block]

// veb_template_stmt_scope_kinds are the nested STATEMENT-body scopes whose templates are expanded
// where the body is parsed (parse_block_body), so an in-place inliner must not reach into them. A
// `lambda_expr` is intentionally absent: its body is a bare expression that is never re-expanded,
// so inline_templates_as_closures descends into it and lowers the template at its own position.
const veb_template_stmt_scope_kinds = [flat.NodeKind.fn_literal, .fn_decl, .block]

// collect_veb_template_node_ids gathers the `.veb_template` placeholders in the subtree
// rooted at `id` that are safe to hoist into the current statement — i.e. reached only
// through unconditional expression composition (calls, selectors, `+`, struct inits,
// indexing, …) and `if`/`match` control expressions. It stops at scope/branch
// boundaries (see veb_template_no_descend_kinds).
fn (p &Parser) collect_veb_template_node_ids(id flat.NodeId, mut out []flat.NodeId) {
	if int(id) < 0 || int(id) >= p.a.nodes.len {
		return
	}
	node := p.a.nodes[int(id)]
	if node.kind == .veb_template {
		out << id
		return
	}
	if node.kind in [.if_expr, .match_stmt] {
		// The control expression (child 0 — an `if` condition/guard or a `match`
		// subject) runs unconditionally in this scope, so a template call there is safe
		// to hoist; the branch bodies/values are conditional and are handled where each
		// branch block is parsed, so they are not descended into.
		if node.children_count > 0 {
			p.collect_veb_template_node_ids(p.a.child(&node, 0), mut out)
		}
		return
	}
	if node.kind == .infix && node.op in [.logical_and, .logical_or] && node.children_count == 2 {
		// Short-circuit operators only evaluate their left operand unconditionally; the
		// right runs solely when the left does not short-circuit (`&&` left true, `||`
		// left false). Hoisting a template from the right operand would render it
		// unconditionally and break that guard, so only descend into the left operand.
		p.collect_veb_template_node_ids(p.a.child(&node, 0), mut out)
		return
	}
	if node.kind == .for_stmt {
		// A `for` header (init/cond/post — children 0..2) runs in this scope, so a
		// template there is safe to hoist; the loop body (children 3+) is a conditional,
		// separately-parsed block and is not descended into.
		header_end := if int(node.children_count) < 3 { int(node.children_count) } else { 3 }
		for i in 0 .. header_end {
			p.collect_veb_template_node_ids(p.a.child(&node, i), mut out)
		}
		return
	}
	if node.kind == .or_expr && node.children_count == 2 {
		// The guarded source expression (child 0) runs unconditionally; the `or {}`
		// block / `?`/`!` propagation (child 1) is conditional and handled on its own.
		p.collect_veb_template_node_ids(p.a.child(&node, 0), mut out)
		return
	}
	if node.kind in veb_template_no_descend_kinds {
		return
	}
	for i in 0 .. node.children_count {
		p.collect_veb_template_node_ids(p.a.child(&node, i), mut out)
	}
}

// replace_short_circuit_templates rewrites, in place, each `$tmpl()`/`$veb.html()` that
// sits in a short-circuited condition operand (the right side of `&&`/`||`) into an
// immediately-invoked closure, so the template renders only when that operand actually
// runs. This must run before collect_veb_template_node_ids, which deliberately skips
// those operands, so they are neither hoisted (which would run unconditionally) nor left
// to leak as `.veb_template` placeholders.
fn (mut p Parser) replace_short_circuit_templates(id flat.NodeId) {
	if int(id) < 0 || int(id) >= p.a.nodes.len {
		return
	}
	node := p.a.nodes[int(id)]
	if node.kind == .infix && node.op in [.logical_and, .logical_or] && node.children_count == 2 {
		// Left runs unconditionally (it may hold further short-circuits); the right runs
		// only when the left does not short-circuit, so any template there is inlined.
		p.replace_short_circuit_templates(p.a.child(&node, 0))
		p.inline_templates_as_closures(p.a.child(&node, 1))
		return
	}
	if node.kind in [.if_expr, .match_stmt] {
		if node.children_count > 0 {
			p.replace_short_circuit_templates(p.a.child(&node, 0))
		}
		return
	}
	if node.kind == .for_stmt {
		// Only the header (init/cond/post) runs in this scope; the loop body is a
		// separately-parsed block handled on its own.
		header_end := if int(node.children_count) < 3 { int(node.children_count) } else { 3 }
		for i in 0 .. header_end {
			p.replace_short_circuit_templates(p.a.child(&node, i))
		}
		return
	}
	if node.kind == .or_expr && node.children_count == 2 {
		// Descend into the guarded source expression only; the `or {}` block runs
		// conditionally and is parsed separately.
		p.replace_short_circuit_templates(p.a.child(&node, 0))
		return
	}
	if node.kind in veb_template_no_descend_kinds {
		return
	}
	for i in 0 .. node.children_count {
		p.replace_short_circuit_templates(p.a.child(&node, i))
	}
}

// inline_templates_as_closures replaces every `.veb_template` in the subtree rooted at
// `id` with an inline immediately-invoked closure. Used for conditionally-evaluated
// operands, where the template must render at its own position rather than be hoisted.
fn (mut p Parser) inline_templates_as_closures(id flat.NodeId) {
	if int(id) < 0 || int(id) >= p.a.nodes.len {
		return
	}
	node := p.a.nodes[int(id)]
	if node.kind == .veb_template {
		if repl := p.veb_template_iife_replacement(node) {
			p.a.nodes[int(id)] = p.a.nodes[int(repl)]
		}
		return
	}
	if node.kind in veb_template_stmt_scope_kinds {
		return
	}
	if node.kind == .lambda_expr {
		// A `lambda_expr` body is a bare expression whose templates render when the lambda runs,
		// so it is NOT skipped here: descend and inline them in place (this also covers a lambda
		// inside a short-circuit operand, this function's other caller). Register the lambda's
		// parameters as local bindings first, scoped to the body, so a template that calls a
		// function-valued parameter (`|render| $tmpl(...)` with `@{render(row)}`) captures
		// `render` — collect_template_free_idents only captures a bare callee that
		// is_local_binding(), and nested lambdas push their own scope on top. The body is the
		// last child; the parameters precede it.
		p.begin_local_binding_scope()
		for i in 0 .. int(node.children_count) - 1 {
			p.declare_local_binding_node(p.a.child(&node, i))
		}
		if node.children_count > 0 {
			p.inline_templates_as_closures(p.a.child(&node, int(node.children_count) - 1))
		}
		p.end_local_binding_scope()
		return
	}
	for i in 0 .. node.children_count {
		p.inline_templates_as_closures(p.a.child(&node, i))
	}
}

// inline_lambda_body_templates lowers, in place, every `$tmpl()`/`$veb.html()` inside an
// expression-bodied lambda (`rows.map(|r| $tmpl('row.txt'))`, `cb := || $tmpl('x.txt')`). A
// lambda body is parsed as a bare expression and — unlike a `fn_literal`/`fn_decl`/`block` body —
// is never re-expanded via parse_block_body, so its `.veb_template` placeholders would otherwise
// leak past the parser (the hoist collector deliberately skips lambda bodies). They also cannot be
// hoisted out of the closure (they must render when the lambda is called), so each is replaced by
// an inline IIFE at its own position, capturing the lambda's parameters like any other local.
fn (mut p Parser) inline_lambda_body_templates(id flat.NodeId) {
	if int(id) < 0 || int(id) >= p.a.nodes.len {
		return
	}
	node := p.a.nodes[int(id)]
	if node.kind == .lambda_expr {
		// inline_templates_as_closures registers this lambda's parameters as local bindings and
		// descends through its whole subtree (its body and any nested expression lambdas),
		// stopping only at separately-parsed statement bodies.
		p.inline_templates_as_closures(id)
		return
	}
	if node.kind in veb_template_stmt_scope_kinds {
		// A `fn_literal`/`fn_decl`/`block` body is parsed on its own; its lambdas are lowered
		// when that body is expanded, so descending here would double-process them.
		return
	}
	for i in 0 .. node.children_count {
		p.inline_lambda_body_templates(p.a.child(&node, i))
	}
}

// veb_template_iife_replacement builds `(fn [captures] () <ret> { <builder>; return
// <value> }())` for a template placeholder, so it renders in place (preserving
// short-circuit / conditional evaluation). The closure explicitly captures the locals
// the template's interpolations reference, since v3 closures do not auto-capture.
fn (mut p Parser) veb_template_iife_replacement(tmpl flat.Node) ?flat.NodeId {
	bname, builder_src, source_lines, mode, helper := p.veb_template_builder_source(tmpl)
	// Parse the builder once to discover which names it references, so the closure can
	// capture the locals among them (capturing a `const`/`fn` too is harmless).
	builder_ids := p.parse_stmts_from_source(builder_src, tmpl.value, tmpl.pos, source_lines, mode, helper)
	mut declared := map[string]bool{}
	declared[bname] = true
	mut seen := map[string]bool{}
	mut names := []string{}
	mut mut_names := map[string]bool{}
	for bid in builder_ids {
		p.collect_template_free_idents(bid, mut declared, mut seen, mut names, mut mut_names)
	}
	ctx_name := p.veb_context_name()
	value_expr := p.template_value_expr(tmpl, bname)
	ret_type := match mode {
		.veb { 'veb.Result' }
		.html { '${p.template_module_alias()}.Html' }
		.text { 'string' }
	}
	mut captures := []string{}
	if mode == .veb {
		// The veb value expression calls the request context's `html` method, so the
		// closure must capture that binding even when the template body never references
		// it — and mutably, since `Context.html` has a mut receiver. Put it first.
		captures << 'mut ${ctx_name}'
	}
	for name in names {
		if mode == .veb && name == ctx_name {
			continue
		}
		// A name used mutably (`@{fill(mut buf)}`) must be captured `mut`, or the
		// closure body cannot pass/mutate it.
		captures << if name in mut_names { 'mut ${name}' } else { name }
	}
	cap_part := if captures.len > 0 { '[${captures.join(', ')}] ' } else { '' }
	iife_src := '(fn ${cap_part}() ${ret_type} {\n${builder_src}\nreturn ${value_expr}\n}())'
	return p.parse_veb_template_replacement_expr(iife_src, tmpl, source_lines, mode, helper)
}

// decl_assign_lhs_rhs_slots returns the child indices that hold the LHS declaration targets and
// the RHS value expressions of a `decl_assign`/`assign` node. The flat layout varies: a single
// `x := y` is `[LHS, RHS]` (value empty); an if-guard `a, b := expr` is `[LHS0, RHS, LHS1, …]`
// (one RHS, value = lhs count, children = lhs+1); a multi `a, b := c, d` and a C-style for init
// interleave as `[LHS0, RHS0, LHS1, RHS1, …]` (value = lhs count, children = 2*lhs).
fn decl_assign_lhs_rhs_slots(node flat.Node) ([]int, []int) {
	count := int(node.children_count)
	n := node.value.int()
	if n >= 2 && count == n + 1 {
		// if-guard `a, b := expr`: one shared RHS at index 1, LHS targets everywhere else.
		mut lhs := []int{cap: n}
		lhs << 0
		for i in 2 .. count {
			lhs << i
		}
		return lhs, [1]
	}
	if n >= 2 && count == 2 * n {
		// `a, b := c, d`: alternating LHS/RHS pairs.
		mut lhs := []int{cap: n}
		mut rhs := []int{cap: n}
		for i in 0 .. count {
			if i % 2 == 0 {
				lhs << i
			} else {
				rhs << i
			}
		}
		return lhs, rhs
	}
	// Single `x := y`, or an unrecognized/arity-mismatch layout: child 0 is the LHS target and
	// every remaining child is treated as RHS (the pre-existing behavior).
	mut rhs := []int{cap: if count > 1 { count - 1 } else { 0 }}
	for i in 1 .. count {
		rhs << i
	}
	return [0], rhs
}

// collect_template_free_idents accumulates, in first-seen order, the identifiers a
// template builder references that are not declared within it (the builder variable and
// any `for`-loop / `:=` bindings), so they can be captured by an inline closure.
fn (p &Parser) collect_template_free_idents(id flat.NodeId, mut declared map[string]bool, mut seen map[string]bool, mut out []string, mut mut_names map[string]bool) {
	if int(id) < 0 || int(id) >= p.a.nodes.len {
		return
	}
	node := p.a.nodes[int(id)]
	match node.kind {
		.ident {
			name := node.value
			// Skip the builder's own bindings and imported module names — a module
			// (`os` in `@{os.base(path)}`) is not a local variable and must not be
			// captured. A module-qualified helper is still reachable inside the closure.
			if name.len > 0 && name != '_' && name !in declared && name !in p.imported_module_names
				&& p.is_local_binding(name) {
				// A mutable use (`mut buf` argument) must be captured `mut`; record it
				// even if the name was already seen through an immutable use.
				if node.is_mut {
					mut_names[name] = true
				}
				if name !in seen {
					seen[name] = true
					out << name
				}
			}
		}
		.for_in_stmt {
			header := if node.value.int() > 0 { node.value.int() } else { 3 }
			// The container (and optional range end) evaluate in the outer scope.
			for i in 2 .. header {
				if i < int(node.children_count) {
					p.collect_template_free_idents(p.a.child(&node, i), mut declared, mut seen, mut out, mut mut_names)
				}
			}
			// The key/value loop variables and any `:=` bindings inside the body are locals
			// of the loop body, not of the enclosing template. Snapshot the outer declared
			// names so a later OUTER use of a shadowed name (`@item` after the loop) is still
			// collected as a capture, then drop the body-local names once the body ends —
			// otherwise the loop var would stay "declared" and the outer use is omitted.
			mut outer_declared := map[string]bool{}
			for name in declared.keys() {
				outer_declared[name] = true
			}
			if node.children_count > 0 {
				p.declare_template_ident(p.a.child(&node, 0), mut declared)
			}
			if node.children_count > 1 {
				p.declare_template_ident(p.a.child(&node, 1), mut declared)
			}
			for i in header .. int(node.children_count) {
				p.collect_template_free_idents(p.a.child(&node, i), mut declared, mut seen, mut out, mut mut_names)
			}
			mut body_local := []string{}
			for name in declared.keys() {
				if name !in outer_declared {
					body_local << name
				}
			}
			for name in body_local {
				declared.delete(name)
			}
		}
		.if_expr {
			// In V, a guard binding `@if item := maybe() { ... }` is scoped to the THEN branch
			// only: the ELSE branch, and code after the whole `if`, see the OUTER `item`. So
			// collect the guard, then branch, and else branch with SEPARATE declared scopes.
			// Declaring the guard binding while collecting the then branch keeps `@item` there
			// guard-local, but it must be dropped before the else branch -- otherwise an `@item`
			// in the else is wrongly treated as guard-local and omitted from the closure's
			// capture list, leaving it unresolved or bound to the wrong symbol. Any `:=` inside
			// a branch body is likewise local to that branch only.
			mut outer_declared := map[string]bool{}
			for name in declared.keys() {
				outer_declared[name] = true
			}
			// Child 0 is the condition/guard; a guard `:=` declares its binding here. Child 1 is
			// the then branch, collected with that binding in scope. The guard RHS is evaluated
			// in the outer scope (see `.decl_assign`), so an outer name reused there is captured.
			if node.children_count > 0 {
				p.collect_template_free_idents(p.a.child(&node, 0), mut declared, mut seen, mut out, mut mut_names)
			}
			if node.children_count > 1 {
				p.collect_template_free_idents(p.a.child(&node, 1), mut declared, mut seen, mut out, mut mut_names)
			}
			// The else branch (children 2+: a block or nested `else if`) does not see the guard
			// binding or the then-branch locals.
			restore_template_declared(mut declared, outer_declared)
			for i in 2 .. int(node.children_count) {
				p.collect_template_free_idents(p.a.child(&node, i), mut declared, mut seen, mut out, mut mut_names)
			}
			// Drop else-branch locals so a use AFTER the whole `if` captures the outer name.
			restore_template_declared(mut declared, outer_declared)
		}
		.lambda_expr {
			// A lambda's parameters are scoped to its body, not the enclosing template, so
			// seed them as declared before walking the body: in `@{items.map(|item|
			// item.name)}` the `item` inside belongs to the lambda and must NOT be captured
			// into the outer IIFE (which would reference a non-existent outer `item`, or the
			// wrong shadowed one). The body is the last child; the parameters precede it and
			// are declaration targets, so they are declared rather than collected. Snapshot
			// and restore the outer declared names (mirroring the loop/if-guard scoping) so an
			// OUTER use of a shadowed name elsewhere is still captured, while a free outer var
			// referenced inside the body (`|item| item.name + suffix`) still is too.
			mut outer_declared := map[string]bool{}
			for name in declared.keys() {
				outer_declared[name] = true
			}
			for i in 0 .. int(node.children_count) - 1 {
				p.declare_template_ident(p.a.child(&node, i), mut declared)
			}
			if node.children_count > 0 {
				p.collect_template_free_idents(p.a.child(&node, int(node.children_count) - 1), mut declared, mut seen, mut out, mut mut_names)
			}
			mut lambda_local := []string{}
			for name in declared.keys() {
				if name !in outer_declared {
					lambda_local << name
				}
			}
			for name in lambda_local {
				declared.delete(name)
			}
		}
		.selector {
			// A selector's base (child 0) is normally a receiver local to capture — `user`
			// in `@{user.name}` or a `recv.method` callee. But a type-qualified static or
			// enum access such as `@{Tool.make(row)}` / `@{Color.red}` has a TYPE name as
			// its base; type names are not variables and must never enter the IIFE capture
			// list, or the generated closure gets an invalid capture like `fn [Tool]`. V
			// forbids capitalised variable names, so an uppercase-initial base that is not
			// an actual local binding is a type/static name — skip it; descend into every
			// other base as before. The field name lives in `node.value`, not a child.
			if node.children_count > 0 {
				base := p.a.child(&node, 0)
				if int(base) >= 0 && int(base) < p.a.nodes.len {
					base_node := p.a.nodes[int(base)]
					base_is_type_name := base_node.kind == .ident && base_node.value.len > 0
						&& base_node.value[0] >= `A` && base_node.value[0] <= `Z`
						&& !p.is_local_binding(base_node.value)
					if !base_is_type_name {
						p.collect_template_free_idents(base, mut declared, mut seen, mut out, mut mut_names)
					}
				}
			}
			for i in 1 .. node.children_count {
				p.collect_template_free_idents(p.a.child(&node, i), mut declared, mut seen, mut out, mut mut_names)
			}
		}
		.call {
			// The callee (child 0) names the function being invoked. A bare-ident callee is
			// captured only when it is an actual in-scope local binding (a function-valued
			// parameter/local, e.g. `render` in `@{render(row)}` where `render` is a handler
			// parameter) — v3 closures do not auto-capture. A bare ident that is not a local
			// binding is a module/top-level function, which is globally reachable and must
			// not be captured. A non-ident callee (a `recv.method` selector) is descended so
			// its receiver local is captured.
			if node.children_count > 0 {
				callee := p.a.child(&node, 0)
				if int(callee) >= 0 && int(callee) < p.a.nodes.len {
					callee_node := p.a.nodes[int(callee)]
					callee_is_local_binding := callee_node.kind == .ident
						&& p.is_local_binding(callee_node.value)
					if callee_node.kind != .ident || callee_is_local_binding {
						p.collect_template_free_idents(callee, mut declared, mut seen, mut out, mut mut_names)
					}
				}
			}
			for i in 1 .. node.children_count {
				p.collect_template_free_idents(p.a.child(&node, i), mut declared, mut seen, mut out, mut mut_names)
			}
		}
		.decl_assign {
			// Collect the value expression(s) as free idents BEFORE binding the declaration's
			// own names, so a RHS that reuses a shadowed outer name is captured rather than
			// treated as builder-local: in `@if item := maybe(item)` the RHS `item` is the
			// OUTER value and must be captured, even though the LHS `item` shadows it for the
			// following scope. A multi-declaration interleaves LHS and RHS in the flat layout
			// (`@if a, b := pair()` is `[a, rhs, b]`), so declare EVERY LHS slot and collect
			// only the RHS slots — otherwise a later LHS like `b` is walked as a free outer
			// ident and the closure captures a non-existent outer `b` instead of the
			// branch-local one. LHS targets are declaration sites, not uses, so they are
			// declared, never collected.
			lhs_slots, rhs_slots := decl_assign_lhs_rhs_slots(node)
			for i in rhs_slots {
				p.collect_template_free_idents(p.a.child(&node, i), mut declared, mut seen, mut out, mut mut_names)
			}
			for i in lhs_slots {
				p.declare_template_ident(p.a.child(&node, i), mut declared)
			}
		}
		else {
			for i in 0 .. node.children_count {
				p.collect_template_free_idents(p.a.child(&node, i), mut declared, mut seen, mut out, mut mut_names)
			}
		}
	}
}

fn (p &Parser) declare_template_ident(id flat.NodeId, mut declared map[string]bool) {
	if int(id) < 0 || int(id) >= p.a.nodes.len {
		return
	}
	node := p.a.nodes[int(id)]
	if node.kind == .ident && node.value.len > 0 {
		declared[node.value] = true
	}
}

// restore_template_declared drops every name in `declared` that was not present in
// `outer_declared`, i.e. everything introduced by a just-collected inner scope (a guard binding
// or a branch/loop-body `:=`), returning `declared` to its pre-scope state so later collection
// sees the outer bindings again.
fn restore_template_declared(mut declared map[string]bool, outer_declared map[string]bool) {
	mut to_drop := []string{}
	for name in declared.keys() {
		if name !in outer_declared {
			to_drop << name
		}
	}
	for name in to_drop {
		declared.delete(name)
	}
}

// parse_veb_template_replacement_expr parses `src` as an expression (via a throwaway
// `_ = <src>` assignment) and returns the RHS node id, used to substitute a rendered
// template value in place of a `.veb_template` placeholder.
fn (mut p Parser) parse_veb_template_replacement_expr(src string, tmpl flat.Node, source_lines []TemplateSourceLine, mode TmplMode, helper string) ?flat.NodeId {
	stmts := p.parse_stmts_from_source('_ = ${src}\n', tmpl.value, tmpl.pos, source_lines, mode, helper)
	if stmts.len != 1 {
		return none
	}
	stmt := p.a.nodes[int(stmts[0])]
	if stmt.kind == .assign && stmt.children_count == 2 {
		return p.a.child(&stmt, 1)
	}
	return none
}

fn (mut p Parser) veb_template_builder_source(tmpl flat.Node) (string, string, []TemplateSourceLine, TmplMode, string) {
	mode := template_mode_from_typ(tmpl.typ_text())
	helper := match mode {
		.veb { 'veb.filter_html' }
		.html { '${p.template_module_alias()}.filter' }
		.text { '' }
	}
	header := if mode == .html {
		p.load_template_header(tmpl.value, false)
	} else {
		TemplateHeader{}
	}
	raw_lines := os.read_lines(tmpl.value) or { []string{} }
	bname, next_counter := next_template_builder_name('v3tmpl_', p.veb_tmpl_counter, header,
		raw_lines, p.s.src)
	p.veb_tmpl_counter = next_counter
	source, source_lines := p.compile_template_file(tmpl.value, bname, mode, helper, header,
		raw_lines)
	return bname, source, source_lines, mode, helper
}

// template_mode_from_typ maps a `.veb_template` node's typ back to its mode.
fn template_mode_from_typ(typ string) TmplMode {
	return match typ {
		'veb' { .veb }
		'html' { .html }
		else { .text }
	}
}

// template_value_expr builds the V expression that turns the rendered builder into the
// node's value: `ctx.html(b)`, `<alias>.raw(b)` or the plain string `b`.
fn (p &Parser) template_value_expr(tmpl flat.Node, bname string) string {
	return match tmpl.typ_text() {
		'veb' { '${p.veb_context_name()}.html(${bname})' }
		'html' { '${p.template_module_alias()}.raw(${bname})' }
		else { bname }
	}
}
