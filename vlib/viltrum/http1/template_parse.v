module http1

import os

// Template is a page parsed once, at startup, and rendered per request with c.render
// (docs/templates.md). The syntax is Mustache's: {{name}} writes a field HTML-escaped,
// {{{name}}} and {{& name}} write it as is, {{#name}}...{{/name}} repeats the block for
// each item of an array (or renders it once when a bool is true, a string or number is
// not empty or zero, or for a struct, inside it), {{^name}}...{{/name}} renders it when
// the field is empty or false, {{.}} is the current item and {{! ...}} a comment.
// shortcut: names resolve in the current item only, not in the items around it, and
// partials, lambdas and delimiter changes are not supported; add them when a page needs them.
@[heap]
pub struct Template {
	text string
	ops  []TOp
}

enum TKind as u8 {
	text
	var // escaped
	raw
	section
	inverted
}

struct TOp {
	kind TKind
	a    int // text: where it starts in Template.text
	n    int // text: its length
	name string
mut:
	end int // section, inverted: the index of the op after the block
}

// load_template reads and parses the template file at path.
pub fn load_template(path string) !&Template {
	text := os.read_file(path)!
	return parse_template(text)
}

// parse_template parses a template's text; an error names a tag that does not close
// or closes what is not open.
pub fn parse_template(text string) !&Template {
	mut ops := []TOp{}
	mut open := []int{}
	mut lit := 0 // where the pending text starts
	mut i := 0
	for i + 1 < text.len {
		if text[i] != `{` || text[i + 1] != `{` {
			i++
			continue
		}
		triple := i + 2 < text.len && text[i + 2] == `{`
		close := if triple { '}}}' } else { '}}' }
		start := i + close.len
		e := tag_end(text, close, start)
		if e < 0 {
			return error('template: a tag at byte ${i} is not closed')
		}
		tag := text[start..e].trim_space()
		mut next := e + close.len
		mut text_end := i
		// a section, close or comment tag alone on its line takes the line with it
		// (Mustache's standalone tags), so blocks do not leave blank lines
		if !triple && tag.len > 0 && tag[0] in [`#`, `^`, `/`, `!`] {
			mut ls := i
			for ls > 0 && text[ls - 1] in [` `, `\t`] {
				ls--
			}
			mut le := next
			for le < text.len && text[le] in [` `, `\t`] {
				le++
			}
			at_start := ls == 0 || text[ls - 1] == `\n`
			if at_start && le < text.len && (text[le] == `\n` || text[le] == `\r`) {
				text_end = ls
				next = if text[le] == `\r` && le + 1 < text.len && text[le + 1] == `\n` {
					le + 2
				} else {
					le + 1
				}
			} else if at_start && le == text.len {
				text_end = ls
				next = le
			}
		}
		if text_end > lit {
			ops << TOp{
				kind: .text
				a:    lit
				n:    text_end - lit
			}
		}
		i = next
		lit = next
		if triple {
			ops << TOp{
				kind: .raw
				name: tag
			}
			continue
		}
		if tag.len == 0 {
			return error('template: an empty tag before byte ${next}')
		}
		match tag[0] {
			`!` {}
			`&` {
				ops << TOp{
					kind: .raw
					name: tag[1..].trim_space()
				}
			}
			`#`, `^` {
				open << ops.len
				ops << TOp{
					kind: if tag[0] == `#` { TKind.section } else { TKind.inverted }
					name: tag[1..].trim_space()
				}
			}
			`/` {
				name := tag[1..].trim_space()
				if open.len == 0 || ops[open.last()].name != name {
					return error('template: {{/${name}}} closes no open {{#${name}}}')
				}
				ops[open.pop()].end = ops.len
			}
			else {
				ops << TOp{
					kind: .var
					name: tag
				}
			}
		}
	}
	if lit < text.len {
		ops << TOp{
			kind: .text
			a:    lit
			n:    text.len - lit
		}
	}
	if open.len > 0 {
		return error('template: {{#${ops[open.last()].name}}} is not closed')
	}
	return &Template{
		text: text
		ops:  ops
	}
}

// tag_end is the index of s in text from start, or -1.
fn tag_end(text string, s string, start int) int {
	for k := start; k + s.len <= text.len; k++ {
		if text[k] == s[0] && text[k..k + s.len] == s {
			return k
		}
	}
	return -1
}
