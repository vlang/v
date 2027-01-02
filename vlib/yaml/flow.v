module yaml

struct FlowParser {
	src string
mut:
	pos   int
	depth int
}

fn parse_flow_value(src string, mut owner Parser) !Any {
	mut parser := FlowParser{
		src:   src
		depth: owner.depth
	}
	value := parser.parse_value(mut owner)!
	parser.skip_space()
	if parser.pos != parser.src.len {
		return error('yaml: unexpected trailing flow content')
	}
	return value
}

fn (mut p FlowParser) parse_value(mut owner Parser) !Any {
	p.skip_space()
	if p.pos >= p.src.len {
		return error('yaml: unexpected end of flow value')
	}
	mut anchor := ''
	mut string_tag := false
	for p.src[p.pos] in [`&`, `!`] {
		if p.src[p.pos] == `!` {
			string_tag = p.parse_reference() == '!str'
		} else {
			anchor = p.parse_reference()
			if anchor == '' { return error('yaml: expected an anchor name') }
		}
		p.skip_space()
		if p.pos >= p.src.len {
			return error('yaml: unexpected end of flow value')
		}
		if p.src[p.pos] in [`,`, `]`, `}`] {
			return owner.register_anchor(anchor, if string_tag { Any('') } else { Any(null) })
		}
	}
	value := match p.src[p.pos] {
		`[` {
			p.depth = increment_nesting_depth(p.depth)!
			defer {
				p.depth--
			}
			p.parse_array(mut owner)!
		}
		`{` {
			p.depth = increment_nesting_depth(p.depth)!
			defer {
				p.depth--
			}
			p.parse_object(mut owner)!
		}
		`"`, `'` { Any(parse_quoted_flow_string(mut p)!) }
		`*` { owner.resolve_alias(p.parse_reference())! }
		else {
			token := p.parse_plain_token()
			if string_tag { Any(token) } else { parse_scalar(token)! }
		}
	}
	return owner.register_anchor(anchor, value)
}

fn (mut p FlowParser) parse_reference() string {
	p.pos++
	start := p.pos
	for p.pos < p.src.len && !is_flow_space(p.src[p.pos])
		&& p.src[p.pos] !in [`,`, `[`, `]`, `{`, `}`] {
		p.pos++
	}
	return p.src[start..p.pos]
}

fn (mut p FlowParser) parse_array(mut owner Parser) !Any {
	p.pos++
	mut items := []Any{}
	for {
		p.skip_space()
		if p.pos >= p.src.len {
			return error('yaml: unterminated flow array')
		}
		if p.src[p.pos] == `]` {
			p.pos++
			break
		}
		if p.src[p.pos] == `,` { return error('yaml: missing flow sequence entry') }
		start := p.pos
		item := p.parse_value(mut owner)!
		end := p.pos
		p.skip_space()
		if p.pos < p.src.len && p.src[p.pos] == `:` {
			if item is []Any || item is map[string]Any {
				return error('yaml: expected a scalar key')
			}
			p.depth = increment_nesting_depth(p.depth)!
			defer { p.depth-- }
			key := if p.src[start] == `*` { item.string() } else { parse_key(p.src[start..end])! }
			mut pair := map[string]Any{}
			pair[key] = p.parse_mapping_value(mut owner)!
			items << Any(pair)
		} else {
			items << item
		}
		p.skip_space()
		if p.pos >= p.src.len {
			return error('yaml: unterminated flow array')
		}
		if p.src[p.pos] == `,` {
			p.pos++
			continue
		}
		if p.src[p.pos] == `]` {
			p.pos++
			break
		}
		return error('yaml: expected `,` or `]` in flow array')
	}
	return Any(items)
}

fn (mut p FlowParser) parse_mapping_value(mut owner Parser) !Any {
	p.pos++
	p.skip_space()
	if p.pos < p.src.len && p.src[p.pos] in [`,`, `}`, `]`] { return null }
	return p.parse_value(mut owner)
}

fn (mut p FlowParser) parse_object(mut owner Parser) !Any {
	p.pos++
	mut result := map[string]Any{}
	for {
		p.skip_space()
		if p.pos >= p.src.len {
			return error('yaml: unterminated flow object')
		}
		if p.src[p.pos] == `}` {
			p.pos++
			break
		}
		if p.src[p.pos] == `,` { return error('yaml: missing flow mapping entry') }
		key := p.parse_key(mut owner)!
		p.skip_space()
		if key in result {
			return error("yaml: duplicate mapping key '${key}' in flow mapping")
		}
		if p.pos < p.src.len && p.src[p.pos] == `:` {
			result[key] = p.parse_mapping_value(mut owner)!
		} else {
			result[key] = null
		}
		p.skip_space()
		if p.pos >= p.src.len {
			return error('yaml: unterminated flow object')
		}
		if p.src[p.pos] == `,` {
			p.pos++
			continue
		}
		if p.src[p.pos] == `}` {
			p.pos++
			break
		}
		return error('yaml: expected `,` or `}` in flow object')
	}
	return Any(result)
}

fn (mut p FlowParser) parse_key(mut owner Parser) !string {
	mut anchor := ''
	for p.pos < p.src.len && p.src[p.pos] in [`&`, `!`] {
		is_anchor := p.src[p.pos] == `&`
		property := p.parse_reference()
		if is_anchor { anchor = property }
		p.skip_space()
	}
	if p.pos < p.src.len && p.src[p.pos] == `*` {
		return owner.mapping_key(MappingEntry{ alias: p.parse_reference() })
	}
	key := p.read_key()!
	owner.register_anchor(anchor, Any(key))
	return key
}

fn (mut p FlowParser) read_key() !string {
	p.skip_space()
	if p.pos >= p.src.len {
		return error('yaml: unexpected end of flow key')
	}
	if p.src[p.pos] in [`"`, `'`] {
		return parse_quoted_flow_string(mut p)
	}
	start := p.pos
	for p.pos < p.src.len {
		ch := p.src[p.pos]
		if (ch == `:` && p.is_separator_colon()) || ch in [`,`, `}`]
			|| (ch == `#` && p.pos > start && is_flow_space(p.src[p.pos - 1])) {
			break
		}
		p.pos++
	}
	return p.src[start..p.pos].trim_space()
}

// is_separator_colon reports whether the colon at `p.pos` ends a plain scalar.
fn (p &FlowParser) is_separator_colon() bool {
	if p.pos + 1 >= p.src.len {
		return true
	}
	next := p.src[p.pos + 1]
	return next.is_space() || next in [`,`, `[`, `]`, `{`, `}`]
}

fn (mut p FlowParser) parse_plain_token() string {
	start := p.pos
	mut bracket_depth := 0
	mut brace_depth := 0
	for p.pos < p.src.len {
		ch := p.src[p.pos]
		if bracket_depth == 0 && brace_depth == 0 {
			if ch == `:` && p.is_separator_colon() { break }
			if ch == `#` && p.pos > start && is_flow_space(p.src[p.pos - 1]) { break }
		}
		if ch == `[` {
			bracket_depth++
		} else if ch == `]` {
			if bracket_depth == 0 {
				break
			}
			bracket_depth--
		} else if ch == `{` {
			brace_depth++
		} else if ch == `}` {
			if brace_depth == 0 {
				break
			}
			brace_depth--
		} else if ch == `,` && bracket_depth == 0 && brace_depth == 0 {
			break
		}
		p.pos++
	}
	return p.src[start..p.pos].trim_space()
}

// is_flow_space reports whether `ch` is YAML white space or a line break.
// `u8.is_space` also accepts 0x85 and 0xA0, which end UTF-8 letters such as `Å` and `à`.
fn is_flow_space(ch u8) bool {
	return ch in [` `, `\t`, `\n`, `\r`]
}

fn (mut p FlowParser) skip_space() {
	for p.pos < p.src.len {
		if is_flow_space(p.src[p.pos]) {
			p.pos++
		} else if p.src[p.pos] == `#` && p.pos > 0 && is_flow_space(p.src[p.pos - 1]) {
			for p.pos < p.src.len && p.src[p.pos] != `\n` { p.pos++ }
		} else {
			break
		}
	}
}

fn parse_quoted_flow_string(mut p FlowParser) !string {
	start := p.pos
	quote := p.src[p.pos]
	p.pos++
	mut escape := false
	for p.pos < p.src.len {
		ch := p.src[p.pos]
		if quote == `"` {
			if escape {
				escape = false
			} else if ch == `\\` {
				escape = true
			} else if ch == `"` {
				p.pos++
				return parse_quoted_string(p.src[start..p.pos])
			}
		} else if ch == `'` {
			if p.pos + 1 < p.src.len && p.src[p.pos + 1] == `'` {
				p.pos += 2
				continue
			}
			p.pos++
			return parse_quoted_string(p.src[start..p.pos])
		}
		p.pos++
	}
	return error('yaml: unterminated quoted flow string')
}
