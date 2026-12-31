module yaml

import math
import strconv
import strings

// Block parsing uses several stack frames per collection, so keep this limit
// conservative for platforms with small process and worker stacks.
const max_nesting_depth = 64
// Bound repeated work when aliases share large or duplicated subtrees.
const max_alias_expanded_nodes = u64(1_000_000)
// Leave formatting headroom while limiting output amplification beyond input.
const max_alias_expanded_output_extra = u64(16 * 1024 * 1024)

struct AliasExpansionBudget {
	max_nodes       u64
	max_output_size u64
mut:
	nodes     u64
	json_size u64
	yaml_size u64
}

fn (mut budget AliasExpansionBudget) count_node() ! {
	if budget.nodes >= budget.max_nodes {
		return error('yaml: alias expansion exceeds the maximum node count')
	}
	budget.nodes++
}

fn (mut budget AliasExpansionBudget) add_json_size(size u64) ! {
	if size > budget.max_output_size - budget.json_size {
		return error('yaml: alias expansion exceeds the maximum output size')
	}
	budget.json_size += size
}

fn (mut budget AliasExpansionBudget) add_yaml_size(size u64) ! {
	if size > budget.max_output_size - budget.yaml_size {
		return error('yaml: alias expansion exceeds the maximum output size')
	}
	budget.yaml_size += size
}

fn increment_nesting_depth(depth int) !int {
	if depth >= max_nesting_depth {
		return error('yaml: exceeded the maximum nesting depth')
	}
	return depth + 1
}

struct Parser {
mut:
	lines                []string
	idx                  int
	depth                int
	source_len           u64
	has_aliases          bool
	anchors              map[string]Any
	inline_document_line int = -1
	string_tag_next      bool
}

fn (mut p Parser) parse() !Any {
	p.skip_trivia(true)
	if p.idx < p.lines.len && has_document_marker(p.lines[p.idx], '---') {
		inline := p.lines[p.idx][3..].trim_left(' \t')
		if strip_comments(inline).trim_space() == '' {
			p.idx++
			p.skip_trivia(false)
		} else {
			p.inline_document_line = p.idx
			p.lines[p.idx] = inline
		}
	}
	mut root := Any(null)
	if p.idx < p.lines.len && !p.at_document_boundary(p.idx) {
		root = p.parse_node(p.line_indent(p.idx)!)!
	}
	p.skip_trivia(false)
	if p.idx < p.lines.len {
		line := p.lines[p.idx]
		if has_document_marker(line, '---') {
			return error('yaml: multiple documents are not supported on line ${p.idx + 1}')
		}
		if !has_document_marker(line, '...') {
			return error('yaml: unexpected trailing content on line ${p.idx + 1}')
		}
		p.finish_document()!
	}
	p.validate_aliases(root)!
	return root
}

fn (mut p Parser) finish_document() ! {
	for p.idx < p.lines.len {
		line := p.lines[p.idx]
		if !has_document_marker(line, '...') || strip_comments(line)[3..].trim_space() != '' {
			return error('yaml: unexpected content after document end on line ${p.idx + 1}')
		}
		p.idx++
		p.skip_trivia(false)
	}
}

fn (p &Parser) validate_aliases(root Any) ! {
	if p.has_aliases {
		mut budget := AliasExpansionBudget{
			max_nodes:       max_alias_expanded_nodes
			max_output_size: p.source_len + max_alias_expanded_output_extra
		}
		validate_alias_expansion(root, 0, 0, mut budget)!
	}
}

// validate_alias_expansion bounds the semantic tree produced by aliases before
// recursive serializers or decoders can expand shared values without limit.
fn validate_alias_expansion(value Any, parent_depth int, yaml_indent u64, mut budget AliasExpansionBudget) ! {
	budget.count_node()!
	match value {
		[]Any {
			depth := increment_nesting_depth(parent_depth)!
			budget.add_json_size(2)!
			if value.len == 0 {
				budget.add_yaml_size(2)!
				return
			}
			mut first := true
			for item in value {
				if !first {
					budget.add_json_size(1)!
					budget.add_yaml_size(1)!
				}
				first = false
				budget.add_yaml_size(add_output_sizes(yaml_indent, 2, budget.max_output_size))!
				validate_alias_expansion(item, depth, yaml_indent + 2, mut budget)!
			}
		}
		map[string]Any {
			depth := increment_nesting_depth(parent_depth)!
			budget.add_json_size(2)!
			if value.len == 0 {
				budget.add_yaml_size(2)!
				return
			}
			mut first := true
			for key, item in value {
				if !first {
					budget.add_yaml_size(1)!
					budget.add_json_size(1)!
				}
				first = false
				key_size := escaped_string_size(key, budget.max_output_size)
				budget.add_json_size(add_output_sizes(key_size, 1, budget.max_output_size))!
				yaml_prefix := add_output_sizes(yaml_indent, key_size, budget.max_output_size)
				budget.add_yaml_size(add_output_sizes(yaml_prefix, 2, budget.max_output_size))!
				validate_alias_expansion(item, depth, yaml_indent + 2, mut budget)!
			}
		}
		string {
			size := escaped_string_size(value, budget.max_output_size)
			budget.add_json_size(size)!
			budget.add_yaml_size(size)!
		}
		bool {
			size := if value { u64(4) } else { u64(5) }
			budget.add_json_size(size)!
			budget.add_yaml_size(size)!
		}
		Null {
			budget.add_json_size(4)!
			budget.add_yaml_size(4)!
		}
		f64 {
			size := u64(yaml_float(value).len)
			budget.add_json_size(if math.is_inf(value, 0) || math.is_nan(value) {
				size + 2
			} else {
				size
			})!
			budget.add_yaml_size(size)!
		}
		i64, int, u64 {
			size := u64(value.str().len)
			budget.add_json_size(size)!
			budget.add_yaml_size(size)!
		}
	}
}

// escaped_string_size matches write_json_escaped_string, used by both YAML
// and JSON emitters, without allocating an encoded copy of the string.
fn add_output_sizes(left u64, right u64, limit u64) u64 {
	if right > limit || left > limit - right {
		return limit + 1
	}
	return left + right
}

fn escaped_string_size(value string, limit u64) u64 {
	mut size := add_output_sizes(u64(value.len), 2, limit)
	if size > limit {
		return size
	}
	for i in 0 .. value.len {
		c := value[i]
		if c < 0x20 {
			size = add_output_sizes(size, if c in [`\b`, `\f`, `\n`, `\r`, `\t`] {
				1
			} else {
				5
			}, limit)
		} else if c in [`"`, `\\`] {
			size = add_output_sizes(size, 1, limit)
		}
		if size > limit {
			return size
		}
	}
	return size
}

fn (mut p Parser) parse_node(indent int) !Any {
	p.skip_trivia(false)
	inherited_string_tag := p.string_tag_next
	p.string_tag_next = false
	if p.idx >= p.lines.len {
		return null
	}
	current_indent := p.line_indent(p.idx)!
	if current_indent < indent {
		return null
	}
	content := p.current_content()!
	if is_sequence_entry(content) {
		p.depth = increment_nesting_depth(p.depth)!
		defer {
			p.depth--
		}
		return p.parse_sequence(current_indent)
	}
	if split_mapping_entry(content).ok {
		p.depth = increment_nesting_depth(p.depth)!
		defer {
			p.depth--
		}
		return p.parse_mapping(current_indent)
	}
	d := extract_decorators(content)
	tagged_string := d.string_tag || inherited_string_tag
	// A tag on the document marker can describe the root node on the next line.
	root_tag := p.idx == p.inline_document_line && content.starts_with('!')
	if d.rest == '' && d.alias == '' && (d.anchor != '' || root_tag) {
		p.idx++
		p.skip_trivia(false)
		if p.idx >= p.lines.len || p.at_document_boundary(p.idx) || p.line_indent(p.idx)! < current_indent {
			return p.register_anchor(d.anchor, if tagged_string { Any('') } else { Any(null) })
		}
		if d.anchor != '' && extract_decorators(p.current_content()!).anchor != '' {
			return error('yaml: duplicate anchor property')
		}
		p.string_tag_next = tagged_string
		value := p.parse_node(current_indent)!
		return p.register_anchor(d.anchor, value)
	}
	if d.alias != '' && d.rest == '' {
		p.idx++
		return p.resolve_alias(d.alias)
	}
	if is_block_scalar(d.rest) {
		p.idx++
		return p.register_anchor(d.anchor, Any(p.parse_block_scalar(current_indent, d.rest)!))
	}
	if d.rest.starts_with('[') || d.rest.starts_with('{') {
		p.idx++
		full := p.collect_flow_continuation(d.rest)!
		return p.register_anchor(d.anchor, parse_flow_value(full, mut p)!)
	}
	p.idx++
	if d.rest.len > 0 && (d.rest[0] == `"` || d.rest[0] == `'`) {
		quoted := p.gather_quoted_continuation(d.rest)!
		return p.register_anchor(d.anchor, parse_scalar(quoted)!)
	}
	folded := p.gather_plain_continuation(d.rest, current_indent)
	return p.register_anchor(d.anchor, if tagged_string {
		Any(folded)
	} else {
		parse_scalar(folded)!
	})
}

// gather_plain_continuation extends a plain scalar with subsequent lines that
// belong to the same node per YAML 1.2 §6.5.1: adjacent non-blank lines fold
// to a single space, blank lines contribute literal `\n`s. The scan stops at
// document markers, structural indicators, or a less-indented line.
fn (mut p Parser) gather_plain_continuation(initial string, base_indent int) string {
	mut sb := strings.new_builder(initial.len * 2)
	sb.write_string(initial.trim_space())
	mut blanks := 0
	for p.idx < p.lines.len {
		line := p.lines[p.idx]
		trimmed_raw := line.trim_space()
		if trimmed_raw == '' {
			blanks++
			p.idx++
			continue
		}
		trimmed := strip_comments(line).trim_space()
		if trimmed == '' {
			blanks++
			p.idx++
			continue
		}
		if p.at_document_boundary(p.idx) {
			break
		}
		line_indent := p.line_indent(p.idx) or { break }
		if line_indent < base_indent {
			break
		}
		if base_indent == 0 && is_sequence_entry(trimmed) {
			break
		}
		if split_mapping_entry(trimmed).ok {
			break
		}
		if blanks > 0 {
			for _ in 0 .. blanks {
				sb.write_u8(`\n`)
			}
			blanks = 0
		} else {
			sb.write_u8(` `)
		}
		sb.write_string(trimmed)
		p.idx++
	}
	return sb.str()
}

fn (mut p Parser) parse_mapping(indent int) !Any {
	mut result := map[string]Any{}
	for p.idx < p.lines.len {
		p.skip_trivia(false)
		if p.idx >= p.lines.len || p.at_document_boundary(p.idx) {
			break
		}
		current_indent := p.line_indent(p.idx)!
		if current_indent < indent {
			break
		}
		if current_indent > indent {
			return error('yaml: unexpected indentation on line ${p.idx + 1}')
		}
		content := p.current_content()!
		entry := split_mapping_entry(content)
		if !entry.ok {
			return error('yaml: expected a mapping entry on line ${p.idx + 1}')
		}
		key := p.mapping_key(entry)!
		if key in result {
			return error("yaml: duplicate mapping key '${key}' on line ${p.idx + 1}")
		}
		p.idx++
		result[key] = p.entry_value(entry, indent)!
	}
	return Any(result)
}

fn (mut p Parser) entry_value(entry MappingEntry, indent int) !Any {
	if !entry.explicit_key {
		return p.parse_mapping_value(entry.rest, indent)
	}
	// Explicit scalar keys may omit the value line (e.g. a set).
	p.skip_trivia(false)
	if p.idx >= p.lines.len || p.at_document_boundary(p.idx) || p.line_indent(p.idx)! != indent {
		return null
	}
	line := p.current_content()!
	if !line.starts_with(':') || (line.len > 1 && !line[1].is_space()) {
		return null
	}
	p.idx++
	return p.parse_mapping_value(line[1..].trim_space(), indent)
}

fn (mut p Parser) parse_mapping_value(rest_in string, indent int) !Any {
	d := extract_decorators(rest_in)
	if d.alias != '' && d.rest == '' {
		return p.resolve_alias(d.alias)
	}
	value := if d.rest == '' {
		next_indent := p.peek_next_indent()
		if next_indent > indent {
			p.string_tag_next = d.string_tag
			p.parse_node(next_indent)!
		} else if next_indent == indent && p.peek_next_is_sequence_entry() {
			// YAML 1.2 §8.2.3: a block sequence may sit at the same
			// indentation as the key it is the value of (`key:\n- item`).
			p.string_tag_next = d.string_tag
			p.parse_node(indent)!
		} else if d.string_tag {
			Any('')
		} else {
			null
		}
	} else if is_block_scalar(d.rest) {
		Any(p.parse_block_scalar(indent, d.rest)!)
	} else if d.rest.starts_with('[') || d.rest.starts_with('{') {
		full := p.collect_flow_continuation(d.rest)!
		parse_flow_value(full, mut p)!
	} else if d.rest.len > 0 && (d.rest[0] == `"` || d.rest[0] == `'`) {
		quoted := p.gather_quoted_continuation(d.rest)!
		parse_scalar(quoted)!
	} else {
		if split_mapping_entry(d.rest).ok { return error('yaml: nested mapping on the same line') }
		plain := p.gather_plain_continuation(d.rest, indent + 1)
		if d.string_tag { Any(plain) } else { parse_scalar(plain)! }
	}
	return p.register_anchor(d.anchor, value)
}

fn is_sequence_entry(s string) bool {
	return s.starts_with('-') && (s.len == 1 || s[1] in [` `, `\t`])
}

fn (mut p Parser) parse_sequence(indent int) !Any {
	mut items := []Any{}
	for p.idx < p.lines.len {
		p.skip_trivia(false)
		if p.idx >= p.lines.len || p.at_document_boundary(p.idx) {
			break
		}
		current_indent := p.line_indent(p.idx)!
		if current_indent < indent {
			break
		}
		if current_indent > indent {
			return error('yaml: unexpected indentation on line ${p.idx + 1}')
		}
		content := p.current_content()!
		if !is_sequence_entry(content) {
			break
		}
		rest := if content.len == 1 { '' } else { content[1..].trim_space() }
		col := indent + content.len - rest.len
		if is_sequence_entry(rest) {
			// `- - a` is a compact nested sequence: it starts at the column of the
			// inner `-`, which is where its next entries line up. Blank out the
			// outer `-` and parse the line again from that column.
			p.lines[p.idx] = ' '.repeat(col) + p.lines[p.idx][col..]
			items << p.parse_sequence(col)!
			continue
		}
		p.idx++
		items << p.parse_sequence_item(rest, indent, col)!
	}
	return Any(items)
}

fn (mut p Parser) parse_sequence_item(rest_in string, indent int, child_indent int) !Any {
	d := extract_decorators(rest_in)
	if d.alias != '' && d.rest == '' {
		return p.resolve_alias(d.alias)
	}
	value := if d.rest == '' {
		next_indent := p.peek_next_indent()
		if next_indent > indent {
			p.string_tag_next = d.string_tag
			p.parse_node(next_indent)!
		} else if d.string_tag {
			Any('')
		} else {
			null
		}
	} else if is_block_scalar(d.rest) {
		Any(p.parse_block_scalar(indent, d.rest)!)
	} else if d.rest.starts_with('[') || d.rest.starts_with('{') {
		full := p.collect_flow_continuation(d.rest)!
		parse_flow_value(full, mut p)!
	} else {
		entry := split_mapping_entry(rest_in)
		if entry.ok {
			p.depth = increment_nesting_depth(p.depth)!
			defer {
				p.depth--
			}
			mut result := map[string]Any{}
			first_key := p.mapping_key(entry)!
			result[first_key] = p.entry_value(entry, child_indent)!
			for p.idx < p.lines.len {
				p.skip_trivia(false)
				if p.idx >= p.lines.len || p.at_document_boundary(p.idx) {
					break
				}
				current_indent := p.line_indent(p.idx)!
				if current_indent <= indent {
					break
				}
				if current_indent != child_indent {
					return error('yaml: unexpected indentation on line ${p.idx + 1}')
				}
				content := p.current_content()!
				next_entry := split_mapping_entry(content)
				if !next_entry.ok {
					break
				}
				key := p.mapping_key(next_entry)!
				if key in result {
					return error("yaml: duplicate mapping key '${key}' on line ${p.idx + 1}")
				}
				p.idx++
				result[key] = p.entry_value(next_entry, child_indent)!
			}
			// A leading anchor belongs to the compact key, not the mapping.
			return Any(result)
		} else if d.rest.len > 0 && (d.rest[0] == `"` || d.rest[0] == `'`) {
			quoted := p.gather_quoted_continuation(d.rest)!
			parse_scalar(quoted)!
		} else {
			plain := p.gather_plain_continuation(d.rest, indent + 1)
			if d.string_tag { Any(plain) } else { parse_scalar(plain)! }
		}
	}
	return p.register_anchor(d.anchor, value)
}

fn (mut p Parser) resolve_alias(name string) !Any {
	value := p.anchors[name] or { return error("yaml: undefined alias '*${name}'") }
	p.has_aliases = true
	return value
}

// register_anchor associates `value` with `anchor` when the latter is set,
// then returns `value` so call sites can `return p.register_anchor(...)`
// in a single statement instead of branching.
fn (mut p Parser) register_anchor(anchor string, value Any) Any {
	if anchor != '' {
		p.anchors[anchor] = value
	}
	return value
}

// parse_block_scalar parses a `|` (literal) or `>` (folded) block, honoring
// the optional chomp indicator from the header (`-` strip, `+` keep, default
// clip). An explicit indentation digit sets the offset from the parent.
// Otherwise the first nonblank content line determines the indentation.
fn (mut p Parser) parse_block_scalar(parent_indent int, header string) !string {
	style, chomp, indicator := parse_block_header(header)!
	mut min_indent := if indicator > 0 { parent_indent + indicator } else { -1 }
	if indicator == 0 {
		for i := p.idx; i < p.lines.len; i++ {
			if p.at_document_boundary(i) { break }
			if p.lines[i].trim(' ') == '' { continue }
			indent := leading_spaces(p.lines[i])
			if indent > parent_indent || (p.depth == 0 && indent == 0) {
				min_indent = indent
			}
			break
		}
	}
	mut lines := []string{}
	for p.idx < p.lines.len {
		line := p.lines[p.idx]
		if line.trim(' ') == '' {
			if min_indent >= 0 && line.len > min_indent {
				lines << line[min_indent..]
			} else {
				lines << ''
			}
			p.idx++
			continue
		}
		if min_indent < 0 || p.at_document_boundary(p.idx) || leading_spaces(line) < min_indent {
			break
		}
		lines << line[min_indent..]
		p.idx++
	}
	mut stripped_trailing := 0
	for lines.len > 0 && lines[lines.len - 1] == '' {
		stripped_trailing++
		lines.delete(lines.len - 1)
	}
	body := if style == `|` { lines.join('\n') } else { fold_block_scalar(lines) }
	return apply_chomp(body, chomp, stripped_trailing)
}

// FlowPosition tells whether a quote can open a quoted scalar: only at a node start.
enum FlowPosition {
	node_start
	in_plain
	after_node // after a quoted scalar or a nested collection
}

struct FlowBalance {
mut:
	position  FlowPosition
	bracket   int
	brace     int
	in_single bool
	in_double bool
	escape    bool
}

// collect_flow_continuation gathers subsequent lines into `initial` until the
// `[` / `{` brackets and the active quoted strings are all balanced. YAML 1.2
// allows flow collections to span lines; without this the parser would reject
// anything that wraps. The returned text is what `parse_flow_value` receives.
fn (mut p Parser) collect_flow_continuation(initial string) !string {
	mut bal := FlowBalance{}
	initial_segment := bal.scan(initial)
	if !bal.unbalanced() {
		return initial_segment
	}
	mut sb := strings.new_builder(initial.len * 2)
	sb.write_string(initial_segment)
	for p.idx < p.lines.len && bal.unbalanced() {
		if p.at_document_boundary(p.idx) {
			break
		}
		line := p.lines[p.idx]
		was_quoted := bal.in_single || bal.in_double
		if was_quoted {
			bal.escape = false
		}
		trimmed := bal.scan(line.trim_space()).trim_space()
		if trimmed == '' && !was_quoted {
			p.idx++
			continue
		}
		if was_quoted {
			sb.write_u8(`\n`)
		} else {
			sb.write_u8(` `)
		}
		sb.write_string(trimmed)
		p.idx++
	}
	if bal.unbalanced() {
		return error('yaml: unterminated flow collection')
	}
	return sb.str()
}

fn (b &FlowBalance) unbalanced() bool {
	return b.bracket > 0 || b.brace > 0 || b.in_single || b.in_double
}

// scan updates flow balance and returns the text before an unquoted comment.
// White space is a space or a tab: `is_space` also accepts the last byte of `à`.
fn (mut b FlowBalance) scan(s string) string {
	for i := 0; i < s.len; i++ {
		ch := s[i]
		if b.in_double {
			if b.escape {
				b.escape = false
			} else if ch == `\\` {
				b.escape = true
			} else if ch == `"` {
				b.in_double = false
			}
			continue
		}
		if b.in_single {
			if ch == `'` {
				if i + 1 < s.len && s[i + 1] == `'` {
					i++
					continue
				}
				b.in_single = false
			}
			continue
		}
		if ch == `#` && (i == 0 || s[i - 1] in [` `, `\t`]) {
			return s[..i].trim_right(' \t')
		}
		match ch {
			`"`, `'` {
				if b.position == .node_start {
					b.in_double = ch == `"`
					b.in_single = ch == `'`
					b.position = .after_node
				}
			}
			`[` {
				b.bracket++
				b.position = .node_start
			}
			`]` {
				b.bracket--
				b.position = .after_node
			}
			`{` {
				b.brace++
				b.position = .node_start
			}
			`}` {
				b.brace--
				b.position = .after_node
			}
			`,` {
				b.position = .node_start
			}
			`:` {
				// `"a":1` needs no space after the colon, `a:1` is one plain scalar.
				b.position = if b.position == .after_node || i + 1 == s.len || s[i + 1] in [
					` `,
					`\t`,
				] {
					.node_start
				} else {
					.in_plain
				}
			}
			else {
				if b.position == .node_start && ch in [`!`, `&`] {
					// A tag or an anchor comes before its node, see `parse_reference`.
					for i + 1 < s.len && s[i + 1] !in [` `, `\t`, `,`, `[`, `]`, `{`, `}`] {
						i++
					}
				} else if ch !in [` `, `\t`] {
					b.position = .in_plain
				}
			}
		}
	}
	return s
}

// parse_block_header accepts one optional indentation digit and one chomping indicator in either order.
fn parse_block_header(s string) !(u8, u8, int) {
	mut chomp := u8(0)
	mut indent := 0
	for c in s[1..] {
		if c in [`+`, `-`] && chomp == 0 {
			chomp = c
		} else if c >= `1` && c <= `9` && indent == 0 {
			indent = int(c - `0`)
		} else {
			return error('yaml: invalid block scalar header ${s}')
		}
	}
	return s[0], chomp, indent
}

// apply_chomp rewrites the block body's trailing whitespace per RFC 9.1.1.2:
// strip removes all trailing newlines, clip keeps a single trailing newline
// when the body is non-empty, keep preserves every original trailing newline.
fn apply_chomp(body string, chomp u8, stripped_trailing int) string {
	return match chomp {
		`-` {
			body
		}
		`+` {
			clipped := if body == '' { '' } else { body + '\n' }
			clipped + '\n'.repeat(stripped_trailing)
		}
		else {
			if body == '' {
				''
			} else {
				body + '\n'
			}
		}
	}
}

fn has_document_marker(line string, marker string) bool {
	return line.starts_with(marker) && (line.len == 3 || line[3] in [` `, `\t`])
}

fn (p &Parser) at_document_boundary(index int) bool {
	if index == p.inline_document_line {
		return false
	}
	line := p.lines[index]
	return has_document_marker(line, '---') || has_document_marker(line, '...')
}

fn (mut p Parser) skip_trivia(allow_directives bool) {
	for p.idx < p.lines.len {
		trimmed := strip_comments(p.lines[p.idx]).trim_space()
		if trimmed != '' && !(allow_directives && trimmed.starts_with('%')) {
			break
		}
		p.idx++
	}
}

fn (p &Parser) peek_next_indent() int {
	mut i := p.idx
	for i < p.lines.len {
		line := p.lines[i]
		if p.at_document_boundary(i) {
			break
		}
		if strip_comments(line).trim_space() == '' {
			i++
			continue
		}
		return p.line_indent(i) or { -1 }
	}
	return -1
}

// peek_next_is_sequence_entry reports whether the next non-ignorable line is a
// block sequence entry (`- item` or a bare `-`).
fn (p &Parser) peek_next_is_sequence_entry() bool {
	mut i := p.idx
	for i < p.lines.len {
		if p.at_document_boundary(i) {
			return false
		}
		trimmed := strip_comments(p.lines[i]).trim_space()
		if trimmed == '' {
			i++
			continue
		}
		return is_sequence_entry(trimmed)
	}
	return false
}

fn (p &Parser) current_content() !string {
	line := p.lines[p.idx]
	indent := p.line_indent(p.idx)!
	if line.len <= indent {
		return ''
	}
	return strip_comments(line[indent..]).trim_space()
}

// In a block scalar, a tab following the indentation belongs to the content.
fn leading_spaces(line string) int {
	mut indent := 0
	for indent < line.len && line[indent] == ` ` {
		indent++
	}
	return indent
}

fn (p &Parser) line_indent(index int) !int {
	line := p.lines[index]
	indent := leading_spaces(line)
	if indent < line.len && line[indent] == `\t` {
		// A tab can separate an indented scalar from its leading spaces.
		if indent > 0 {
			content := line[indent..].trim_space()
			if !is_sequence_entry(content) && !split_mapping_entry(content).ok {
				return indent
			}
		}
		return error('yaml: tabs are not supported for indentation on line ${index + 1}')
	}
	return indent
}

struct MappingEntry {
	anchor       string
	explicit_key bool
	key          string
	alias        string
	rest         string
	ok           bool
}

fn (mut p Parser) mapping_key(entry MappingEntry) !string {
	if entry.alias == '' {
		if entry.anchor != '' {
			p.register_anchor(entry.anchor, Any(entry.key))
		}
		return entry.key
	}
	value := p.resolve_alias(entry.alias)!
	if value is []Any || value is map[string]Any {
		return error('yaml: expected a scalar mapping key')
	}
	return value.string()
}

fn split_mapping_entry(content string) MappingEntry {
	if content.len > 1 && content[0] == `?` && content[1].is_space() {
		key_text := content[1..].trim_space()
		decorators := extract_decorators(key_text)
		return MappingEntry{
			explicit_key: true
			anchor:       decorators.anchor
			alias:        decorators.alias
			key:          parse_key(key_text) or { return MappingEntry{} }
			ok:           true
		}
	}
	plain := content.len > 0 && content[0] !in [`"`, `'`, `{`, `[`, `&`, `!`]
	mut in_single := false
	mut in_double := false
	mut escape := false
	mut bracket_depth := 0
	mut brace_depth := 0
	// Colons in an anchor name belong to the anchor, not the key separator.
	mut i := if content.starts_with('&') || content.starts_with('!') {
		content.len - extract_decorators(content).rest.len
	} else {
		0
	}
	for i < content.len {
		ch := content[i]
		if plain && ch != `:` {
			i++
			continue
		}
		if in_double {
			if escape {
				escape = false
			} else if ch == `\\` {
				escape = true
			} else if ch == `"` {
				in_double = false
			}
			i++
			continue
		}
		if in_single {
			if ch == `'` {
				if i + 1 < content.len && content[i + 1] == `'` {
					i += 2
					continue
				}
				in_single = false
			}
			i++
			continue
		}
		match ch {
			`"` {
				in_double = true
			}
			`'` {
				in_single = true
			}
			`[` {
				bracket_depth++
			}
			`]` {
				if bracket_depth > 0 {
					bracket_depth--
				}
			}
			`{` {
				brace_depth++
			}
			`}` {
				if brace_depth > 0 {
					brace_depth--
				}
			}
			`:` {
				if bracket_depth == 0 && brace_depth == 0
					&& (i + 1 == content.len || content[i + 1].is_space()) {
					key_text := content[..i].trim_space()
					if key_text == '' {
						return MappingEntry{}
					}
					decorators := extract_decorators(key_text)
					return MappingEntry{
						anchor: decorators.anchor
						alias:  decorators.alias
						key:    parse_key(key_text) or { return MappingEntry{} }
						rest:   if i + 1 < content.len {
							content[i + 1..].trim_space()
						} else {
							''
						}
						ok:     true
					}
				}
			}
			else {}
		}

		i++
	}
	return MappingEntry{}
}

// strip_node_decorators removes a leading anchor (`&id`), a tag (`!Type` or
// `!!Type`), or a sequence of both, from a YAML node's text. The semantics of
// anchors and tags are intentionally not implemented: stripping them lets the
// underlying scalar/collection still parse, which matches the common practical
// case where the document carries decorators but does not rely on them. A
// stand-alone alias (`*name`) cannot be resolved without anchor tracking and
// is therefore left untouched, so the caller still sees that something was
// referenced.
fn strip_node_decorators(s string) string {
	return extract_decorators(s).rest
}

// Decorators carries the anchor / alias / remaining content split off a node.
struct Decorators {
	string_tag bool
	anchor     string
	alias      string
	rest       string
}

// extract_decorators peels leading anchor / alias / tag decorators off `s` and
// returns the anchor name, alias name, and remaining content. At most one
// anchor and one alias are recognized; tags are stripped without being
// returned.
fn extract_decorators(s string) Decorators {
	mut anchor := ''
	mut alias := ''
	mut string_tag := false
	mut out := s.trim_left(' \t')
	// A non-specific tag can be a single !. Anchors and aliases need a name.
	for out.len > 0 {
		c := out[0]
		if out.len > 1 && (c == `&` || c == `*`) && out[1] != ` ` && out[1] != `\t` {
			mut i := 1
			for i < out.len && out[i] != ` ` && out[i] != `\t` {
				i++
			}
			name := out[1..i]
			if c == `&` {
				anchor = name
			} else {
				alias = name
			}
			out = out[i..].trim_left(' \t')
			continue
		}
		if c == `!` {
			mut i := 1
			if i < out.len && out[i] == `!` {
				i++
			}
			for i < out.len && out[i] != ` ` && out[i] != `\t` {
				i++
			}
			if out[..i] == '!!str' { string_tag = true }
			out = out[i..].trim_left(' \t')
			continue
		}
		break
	}
	return Decorators{
		string_tag: string_tag
		anchor:     anchor
		alias:      alias
		rest:       out
	}
}

// parse_key resolves a mapping-key token: drops anchor / tag decorators,
// unquotes the result if surrounded by matching `"` or `'` quotes, and
// returns the cleaned key string otherwise.
fn parse_key(src string) !string {
	cleaned := strip_node_decorators(src)
	if cleaned.len >= 2 && ((cleaned[0] == `"` && cleaned[cleaned.len - 1] == `"`)
		|| (cleaned[0] == `'` && cleaned[cleaned.len - 1] == `'`)) {
		return parse_quoted_string(cleaned)
	}
	return cleaned.trim_space()
}

// parse_scalar resolves a scalar token to its YAML 1.2 typed value: quoted
// strings unquote, the case-insensitive keywords `null`/`~`, `true`/`yes`/`on`
// and `false`/`no`/`off` produce the matching constants, integer and float
// literals (with `_` digit separators) parse to `i64`/`u64`/`f64`, and any
// other text falls back to a plain string.
fn parse_scalar(text string) !Any {
	value := strip_node_decorators(text).trim_space()
	if value == '' {
		return Any('')
	}
	if value.len >= 2 && ((value[0] == `"` && value[value.len - 1] == `"`)
		|| (value[0] == `'` && value[value.len - 1] == `'`)) {
		return Any(parse_quoted_string(value)!)
	}
	// Keyword check: only strings of length 1..5 can match `~`, `null`, `true`,
	// `yes`, `on`, `false`, `no`, `off`. Length-bound first to skip the
	// allocation of `to_lower()` for every plain scalar (the overwhelmingly
	// common case in real documents).
	if value.len <= 5 {
		if equals_ascii_ci(value, '.inf') || equals_ascii_ci(value, '+.inf') {
			return Any(math.inf(1))
		}
		if equals_ascii_ci(value, '-.inf') { return Any(math.inf(-1)) }
		if equals_ascii_ci(value, '.nan') { return Any(math.nan()) }
		if value.len == 1 && value[0] == `~` {
			return null
		}
		if equals_ascii_ci(value, 'null') {
			return null
		}
		if equals_ascii_ci(value, 'true') || equals_ascii_ci(value, 'yes')
			|| equals_ascii_ci(value, 'on') {
			return Any(true)
		}
		if equals_ascii_ci(value, 'false') || equals_ascii_ci(value, 'no')
			|| equals_ascii_ci(value, 'off') {
			return Any(false)
		}
	}
	if value.starts_with('_') || value.starts_with('-_') || value.starts_with('+_') {
		return Any(value)
	}
	numeric := strip_underscores(value)
	if is_integer(numeric) {
		if numeric.starts_with('-') {
			return Any(numeric.parse_int(0, 64)!)
		}
		if numeric.starts_with('+') {
			return Any(numeric[1..].parse_uint(0, 64)!)
		}
		return Any(numeric.parse_uint(0, 64)!)
	}
	if is_float(numeric) {
		return Any(strconv.atof64(numeric, allow_overflow: true)!)
	}
	return Any(value)
}

// parse_quoted_string unquotes a YAML scalar wrapped in matching `"` or `'`
// quotes. Single-quoted strings only undouble `''` to `'`. Double-quoted
// strings honor the YAML 1.2 §5.7 escape set (`\0 \a \b \t \n \v \f \r \e \" \/
// \\ \N \_ \L \P \xXX \uXXXX \UXXXXXXXX`), escaped spaces, tabs and line continuations.
fn parse_quoted_string(src string) !string {
	if src.len < 2 {
		return error('yaml: invalid quoted string')
	}
	quote := src[0]
	body := src[1..src.len - 1]
	inner := fold_quoted_inner(if quote == `"` { join_escaped_lines(body) } else { body })
	if quote == `'` {
		// Single-quoted strings only undouble `''`. When the body has no
		// doubled quote, return the slice as-is — `inner` already shares the
		// source buffer, so this avoids a `replace` allocation.
		if !inner.contains("''") {
			return inner
		}
		return inner.replace("''", "'")
	}
	// Double-quoted fast path: if there's no `\` in the body, no escape
	// resolution is needed — `inner` is the final value verbatim.
	if !inner.contains_u8(`\\`) {
		return inner
	}
	mut out := []u8{cap: inner.len}
	mut i := 0
	for i < inner.len {
		ch := inner[i]
		if ch != `\\` {
			out << ch
			i++
			continue
		}
		i++
		if i >= inner.len {
			return error('yaml: invalid escape sequence')
		}
		esc := inner[i]
		match esc {
			`"`, `\\`, `/`, ` `, `\t` {
				out << esc
			}
			`b` {
				out << `\b`
			}
			`f` {
				out << `\f`
			}
			`n` {
				out << `\n`
			}
			`r` {
				out << `\r`
			}
			`t` {
				out << `\t`
			}
			`0` { out << rune(0).str().bytes() }
			`a` { out << `\a` }
			`v` { out << `\v` }
			`e` { out << rune(0x1b).str().bytes() }
			`N` { out << rune(0x85).str().bytes() }
			`_` { out << rune(0xa0).str().bytes() }
			`L` { out << rune(0x2028).str().bytes() }
			`P` { out << rune(0x2029).str().bytes() }
			`U` {
				if i + 8 >= inner.len {
					return error('yaml: invalid unicode escape')
				}
				codepoint := u32(inner[i + 1..i + 9].parse_uint(16, 32)!)
				if codepoint > 0x10ffff || (codepoint >= 0xd800 && codepoint <= 0xdfff) {
					return error('yaml: invalid unicode code point')
				}
				out << rune(codepoint).str().bytes()
				i += 8
			}
			`x` {
				if i + 2 >= inner.len || !inner[i + 1].is_hex_digit() || !inner[i + 2].is_hex_digit() {
					return error('yaml: invalid hexadecimal escape')
				}
				out << rune(inner[i + 1..i + 3].parse_uint(16, 8)!).str().bytes()
				i += 2
			}
			`u` {
				if i + 4 >= inner.len {
					return error('yaml: invalid unicode escape')
				}
				mut codepoint := u32(inner[i + 1..i + 5].parse_uint(16, 32)!)
				if codepoint >= 0xd800 && codepoint <= 0xdbff {
					// A character outside the BMP may be escaped as a UTF-16
					// surrogate pair, which has to be combined into one code
					// point (RFC 8259 section 7).
					if i + 10 >= inner.len || inner[i + 5] != `\\` || inner[i + 6] != `u` {
						return error('yaml: high surrogate must be followed by a low surrogate')
					}
					low := u32(inner[i + 7..i + 11].parse_uint(16, 32)!)
					if low < 0xdc00 || low > 0xdfff {
						return error('yaml: invalid low surrogate')
					}
					codepoint = 0x10000 + ((codepoint - 0xd800) << 10) + (low - 0xdc00)
					i += 6
				} else if codepoint >= 0xdc00 && codepoint <= 0xdfff {
					return error('yaml: unexpected low surrogate')
				}
				out << rune(codepoint).str().bytes()
				i += 4
			}
			else {
				return error('yaml: unknown escape sequence \\${rune(esc).str()}')
			}
		}

		i++
	}
	return out.bytestr()
}

// Remove escaped breaks before folding. Paired backslashes represent literal backslashes.
fn join_escaped_lines(body string) string {
	if !body.contains('\\\n') { return body }
	mut out := strings.new_builder(body.len)
	mut i := 0
	for i < body.len {
		if body[i] == `\\` && i + 1 < body.len {
			if body[i + 1] == `\n` {
				i += 2
				for i < body.len && body[i] in [` `, `\t`] { i++ }
				// A blank line after a continuation is a literal line break.
				for i < body.len && body[i] == `\n` {
					out.write_string('\\n')
					i++
					for i < body.len && body[i] in [` `, `\t`] { i++ }
				}
				continue
			}
			out.write_u8(body[i])
			i++
		}
		out.write_u8(body[i])
		i++
	}
	return out.str()
}

// fold_quoted_inner folds unescaped breaks in quoted scalars (YAML 1.2 §6.5).
// The two quotes bound the first and last lines, even when those lines have
// no text. Only empty lines between them count as extra breaks.
fn fold_quoted_inner(inner string) string {
	if !inner.contains_u8(`\n`) {
		return inner
	}
	lines := inner.split('\n')
	mut sb := strings.new_builder(inner.len)
	sb.write_string(lines[0].trim_right(' \t'))
	mut blanks := 0
	for i in 1 .. lines.len {
		last := i == lines.len - 1
		line := if last { lines[i].trim_left(' \t') } else { lines[i].trim(' \t') }
		if !last && line == '' {
			blanks++
			continue
		}
		if blanks == 0 {
			sb.write_u8(` `)
		} else {
			for _ in 0 .. blanks {
				sb.write_u8(`\n`)
			}
		}
		blanks = 0
		sb.write_string(line)
	}
	return sb.str()
}

// closing_quote_index returns the index of the first unescaped `quote` in
// `line` at or after `start`, or -1 if there is none. Single quotes are escaped
// by doubling, double quotes by `\`. No escape spans a line break, so each line
// of a scalar can be searched on its own.
fn closing_quote_index(line string, start int, quote u8) int {
	mut i := start
	for i < line.len {
		if line[i] == `\\` && quote == `"` {
			i += 2
			continue
		}
		if line[i] == quote {
			if quote == `'` && i + 1 < line.len && line[i + 1] == `'` {
				i += 2
				continue
			}
			return i
		}
		i++
	}
	return -1
}

// gather_quoted_continuation accumulates subsequent lines into a quoted scalar
// that doesn't terminate on its first line. The returned string ends with the
// closing quote, which only white space and a comment may follow. It still wraps
// the original line breaks; `fold_quoted_inner` collapses them later.
fn (mut p Parser) gather_quoted_continuation(initial string) !string {
	if initial == '' {
		return initial
	}
	quote := initial[0]
	if quote != `"` && quote != `'` {
		return initial
	}
	mut line := initial
	mut end := closing_quote_index(line, 1, quote)
	mut buf := []u8{}
	for end < 0 {
		if p.idx >= p.lines.len || p.at_document_boundary(p.idx) {
			return error('yaml: unterminated quoted string')
		}
		buf << line.bytes()
		buf << `\n`
		line = p.lines[p.idx]
		p.idx++
		end = closing_quote_index(line, 0, quote)
	}
	// A comment needs white space before its `#`.
	trailing := line[end + 1..]
	if trailing.starts_with('#') || strip_comments(trailing) != '' {
		return error('yaml: unexpected text after quoted string')
	}
	if buf.len == 0 {
		return line[..end + 1]
	}
	buf << line[..end + 1].bytes()
	return buf.bytestr()
}

// strip_comments returns `line` without its trailing comment and white space.
// A quote or a bracket is syntax only where a scalar can start: at the line start, after a `- `,
// `? ` or `: ` indicator, after a tag or an anchor, and inside brackets also after `[`, `{`, `,`
// and the `:` of a JSON-style `"key":value`. Elsewhere it is an ordinary character of a plain
// scalar, as in `don't`. Inside brackets, `[` and `{` always open a nested collection.
fn strip_comments(line string) string {
	// Fast path: the overwhelming majority of YAML lines have no `#`.
	if !line.contains_u8(`#`) {
		return line.trim_right(' \t')
	}
	mut in_single := false
	mut in_double := false
	mut escape := false
	mut depth := 0
	mut at_scalar_start := true
	mut after_node := false // after a quoted scalar or a flow collection
	for i := 0; i < line.len; i++ {
		ch := line[i]
		if in_double {
			if escape {
				escape = false
			} else if ch == `\\` {
				escape = true
			} else if ch == `"` {
				in_double = false
			}
			continue
		}
		if in_single {
			if ch == `'` {
				if i + 1 < line.len && line[i + 1] == `'` {
					i++
					continue
				}
				in_single = false
			}
			continue
		}
		if ch in [` `, `\t`] {
			continue
		}
		// a comment starts at a `#` that begins the line or follows white space;
		// elsewhere (`a#b`, `file.arxml#Cluster`) it is part of the scalar
		if ch == `#` && (i == 0 || line[i - 1] in [` `, `\t`]) {
			return line[..i].trim_right(' \t')
		}
		can_open := at_scalar_start
		is_json_key := after_node && depth > 0
		at_scalar_start = false
		after_node = false
		match ch {
			`"`, `'` {
				if can_open {
					in_double = ch == `"`
					in_single = ch == `'`
					after_node = true
				}
			}
			`[`, `{` {
				if can_open || depth > 0 {
					depth++
					at_scalar_start = true
				}
			}
			`]`, `}` {
				if depth > 0 {
					depth--
					after_node = true
				}
			}
			`,` {
				at_scalar_start = depth > 0
			}
			`:`, `-`, `?` {
				is_indicator := i + 1 == line.len || line[i + 1] in [` `, `\t`]
				at_scalar_start = if ch == `:` {
					is_indicator || is_json_key
				} else {
					is_indicator && can_open
				}
			}
			`!`, `&` {
				if can_open {
					// skip the tag or the anchor, its scalar comes next
					for i + 1 < line.len && line[i + 1] !in [` `, `\t`]
						&& (depth == 0 || line[i + 1] !in [`,`, `[`, `]`, `{`, `}`]) {
						i++
					}
					at_scalar_start = true
				}
			}
			else {}
		}
	}
	return line.trim_right(' \t')
}

fn fold_block_scalar(lines []string) string {
	// Build the folded body in one buffer. Repeated string concatenation here
	// allocated a fresh, ever-growing string for every line, making a folded
	// scalar with many lines quadratic in both time and allocated bytes.
	mut size := 0
	for line in lines {
		size += line.len + 1
	}
	mut out := strings.new_builder(size)
	mut pending_newlines := 0
	mut started := false
	mut previous_indented := false
	for line in lines {
		if line == '' {
			pending_newlines++
			continue
		}
		indented := line[0] in [` `, `\t`]
		if started && (previous_indented || indented) {
			pending_newlines++
		}
		if started && pending_newlines == 0 { out.write_u8(` `) }
		for _ in 0 .. pending_newlines { out.write_u8(`\n`) }
		started = true
		previous_indented = indented
		out.write_string(line)
		pending_newlines = 0
	}
	for _ in 0 .. pending_newlines {
		out.write_u8(`\n`)
	}
	return out.str()
}

fn is_block_scalar(value string) bool {
	if value == '' || (value[0] != `|` && value[0] != `>`) {
		return false
	}
	// Allow `|`, `>`, `|-`, `|+`, `>2`, `|3-`, etc. Any other char rules it out
	// (e.g. `> something` is just a plain scalar starting with `>`).
	for i := 1; i < value.len; i++ {
		c := value[i]
		if c != `+` && c != `-` && !(c >= `0` && c <= `9`) {
			return false
		}
	}
	return true
}

fn is_integer(value string) bool {
	if value == '' {
		return false
	}
	if value[0] in [`+`, `-`] {
		if value.len == 1 {
			return false
		}
		if value[0] == `-` {
			value.parse_int(0, 64) or { return false }
			return true
		}
		value[1..].parse_uint(0, 64) or { return false }
		return true
	}
	value.parse_uint(0, 64) or { return false }
	return true
}

fn is_float(value string) bool {
	if value == '' {
		return false
	}
	if !value.contains('.') && !value.contains('e') && !value.contains('E') {
		return false
	}
	strconv.atof64(value, allow_overflow: true) or { return false }
	return true
}

// equals_ascii_ci reports whether `s` equals `lower_ref` byte-for-byte once
// ASCII letters in `s` are lower-cased. `lower_ref` MUST already be lowercase
// ASCII; mixing case in it silently breaks the comparison. Used by
// `parse_scalar` to recognize boolean / null keywords without allocating a
// lower-cased copy of every plain scalar in the document.
fn equals_ascii_ci(s string, lower_ref string) bool {
	if s.len != lower_ref.len {
		return false
	}
	for i := 0; i < s.len; i++ {
		mut c := s[i]
		if c >= `A` && c <= `Z` {
			c |= 0x20
		}
		if c != lower_ref[i] {
			return false
		}
	}
	return true
}

// strip_underscores removes `_` digit separators from a numeric literal in a
// single pass. Returns `value` unchanged when no `_` is present, avoiding an
// allocation on the common case.
fn strip_underscores(value string) string {
	if !value.contains_u8(`_`) {
		return value
	}
	mut out := []u8{cap: value.len}
	for c in value {
		if c != `_` {
			out << c
		}
	}
	return out.bytestr()
}
