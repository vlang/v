module svg

import strings

// CssRule is a simple CSS rule: a selector and its declarations.
pub struct CssRule {
pub:
	selector string
	style    Style
}

// parse_css parses a small CSS subset: type, .class, #id and descendant
// combinators. At-rules are preserved as raw rules with their selector text.
pub fn parse_css(input string) []CssRule {
	mut rules := []CssRule{}
	// Strip comments first.
	mut clean := strings.new_builder(input.len)
	mut i := 0
	for i < input.len {
		if i + 3 < input.len && input[i..i + 2] == '/*' {
			end := input.index_after('*/', i + 2) or { break }
			i = end + 2
			continue
		}
		clean.write_string(input[i..i + 1])
		i++
	}
	text := clean.str()
	for block in split_blocks(text) {
		open := block.index('{') or { continue }
		close := block.index_after('}', open) or { continue }
		selector := block[0..open].trim_space()
		decls := block[open + 1..close]
		if selector == '' {
			continue
		}
		style := parse_style(decls) or { Style{} }
		for sel in selector.split(',') {
			s := sel.trim_space()
			if s != '' {
				rules << CssRule{ selector: s, style: style }
			}
		}
	}
	return rules
}

fn split_blocks(s string) []string {
	mut out := []string{}
	mut depth := 0
	mut start := 0
	for i, c in s {
		if c == `{` {
			depth++
		} else if c == `}` {
			if depth > 0 {
				depth--
			}
			if depth == 0 {
				out << s[start..i + 1]
				start = i + 1
			}
		}
	}
	return out
}

// selector_matches matches compound selectors from the subject up through distinct ancestors.
pub fn selector_matches(e &Element, selector string) bool {
	parts := selector.fields()
	if parts.len == 0 || !single_selector_matches(e, parts.last()) { return false }
	mut index := parts.len - 2
	mut parent := e.css_parent
	for index >= 0 {
		ancestor := parent or { return false }
		if single_selector_matches(ancestor, parts[index]) { index-- }
		parent = ancestor.css_parent
	}
	return true
}

fn single_selector_matches(e &Element, s string) bool {
	mut i := 0
	for i < s.len {
		start := i
		i++
		for i < s.len && s[i] !in [`.`, `#`] { i++ }
		part := s[start..i]
		match part[0] {
			`#` {
				if part.len == 1 || e.id() != part[1..] { return false }
			}
			`.` {
				if part.len == 1 || part[1..] !in e.classes() { return false }
			}
			else {
				if part != '*' && part != e.tag { return false }
			}
		}
	}
	return true
}

// specificity returns the (id, class, type) specificity across all selector components.
pub fn specificity(selector string) (int, int, int) {
	mut ids := 0
	mut classes := 0
	mut types := 0
	for token in selector.fields() {
		ids += token.count('#')
		classes += token.count('.')
		if token[0] !in [`*`, `#`, `.`] { types++ }
	}
	return ids, classes, types
}

// cascade_style applies matching CSS rules to an element's inline style.
// More specific rules win; later rules win ties.
pub fn cascade_style(e &Element, rules []CssRule) Style {
	mut result := Style{}
	cascade_style_into(e, rules, mut result)
	return result
}

// cascade_style_into merges matching rules into an existing style, avoiding
// an extra allocation when the caller already has a style buffer.
// Specificity is tracked independently per property so a more specific
// fill cannot suppress an unrelated stroke from a less specific rule.
pub fn cascade_style_into(e &Element, rules []CssRule, mut out Style) {
	mut best := map[string]int{}
	for r in rules {
		if !selector_matches(e, r.selector) {
			continue
		}
		ids, classes, types := specificity(r.selector)
		score := ids * 1000000 + classes * 1000 + types
		for p in r.style.props {
			prev := best[p.name] or { -1 }
			if score >= prev {
				out.set(p.name, p.value)
				best[p.name] = score
			}
		}
	}
	// Inline style wins over stylesheet rules.
	for p in e.style.props {
		out.set(p.name, p.value)
	}
}
