module find

import os

// Bounds keep a hostile .gitignore from exhausting CPU, memory, or stack.
const max_ignore_file_bytes = 256 * 1024
const max_ignore_rule_count = 4096
const max_ignore_pattern_bytes = 512
const max_glob_depth = 64
const max_glob_steps = 4096

// IgnoreRule is one compiled `.gitignore`-style pattern.
struct IgnoreRule {
	pat      []rune
	negated  bool
	dir_only bool
	anchored bool
}

// IgnoreRules holds ordered ignore patterns that can be shared by find-like and
// grep-like traversals. Rules are evaluated in order: the last matching rule
// decides the result, so a later `!pattern` overrides an earlier exclusion.
// Set `ignore_git = true` to ignore every directory named `.git` as if a
// `.git/` rule had been placed before the parsed rules; explicit rules can
// still re-include such a path.
pub struct IgnoreRules {
pub mut:
	ignore_git bool
mut:
	rules []IgnoreRule
}

// parse_ignore parses `.gitignore`-style lines from `data` into IgnoreRules.
// Blank lines and `#` comments are skipped. `!pattern` negates a rule, a
// trailing `/` restricts it to directories, a leading `/` anchors it to the
// search root, and `*`, `?`, `**`, `[abc]` / `[a-z]` / `[!a-z]` are supported
// (`*` and `?` do not cross `/`; `**/` matches zero or more directories).
// Anchoring also applies to patterns containing a `/` in the middle, following
// gitignore: such patterns match the full path relative to the search root.
pub fn parse_ignore(data string) IgnoreRules {
	mut res := IgnoreRules{}
	if data.len > max_ignore_file_bytes {
		return res
	}
	for raw_line in data.split('\n') {
		if res.rules.len >= max_ignore_rule_count {
			break
		}
		line := clean_ignore_line(raw_line)
		if line == '' || line.starts_with('#') {
			continue
		}
		mut pat := line
		mut negated := false
		if pat.starts_with('!') {
			negated = true
			pat = pat[1..]
		} else if pat.starts_with('\\!') || pat.starts_with('\\#') {
			pat = pat[1..]
		}
		mut dir_only := false
		if pat.ends_with('/') && !is_escaped_tail(pat) {
			dir_only = true
			pat = pat.trim_right('/')
		}
		mut anchored := false
		if pat.starts_with('/') {
			anchored = true
			pat = pat[1..]
		}
		if pat.contains('/') {
			anchored = true
		}
		pat = pat.trim_left('/')
		if pat == '' || pat.len > max_ignore_pattern_bytes {
			continue
		}
		res.rules << IgnoreRule{
			pat:      normalize_stars(pat.runes(), anchored)
			negated:  negated
			dir_only: dir_only
			anchored: anchored
		}
	}
	return res
}

// load_ignore_file reads an ignore file at `path` and parses its contents.
// Files larger than max_ignore_file_bytes are rejected before being read.
pub fn load_ignore_file(path string) !IgnoreRules {
	size := os.file_size(path)
	if size > max_ignore_file_bytes {
		return error('find: ignore file exceeds ${max_ignore_file_bytes} bytes: ${path}')
	}
	data := os.read_file(path)!
	if data.len > max_ignore_file_bytes {
		return error('find: ignore file exceeds ${max_ignore_file_bytes} bytes: ${path}')
	}
	return parse_ignore(data)
}

// ignored reports whether `path` should be ignored, given whether it is a
// directory. `path` is relative to the search root and uses `/` separators.
// Later matching rules override earlier ones, including negations.
// This method accepts Windows separators on every platform. During walk, rules instead
// match literal POSIX names so a backslash in a file name does not create a directory.
pub fn (r &IgnoreRules) ignored(path string, is_dir bool) bool {
	return r.ignored_relative(normalize_ignore_path(path), is_dir)
}

// Walk already supplies slash-separated paths, including literal POSIX backslashes.
fn (r &IgnoreRules) ignored_relative(rel string, is_dir bool) bool {
	if rel == '' {
		return false
	}
	mut decision := false
	mut matched := false
	if r.ignore_git && is_dir {
		for part in rel.split('/') {
			if part == '.git' {
				decision = true
				matched = true
				break
			}
		}
	}
	for rule in r.rules {
		if rule.dir_only && !is_dir {
			continue
		}
		if rule_matches(rule, rel) {
			matched = true
			decision = !rule.negated
		}
	}
	return matched && decision
}

fn clean_ignore_line(raw string) string {
	line := raw.trim_right('\r')
	mut end := line.len
	for end > 0 && (line[end - 1] == ` ` || line[end - 1] == `\t`) {
		mut backslashes := 0
		for j := end - 2; j >= 0 && line[j] == `\\`; j-- {
			backslashes++
		}
		if backslashes % 2 == 1 {
			break
		}
		end--
	}
	return line[..end].trim_left(' \t')
}

fn is_escaped_tail(s string) bool {
	mut backslashes := 0
	for j := s.len - 2; j >= 0 && s[j] == `\\`; j-- {
		backslashes++
	}
	return backslashes % 2 == 1
}

fn normalize_ignore_path(path string) string {
	mut rel := path.replace('\\', '/')
	for rel.starts_with('./') {
		rel = rel[2..]
	}
	rel = rel.trim_left('/')
	rel = rel.trim_right('/')
	return rel
}

fn rule_matches(rule IgnoreRule, rel string) bool {
	if rule.anchored {
		return glob_match(rule.pat, rel.runes())
	}
	// Patterns without a separator may match at any component boundary.
	parts := rel.split('/')
	for i := 0; i < parts.len; i++ {
		if glob_match(rule.pat, parts[i..].join('/').runes()) {
			return true
		}
	}
	return false
}

// normalize_stars shortens every run of stars to `*`, or to `**` where git lets the run
// cross `/`, so that glob_match can treat each remaining `**` as deep. As in git, a run is
// deep only in an anchored pattern, when it has two or more stars and fills its path
// component: a `/` or the end of the pattern follows it, and a `/` or the start of the
// pattern precedes it. Git matches the literal prefix of a pattern separately and applies
// this test to the rest, so the first run is also deep right after literal text: `a**/b`
// matches `a/x/b`, but `a/?**/b` does not match `a/x/y/b`.
fn normalize_stars(pat []rune, anchored bool) []rune {
	mut out := []rune{cap: pat.len}
	mut in_literal_prefix := true
	mut i := 0
	for i < pat.len {
		start := i
		for i < pat.len && pat[i] == `*` {
			i++
		}
		if i > start {
			out << `*`
			if anchored && i - start > 1 && (in_literal_prefix || pat[start - 1] == `/`)
				&& (i == pat.len || pat[i] == `/`) {
				out << `*`
			}
			in_literal_prefix = false
			continue
		}
		if pat[i] in [`?`, `[`, `\\`] {
			in_literal_prefix = false
		}
		if pat[i] == `\\` && i + 1 < pat.len {
			// Copy the escaped character too: `\*` is not a wildcard.
			out << pat[i]
			i++
		}
		out << pat[i]
		i++
	}
	return out
}

struct GlobBudget {
mut:
	steps int
}

fn glob_match(pat []rune, txt []rune) bool {
	mut budget := &GlobBudget{ steps: max_glob_steps }
	return glob_match_depth(pat, txt, 0, mut budget)
}

// glob_match_depth bounds recursion depth and total `**/` branches so that a
// hostile pattern cannot exhaust the stack or backtrack exponentially.
fn glob_match_depth(pat []rune, txt []rune, depth int, mut budget &GlobBudget) bool {
	if depth >= max_glob_depth || budget.steps <= 0 {
		return false
	}
	budget.steps--
	mut pi := 0
	mut ti := 0
	mut star_pi := -1
	mut star_ti := 0
	mut star_deep := false
	for ti < txt.len {
		if pi < pat.len {
			// `**/` matches zero or more whole path segments.
			if pi + 2 < pat.len && pat[pi] == `*` && pat[pi + 1] == `*` && pat[pi + 2] == `/` {
				if glob_match_depth(pat[pi + 3..], txt[ti..], depth + 1, mut budget) {
					return true
				}
				mut slash := -1
				for j := ti; j < txt.len; j++ {
					if txt[j] == `/` {
						slash = j
						break
					}
				}
				if slash >= 0 {
					return glob_match_depth(pat[pi..], txt[slash + 1..], depth + 1, mut budget)
				}
				return false
			}
			c := pat[pi]
			if c == `*` {
				star_deep = pi + 1 < pat.len && pat[pi + 1] == `*`
				if star_deep {
					pi += 2
				} else {
					pi++
				}
				star_pi = pi
				star_ti = ti
				continue
			}
			if c == `?` {
				if txt[ti] != `/` {
					pi++
					ti++
					continue
				}
			} else if c == `[` {
				ok, next := match_class(pat, pi, txt[ti])
				if ok && txt[ti] != `/` {
					pi = next
					ti++
					continue
				}
			} else if c == `\\` && pi + 1 < pat.len {
				if pat[pi + 1] == txt[ti] {
					pi += 2
					ti++
					continue
				}
			} else if c == txt[ti] {
				pi++
				ti++
				continue
			}
		}
		if star_pi >= 0 && (star_deep || txt[star_ti] != `/`) {
			star_ti++
			ti = star_ti
			pi = star_pi
			continue
		}
		return false
	}
	// A trailing `**/` can match zero remaining segments.
	if pi + 2 == pat.len && pat[pi] == `*` && pat[pi + 1] == `*` {
		return true
	}
	for pi < pat.len && pat[pi] == `*` {
		pi++
	}
	return pi == pat.len
}

fn match_class(pat []rune, start int, ch rune) (bool, int) {
	mut i := start + 1
	mut negate := false
	if i < pat.len && (pat[i] == `!` || pat[i] == `^`) {
		negate = true
		i++
	}
	mut matched := false
	mut first := true
	for i < pat.len && (pat[i] != `]` || first) {
		first = false
		mut lo := pat[i]
		if lo == `\\` && i + 1 < pat.len {
			i++
			lo = pat[i]
		}
		i++
		mut hi := lo
		if i + 1 < pat.len && pat[i] == `-` && pat[i + 1] != `]` {
			i++
			hi = pat[i]
			if hi == `\\` && i + 1 < pat.len {
				i++
				hi = pat[i]
			}
			i++
		}
		if lo <= ch && ch <= hi {
			matched = true
		}
	}
	if i >= pat.len || pat[i] != `]` {
		return false, start + 1
	}
	return matched != negate, i + 1
}
