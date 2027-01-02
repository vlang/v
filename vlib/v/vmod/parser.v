module vmod

import os

const err_label = 'vmod:'

// valid_memory_models lists the explicit memory models accepted by the `memory`
// field of v.mod. An empty value means the model is unspecified.
pub const valid_memory_models = ['gc', 'none', 'nogc', 'freestanding']

enum TokenKind {
	module_keyword
	field_key
	lcbr
	rcbr
	labr
	rabr
	comma
	colon
	eof
	str
	ident
	number
	unknown
}

pub struct Manifest {
pub mut:
	name          string
	base_url      string
	description   string
	version       string
	license       string
	repo_url      string
	repo_branch   string = 'master'
	author        string
	backend       string
	require_vprod bool
	// value_semantics marks a module written for V's value semantics. Ownership programs
	// that import it check its bodies like the standard library's.
	value_semantics bool
	// memory declares the project's memory model: '', 'gc', 'none', 'nogc' or
	// 'freestanding'. `v memory --strict-memory` checks it against dependencies.
	memory       string
	dependencies []string
	unknown      map[string][]string
	catalog      map[string]string
	workspaces   []string
}

struct Scanner {
mut:
	pos         int
	line        int = 1
	text        string
	inside_text bool
	tokens      []Token
}

struct Parser {
mut:
	file_path string
	scanner   Scanner
}

struct Token {
	typ  TokenKind
	val  string
	line int
}

pub fn from_file(vmod_path string) !Manifest {
	if !os.exists(vmod_path) {
		return error('v.mod: v.mod file not found.')
	}
	contents := os.read_file(vmod_path) or { '' }
	return decode(contents)
}

pub fn decode(contents string) !Manifest {
	mut parser := Parser{
		scanner: Scanner{
			pos:  0
			text: contents
		}
	}
	return parser.parse()
}

fn (mut s Scanner) tokenize(t_type TokenKind, val string) {
	s.tokens << Token{t_type, val, s.line}
}

fn (mut s Scanner) skip_whitespace() {
	for s.pos < s.text.len && s.text[s.pos].is_space() {
		s.pos++
	}
}

fn is_name_alpha(chr u8) bool {
	return chr.is_letter() || chr == `_`
}

fn (mut s Scanner) create_string(q u8) string {
	mut str := ''
	for s.pos < s.text.len && s.text[s.pos] != q {
		if s.text[s.pos] == `\\` && s.pos + 1 < s.text.len && s.text[s.pos + 1] == q {
			str += s.text[s.pos + 1].ascii_str()
			s.pos += 2
		} else {
			str += s.text[s.pos].ascii_str()
			s.pos++
		}
	}
	return str
}

fn (mut s Scanner) create_ident() string {
	mut text := ''
	for s.pos < s.text.len && (is_name_alpha(s.text[s.pos]) || s.text[s.pos].is_digit()
		|| s.text[s.pos] == `.`) {
		text += s.text[s.pos].ascii_str()
		s.pos++
	}
	return text
}

fn (mut s Scanner) create_number() string {
	start := s.pos
	if start >= s.text.len { return '' }
	for s.pos < s.text.len && (s.text[s.pos].is_digit() || s.text[s.pos] == `.`) {
		s.pos++
	}
	return s.text[start..s.pos]
}

fn (s &Scanner) peek_char(c u8) bool {
	return s.pos > 0 && s.pos - 1 < s.text.len && s.text[s.pos - 1] == c
}

fn (mut s Scanner) scan_all() {
	for s.pos < s.text.len {
		c := s.text[s.pos]
		if c.is_space() || c == `\\` {
			s.pos++
			if c == `\n` {
				s.line++
			}
			continue
		}
		// skip `//` line comments up to the end of the line
		if c == `/` && s.pos + 1 < s.text.len && s.text[s.pos + 1] == `/` {
			for s.pos < s.text.len && s.text[s.pos] != `\n` {
				s.pos++
			}
			continue
		}
		if is_name_alpha(c) {
			name := s.create_ident()
			if name == 'Module' {
				s.tokenize(.module_keyword, name)
				continue
			} else if s.pos < s.text.len && s.text[s.pos] == `:` {
				s.pos++
				s.tokenize(.field_key, name + ':')
				continue
			} else {
				s.tokenize(.ident, name)
				continue
			}
		}
		if c.is_digit() {
			s.tokenize(.number, s.create_number())
			continue
		}
		if c in [`'`, `\"`] && !s.peek_char(`\\`) {
			s.pos++
			str := s.create_string(c)
			if s.pos < s.text.len { s.pos++ }
			s.tokenize(.str, str)
			continue
		}
		s.pos++
		match c {
			`{` { s.tokenize(.lcbr, c.ascii_str()) }
			`}` { s.tokenize(.rcbr, c.ascii_str()) }
			`[` { s.tokenize(.labr, c.ascii_str()) }
			`]` { s.tokenize(.rabr, c.ascii_str()) }
			`:` { s.tokenize(.colon, c.ascii_str()) }
			`,` { s.tokenize(.comma, c.ascii_str()) }
			else { s.tokenize(.unknown, c.ascii_str()) }
		}
	}
	s.tokenize(.eof, 'eof')
}

// token_at returns the token at an index, or `.eof` past the end of the tokens.
fn token_at(tokens []Token, i int) Token {
	if i >= 0 && i < tokens.len { return tokens[i] }
	line := if tokens.len > 0 { tokens[tokens.len - 1].line } else { 0 }
	return Token{ typ: .eof, val: 'eof', line: line }
}

fn get_array_content(tokens []Token, st_idx int, allow_legacy_dependencies bool) !([]string, int) {
	if st_idx < 0 || st_idx >= tokens.len || tokens[st_idx].typ != .labr {
		return error('${err_label} not a valid array, at line ${token_at(tokens, st_idx).line}')
	}
	mut vals := []string{}
	mut idx := st_idx + 1
	for idx < tokens.len {
		tok := tokens[idx]
		if tok.typ == .rabr {
			return vals, idx + 1
		}
		if tok.typ !in [.str, .ident, .field_key] || (tok.typ != .str && !allow_legacy_dependencies) {
			return error('${err_label} invalid token "${tok.val}", at line ${tok.line}')
		}
		mut value := tok.val
		idx++
		if allow_legacy_dependencies {
			mut has_version := tok.typ == .field_key
			if has_version {
				value = value.trim_right(':')
			} else if idx < tokens.len && tokens[idx].typ == .colon {
				has_version = true
				idx++
			}
			if has_version {
				// Manifest.dependencies stores names only, so ignore legacy version values.
				if idx >= tokens.len || tokens[idx].typ !in [.str, .number] {
					found := token_at(tokens, idx)
					return error('${err_label} invalid token "${found.val}", at line ${found.line}')
				}
				idx++
			}
		}
		vals << value
		if idx < tokens.len && tokens[idx].typ == .comma {
			idx++
		} else if idx >= tokens.len || tokens[idx].typ != .rabr {
			found := token_at(tokens, idx)
			return error('${err_label} invalid separator "${found.val}", at line ${tok.line}')
		}
	}
	return error('${err_label} unterminated array')
}

fn (mut p Parser) parse() !Manifest {
	if p.scanner.text.len == 0 {
		return error('${err_label} no content.')
	}
	p.scanner.scan_all()
	tokens := p.scanner.tokens
	mut mn := Manifest{}
	if token_at(tokens, 0).typ != .module_keyword {
		return error('${err_label} v.mod files should start with Module, at line ${token_at(tokens, 0).line}')
	}
	mut i := 1
	for i < tokens.len {
		tok := token_at(tokens, i)
		match tok.typ {
			.lcbr {
				if token_at(tokens, i + 1).typ !in [.field_key, .rcbr] {
					return error('${err_label} invalid content after opening brace, at line ${tok.line}')
				}
				i++
				continue
			}
			.rcbr {
				break
			}
			.field_key {
				field_name := tok.val.trim_right(':')
				if i + 1 >= tokens.len {
					return error('${err_label} missing value for field "${field_name}"')
				}
				if field_name in ['require_vprod', 'value_semantics'] {
					value := token_at(tokens, i + 1)
					if value.typ != .ident || value.val !in ['true', 'false'] {
						return error('${err_label} value of field "${field_name}" must be a boolean, at line ${tok.line}')
					}
					if field_name == 'require_vprod' {
						mn.require_vprod = value.val == 'true'
					} else {
						mn.value_semantics = value.val == 'true'
					}
					i += 2
					continue
				}
				if field_name == 'memory' {
					value := token_at(tokens, i + 1)
					if value.typ !in [.str, .ident]
						|| (value.val != '' && value.val !in valid_memory_models) {
						choices := valid_memory_models.map("'${it}'").join(', ')
						return error('${err_label} value of field "memory" must be one of ${choices}, at line ${tok.line}')
					}
					mn.memory = value.val
					i += 2
					continue
				}
				if token_at(tokens, i + 1).typ !in [.str, .labr]
					&& !(field_name == 'catalog' && token_at(tokens, i + 1).typ == .lcbr) {
					return error('${err_label} value of field "${field_name}" must be either string or an array of strings, at line ${tok.line}')
				}
				field_value := token_at(tokens, i + 1).val
				match field_name {
					'name' {
						mn.name = field_value
					}
					'base_url' {
						mn.base_url = field_value
					}
					'version' {
						mn.version = field_value
					}
					'license' {
						mn.license = field_value
					}
					'repo_url' {
						mn.repo_url = field_value
					}
					'repo_branch' {
						mn.repo_branch = field_value
					}
					'description' {
						mn.description = field_value
					}
					'author' {
						mn.author = field_value
					}
					'backend' {
						mn.backend = field_value
					}
					'dependencies' {
						deps, idx := get_array_content(tokens, i + 1, true)!
						mn.dependencies = deps
						i = idx
						continue
					}
					'catalog' {
						if token_at(tokens, i + 1).typ != .lcbr {
							return error('${err_label} value of field "catalog" must be an object, at line ${tok.line}')
						}
						mut catalog := map[string]string{}
						mut j := i + 2
						for j < tokens.len && token_at(tokens, j).typ != .rcbr {
							mut key := ''
							if token_at(tokens, j).typ == .field_key {
								key = token_at(tokens, j).val.trim_right(':')
								j++
							} else if token_at(tokens, j).typ == .str && j + 1 < tokens.len && token_at(tokens, j + 1).typ == .colon {
								key = token_at(tokens, j).val
								j += 2
							} else {
								return error('${err_label} invalid catalog entry at line ${token_at(tokens, j).line}')
							}
							if key == '' || key in catalog {
								return error('${err_label} empty or duplicate catalog key "${key}"')
							}
							if j >= tokens.len || token_at(tokens, j).typ != .str {
								return error('${err_label} catalog value for "${key}" must be a string')
							}
							catalog[key] = token_at(tokens, j).val
							j++
							if j < tokens.len && token_at(tokens, j).typ == .comma { j++ }
						}
						if j >= tokens.len {
							return error('${err_label} unterminated catalog object')
						}
						if j + 1 >= tokens.len {
							return error('${err_label} unterminated Module object after catalog')
						}
						mn.catalog = catalog
						i = j + 1
						continue
					}
					'workspaces' {
						ws, idx := get_array_content(tokens, i + 1, false)!
						mn.workspaces = ws
						i = idx
						continue
					}
					else {
						if token_at(tokens, i + 1).typ == .labr {
							vals, idx := get_array_content(tokens, i + 1, false)!
							mn.unknown[field_name] = vals
							i = idx
							continue
						}
						mn.unknown[field_name] = [field_value]
					}
				}

				i += 2
				continue
			}
			.comma {
				if i < 1 || token_at(tokens, i - 1).typ !in [.str, .rabr, .rcbr, .ident]
					|| token_at(tokens, i + 1).typ != .field_key {
					return error('${err_label} invalid comma placement, at line ${tok.line}')
				}
				i++
				continue
			}
			else {
				return error('${err_label} invalid token "${tok.val}", at line ${tok.line}')
			}
		}
	}
	return mn
}
