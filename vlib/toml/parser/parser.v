// Copyright (c) 2021 Lars Pontoppidan. All rights reserved.
// Use of this source code is governed by an MIT license
// that can be found in the LICENSE file.
module parser

import toml.ast
import toml.checker
import toml.decoder
import toml.util
import toml.token
import toml.scanner

pub const all_formatting = [token.Kind.whitespace, .tab, .cr, .nl]
pub const space_formatting = [token.Kind.whitespace, .tab]
pub const keys_and_space_formatting = [token.Kind.whitespace, .tab, .minus, .bare, .quoted, .boolean,
	.number, .underscore]

// max_nesting_depth guards the `value_into` recursion of nested arrays and
// inline tables: the C/WASM backends run on a fixed-size stack, which the
// parser's mutual recursion can exhaust at a few thousand nesting levels
// (measured ~4,400 arrays / ~2,800 inline tables on an 8 MiB main-thread
// stack). 1024 keeps the 1001-level valid fixtures of the external TOML
// test suites parseable while leaving stack headroom. See issue #31946.
const max_nesting_depth = 1024

type DottedKey = []string

// str returns the dotted key as a string.
pub fn (dk DottedKey) str() string {
	return dk.join('.')
}

// starts_with returns true if the dotted key starts with the same key entries as `target`.
fn (dk DottedKey) starts_with(target DottedKey) bool {
	if dk.len >= target.len {
		for i := 0; i < target.len; i++ {
			if dk[i] != target[i] {
				return false
			}
		}
		return true
	}
	return false
}

// Parser contains the necessary fields for keeping the state of the parsing process.
pub struct Parser {
pub:
	config Config
mut:
	scanner   &scanner.Scanner = unsafe { nil }
	prev_tok  token.Token
	tok       token.Token
	peek_tok  token.Token
	tokens    []token.Token // To be able to peek more than one token ahead.
	skip_next bool
	// The root map (map is called table in TOML world)
	root_map                          map[string]ast.Value
	root_map_key                      DottedKey
	value_is_immutable                bool
	immutables                        []KeyIndex = [KeyIndex{}] // root, then one index per inline table
	explicit_declared                 KeyIndex
	explicit_declared_array_of_tables KeyIndex
	implicit_declared                 KeyIndex
	// Array of Tables state
	last_aot       DottedKey
	last_aot_index int
	// nesting_depth is the depth of nested arrays/inline tables reached by
	// the current value_into chain; see max_nesting_depth.
	nesting_depth int
	// Root of the tree
	ast_root &ast.Root = &ast.Root{}
}

// Config is used to configure a Parser instance.
// `run_checks` is used to en- or disable running of the strict `checker.Checker` type checks.
// `decode_values` is used to en- or disable decoding of values with the `decoder.Decoder`.
pub struct Config {
pub:
	scanner       &scanner.Scanner = unsafe { nil }
	run_checks    bool             = true
	decode_values bool             = true
}

// new_parser returns a new, stack allocated, `Parser`.
pub fn new_parser(config Config) Parser {
	return Parser{
		config:  config
		scanner: config.scanner
	}
}

// init initializes the parser.
pub fn (mut p Parser) init() ! {
	p.root_map = map[string]ast.Value{}
	p.next()!
}

// run_checker validates the parsed `ast.Value` nodes in the
// the generated AST.
fn (mut p Parser) run_checker() ! {
	if p.config.run_checks {
		chckr := checker.Checker{
			scanner: p.scanner
		}
		chckr.check(&p.ast_root.table)!
		for comment in p.ast_root.comments {
			chckr.check_comment(comment)!
		}
	}
}

// run_decoder decodes values in the parsed `ast.Value` nodes in the
// the generated AST.
fn (mut p Parser) run_decoder() ! {
	if p.config.decode_values {
		dcoder := decoder.Decoder{
			scanner: p.scanner
		}
		dcoder.decode(mut p.ast_root.table)!
	}
}

// parse starts parsing the input and returns the root
// of the generated AST.
pub fn (mut p Parser) parse() !&ast.Root {
	if p.immutables.len == 0 {
		p.immutables << KeyIndex{}
	}
	defer {
		p.immutables[0].free()
		unsafe { p.immutables.free() }
		p.explicit_declared.free()
		p.explicit_declared_array_of_tables.free()
		p.implicit_declared.free()
		unsafe { p.tokens.free() }
	}
	p.init()!
	p.root_table()!
	// The AST keeps the parsed table after the parser is gone, so transfer the
	// map storage instead of leaving `root_map` as a second owner that ownership
	// cleanup would free (and with it the returned AST).
	p.ast_root.table = p.root_map.move()
	p.run_checker()!
	p.run_decoder()!
	return p.ast_root
}

// next forwards the parser to the next token.
fn (mut p Parser) next() ! {
	p.prev_tok = p.tok
	p.tok = p.peek_tok
	if p.tokens.len == 0 {
		p.peek_tok = p.scanner.scan()!
		return
	}
	p.peek_tok = p.tokens.first()
	p.tokens.delete(0)
}

// peek peeks forward `n` tokens.
// peek returns `.unknown` if it can not peek ahead long enough.
fn (mut p Parser) peek(n int) !token.Token {
	if n < 0 {
		return error(@MOD + '.' + @STRUCT + '.' + @FN + ' peeking backwards is not supported.')
	}
	if n == 0 {
		return p.peek_tok
	}
	if n <= p.tokens.len {
		return p.tokens[n - 1]
	}
	mut token_ := token.Token{}
	count := n - p.tokens.len
	util.printdbg(@MOD + '.' + @STRUCT + '.' + @FN, 'buffering ${count} tokens...')
	for p.tokens.len < n {
		token_ = p.scanner.scan()!
		p.tokens << token_
		if token_.kind == .eof {
			break
		}
	}
	return token_
}

// check forwards the parser to the next token if the current
// token's `Kind` is equal that of `check_token`.
fn (mut p Parser) check(check_token token.Kind) ! {
	if p.tok.kind == check_token {
		p.next()!
	} else {
		return error(@MOD + '.' + @STRUCT + '.' + @FN +
			' expected token "${check_token}" but found "${p.tok.kind}" in this (excerpt): "...${p.excerpt()}..."')
	}
}

// peek_for_correct_line_ending_or_fail peeks past any formatting tokens
// and return an error if the next token is not one of [.cr, .nl, .hash, .eof].
fn (mut p Parser) peek_for_correct_line_ending_or_fail() ! {
	// Disallow anything else than [.cr, .nl, .hash, .eof] after any space formatting.
	peek_tok, _ := p.peek_over(1, space_formatting)!
	if peek_tok.kind !in [.cr, .nl, .hash, .eof] {
		p.next()! // Forward to the peek_tok
		return error(@MOD + '.' + @STRUCT + '.' + @FN +
			' unexpected EOL "${p.tok.kind}" "${p.tok.lit}" expected one of [.cr, .nl, .hash, .eof] at this (excerpt): "...${p.excerpt()}..."')
	}
}

// check_one_of forwards the parser to the next token if the current
// token's `Kind` can be found in `tokens`. Otherwise it returns an error.
fn (mut p Parser) check_one_of(tokens []token.Kind) ! {
	if p.tok.kind in tokens {
		p.next()!
	} else {
		return error(@MOD + '.' + @STRUCT + '.' + @FN +
			' expected one of ${tokens} but found "${p.tok.kind}" in this (excerpt): "...${p.excerpt()}..."')
	}
}

// ignore_while forwards the parser to the next token as long as the current
// token's `Kind` can be found in `tokens`. This is helpful for ignoring
// a stream of formatting tokens.
fn (mut p Parser) ignore_while(tokens []token.Kind) ! {
	for p.tok.kind in tokens {
		util.printdbg(@MOD + '.' + @STRUCT + '.' + @FN, 'ignoring "${p.tok.kind}" ...')
		p.next()!
	}
}

// ignore_while_peek forwards the parser to the next token as long as `peek_tok`
// token's `Kind` can be found in `tokens`. This is helpful for ignoring
// a stream of formatting tokens.
// In contrast to `ignore_while`, `ignore_while_peek` compares on `peek_tok` this is
// sometimes necessary since not all parser calls forward using the `next()` call.
fn (mut p Parser) ignore_while_peek(tokens []token.Kind) ! {
	for p.peek_tok.kind in tokens {
		util.printdbg(@MOD + '.' + @STRUCT + '.' + @FN, 'eating "${p.tok.kind}" ...')
		p.next()!
	}
}

// peek_over peeks ahead from token starting at `i` skipping over
// any `token.Kind`s found in `tokens`. `peek_over` returns the next token *not*
// found in `tokens`.
fn (mut p Parser) peek_over(i int, tokens []token.Kind) !(token.Token, int) {
	mut peek_tok := p.peek_tok

	// Peek ahead as far as we can from token at `i` while the peeked
	// token is found in `tokens`.
	mut peek_i := i
	for peek_tok.kind in tokens {
		peek_tok = p.peek(peek_i)!
		peek_i++
	}
	return peek_tok, peek_i
}

fn (mut p Parser) peek_token_at(offset int) !token.Token {
	if offset == 0 {
		return p.peek_tok
	}
	return p.peek(offset)!
}

fn quoted_from_token(tok token.Token) ast.Quoted {
	if tok.lit.len < 2 {
		return ast.Quoted{
			text: tok.lit
			pos:  tok.pos()
		}
	}
	quote := tok.lit[0]
	is_multiline := tok.lit.len >= 6 && tok.lit[1] == quote && tok.lit[2] == quote
	mut lit := tok.lit[1..tok.lit.len - 1]
	if is_multiline {
		lit = tok.lit[3..tok.lit.len - 3]
		if lit.len > 0 && lit[0] == `\n` {
			lit = lit[1..]
		}
	}
	return ast.Quoted{
		text:         lit
		pos:          tok.pos()
		quote:        quote
		is_multiline: is_multiline
	}
}

fn (mut p Parser) decoded_quoted_key_lit(tok token.Token) !string {
	mut quoted := quoted_from_token(tok)
	if p.config.run_checks {
		if quoted.is_multiline {
			return error(@MOD + '.' + @STRUCT + '.' + @FN +
				' multiline string as key is not allowed. (excerpt): "...${p.scanner.excerpt(tok.pos, 10)}..."')
		}
		chckr := checker.Checker{
			scanner: p.scanner
		}
		chckr.check_quoted(quoted)!
	}
	if p.config.decode_values {
		decoder.decode_quoted_escapes(mut quoted)!
	}
	return quoted.text
}

fn (mut p Parser) peek_key_at(offset int) !(string, int, bool) {
	tok := p.peek_token_at(offset)!
	match tok.kind {
		.quoted {
			return p.decoded_quoted_key_lit(tok)!, offset + 1, true
		}
		.bare, .boolean, .number, .minus, .underscore {
			mut lit := tok.lit
			mut next_offset := offset + 1
			for {
				next_tok := p.peek_token_at(next_offset)!
				if next_tok.kind !in [.bare, .boolean, .minus, .number, .underscore] {
					break
				}
				lit += next_tok.lit
				next_offset++
			}
			return lit, next_offset, true
		}
		else {
			return '', offset, false
		}
	}
}

fn (mut p Parser) peek_dotted_key_after_lsbr() !DottedKey {
	mut dotted_key := DottedKey([]string{})
	mut offset := 0
	for {
		tok := p.peek_token_at(offset)!
		if tok.kind !in space_formatting {
			break
		}
		offset++
	}
	for {
		key, next_offset, ok := p.peek_key_at(offset)!
		if !ok {
			break
		}
		dotted_key << key
		offset = next_offset
		for {
			tok := p.peek_token_at(offset)!
			if tok.kind !in space_formatting {
				break
			}
			offset++
		}
		tok := p.peek_token_at(offset)!
		if tok.kind != .period {
			break
		}
		offset++
		for {
			next_tok := p.peek_token_at(offset)!
			if next_tok.kind !in space_formatting {
				break
			}
			offset++
		}
	}
	return dotted_key
}

// is_at returns true if the token kind is equal to `expected_token`.
fn (mut p Parser) is_at(expected_token token.Kind) bool {
	return p.tok.kind == expected_token
}

// expect will error if the token kind is not equal to `expected_token`.
fn (mut p Parser) expect(expected_token token.Kind) ! {
	if p.tok.kind == expected_token {
		return
	} else {
		return error(@MOD + '.' + @STRUCT + '.' + @FN +
			' expected token "${expected_token}" but found "${p.tok.kind}" in this text "...${p.excerpt()}..."')
	}
}

// build_abs_dotted_key returns the absolute dotted key path.
fn (p &Parser) build_abs_dotted_key(key DottedKey) DottedKey {
	if p.root_map_key.len > 0 {
		mut abs_dotted_key := DottedKey([]string{})
		abs_dotted_key << p.root_map_key
		abs_dotted_key << key
		return abs_dotted_key
	}
	return key
}

// todo_msvc_astring2dkey worksaround a MSVC compile error.
// TODO: remove.
fn todo_msvc_astring2dkey(s []string) DottedKey {
	return s
}

// check_immutable returns an error if `key` has been declared as immutable.
fn (p &Parser) check_immutable(key DottedKey) ! {
	if p.immutables[p.immutables.len - 1].has(key) {
		return error(@MOD + '.' + @STRUCT + '.' + @FN +
			' key `${key.str()}` is immutable. Unexpected mutation at "${p.tok.kind}" "${p.tok.lit}" in this (excerpt): "...${p.excerpt()}..."')
	}
}

fn (p &Parser) check_table_path(key DottedKey) ! {
	if p.immutables[p.immutables.len - 1].keys.len == 0 {
		return
	}
	for end in 1 .. key.len + 1 {
		prefix := DottedKey(unsafe { key[..end] })
		p.check_immutable(prefix)!
	}
}

// check_explicitly_declared returns an error if `key` has been explicitly declared.
fn (p &Parser) check_explicitly_declared(key DottedKey) ! {
	if p.explicit_declared.has(key) {
		return error(@MOD + '.' + @STRUCT + '.' + @FN +
			' key `${key.str()}` is already explicitly declared. Unexpected redeclaration at "${p.tok.kind}" "${p.tok.lit}" in this (excerpt): "...${p.excerpt()}..."')
	}
}

// check_explicitly_declared_array_of_tables returns an error if `key` has been
// explicitly declared as an array of tables.
fn (p &Parser) check_explicitly_declared_array_of_tables(key DottedKey) ! {
	if p.explicit_declared_array_of_tables.has(key) {
		return error(@MOD + '.' + @STRUCT + '.' + @FN +
			' key `${key.str()}` is already an explicitly declared array of tables. Unexpected redeclaration at "${p.tok.kind}" "${p.tok.lit}" in this (excerpt): "...${p.excerpt()}..."')
	}
}

// check_implicitly_declared returns an error if `key` has been implicitly declared.
fn (p &Parser) check_implicitly_declared(key DottedKey) ! {
	if p.implicit_declared.has(key) {
		return error(@MOD + '.' + @STRUCT + '.' + @FN +
			' key `${key.str()}` is already implicitly declared. Unexpected redeclaration at "${p.tok.kind}" "${p.tok.lit}" in this (excerpt): "...${p.excerpt()}..."')
	}
}

// find_table returns a shared reference to the current root table, allocating missing segments.
// The returned heap header shares table storage without borrowing an inline value's address.
@[manualfree]
pub fn (mut p Parser) find_table() !&map[string]ast.Value {
	table := p.find_table_view()!
	return &table
}

// find_sub_table returns a shared reference to a subtable relative to the current root table.
// Missing dotted-key segments are allocated before the reference is returned.
@[manualfree]
pub fn (mut p Parser) find_sub_table(key DottedKey) !&map[string]ast.Value {
	table := p.find_sub_table_view(key)!
	return &table
}

// find_in_table returns a shared reference to the dotted-key table within table.
// Missing segments are allocated, and the returned heap header shares their storage.
@[manualfree]
pub fn (mut p Parser) find_in_table(mut table map[string]ast.Value, key DottedKey) !&map[string]ast.Value {
	view := p.find_in_table_view(mut table, key)!
	return &view
}

// find_table returns a map sharing the table storage if found in the *root* table given a "dotted" key (`a.b.c`).
// If some segments of the key does not exist in the root table find_table will
// allocate a new map for each segment. This behavior is needed because you can
// reference maps by multiple keys "dotted" (separated by "." periods) in TOML documents.
// See also `find_in_table`.
fn (mut p Parser) find_table_view() !map[string]ast.Value {
	util.printdbg(@MOD + '.' + @STRUCT + '.' + @FN,
		'locating "${p.root_map_key}" in map ${ptr_str(p.root_map)}')
	// Also walk the empty path. Returning a local map directly makes
	// autofree clone the root, so top-level values never reach the AST.
	mut t := unsafe { p.root_map }
	return p.find_in_table_view(mut t, p.root_map_key)
}

// allocate_table allocates all tables in "dotted" `key` (`a.b.c`) in the *root* table.
pub fn (mut p Parser) allocate_table(key DottedKey) ! {
	util.printdbg(@MOD + '.' + @STRUCT + '.' + @FN,
		'allocating "${key}" in map ${ptr_str(p.root_map)}')
	mut t := unsafe { p.root_map }
	if key.len == 0 {
		return
	}
	p.allocate_in_table(mut t, key)!
}

// sub_table_key returns the logic parts of a dotted key (`a.b.c`) for
// use with the `find_sub_table` method.
pub fn (mut p Parser) sub_table_key(key DottedKey) (DottedKey, DottedKey) {
	last := DottedKey([key.last()])
	first := DottedKey(key[..key.len - 1])
	return first, last
}

// find_sub_table returns a map sharing the table storage if found in the *root* table given a "dotted" key (`a.b.c`).
// If some segments of the key does not exist in the input map find_sub_table will
// allocate a new map for the segment. This behavior is needed because you can
// reference maps by multiple keys "dotted" (separated by "." periods) in TOML documents.
// See also `find_in_table`.
fn (mut p Parser) find_sub_table_view(key DottedKey) !map[string]ast.Value {
	mut ky := DottedKey([]string{})
	ky << p.root_map_key
	ky << key
	if p.root_map_key.len == 0 {
		ky = key
	}
	util.printdbg(@MOD + '.' + @STRUCT + '.' + @FN,
		'locating "${ky}" in map ${ptr_str(p.root_map)}')
	mut t := unsafe { p.root_map }
	if ky.len == 0 {
		return t
	}

	return p.find_in_table_view(mut t, ky)
}

// find_in_table returns a map sharing the table storage if found in `table` given a "dotted" key (`a.b.c`).
// If some segments of the key does not exist in the input map find_in_table will
// allocate a new map for the segment. This behavior is needed because you can
// reference maps by multiple keys "dotted" (separated by "." periods) in TOML documents.
// A segment naming an array of tables selects its last table, as table headers do.
fn (mut p Parser) find_in_table_view(mut table map[string]ast.Value, key DottedKey) !map[string]ast.Value {
	return p.find_in_table_path(mut table, key, true)
}

// find_key_table_view returns a map sharing the storage of the table that the
// dotted key `key` (`a.b.c`) of a key/value pair names in `table`, allocating
// missing segments. Unlike table headers, dotted keys never enter an array of
// tables or a static array, so such a segment is an error.
fn (mut p Parser) find_key_table_view(mut table map[string]ast.Value, key DottedKey) !map[string]ast.Value {
	return p.find_in_table_path(mut table, key, false)
}

// find_in_table_path walks `key` from `table`, allocating missing segments.
// With `enter_arrays`, a segment naming an array selects its last element.
// The returned map shares `table`'s storage: it is a view, not an owned copy,
// so ownership cleanup must not drop it (same reason as `array_of_tables`).
@[manualfree]
fn (mut p Parser) find_in_table_path(mut table map[string]ast.Value, key DottedKey, enter_arrays bool) !map[string]ast.Value {
	mut cursor := &table
	for part in key {
		// Each view borrows the table at this depth.
		mut current := unsafe { *cursor }
		if part !in current {
			current[part] = map[string]ast.Value{}
		}
		value := unsafe { &current[part] }
		if enter_arrays && value is []ast.Value && value.len == 0 {
			return error('empty array of tables `${part}`')
		}
		selected := if enter_arrays && value is []ast.Value {
			unsafe { &value[value.len - 1] }
		} else {
			value
		}
		if selected !is map[string]ast.Value {
			return error(@MOD + '.' + @STRUCT + '.find_in_table' +
				' "${part}" in "${key}" is not a map but `${selected.type_name()}`')
		}
		cursor = &(selected as map[string]ast.Value)
	}
	// The caller needs a view into the original table.
	return unsafe { *cursor }
}

// is_all_tables returns `true` if *all* entries in `dotted_key` (`a.b.c`) are tables (`map[string]ast.Value`), `false` otherwise.
// `current` is a view of `table`'s storage, not an owned copy.
@[manualfree]
fn is_all_tables(table map[string]ast.Value, dotted_key DottedKey) bool {
	if dotted_key.len == 0 {
		return false
	}
	// The cursor advances without modifying the input table.
	mut cursor := unsafe { &table }
	for key in dotted_key {
		value := unsafe { &(*cursor)[key] or { return false } }
		if value !is map[string]ast.Value {
			return false
		}
		cursor = &(value as map[string]ast.Value)
	}
	return true
}

// find_array_of_tables returns an array if found in the root table based on the parser's
// last encountered "Array Of Tables" key.
// If the state key does not exist find_array_in_table will return an error.
pub fn (mut p Parser) find_array_of_tables() ![]ast.Value {
	mut t := unsafe { p.root_map }
	key := if p.last_aot.len > 1 {
		DottedKey([p.last_aot[0]])
	} else {
		p.last_aot
	}
	util.printdbg(@MOD + '.' + @STRUCT + '.' + @FN, 'locating "${key}" in map ${ptr_str(t)}')
	if val := t[key.str()] {
		util.printdbg(@MOD + '.' + @STRUCT + '.' + @FN, 'found key "${key}" in ${t.keys()}')
		if val is []ast.Value {
			return val
		}
	}

	return error(@MOD + '.' + @STRUCT + '.' + @FN + 'no key `${key}` found in map ${ptr_str(t)}"')
}

// allocate_in_table allocates all tables in "dotted" `key` (`a.b.c`) in `table`.
// As in a table header, a segment before the last that names an array of tables
// selects its last table, but the last segment must name a table: `[[a]]` followed
// by `[a]` redeclares `a`.
@[manualfree]
pub fn (mut p Parser) allocate_in_table(mut table map[string]ast.Value, key DottedKey) ! {
	if key.len == 0 {
		return
	}
	parent_key, _ := p.sub_table_key(key)
	// The parent is part of the input table.
	mut parent := unsafe { p.find_in_table_view(mut table, parent_key)! }
	last := key.last()
	if last !in parent {
		parent[last] = map[string]ast.Value{}
		return
	}
	value := parent[last] or { return }
	if value !is map[string]ast.Value {
		return error(@MOD + '.' + @STRUCT + '.' + @FN +
			' "${last}" in "${key}" is not a table but `${value.type_name()}`')
	}
}

// dotted_key returns a string of the next tokens parsed as
// sub/nested/path keys (e.g. `a.b.c`). In TOML, this form of key is referred to as a "dotted" key.
pub fn (mut p Parser) dotted_key() !DottedKey {
	util.printdbg(@MOD + '.' + @STRUCT + '.' + @FN, 'parsing dotted key...')
	key := p.key()!
	p.ignore_while_peek(space_formatting)!
	// Each component outlives the temporary ast.Key that produced it.
	mut dotted_key := DottedKey([key.str()])
	for p.peek_tok.kind == .period {
		p.next()! // .
		p.check(.period)!
		p.ignore_while(space_formatting)!
		next_key := p.key()!
		dotted_key << next_key.str()
		p.ignore_while_peek(space_formatting)!
	}
	p.next()!
	util.printdbg(@MOD + '.' + @STRUCT + '.' + @FN,
		'parsed dotted key `${dotted_key}` now at "${p.tok.kind}" "${p.tok.lit}"')
	return dotted_key
}

// root_table parses next tokens into the root map of `ast.Value`s.
// The V `map` type is corresponding to a "table" in TOML.
// The table views it writes through share `root_map`'s storage, so ownership
// cleanup must not drop them (same reason as `array_of_tables`).
@[manualfree]
pub fn (mut p Parser) root_table() ! {
	util.printdbg(@MOD + '.' + @STRUCT + '.' + @FN, 'parsing root table...')

	for p.tok.kind != .eof {
		if !p.skip_next {
			p.next()!
		} else {
			p.skip_next = false
		}

		util.printdbg(@MOD + '.' + @STRUCT + '.' + @FN,
			'parsing token "${p.tok.kind}" "${p.tok.lit}"')
		match p.tok.kind {
			.hash {
				c := p.comment()
				p.ast_root.comments << c
				util.printdbg(@MOD + '.' + @STRUCT + '.' + @FN, 'skipping comment "${c.text}"')
			}
			.whitespace, .tab, .nl, .cr {
				util.printdbg(@MOD + '.' + @STRUCT + '.' + @FN,
					'skipping formatting "${p.tok.kind}" "${p.tok.lit}"')
				continue
			}
			.bare, .boolean, .quoted, .number, .minus, .underscore {
				// Peek forward as far as we can skipping over space formatting tokens.
				peek_tok, _ := p.peek_over(1, keys_and_space_formatting)!

				if peek_tok.kind == .period {
					dotted_key, val := p.dotted_key_value()!

					sub_table, key := p.sub_table_key(dotted_key)

					if is_all_tables(p.root_map, dotted_key) {
						return error(@MOD + '.' + @STRUCT + '.' + @FN +
							' key `${dotted_key.str()}` is already declared. Unexpected redeclaration at "${p.tok.kind}" "${p.tok.lit}" in this (excerpt): "...${p.excerpt()}..."')
					}

					absolute_key := p.build_abs_dotted_key(sub_table)
					if p.explicit_declared.has(absolute_key) {
						return error(@MOD + '.' + @STRUCT + '.' + @FN +
							' key `${sub_table}` has already been explicitly declared. Unexpected redeclaration at "${p.tok.kind}" "${p.tok.lit}" in this (excerpt): "...${p.excerpt()}..."')
					}
					if p.explicit_declared.has_parent(absolute_key, p.root_map_key) {
						return error(@MOD + '.' + @STRUCT + '.' + @FN +
							' key `${dotted_key}` has already been explicitly declared. Unexpected redeclaration at "${p.tok.kind}" "${p.tok.lit}" in this (excerpt): "...${p.excerpt()}..."')
					}

					// Register implicit declaration
					mut dotted_key_copy := dotted_key.clone()
					dotted_key_copy.pop()
					implicit_keys := todo_msvc_astring2dkey(dotted_key_copy)
					mut abs_dotted_key := p.build_abs_dotted_key(implicit_keys)
					if !p.implicit_declared.has(abs_dotted_key) {
						p.implicit_declared.add(abs_dotted_key)
					}

					// Both views borrow storage owned by the parser.
					mut parent := unsafe { p.find_table_view()! }
					mut t := unsafe { p.find_key_table_view(mut parent, sub_table)! }
					util.printdbg(@MOD + '.' + @STRUCT + '.' + @FN,
						'setting "${key}" = ${val} in table ${ptr_str(t)}')
					t[key.str()] = val
				} else {
					p.ignore_while(space_formatting)!
					key, val := p.key_value()!

					// The parser owns the table storage.
					mut t := unsafe { p.find_table_view()! }
					util.printdbg(@MOD + '.' + @STRUCT + '.' + @FN,
						'setting "${key.str()}" = ${val} in table ${ptr_str(t)}')
					key_str := key.str()
					if _ := t[key_str] {
						return error(@MOD + '.' + @STRUCT + '.' + @FN +
							' key "${key}" is already initialized with a value. At "${p.tok.kind}" "${p.tok.lit}" in this (excerpt): "...${p.excerpt()}..."')
					}
					t[key_str] = val
				}
				p.peek_for_correct_line_ending_or_fail()!
			}
			.lsbr {
				p.check(.lsbr)! // '[' bracket
				mut peek_tok := p.peek_tok

				// Disallow `[ [table]]`
				if p.tok.kind in space_formatting {
					peek_tok, _ = p.peek_over(1, space_formatting)!
					if peek_tok.kind == .lsbr {
						return error(@MOD + '.' + @STRUCT + '.' + @FN +
							' unexpected "${p.tok.kind}" "${p.tok.lit}" at this (excerpt): "...${p.excerpt()}..."')
					}
				}

				// Allow `[ d.e.f]`
				p.ignore_while(space_formatting)!

				// Peek forward as far as we can skipping over space formatting tokens.
				peek_tok, _ = p.peek_over(1, keys_and_space_formatting)!

				if p.tok.kind == .lsbr {
					// Parse `[[table]]`
					p.array_of_tables(mut &p.root_map)!

					p.skip_next = true // skip calling p.next() in coming iteration
					util.printdbg(@MOD + '.' + @STRUCT + '.' + @FN,
						'leaving double bracket at "${p.tok.kind}" "${p.tok.lit}". NEXT is "${p.peek_tok.kind} "${p.peek_tok.lit}"')
				} else if peek_tok.kind == .period {
					// Parse `[d.e.f]`
					dotted_key := p.dotted_key()!

					// So apparently TOML is a *very* key context sensitive language...
					// [[table]]   <- parsed previously
					//   ...
					// [table.key] <- parser is here
					//
					// `table.key` now shape shifts into being a *double array of tables* key...
					// ... but with a different set of rules - making it hard to reuse the code we already have for that ...
					// See `testdata/array_of_tables_edge_case_<N>_test.toml` for the type of constructs parsed.
					if p.last_aot.len == 1 && dotted_key.len > 1
						&& dotted_key[0] == p.last_aot.str() {
						// Disallow re-declaring the key
						p.check_explicitly_declared_array_of_tables(dotted_key)!
						p.check(.rsbr)!
						p.ignore_while(space_formatting)!
						arr := p.find_array_of_tables()!
						if val := arr[p.last_aot_index] {
							if val is map[string]ast.Value {
								mut m := map[string]ast.Value{}
								previous_key := p.root_map_key
								p.check_table_path(dotted_key)!
								p.root_map_key = dotted_key
								p.table_contents(mut m)!
								p.root_map_key = previous_key
								unsafe {
									mut mut_val := &val
									if dotted_key.len == 2 {
										// [table.key]
										mut_val[dotted_key[1].str()] = m
									} else {
										// [table.key.key.etc]
										mut dotted_key_copy := dotted_key.clone()
										dotted_key_copy.delete(0)
										new_key := todo_msvc_astring2dkey(dotted_key_copy)
										sub_table, key := p.sub_table_key(new_key)
										t := p.find_in_table_view(mut mut_val, sub_table)!
										util.printdbg(@MOD + '.' + @STRUCT + '.' + @FN,
											'setting "${key}" = ${val} in table ${ptr_str(t)}')
										t[new_key.last().str()] = m
									}
								}
							} else {
								return error(@MOD + '.' + @STRUCT + '.' + @FN +
									' "${p.last_aot_index}" in array is not a map but `${typeof(val).name}`')
							}
						}
						continue
					}

					p.check_table_path(dotted_key)!

					if is_all_tables(p.root_map, dotted_key) {
						return error(@MOD + '.' + @STRUCT + '.' + @FN +
							' key `${dotted_key.str()}` is already declared. Unexpected redeclaration at "${p.tok.kind}" "${p.tok.lit}" in this (excerpt): "...${p.excerpt()}..."')
					}
					p.explicit_declared.add(dotted_key)

					p.ignore_while(space_formatting)!
					util.printdbg(@MOD + '.' + @STRUCT + '.' + @FN,
						'setting root map key to `${dotted_key}` at "${p.tok.kind}" "${p.tok.lit}"')
					p.root_map_key = dotted_key
					p.allocate_table(p.root_map_key)!
					p.expect(.rsbr)!
					p.peek_for_correct_line_ending_or_fail()!
				} else {
					// Parse `[key]`
					key := p.key()!
					dotted_key := DottedKey([key.text])

					p.check_implicitly_declared(dotted_key) or {
						p.check_explicitly_declared(dotted_key) or {
							if p.root_map[key.str()] or { ast.Bool{} } is map[string]ast.Value {
								// NOTE: Here we "undo" the implicit-explicit special case declaration for:
								// https://github.com/toml-lang/toml-test/blob/576db852/tests/invalid/table/array-implicit.toml
								// ... to make the following test pass:
								// https://github.com/toml-lang/toml-test/blob/229ce2e/tests/valid/table/array-implicit-and-explicit-after.toml
								p.undo_special_case_01(dotted_key)
							}
						}
					}
					// Disallow re-declaring the key
					p.check_explicitly_declared(dotted_key)!
					p.explicit_declared.add(dotted_key)

					// Allow [ key ]
					p.ignore_while(space_formatting)!

					util.printdbg(@MOD + '.' + @STRUCT + '.' + @FN,
						'setting root map key to `${dotted_key}` at "${p.tok.kind}" "${p.tok.lit}"')
					p.root_map_key = dotted_key
					p.allocate_table(p.root_map_key)!
					p.next()!
					p.ignore_while(space_formatting)!
					p.expect(.rsbr)!
					p.peek_for_correct_line_ending_or_fail()!
				}
			}
			.eof {
				return
			}
			else {
				return error(@MOD + '.' + @STRUCT + '.' + @FN +
					' could not parse "${p.tok.kind}" "${p.tok.lit}" in this (excerpt): "...${p.excerpt()}..."')
			}
		}
	}
}

// excerpt returns a string of the characters surrounding `Parser.tok.pos`
fn (p &Parser) excerpt() string {
	return p.scanner.excerpt(p.tok.pos, 10)
}

// table_contents parses next tokens into a map of `ast.Value`s.
// The V `map` type is corresponding to a "table" in TOML.
// The table views it writes through share `tbl`'s storage, so ownership
// cleanup must not drop them (same reason as `array_of_tables`).
@[manualfree]
pub fn (mut p Parser) table_contents(mut tbl map[string]ast.Value) ! {
	util.printdbg(@MOD + '.' + @STRUCT + '.' + @FN, 'parsing table contents...')

	for p.tok.kind != .eof {
		if p.peek_tok.kind == .lsbr {
			return
		}
		if !p.skip_next {
			p.next()!
		} else {
			p.skip_next = false
		}

		util.printdbg(@MOD + '.' + @STRUCT + '.' + @FN,
			'parsing token "${p.tok.kind}" "${p.tok.lit}"')
		match p.tok.kind {
			.hash {
				c := p.comment()
				p.ast_root.comments << c
				util.printdbg(@MOD + '.' + @STRUCT + '.' + @FN, 'skipping comment "${c.text}"')
			}
			.whitespace, .tab, .nl, .cr {
				util.printdbg(@MOD + '.' + @STRUCT + '.' + @FN,
					'skipping formatting "${p.tok.kind}" "${p.tok.lit}"')
				continue
			}
			.bare, .boolean, .quoted, .number, .minus, .underscore {
				// Peek forward as far as we can skipping over space formatting tokens.
				peek_tok, _ := p.peek_over(1, keys_and_space_formatting)!

				if peek_tok.kind == .period {
					dotted_key, val := p.dotted_key_value()!

					sub_table, key := p.sub_table_key(dotted_key)

					mut t := p.find_key_table_view(mut tbl, sub_table)!
					util.printdbg(@MOD + '.' + @STRUCT + '.' + @FN,
						'setting "${key}" = ${val} in table ${ptr_str(t)}')
					t[key.str()] = val
				} else {
					p.ignore_while(space_formatting)!
					key, val := p.key_value()!

					util.printdbg(@MOD + '.' + @STRUCT + '.' + @FN,
						'setting "${key.str()}" = ${val} in table ${ptr_str(tbl)}')
					key_str := key.str()
					if _ := tbl[key_str] {
						return error(@MOD + '.' + @STRUCT + '.' + @FN +
							' key "${key}" is already initialized with a value. At "${p.tok.kind}" "${p.tok.lit}" in this (excerpt): "...${p.excerpt()}..."')
					}
					tbl[key_str] = val
				}
				p.peek_for_correct_line_ending_or_fail()!
			}
			.eof {
				break
			}
			else {
				return error(@MOD + '.' + @STRUCT + '.' + @FN +
					' could not parse "${p.tok.kind}" "${p.tok.lit}" in this (excerpt): "...${p.excerpt()}..."')
			}
		}
	}
}

// inline_table parses next tokens into a map of `ast.Value`s.
// The V map type is corresponding to a "table" in TOML.
// Nested inline tables and arrays recurse through here, so the work around the recursive
// calls is done by `@[noinline]` helpers: every level of nesting must keep a small stack frame.
pub fn (mut p Parser) inline_table(mut tbl map[string]ast.Value) ! {
	util.printdbg(@MOD + '.' + @STRUCT + '.' + @FN, 'parsing inline table into ${ptr_str(tbl)}...')
	p.enter_inline_table()
	defer {
		p.leave_inline_table()
	}
	mut previous_token_was_value := false
	for p.tok.kind != .eof {
		p.next()!
		util.printdbg(@MOD + '.' + @STRUCT + '.' + @FN, 'parsing token "${p.tok.kind}"')

		if previous_token_was_value {
			p.inline_table_value_separator()!
		}

		match p.tok.kind {
			.whitespace, .tab {
				/*
				if !p.scanner.config.tokenize_formatting {
					util.printdbg(@MOD + '.' + @STRUCT + '.' + @FN, 'skipping "${p.tok.kind}" "${p.tok.lit}"')
					continue
				}*/
				util.printdbg(@MOD + '.' + @STRUCT + '.' + @FN,
					'skipping formatting "${p.tok.kind}" "${p.tok.lit}"')
				continue
			}
			.comma {
				if !previous_token_was_value {
					return p.inline_table_token_error()
				}
				previous_token_was_value = false
				p.inline_table_comma()!
				continue
			}
			.rcbr {
				// '}' bracket
				return
			}
			.bare, .boolean, .quoted, .number, .minus, .underscore {
				if p.inline_table_key_is_dotted()! {
					p.inline_dotted_key_value(mut tbl)!
				} else {
					p.ignore_while(space_formatting)!
					p.inline_key_value(mut tbl)!
				}
				previous_token_was_value = true
			}
			else {
				return p.inline_table_token_error()
			}
		}
	}
	// Make sure the inline-table actually use the return at .rcbr match branch.
	return p.inline_table_end_error()
}

// enter_inline_table starts the set of immutable keys of an inline table.
// Each index stays in its own slot so entering an inline table never copies it.
@[noinline]
fn (mut p Parser) enter_inline_table() {
	p.immutables << KeyIndex{}
}

// leave_inline_table drops the immutable keys of an inline table and restores the ones of
// the enclosing table.
@[noinline]
fn (mut p Parser) leave_inline_table() {
	p.immutables[p.immutables.len - 1].free()
	p.immutables.delete_last()
	p.value_is_immutable = true
}

// inline_table_value_separator checks what follows a key/value pair in an inline table.
@[noinline]
fn (mut p Parser) inline_table_value_separator() ! {
	p.ignore_while(space_formatting)!
	if p.tok.kind != .rcbr {
		p.expect(.comma)!
	}
}

// inline_table_comma skips a comma key/value separator in an inline table.
@[noinline]
fn (mut p Parser) inline_table_comma() ! {
	p.ignore_while_peek(space_formatting)!
	if p.peek_tok.kind in [.comma, .rcbr] {
		p.next()! // Forward to the peek_tok
		return error(@MOD + '.' + @STRUCT + '.inline_table' +
			' unexpected "${p.tok.kind}" "${p.tok.lit}" at this (excerpt): "...${p.excerpt()}..."')
	}
	util.printdbg(@MOD + '.' + @STRUCT + '.inline_table',
		'skipping comma table value separator "${p.tok.lit}"')
}

// inline_table_key_is_dotted reports whether the key at the current token is a dotted key.
@[noinline]
fn (mut p Parser) inline_table_key_is_dotted() !bool {
	// Peek forward as far as we can skipping over space formatting tokens.
	peek_tok, _ := p.peek_over(1, space_formatting)!
	return peek_tok.kind == .period
}

// inline_key_value parses a `key = value` pair into the inline table `tbl`.
fn (mut p Parser) inline_key_value(mut tbl map[string]ast.Value) ! {
	key := p.key_and_assign()!
	mut value := ast.Value(ast.Null{})
	// `key.text` stays owned by `key`: give the parser state array its own copy,
	// since leaving the key frees the array's entries (see begin_assigned_value).
	p.assigned_value_into(DottedKey([key.text.clone()]), mut value)!
	p.insert_inline_value(mut tbl, key.str(), mut value)!
}

// insert_inline_value inserts the value of a `key = value` pair into the inline table `tbl`.
@[noinline]
fn (mut p Parser) insert_inline_value(mut tbl map[string]ast.Value, key_str string, mut val ast.Value) ! {
	util.printdbg(@MOD + '.' + @STRUCT + '.inline_table',
		'inserting @5 "${key_str}" = ${val} into ${ptr_str(tbl)}')
	if _ := tbl[key_str] {
		return error(@MOD + '.' + @STRUCT + '.inline_table' +
			' key "${key_str}" is already initialized with a value. At "${p.tok.kind}" "${p.tok.lit}" in this (excerpt): "...${p.excerpt()}..."')
	}
	tbl[key_str] = val
}

// inline_dotted_key_value parses a `dotted.key = value` pair into the inline table `tbl`.
fn (mut p Parser) inline_dotted_key_value(mut tbl map[string]ast.Value) ! {
	dotted_key := p.dotted_key_and_assign()!
	mut value := ast.Value(ast.Null{})
	p.assigned_value_into(dotted_key, mut value)!
	p.insert_inline_dotted_value(mut tbl, dotted_key, mut value)!
}

// insert_inline_dotted_value inserts the value of a `dotted.key = value` pair into the
// inline table `tbl`.
@[manualfree; noinline]
fn (mut p Parser) insert_inline_dotted_value(mut tbl map[string]ast.Value, dotted_key DottedKey, mut val ast.Value) ! {
	sub_table, key := p.sub_table_key(dotted_key)
	mut t := p.find_key_table_view(mut tbl, sub_table)!

	// Disallow mutation of immutable values (inline tables)
	if p.explicit_declared.has(dotted_key) {
		left_most := DottedKey([dotted_key[0]])
		if t.len > 0 {
			p.check_immutable(left_most)!
		}
	}
	key_str := key.str()
	util.printdbg(@MOD + '.' + @STRUCT + '.inline_table',
		'inserting @6 "${key_str}" = ${val} into ${ptr_str(t)}')
	if _ := t[key_str] {
		return error(@MOD + '.' + @STRUCT + '.inline_table' +
			' key "${key_str}" is already initialized with a value. At "${p.tok.kind}" "${p.tok.lit}" in this (excerpt): "...${p.excerpt()}..."')
	}
	t[key_str] = val
}

// inline_table_token_error returns the error for a token that cannot start a key/value pair
// in an inline table.
@[noinline]
fn (p &Parser) inline_table_token_error() IError {
	return error(@MOD + '.' + @STRUCT + '.inline_table' +
		' unexpected "${p.tok.kind}" "${p.tok.lit}" at this (excerpt): "...${p.excerpt()}..."')
}

// inline_table_end_error returns the error for an inline table that is not closed.
@[noinline]
fn (p &Parser) inline_table_end_error() IError {
	return error(@MOD + '.' + @STRUCT + '.inline_table' +
		' unexpected end of inline-table "${p.tok.kind}" "${p.tok.lit}" at this (excerpt): "...${p.excerpt()}..."')
}

// array_of_tables parses next tokens into an array of `ast.Value`s.
@[manualfree]
pub fn (mut p Parser) array_of_tables(mut table map[string]ast.Value) ! {
	util.printdbg(@MOD + '.' + @STRUCT + '.' + @FN,
		'parsing array of tables "${p.tok.kind}" "${p.tok.lit}"')
	// NOTE this is starting to get ugly. TOML isn't simple at this point
	p.check(.lsbr)! // '[' bracket

	// Allow [[ key]]
	p.ignore_while(space_formatting)!
	peek_tok, _ := p.peek_over(1, space_formatting)!
	p.ignore_while(space_formatting)!

	// [[key.key]] horror
	if peek_tok.kind == .period {
		p.double_array_of_tables(mut table)!
		return
	}

	key := p.key()!
	p.next()!

	// Allow [[key ]]
	p.ignore_while(space_formatting)!

	p.check(.rsbr)!
	p.peek_for_correct_line_ending_or_fail()!
	p.expect(.rsbr)!

	p.ignore_while(all_formatting)!

	dotted_key := DottedKey([key.text])
	dotted_key_str := dotted_key.str()

	// Disallow re-declaring the key
	p.check_explicitly_declared(dotted_key)!
	p.check_table_path(dotted_key)!
	p.immutables[p.immutables.len - 1].reset(dotted_key)
	p.explicit_declared.reset(dotted_key)
	p.implicit_declared.reset(dotted_key)
	p.explicit_declared_array_of_tables.reset(dotted_key)
	previous_key := p.root_map_key
	p.root_map_key = dotted_key
	defer { p.root_map_key = previous_key }
	unsafe {
		if val := table[dotted_key_str] {
			if val is []ast.Value {
				arr := &(table[dotted_key_str] as []ast.Value)
				arr << p.array_of_tables_contents()!
				table[dotted_key_str] = arr
			} else {
				return error(@MOD + '.' + @STRUCT + '.' + @FN +
					' table[${dotted_key_str}] is not an array. (excerpt): "...${p.excerpt()}..."')
			}
		} else {
			table[dotted_key_str] = p.array_of_tables_contents()!
		}
	}
	p.last_aot = dotted_key

	unsafe {
		arr := &(table[p.last_aot.str()] as []ast.Value)
		p.last_aot_index = arr.len - 1
	}
}

// array_of_tables_contents parses next tokens into an array of `ast.Value`s.
@[manualfree]
pub fn (mut p Parser) array_of_tables_contents() ![]ast.Value {
	util.printdbg(@MOD + '.' + @STRUCT + '.' + @FN,
		'parsing contents from "${p.tok.kind}" "${p.tok.lit}"')
	mut tbl := map[string]ast.Value{}

	p.table_contents(mut tbl)!

	mut arr := []ast.Value{}
	arr << tbl
	util.printdbg(@MOD + '.' + @STRUCT + '.' + @FN,
		'parsed array of tables ${ast.Value(arr)}. leaving at "${p.tok.kind}" "${p.tok.lit}"')
	return arr
}

// double_array_of_tables parses next tokens into an array of tables of arrays of `ast.Value`s...
@[manualfree]
pub fn (mut p Parser) double_array_of_tables(mut table map[string]ast.Value) ! {
	util.printdbg(@MOD + '.' + @STRUCT + '.' + @FN,
		'parsing nested array of tables "${p.tok.kind}" "${p.tok.lit}"')

	dotted_key := p.dotted_key()!
	p.ignore_while(space_formatting)!

	p.check(.rsbr)!
	p.expect(.rsbr)!

	p.ignore_while(all_formatting)!

	p.check_explicitly_declared(dotted_key)!
	p.check_table_path(dotted_key)!
	if is_all_tables(p.root_map, dotted_key) {
		return error(@MOD + '.' + @STRUCT + '.' + @FN +
			' key `${dotted_key.str()}` is already declared. Unexpected redeclaration at "${p.tok.kind}" "${p.tok.lit}" in this (excerpt): "...${p.excerpt()}..."')
	}

	parent_key := DottedKey(unsafe { dotted_key[..dotted_key.len - 1] })
	// The parent is part of the input table.
	mut parent := unsafe { p.find_in_table_view(mut table, parent_key)! }
	key := dotted_key.last()
	mut entries := parent[key] or { ast.Value([]ast.Value{}) }
	if mut entries !is []ast.Value {
		return error('`${dotted_key}` is not an array of tables')
	}
	p.immutables[p.immutables.len - 1].reset(dotted_key)
	p.explicit_declared.reset(dotted_key)
	p.implicit_declared.reset(dotted_key)
	p.explicit_declared_array_of_tables.reset(dotted_key)
	p.explicit_declared_array_of_tables.add(dotted_key)
	entry := p.array_table_contents(dotted_key)!
	entries << ast.Value(entry)
	parent[key] = entries
	root := table[dotted_key[0]] or { return }
	if root !is []ast.Value {
		p.last_aot.clear()
		p.last_aot_index = 0
	}
}

// double_array_of_tables_contents parses one nested table body into a one-element value array.
// The following array-of-tables header remains available to the caller.
@[manualfree]
pub fn (mut p Parser) double_array_of_tables_contents(target_key DottedKey) ![]ast.Value {
	table := p.array_table_contents(target_key)!
	mut values := []ast.Value{}
	values << ast.Value(table)
	return values
}

@[manualfree]
fn (mut p Parser) array_table_contents(target_key DottedKey) !map[string]ast.Value {
	previous_key := p.root_map_key
	p.root_map_key = target_key
	defer { p.root_map_key = previous_key }
	util.printdbg(@MOD + '.' + @STRUCT + '.' + @FN,
		'parsing contents from "${p.tok.kind}" "${p.tok.lit}"')
	mut tbl := map[string]ast.Value{}

	mut implicit_allocation_key := DottedKey([]string{})
	mut peeked_over := 0
	mut peek_tok := p.peek_tok

	for p.tok.kind != .eof {
		p.next()!
		util.printdbg(@MOD + '.' + @STRUCT + '.' + @FN, 'parsing token "${p.tok.kind}"')
		p.ignore_while(all_formatting)!

		// Peek forward as far as we can skipping over space formatting tokens.
		peek_tok, peeked_over = p.peek_over(1, space_formatting)!
		// Peek for occurrence of `[[`
		if peek_tok.kind == .lsbr {
			peek_tok, peeked_over = p.peek_over(peeked_over + 1, space_formatting)!
			if peek_tok.kind == .lsbr {
				return tbl
			}
		}
		if p.tok.kind == .lsbr {
			dotted_key := p.peek_dotted_key_after_lsbr()!
			if dotted_key.len <= target_key.len || !dotted_key.starts_with(target_key) {
				break
			}
		}

		match p.tok.kind {
			.bare, .boolean, .quoted, .number, .minus, .underscore {
				p.array_table_entry(mut tbl, implicit_allocation_key)!
			}
			.lsbr {
				p.check(.lsbr)! // '[' bracket
				peek_tok = p.peek_tok

				// Allow `[ d.e.f]`
				p.ignore_while(space_formatting)!

				// Peek forward as far as we can skipping over space formatting tokens.
				peek_tok, _ = p.peek_over(1, space_formatting)!

				if peek_tok.kind == .period {
					// Parse `[d.e.f]`
					p.ignore_while(space_formatting)!
					dotted_key := p.dotted_key()!
					p.check_table_path(dotted_key)!
					p.root_map_key = dotted_key
					implicit_allocation_key = dotted_key[target_key.len..]
					p.ignore_while(space_formatting)!
					util.printdbg(@MOD + '.' + @STRUCT + '.' + @FN,
						'keys are: dotted `${dotted_key}`, target `${target_key}`, implicit `${implicit_allocation_key}` at "${p.tok.kind}" "${p.tok.lit}"')
					p.expect(.rsbr)!
					p.peek_for_correct_line_ending_or_fail()!
					p.explicit_declared.add(dotted_key)
					continue
				} else {
					return error(@MOD + '.' + @STRUCT + '.' + @FN +
						' could not parse "${p.tok.kind}" "${p.tok.lit}" in this (excerpt): "...${p.excerpt()}..."')
				}
			}
			.hash {
				c := p.comment()
				p.ast_root.comments << c
				util.printdbg(@MOD + '.' + @STRUCT + '.' + @FN, 'skipping comment "${c.text}"')
			}
			else {
				break
			}
		}
	}
	return tbl
}

// array_table_entry parses a key/value pair into `table`, the current table of an
// array of tables, below the table header path `context`.
@[manualfree]
fn (mut p Parser) array_table_entry(mut table map[string]ast.Value, context DottedKey) ! {
	mut path, value := p.dotted_key_value()!
	last := path.len - 1
	name := path[last]
	path.trim(last)
	mut target := unsafe { table }
	if context.len > 0 {
		target = p.find_in_table_view(mut target, context)!
	}
	if path.len > 0 {
		target = p.find_key_table_view(mut target, path)!
	}
	target[name] = value
}

// array parses next tokens into an array of `ast.Value`s.
pub fn (mut p Parser) array() ![]ast.Value {
	mut arr := []ast.Value{}
	p.array_into(mut arr)!
	return arr
}

// array_into parses next tokens into `arr`.
// Nested arrays and inline tables recurse through here, so each element is parsed in place,
// into its slot of `arr`: every level of nesting must keep a small stack frame.
fn (mut p Parser) array_into(mut arr []ast.Value) ! {
	util.printdbg(@MOD + '.' + @STRUCT + '.' + @FN, 'parsing array...')
	p.expect(.lsbr)! // '[' bracket
	mut previous_token_was_value := false
	for p.tok.kind != .eof {
		p.next()!
		util.printdbg(@MOD + '.' + @STRUCT + '.' + @FN,
			'parsing token "${p.tok.kind}" "${p.tok.lit}"')

		if previous_token_was_value {
			p.array_value_separator()!
		} else {
			p.ignore_while(all_formatting)!
		}
		match p.tok.kind {
			.boolean, .lcbr, .number, .quoted, .lsbr {
				arr << ast.Value(ast.Null{})
				p.value_into(mut arr[arr.len - 1])!
				previous_token_was_value = true
			}
			.comma {
				if !previous_token_was_value {
					return p.array_empty_value_error()
				}
				previous_token_was_value = false
				p.array_comma()!
				continue
			}
			.hash {
				p.array_comment()
			}
			.rsbr {
				break
			}
			else {
				return p.array_token_error()
			}
		}
	}
	p.expect(.rsbr)! // ']' bracket
	$if debug {
		flat := arr.str().replace('\n', r'\n')
		util.printdbg(@MOD + '.' + @STRUCT + '.' + @FN,
			'parsed array: ${flat} . Currently @ token "${p.tok.kind}"')
	}
}

// array_value_separator checks what follows a value in an array.
@[noinline]
fn (mut p Parser) array_value_separator() ! {
	p.ignore_while(all_formatting)!
	if p.tok.kind != .rsbr && p.tok.kind != .hash {
		p.expect(.comma)!
	}
}

// array_empty_value_error reports a comma that does not follow a value.
@[noinline]
fn (p &Parser) array_empty_value_error() IError {
	return error(@MOD + '.' + @STRUCT + '.array' +
		' unexpected empty value in array "${p.tok.kind}" "${p.tok.lit}" at this (excerpt): "...${p.excerpt()}..."')
}

// array_comma skips a comma value separator in an array.
@[noinline]
fn (mut p Parser) array_comma() ! {
	p.ignore_while_peek(space_formatting)!
	// Trailing commas before array close is allowed
	// so we do not do `if p.peek_tok.kind == .rsbr { ... }`

	// Check for known errors:
	if p.peek_tok.kind in [.comma, .bare] {
		p.next()! // Forward to the peek_tok
		return error(@MOD + '.' + @STRUCT + '.array' +
			' unexpected "${p.tok.kind}" "${p.tok.lit}" at this (excerpt): "...${p.excerpt()}..."')
	}
	util.printdbg(@MOD + '.' + @STRUCT + '.array',
		'skipping comma table value separator "${p.tok.lit}"')
}

// array_comment collects a comment inside an array.
@[noinline]
fn (mut p Parser) array_comment() {
	c := p.comment()
	p.ast_root.comments << c
	util.printdbg(@MOD + '.' + @STRUCT + '.array', 'skipping comment "${c.text}"')
}

// array_token_error returns the error for a token that cannot appear in an array.
@[noinline]
fn (p &Parser) array_token_error() IError {
	return match p.tok.kind {
		.eof {
			error(@MOD + '.' + @STRUCT + '.array' +
				' could not parse array. Reached EOF "${p.tok.kind}" "${p.tok.lit}" ("${p.tok.lit}") in this (excerpt): "...${p.excerpt()}..."')
		}
		.bare {
			error(@MOD + '.' + @STRUCT + '.array' +
				' unexpected value "${p.tok.lit}". Array values should be quoted (with " or \') in this (excerpt): "...${p.excerpt()}..."')
		}
		else {
			error(@MOD + '.' + @STRUCT + '.array' +
				' unexpected token "${p.tok.kind}" "${p.tok.lit}" in this (excerpt): "...${p.excerpt()}..."')
		}
	}
}

// comment returns an `ast.Comment` type.
pub fn (mut p Parser) comment() ast.Comment {
	util.printdbg(@MOD + '.' + @STRUCT + '.' + @FN, 'parsed hash comment "#${p.tok.lit}"')
	return ast.Comment{
		text: p.tok.lit
		pos:  p.tok.pos()
	}
}

// key parse and returns an `ast.Key` type.
// Keys are the token(s) appearing before an assignment operator (=).
pub fn (mut p Parser) key() !ast.Key {
	util.printdbg(@MOD + '.' + @STRUCT + '.' + @FN, 'parsing key from "${p.tok.lit}" ...')

	mut key := ast.Key(ast.Null{})
	if p.tok.kind == .number {
		if p.peek_tok.kind == .minus {
			mut lits := p.tok.lit
			pos := p.tok.pos()
			for p.peek_tok.kind != .assign && p.peek_tok.kind != .period && p.peek_tok.kind != .rsbr && p.peek_tok.kind !in space_formatting {
				p.next()!
				if p.tok.kind in [.bare, .minus, .underscore, .number, .boolean] {
					lits += p.tok.lit
					continue
				}
				return error(@MOD + '.' + @STRUCT + '.' + @FN +
					' bare key expected .bare, .minus, .underscore, .number or .boolean but got "${p.tok.kind}"')
			}
			return ast.Key(ast.Bare{
				text: lits
				pos:  pos
			})
		}
		num := p.number()
		// Handles if key is `1key`
		if p.peek_tok.kind in [.bare, .underscore, .minus] {
			bare := p.bare()!
			return bare
		}
		key = ast.Key(num)
	} else {
		key = match p.tok.kind {
			.bare, .underscore, .minus {
				ast.Key(p.bare()!)
			}
			.boolean {
				ast.Key(p.boolean()!)
			}
			.quoted {
				ast.Key(p.quoted())
			}
			else {
				ast.Key(ast.Null{})
			}
		}
	}

	// NOTE kept for eased debugging
	// util.printdbg(@MOD +'.' + @STRUCT + '.' + @FN, 'parsed key "${p.tok.lit}"')
	// panic(@MOD + '.' + @STRUCT + '.' + @FN + ' could not parse ${p.tok.kind} ("${p.tok.lit}") token \n${p.tok}')
	// return ast.Key(ast.Bare{})

	if key is ast.Null {
		return error(@MOD + '.' + @STRUCT + '.' + @FN +
			' key expected .bare, .underscore, .number, .quoted or .boolean but got "${p.tok.kind}"')
	}

	// A few small exceptions that can't easily be done via `checker` or `decoder` *after* the
	// main table has been build since information like `is_multiline` is lost when using the key.text as a
	// V `map` key directly.
	mut decoded_key := key
	if key is ast.Quoted {
		if p.config.run_checks {
			quoted := key as ast.Quoted
			if quoted.is_multiline {
				return error(@MOD + '.' + @STRUCT + '.' + @FN +
					' multiline string as key is not allowed. (excerpt): "...${p.excerpt()}..."')
			}
			chckr := checker.Checker{
				scanner: p.scanner
			}
			chckr.check_quoted(quoted)!
		}
		if p.config.decode_values {
			mut quoted := key as ast.Quoted
			decoder.decode_quoted_escapes(mut quoted)!
			decoded_key = ast.Key(quoted)
		}
	}

	return decoded_key
}

// key_value parse and returns a pair `ast.Key` and `ast.Value` type.
// see also `key()` and `value()`
pub fn (mut p Parser) key_value() !(ast.Key, ast.Value) {
	util.printdbg(@MOD + '.' + @STRUCT + '.' + @FN, 'parsing key value pair...')
	key := p.key_and_assign()!
	mut value := ast.Value(ast.Null{})
	// `key.text` stays owned by `key`: give the parser state array its own copy,
	// since leaving the key frees the array's entries (see begin_assigned_value).
	p.assigned_value_into(DottedKey([key.text.clone()]), mut value)!
	util.printdbg(@MOD + '.' + @STRUCT + '.' + @FN, 'parsed key value pair. `${key} = ${value}`')
	return key, value
}

// dotted_key_value parse and returns a pair `DottedKey` and `ast.Value` type.
// see also `key()` and `value()`
pub fn (mut p Parser) dotted_key_value() !(DottedKey, ast.Value) {
	util.printdbg(@MOD + '.' + @STRUCT + '.' + @FN, 'parsing dotted key value pair...')
	dotted_key := p.dotted_key_and_assign()!
	mut value := ast.Value(ast.Null{})
	p.assigned_value_into(dotted_key, mut value)!
	util.printdbg(@MOD + '.' + @STRUCT + '.' + @FN,
		'parsed dotted key value pair `${dotted_key} = ${value}`...')

	return dotted_key, value
}

// key_and_assign parses a key and the `=` after it, up to the first token of the value.
@[noinline]
fn (mut p Parser) key_and_assign() !ast.Key {
	key := p.key()!
	p.next()!
	p.ignore_while(space_formatting)!
	p.check(.assign)! // Assignment operator
	p.ignore_while(space_formatting)!
	return key
}

// dotted_key_and_assign parses a dotted key and the `=` after it, up to the first token of
// the value.
@[noinline]
fn (mut p Parser) dotted_key_and_assign() !DottedKey {
	p.ignore_while(space_formatting)!
	dotted_key := p.dotted_key()!
	p.ignore_while(space_formatting)!
	p.check(.assign)!
	p.ignore_while(space_formatting)!
	return dotted_key
}

// assigned_value_into parses the value assigned to `key` into `value`.
// Nested inline tables and arrays recurse through here, so the value is parsed in place
// instead of being returned: every level of nesting must keep a small stack frame.
fn (mut p Parser) assigned_value_into(key DottedKey, mut value ast.Value) ! {
	depth := p.begin_assigned_value(key)!
	p.value_into(mut value) or {
		p.root_map_key.trim(depth)
		return err
	}
	p.end_assigned_value(depth)
}

// begin_assigned_value enters `key` and checks that a value may be assigned to it.
// It returns the depth to restore with `end_assigned_value`.
@[noinline]
fn (mut p Parser) begin_assigned_value(key DottedKey) !int {
	depth := p.root_map_key.len
	p.root_map_key << key
	p.check_table_path(p.root_map_key) or {
		p.root_map_key.trim(depth)
		return err
	}
	p.explicit_declared.add(p.root_map_key)
	return depth
}

// end_assigned_value records an immutable value and leaves the key entered by
// `begin_assigned_value`.
@[noinline]
fn (mut p Parser) end_assigned_value(depth int) {
	if p.value_is_immutable {
		p.immutables[p.immutables.len - 1].add(p.root_map_key)
		p.value_is_immutable = false
	}
	p.root_map_key.trim(depth)
}

// value parse and returns an `ast.Value` type.
// values are the token(s) appearing after an assignment operator (=).
pub fn (mut p Parser) value() !ast.Value {
	mut value := ast.Value(ast.Null{})
	p.value_into(mut value)!
	return value
}

// value_into parses the value starting at the current token into `value`.
// Arrays and inline tables are parsed in place, into the payload of `value`.
fn (mut p Parser) value_into(mut value ast.Value) ! {
	util.printdbg(@MOD + '.' + @STRUCT + '.' + @FN,
		'parsing value from token "${p.tok.kind}" "${p.tok.lit}"...')
	match p.tok.kind {
		.lsbr {
			if p.nesting_depth >= max_nesting_depth {
				return error('exceeded the maximum nesting depth')
			}
			p.nesting_depth++
			defer {
				p.nesting_depth--
			}
			value = ast.Value([]ast.Value{})
			if mut value is []ast.Value {
				p.array_into(mut value)!
			}
		}
		.lcbr {
			if p.nesting_depth >= max_nesting_depth {
				return error('exceeded the maximum nesting depth')
			}
			p.nesting_depth++
			defer {
				p.nesting_depth--
			}
			p.ignore_while(space_formatting)!
			value = ast.Value(map[string]ast.Value{})
			if mut value is map[string]ast.Value {
				p.inline_table(mut value)!
			}
		}
		else {
			p.scalar_value_into(mut value)!
		}
	}
	util.printdbg(@MOD + '.' + @STRUCT + '.' + @FN, 'parsed "${p.tok.kind}" as value ${value}')
}

// scalar_value_into parses a number, date, time, string or boolean into `value`.
@[noinline]
fn (mut p Parser) scalar_value_into(mut value ast.Value) ! {
	match p.tok.kind {
		.number {
			value = p.number_or_date()!
		}
		.quoted {
			value = ast.Value(p.quoted())
		}
		.boolean {
			value = ast.Value(p.boolean()!)
		}
		else {
			return error(@MOD + '.' + @STRUCT + '.value' +
				' value expected .boolean, .quoted, .lsbr, .lcbr or .number got "${p.tok.kind}" "${p.tok.lit}" in this (excerpt): "...${p.excerpt()}..."')
		}
	}
}

// number_or_date parse and returns an `ast.Value` type as
// one of [`ast.Date`, `ast.Time`, `ast.DateTime`, `ast.Number`]
pub fn (mut p Parser) number_or_date() !ast.Value {
	// Handle Date/Time
	if p.peek_tok.kind == .minus || p.peek_tok.kind == .colon {
		date_time_type := p.date_time()!
		match date_time_type {
			ast.Date {
				return ast.Value(date_time_type)
			}
			ast.Time {
				return ast.Value(date_time_type)
			}
			ast.DateTime {
				return ast.Value(date_time_type)
			}
		}
	}
	return ast.Value(p.number())
}

// bare joins adjacent tokens into a bare key without converting numeric suffixes.
pub fn (mut p Parser) bare() !ast.Bare {
	mut lits := p.tok.lit
	pos := p.tok.pos()
	for p.peek_tok.kind != .assign && p.peek_tok.kind != .period && p.peek_tok.kind != .rsbr
		&& p.peek_tok.kind !in space_formatting {
		p.next()!
		if p.tok.kind in [.bare, .minus, .underscore, .boolean]
			|| (p.tok.kind == .number && !p.tok.lit.contains_any('+.')) {
			lits += p.tok.lit
			continue
		}
		return error(@MOD + '.' + @STRUCT + '.' + @FN +
			' bare key expected .bare, .minus, .underscore, .number or .boolean but got "${p.tok.kind}"')
	}
	return ast.Bare{
		text: lits
		pos:  pos
	}
}

// quoted parse and returns an `ast.Quoted` type.
pub fn (mut p Parser) quoted() ast.Quoted {
	// To get more info about the quote type and enable better checking,
	// the scanner is returning the literal *with* single- or double-quotes.
	return quoted_from_token(p.tok)
}

// boolean parse and returns an `ast.Bool` type.
pub fn (mut p Parser) boolean() !ast.Bool {
	if p.tok.lit !in ['true', 'false'] {
		return error(@MOD + '.' + @STRUCT + '.' + @FN +
			' expected literal to be either `true` or `false` got "${p.tok.kind}"')
	}
	return ast.Bool{
		text: p.tok.lit
		pos:  p.tok.pos()
	}
}

// number parse and returns an `ast.Number` type.
pub fn (mut p Parser) number() ast.Number {
	return ast.Number{
		text: p.tok.lit
		pos:  p.tok.pos()
	}
}

// date_time parses dates and time in RFC 3339 format.
// https://datatracker.ietf.org/doc/html/rfc3339
pub fn (mut p Parser) date_time() !ast.DateTimeType {
	// Date and/or Time
	mut lit := ''
	pos := p.tok.pos()

	if p.peek_tok.kind == .minus {
		date := p.date()!
		lit += date.text
		// Look for any THH:MM:SS or <space>HH:MM:SS
		if (p.peek_tok.kind == .bare && (p.peek_tok.lit.starts_with('T')
			|| p.peek_tok.lit.starts_with('t'))) || p.peek_tok.kind == .whitespace {
			p.next()! // Advance to token with Txx or whitespace special case
			if p.tok.lit.starts_with('T') || p.tok.lit.starts_with('t') {
				lit += p.tok.lit[0].ascii_str() //'T' or 't'
			} else {
				peek := p.peek(0)!
				if peek.kind != .number {
					// return early as date for strings yyyy-mm-dd_X... (_ is space, X is not numeric)
					return ast.Date{
						text: lit
						pos:  pos
					}
				}
				lit += p.tok.lit
				p.next()!
			}
			time := p.time()!
			lit += time.text

			util.printdbg(@MOD + '.' + @STRUCT + '.' + @FN, 'parsed date-time: "${lit}"')
			return ast.DateTime{
				text: lit
				pos:  pos
				date: date
				time: time
			}
		}
	} else if p.peek_tok.kind == .colon {
		time := p.time()!
		return time
	}

	return ast.Date{
		text: lit
		pos:  pos
	}
}

// date parse and returns an `ast.Date` type.
pub fn (mut p Parser) date() !ast.Date {
	// Date
	mut lit := p.tok.lit
	pos := p.tok.pos()

	p.check(.number)!
	lit += p.tok.lit
	p.check(.minus)!
	lit += p.tok.lit
	p.check(.number)!
	lit += p.tok.lit
	p.check(.minus)!
	lit += p.tok.lit
	p.expect(.number)!

	util.printdbg(@MOD + '.' + @STRUCT + '.' + @FN, 'parsed date: "${lit}"')
	return ast.Date{
		text: lit
		pos:  pos
	}
}

// time parse and returns an `ast.Time` type.
pub fn (mut p Parser) time() !ast.Time {
	// Time
	mut lit := p.tok.lit
	pos := p.tok.pos()

	if p.is_at(.bare) && (lit.starts_with('T') || lit.starts_with('t')) {
		if p.tok.lit.starts_with('T') {
			lit = lit.all_after('T')
		} else if p.tok.lit.starts_with('t') {
			lit = lit.all_after('t')
		}
		p.next()!
	} else {
		p.check(.number)!
	}
	lit += p.tok.lit
	p.check(.colon)!
	lit += p.tok.lit
	p.check(.number)!
	lit += p.tok.lit
	// NOTE: TOML v1.1.0 have optional seconds
	// if p.peek_tok.kind == .colon {
	p.check(.colon)!
	lit += p.tok.lit
	p.expect(.number)!
	//}

	// Optional milliseconds
	if p.peek_tok.kind == .period {
		p.next()!
		lit += p.tok.lit // lit += '.'
		p.check(.period)!
		lit += p.tok.lit
		p.expect(.number)!
	}

	if !lit[lit.len - 1].is_digit() {
		return error(@MOD + '.' + @STRUCT + '.' + @FN +
			' expected a number as last occurrence in "${lit}" got "${lit[lit.len -
				1].ascii_str()}"')
	}

	// Parse offset
	if p.peek_tok.kind == .minus || p.peek_tok.kind == .plus {
		p.next()!
		lit += p.tok.lit // lit += '-'
		p.check_one_of([.minus, .plus])!
		lit += p.tok.lit
		p.check(.number)!
		lit += p.tok.lit
		p.check(.colon)!
		lit += p.tok.lit
		p.expect(.number)!
	} else if p.peek_tok.kind == .bare && (p.peek_tok.lit == 'Z' || p.peek_tok.lit == 'z') {
		p.next()!
		lit += p.tok.lit
		p.expect(.bare)!
	}

	util.printdbg(@MOD + '.' + @STRUCT + '.' + @FN, 'parsed time: "${lit}"')
	return ast.Time{
		text: lit
		pos:  pos
	}
}

// undo_special_case_01 reverts an operation needed for a few special case / edge case tests to pass.
// See:
// https://github.com/toml-lang/toml-test/blob/576db852/tests/invalid/table/array-implicit.toml
// https://github.com/toml-lang/toml-test/blob/229ce2e/tests/valid/table/array-implicit-and-explicit-after.toml
// https://github.com/toml-lang/toml-test/blob/229ce2e/tests/valid/array/open-parent-table.toml
pub fn (mut p Parser) undo_special_case_01(dotted_key DottedKey) {
	if p.explicit_declared.remove(dotted_key) {
		p.last_aot.clear()
	}
}

// eof returns an `ast.EOF` type.
pub fn (mut p Parser) eof() ast.EOF {
	return ast.EOF{
		pos: p.tok.pos()
	}
}
