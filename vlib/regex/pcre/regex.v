/*
regex2 0.9.6 beta (VM Edition) - Performance Optimized

Copyright (c) 2026 Dario Deledda. All rights reserved.
Use of this source code is governed by an MIT license
that can be found in the LICENSE file.

This file contains a regex module based on a Virtual Machine approach.

Features:
 - **Non-recursive VM**: Safe execution without stack overflow on complex patterns.
 - UTF8 support with Fast ASCII path.
 - Literal characters, '.', '*', '{m,n}'.
 - Short quantifiers: '?', '+'.
 - Non-greedy quantifiers: '*?', '+?', '??'.
 - Nested groups: '()'.
 - Named groups: '(?P<name>...)'.
 - Non-capturing groups: '(?:...)'.
 - Character classes: \w, \W, \d, \D, \s, \S, \a, \A.
 - Hex escapes: \xHH, \XHHHH.
 - Alternation: '|'.
 - Bracket classes: [abc], [^abc], [a-z], [\w.-], [\]] (literal closing bracket).
 - Anchors: '^' (start of string), '$' (end of string).
 - Word boundaries: '\b' (word boundary), '\B' (non-word boundary).
 - Inline Flags:
   - '(?i)' Case insensitive.
   - '(?m)' Multiline (anchors match newlines).
   - '(?s)' Dot-all (dot matches newline).

Configuration:
 - `max_stack_depth`: Controls the capacity of the backtracking stack.
    Default is 2048. Increase this value if you encounter complex patterns failing
    on deep recursions/backtracking, or decrease it to limit memory usage.

Functions:
 - `compile(pattern) !Regex` -> Compiles a pattern into a Regex object.
 - `(r Regex) find(text) ?Match` -> Finds the first match in a string.
 - `(r Regex) find_checked(text) !(Match, bool)` -> Finds the first match or returns `StackOverflowError` on stack exhaustion.
 - `(r Regex) find_all(text) []Match` -> Finds all non-overlapping matches.
 - `(r Regex) find_all_checked(text) ![]Match` -> Finds all matches or returns `StackOverflowError`.
 - `(r Regex) find_from(text, start_index) ?Match` -> Finds the first match starting from a specific index.
 - `(r Regex) find_from_checked(text, start_index) !(Match, bool)` -> Checked variant of `find_from`.
 - `(r Regex) replace(text, repl) string` -> Finds and replaces the first match.
 - `(r Regex) fullmatch(text string) ?Match` -> Match exact strings.
 - `(r Regex) fullmatch_checked(text string) !(Match, bool)` -> Checked variant of `fullmatch`.
 - `(r Regex) group_by_name(m Match, name string) string` -> Get text of a named group.

Key Architectural Features and Optimizations:
 - **Pre-allocated Machine workspace**: All search operations are zero-allocation.
 - **Raw pointer access**: Bypasses bounds checking for string and instruction access.
 - **Fast ASCII Path**: Characters < 128 bypass heavy UTF-8 decoding.
 - **Instruction merging**: Consecutive character matches are merged into string blocks.
 - **Bitmap lookups**: ASCII character classes use a 128-bit bitset for O(1) matching.
 - **NFA Virtual Machine**: Executes bytecode instructions to simulate pattern matching.
 - **Backtracking Stack**: Reserves room for loop positions in every frame.
 - **Zero-Allocation Search**: Reuses a pre-allocated Machine workspace for search operations.
 - **Anchored Optimization**: Patterns starting with '^' skip the scanning loop.
 - **Prefix Skipping**: Uses Boyer-Moore-like skipping for literal prefixes.

*/

module pcre

import encoding.utf8
import strconv
import strings

// Bound the recursion of the AST parser and bytecode emitter on patterns with
// deeply nested groups, which otherwise exhaust the call stack at compile time.
const max_parse_depth = 128
const max_compile_depth = 256

/******************************************************************************
*
* VM Instruction Definition
*
******************************************************************************/

// InstType defines the operation codes for the Virtual Machine.
enum InstType as u8 {
	match             // Halt and signal a successful match.
	char              // Match a single UTF-8 rune.
	string            // Match a sequence of ASCII characters (merged optimization).
	any               // Match any character (dot).
	class             // Match a character class (e.g., [a-z] or \d).
	split             // Branch execution: target_x (primary), target_y (backtrack).
	jmp               // Unconditional jump to target_x.
	repeat_tail       // Extend a terminal greedy loop's saved match and repeat its atom.
	save              // Save current string position into a capture group index.
	assert_start      // Assert current position is start of string.
	assert_end        // Assert current position is end of string.
	assert_line_start // Assert current position is start of a line (multiline mode).
	assert_line_end   // Assert current position is end of a line (multiline mode).
	assert_bound      // Assert word boundary (\b).
	assert_nbound     // Assert non-word boundary (\B).
	loop_check        // End a loop iteration: target_x if it consumed input, else target_y.
}

// Inst represents a single bytecode instruction.
// Packed for memory locality.
struct Inst {
mut:
	typ         InstType
	val         rune   // Used by .char
	val_str     string // Used by .string
	val_len     int    // Byte length of val_str
	target_x    int    // Primary jump/split target
	target_y    int    // Backtrack target for .split
	group_idx   int    // Capture group index for .save
	char_class  []rune // Non-ASCII literals in a character class
	bitmap      [4]u32 // 128-bit bitset for ASCII character classes
	inverted    bool   // Negation flag for classes
	non_ascii   bool   // Whether a class holds every non-ASCII rune (\W, \D, \S in [...])
	ignore_case bool   // Case-insensitive flag
	dot_all     bool   // Whether '.' matches '\n'
}

// Machine provides a workspace for VM execution.
// To ensure thread safety, this is created per top-level API call.
pub struct Machine {
mut:
	stack                  []int // Backtracking stack stores: [capture_states..., string_ptr, next_pc]
	captures               []int // Flat array of [start, end] byte indices for groups
	anchor_end             bool  // Accept a match only at the end of the text (used by fullmatch).
	fail_on_stack_overflow bool  // Return StackOverflowError instead of backtracking on stack exhaustion.
}

// Regex is the compiled regular expression object.
pub struct Regex {
	loop_slots int // Positions saved at the start of loops whose body can match empty
pub:
	pattern      string         // The original regex string
	prog         []Inst         // Compiled bytecode
	total_groups int            // Number of capture groups defined in pattern
	group_map    map[string]int // Mapping of names to indices for (?P<name>...)
	prefix_lit   string         // Pre-calculated literal prefix for fast-skip optimization
	has_prefix   bool           // Whether a literal prefix exists
	anchored     bool           // True if pattern starts with '^' (optimization hint)
pub mut:
	max_stack_depth int // User-defined stack limit hint
}

// Match contains the results of a successful regex match.
pub struct Match {
pub:
	text   string   // The full text of the match
	start  int      // Starting byte index in the source string
	end    int      // Ending byte index in the source string
	groups []string // Sub-strings captured by groups
}

// StackOverflowError is returned by the `*_checked` matching methods when the
// VM's backtracking stack reaches `max_stack_depth`.
pub struct StackOverflowError {
	Error
pub:
	max_stack_depth int
}

// msg returns the error description for a backtracking stack overflow.
pub fn (e StackOverflowError) msg() string {
	return 'pcre: backtracking stack exhausted (max_stack_depth=${e.max_stack_depth})'
}

// Internal structures for Compilation
struct Quantifier {
mut:
	min    int
	max    int // -1 for infinity
	greedy bool
}

struct Flags {
mut:
	ignore_case bool
	multiline   bool
	dot_all     bool
}

enum NodeType {
	chr
	any_char
	group
	alternation
	char_class
	start_of_string
	end_of_string
	word_boundary
	non_word_boundary
	word_char
	non_word_char
	digit
	non_digit
	whitespace
	non_whitespace
	lowercase_char
	uppercase_char
}

struct Node {
mut:
	typ                 NodeType
	chr                 rune
	quant               Quantifier
	nodes               []Node
	alternatives        [][]Node
	group_capture_index int = -1
	char_set            []rune
	inverted            bool
	non_ascii           bool
	ignore_case         bool
	multiline           bool
	dot_all             bool
}

/******************************************************************************
*
* Internal Utilities (Inlined for Speed)
*
******************************************************************************/

// read_rune_at decodes a UTF-8 rune from a byte pointer safely.
// Marked inline to be embedded directly into the VM loop.
@[inline]
fn read_rune_at(str &u8, len int, index int) (rune, int) {
	unsafe {
		if index >= len {
			return 0, 0
		}
		b0 := u32(str[index])
		if b0 < 0x80 {
			return rune(b0), 1
		}
		if (b0 & 0xE0) == 0xC0 && index + 1 < len {
			return rune(((b0 & 0x1F) << 6) | (u32(str[index + 1]) & 0x3F)), 2
		}
		if (b0 & 0xF0) == 0xE0 && index + 2 < len {
			return rune(((b0 & 0x0F) << 12) | ((u32(str[index + 1]) & 0x3F) << 6) | (u32(str[index + 2]) & 0x3F)), 3
		}
		if (b0 & 0xF8) == 0xF0 && index + 3 < len {
			return rune(((b0 & 0x07) << 18) | ((u32(str[index + 1]) & 0x3F) << 12) | ((u32(str[index + 2]) & 0x3F) << 6) | (u32(str[index + 3]) & 0x3F)), 4
		}
	}
	return 0, 0
}

// is_word_char returns true for alphanumeric ASCII characters and underscore.
@[inline]
fn is_word_char(r u8) bool {
	return (r >= `a` && r <= `z`) || (r >= `A` && r <= `Z`) || (r >= `0` && r <= `9`) || r == `_`
}

// set_bitmap sets a specific bit in a 128-bit bitset for ASCII matching.
@[inline]
fn set_bitmap(mut bitmap [4]u32, r rune) {
	if r >= 0 && r < 128 {
		idx := u32(r) >> 5
		bit := u32(r) & 31
		bitmap[idx] |= (u32(1) << bit)
	}
}

/******************************************************************************
*
* Compiler Logic
*
******************************************************************************/

// compile transforms a UTF-8 regex pattern into a Regex object.
// Embedded NUL characters are literal. Unsupported group syntax is an error.
pub fn compile(pattern string) !Regex {
	if !utf8.validate_str(pattern) {
		return error('Invalid UTF-8 in pattern')
	}
	mut group_map := map[string]int{}
	initial_flags := Flags{false, false, false}

	// Phase 1: AST Parsing
	nodes, _, final_group_count := parse_nodes(pattern, 0, false, 0, initial_flags, 0, mut group_map)!

	root := Node{
		typ:   .group
		nodes: nodes
		quant: Quantifier{1, 1, true}
	}

	// Phase 2: Bytecode Emission
	mut compiler := Compiler{
		prog:      []Inst{cap: 128}
		slot_base: final_group_count * 2
	}
	compiler.emit_node(root)!
	compiler.emit(Inst{ typ: .match })

	// Phase 3: Optimization
	optimized_prog := compiler.optimize()

	// Detect Prefix and Anchor optimizations
	mut prefix := ''
	mut has_prefix := false
	mut anchored := false

	if optimized_prog.len > 0 {
		first := optimized_prog[0]
		if first.typ == .string {
			prefix = first.val_str
			has_prefix = true
		} else if first.typ == .char && !first.ignore_case && first.val < 128 {
			prefix = unsafe { u8(first.val).ascii_str() }
			has_prefix = true
		} else if first.typ == .assert_start {
			anchored = true
		}
	}

	return Regex{
		max_stack_depth: 2048
		pattern:         pattern
		prog:            optimized_prog
		total_groups:    final_group_count
		group_map:       group_map
		prefix_lit:      prefix
		has_prefix:      has_prefix
		anchored:        anchored
		loop_slots:      compiler.loop_slots
	}
}

// new_machine allocates a new VM state machine.
// This isolates the runtime memory (stack/captures) from the compiled regex, allowing thread-safe usage.
pub fn (r &Regex) new_machine() Machine {
	// The original stack admitted frames strictly below max_stack_depth.
	// Preserve that count, reserving the extra loop positions in each frame.
	group_slots := r.total_groups * 2
	frame_size := group_slots + r.loop_slots + 2
	mut frames := if r.max_stack_depth > 0 {
		(r.max_stack_depth - 1) / (group_slots + 2)
	} else {
		0
	}
	if frames > max_int / frame_size {
		frames = max_int / frame_size
	}
	return Machine{
		stack:    []int{len: frames * frame_size}
		captures: []int{len: group_slots + r.loop_slots}
	}
}

// Compiler holds the state for generating the bytecode instructions.
struct Compiler {
mut:
	prog       []Inst
	slot_base  int // First capture index used for loop start positions
	loop_slots int
	depth      int // Current AST emission nesting depth
}

// emit appends an instruction to the program and returns its index.
fn (mut c Compiler) emit(i Inst) int {
	c.prog << i
	return c.prog.len - 1
}

// optimize merges consecutive literal characters into single string instructions
// and resolves jump targets to absolute indices.
fn (mut c Compiler) optimize() []Inst {
	mut targets := map[int]bool{}
	for inst in c.prog {
		if inst.typ in [.split, .jmp, .loop_check] {
			targets[inst.target_x] = true
			targets[inst.target_y] = true
		}
	}

	mut new_prog := []Inst{cap: c.prog.len}
	mut idx_map := map[int]int{}

	mut i := 0
	for i < c.prog.len {
		inst := c.prog[i]
		idx_map[i] = new_prog.len

		// Optimization: Merge consecutive chars
		if inst.typ == .char && !inst.ignore_case && inst.val < 128 {
			mut s_val := unsafe { u8(inst.val).ascii_str() }
			mut j := i + 1
			for j < c.prog.len && !targets[j] {
				next := c.prog[j]
				if next.typ == .char && !next.ignore_case && next.val < 128 {
					s_val += unsafe { u8(next.val).ascii_str() }
					j++
				} else {
					break
				}
			}
			if j > i + 1 {
				new_prog << Inst{
					typ:     .string
					val_str: s_val
					val_len: s_val.len
				}
				for k := i + 1; k < j; k++ {
					idx_map[k] = new_prog.len
				}
				i = j
				continue
			}
		}
		new_prog << inst
		i++
	}
	idx_map[c.prog.len] = new_prog.len

	// Fix jump offsets
	for mut inst in new_prog {
		if inst.typ in [.split, .jmp, .loop_check] {
			inst.target_x = idx_map[inst.target_x] or { inst.target_x }
			inst.target_y = idx_map[inst.target_y] or { inst.target_y }
		}
	}
	// A greedy single-rune loop immediately before .match never needs a shorter
	// match. Its split saves one exit frame, and the atom leaves captures intact.
	end := new_prog.len - 1
	if end >= 3 && new_prog[end].typ == .match && new_prog[end - 1].typ == .jmp
		&& new_prog[end - 1].target_x == end - 3 && new_prog[end - 2].typ in [.char, .any, .class]
		&& new_prog[end - 3].typ == .split && new_prog[end - 3].target_x == end - 2
		&& new_prog[end - 3].target_y == end {
		new_prog[end - 1] = Inst{ typ: .repeat_tail, target_x: end - 2 }
	}
	return new_prog
}

// emit_class generates the instructions for a character class node.
// It populates the bitmap for O(1) ASCII matching and the slice for Unicode.
fn (mut c Compiler) emit_class(node Node) {
	mut bitmap := [4]u32{}
	mut char_class := []rune{}
	mut inverted := node.inverted

	// Pre-compile common classes into the bitmap for O(1) lookups
	match node.typ {
		.word_char {
			for r := `0`; r <= `9`; r++ {
				set_bitmap(mut bitmap, r)
			}
			for r := `a`; r <= `z`; r++ {
				set_bitmap(mut bitmap, r)
			}
			for r := `A`; r <= `Z`; r++ {
				set_bitmap(mut bitmap, r)
			}
			set_bitmap(mut bitmap, `_`)
		}
		.non_word_char {
			inverted = true
			for r := `0`; r <= `9`; r++ {
				set_bitmap(mut bitmap, r)
			}
			for r := `a`; r <= `z`; r++ {
				set_bitmap(mut bitmap, r)
			}
			for r := `A`; r <= `Z`; r++ {
				set_bitmap(mut bitmap, r)
			}
			set_bitmap(mut bitmap, `_`)
		}
		.digit {
			for r := `0`; r <= `9`; r++ {
				set_bitmap(mut bitmap, r)
			}
		}
		.non_digit {
			inverted = true
			for r := `0`; r <= `9`; r++ {
				set_bitmap(mut bitmap, r)
			}
		}
		.whitespace {
			for r in [` `, `\t`, `\n`, `\r`, `\v`, `\f`] {
				set_bitmap(mut bitmap, r)
			}
		}
		.non_whitespace {
			inverted = true
			for r in [` `, `\t`, `\n`, `\r`, `\v`, `\f`] {
				set_bitmap(mut bitmap, r)
			}
		}
		.lowercase_char {
			for r := `a`; r <= `z`; r++ {
				set_bitmap(mut bitmap, r)
			}
		}
		.uppercase_char {
			for r := `A`; r <= `Z`; r++ {
				set_bitmap(mut bitmap, r)
			}
		}
		.char_class {
			for r in node.char_set {
				if r >= 128 {
					char_class << r
					continue
				}
				set_bitmap(mut bitmap, r)
				if node.ignore_case {
					if r >= `a` && r <= `z` {
						set_bitmap(mut bitmap, r - 32)
					} else if r >= `A` && r <= `Z` {
						set_bitmap(mut bitmap, r + 32)
					}
				}
			}
		}
		else {}
	}

	c.emit(Inst{
		typ:         .class
		char_class:  char_class
		bitmap:      bitmap
		inverted:    inverted
		non_ascii:   node.non_ascii
		ignore_case: node.ignore_case
	})
}

// emit_node handles quantifiers and loops, delegating the actual logic to emit_logic.
fn (mut c Compiler) emit_node(node Node) ! {
	for _ in 0 .. node.quant.min {
		c.emit_logic(node)!
	}

	if node.quant.max == -1 {
		split_idx := c.emit(Inst{ typ: .split })
		start_pc := c.prog.len
		if can_match_empty(node) {
			// An iteration that matches the empty string ends the loop, as in Perl.
			slot := c.slot_base + c.loop_slots
			c.loop_slots++
			c.emit(Inst{ typ: .save, group_idx: slot })
			c.emit_logic(node)!
			check_idx := c.emit(Inst{ typ: .loop_check, group_idx: slot, target_x: split_idx })
			c.prog[check_idx].target_y = c.prog.len
		} else {
			c.emit_logic(node)!
			c.emit(Inst{ typ: .jmp, target_x: split_idx })
		}
		if node.quant.greedy {
			c.prog[split_idx].target_x = start_pc
			c.prog[split_idx].target_y = c.prog.len
		} else {
			c.prog[split_idx].target_x = c.prog.len
			c.prog[split_idx].target_y = start_pc
		}
	} else if node.quant.max > node.quant.min {
		rem := node.quant.max - node.quant.min
		mut splits := []int{}
		for _ in 0 .. rem {
			idx := c.emit(Inst{ typ: .split })
			match_pc := c.prog.len
			if node.quant.greedy {
				c.prog[idx].target_x = match_pc
			} else {
				c.prog[idx].target_y = match_pc
			}
			c.emit_logic(node)!
			splits << idx
		}
		end_pc := c.prog.len
		for idx in splits {
			if node.quant.greedy {
				c.prog[idx].target_y = end_pc
			} else {
				c.prog[idx].target_x = end_pc
			}
		}
	}
}

// can_match_empty reports whether one repetition of node can match the empty string.
fn can_match_empty(node Node) bool {
	return match node.typ {
		.group { node.nodes.all(it.quant.min == 0 || can_match_empty(it)) }
		.alternation { node.alternatives.any(it.all(it.quant.min == 0 || can_match_empty(it))) }
		.start_of_string, .end_of_string, .word_boundary, .non_word_boundary { true }
		else { false }
	}
}

// emit_logic generates instructions for specific node types (char, group, alternation).
fn (mut c Compiler) emit_logic(node Node) ! {
	if c.depth >= max_compile_depth {
		return error('regex: compilation nesting depth exceeds ${max_compile_depth}')
	}
	c.depth++
	defer {
		c.depth--
	}
	match node.typ {
		.chr {
			c.emit(Inst{ typ: .char, val: node.chr, ignore_case: node.ignore_case })
		}
		.any_char {
			c.emit(Inst{ typ: .any, dot_all: node.dot_all })
		}
		.group {
			if node.group_capture_index != -1 {
				c.emit(Inst{ typ: .save, group_idx: node.group_capture_index * 2 })
			}
			for child in node.nodes {
				c.emit_node(child)!
			}
			if node.group_capture_index != -1 {
				c.emit(Inst{ typ: .save, group_idx: node.group_capture_index * 2 + 1 })
			}
		}
		.alternation {
			if node.alternatives.len == 0 {
				return
			}
			mut end_jumps := []int{}
			for i := 0; i < node.alternatives.len - 1; i++ {
				split_idx := c.emit(Inst{ typ: .split })
				c.prog[split_idx].target_x = c.prog.len
				for child in node.alternatives[i] {
					c.emit_node(child)!
				}
				end_jumps << c.emit(Inst{ typ: .jmp })
				c.prog[split_idx].target_y = c.prog.len
			}
			for child in node.alternatives.last() {
				c.emit_node(child)!
			}
			for idx in end_jumps {
				c.prog[idx].target_x = c.prog.len
			}
		}
		.start_of_string {
			c.emit(Inst{
				typ: if node.multiline { InstType.assert_line_start } else { InstType.assert_start }
			})
		}
		.end_of_string {
			c.emit(Inst{
				typ: if node.multiline { InstType.assert_line_end } else { InstType.assert_end }
			})
		}
		.word_boundary {
			c.emit(Inst{ typ: .assert_bound })
		}
		.non_word_boundary {
			c.emit(Inst{ typ: .assert_nbound })
		}
		else {
			c.emit_class(node)
		}
	}
}

// parse_hex_escape decodes the digits at pos of \xHH (two hex digits, a character)
// or \XHHHH (four hex digits, a Unicode codepoint), and returns the position after them.
fn parse_hex_escape(pattern string, pos int, esc rune) !(rune, int) {
	digits := if esc == `x` { 2 } else { 4 }
	if pos + digits > pattern.len {
		return error('\\${esc} requires exactly ${digits} hex digits')
	}
	hex_str := pattern[pos..pos + digits]
	val := strconv.parse_uint(hex_str, 16, 32) or {
		return error('Invalid hex escape \\${esc}${hex_str}')
	}
	return rune(val), pos + digits
}

// in_class_escape reports whether the ASCII byte b belongs to \w, \d, \s, \a or \A.
// \W, \D and \S give the same answer as their lower-case forms; the caller negates it.
fn in_class_escape(esc rune, b u8) bool {
	return match esc {
		`w`, `W` { is_word_char(b) }
		`d`, `D` { b >= `0` && b <= `9` }
		`s`, `S` { b == ` ` || (b >= `\t` && b <= `\r`) }
		`a` { b >= `a` && b <= `z` }
		else { b >= `A` && b <= `Z` }
	}
}

// read_class_atom reads one member of a bracket class at pos and returns it with the
// position after it. A class escape (\w \W \d \D \s \S \a \A) adds its runes to class
// and returns true as the third value. Other escapes stand for one rune.
fn read_class_atom(pattern string, pos int, mut class Node) !(rune, int, bool) {
	c, l := read_rune_at(pattern.str, pattern.len, pos)
	if l <= 0 {
		return error('Invalid UTF-8 in character class')
	}
	if c != `\\` {
		return c, pos + l, false
	}
	if pos + 1 >= pattern.len {
		return error('Unclosed character class')
	}
	esc, el := read_rune_at(pattern.str, pattern.len, pos + 1)
	if el <= 0 {
		return error('Invalid UTF-8 in character class')
	}
	next := pos + 1 + el
	match esc {
		`w`, `W`, `d`, `D`, `s`, `S`, `a`, `A` {
			negated := esc in [`W`, `D`, `S`]
			for r := rune(0); r < 128; r++ {
				if in_class_escape(esc, u8(r)) != negated {
					class.char_set << r
				}
			}
			if negated {
				// \W, \D and \S also match every non-ASCII rune
				class.non_ascii = true
			}
			return 0, next, true
		}
		`n` {
			return `\n`, next, false
		}
		`r` {
			return `\r`, next, false
		}
		`t` {
			return `\t`, next, false
		}
		`b` {
			// inside a class \b is a backspace, as in PCRE
			return rune(0x08), next, false
		}
		`x`, `X` {
			val, after := parse_hex_escape(pattern, next, esc)!
			return val, after, false
		}
		else {
			return esc, next, false
		}
	}
}

fn repetition_count(digits string) !int {
	n := strconv.parse_uint(digits, 10, int(sizeof(int)) * 8 - 1) or {
		return error('Invalid quantifier')
	}
	return int(n)
}

// parse_nodes implements a recursive descent parser to construct the AST from the pattern string.
fn parse_nodes(pattern string, pos_start int, in_group bool, group_counter_start int, passed_flags Flags, depth int, mut group_map map[string]int) !([]Node, int, int) {
	if depth > max_parse_depth {
		return error('regex: group nesting depth exceeds ${max_parse_depth}')
	}
	mut pos := pos_start
	mut group_counter := group_counter_start
	mut current_flags := passed_flags
	mut alternatives := [][]Node{}
	mut current_sequence := []Node{}

	for pos < pattern.len {
		chr, char_len := read_rune_at(pattern.str, pattern.len, pos)
		if in_group && chr == `)` {
			pos += char_len
			if alternatives.len > 0 {
				alternatives << current_sequence
				return [
					Node{
						typ:          .alternation
						alternatives: alternatives
						quant:        Quantifier{1, 1, true}
					},
				], pos, group_counter
			}
			return current_sequence, pos, group_counter
		}
		if chr == `|` {
			pos += char_len
			if current_sequence.len == 0 {
				return error('Empty alternative')
			}
			alternatives << current_sequence
			current_sequence = []Node{}
			continue
		}

		mut parsed_nodes := []Node{}
		match chr {
			`^` {
				pos += char_len
				parsed_nodes << Node{
					typ:       .start_of_string
					multiline: current_flags.multiline
				}
			}
			`$` {
				pos += char_len
				parsed_nodes << Node{
					typ:       .end_of_string
					multiline: current_flags.multiline
				}
			}
			`.` {
				pos += char_len
				parsed_nodes << Node{
					typ:     .any_char
					dot_all: current_flags.dot_all
				}
			}
			`*`, `+`, `?`, `{` {
				return error('Quantifier must follow a token')
			}
			`)` {
				// only reached when no group is open: an open group stops at its terminator above
				return error('Unmatched closing parenthesis')
			}
			`(` {
				pos += char_len
				mut idx := -1
				mut cap := true
				if pos < pattern.len && pattern[pos] == `?` {
					pos++
					if pos < pattern.len && pattern[pos] in [`i`, `m`, `s`] {
						mut scoped_flags := current_flags
						for pos < pattern.len && pattern[pos] in [`i`, `m`, `s`] {
							match pattern[pos] {
								`i` { scoped_flags.ignore_case = true }
								`m` { scoped_flags.multiline = true }
								`s` { scoped_flags.dot_all = true }
								else {}
							}

							pos++
						}
						if pos < pattern.len && pattern[pos] == `:` {
							cap = false
							pos++
							sub, new_p, new_c := parse_nodes(pattern, pos, true, group_counter,
								scoped_flags, depth + 1, mut group_map)!
							pos = new_p
							group_counter = new_c
							parsed_nodes << Node{
								typ:                 .group
								nodes:               sub
								group_capture_index: -1
							}
						} else if pos < pattern.len && pattern[pos] == `)` {
							current_flags = scoped_flags
							pos++
							continue
						} else {
							return error('Invalid inline flags')
						}
					} else if pos < pattern.len && pattern[pos] == `:` {
						cap = false
						pos++
					} else if pos < pattern.len && pattern[pos] == `P` {
						pos++
						if pos >= pattern.len || pattern[pos] != `<` {
							return error('Invalid named group syntax')
						}
						pos++
						end := pattern.index_after('>', pos) or { -1 }
						if end == -1 {
							return error('Unclosed named group')
						}
						name := pattern[pos..end]
						if name in group_map {
							return error('Duplicate named group: ${name}')
						}
						idx = group_counter
						group_map[name] = idx
						pos = end + 1
					} else {
						return error('Unsupported group syntax')
					}
				}
				if parsed_nodes.len == 0 {
					if cap {
						if idx == -1 {
							idx = group_counter
						}
						group_counter++
					}
					sub, new_p, new_c := parse_nodes(pattern, pos, true, group_counter,
						current_flags, depth + 1, mut group_map)!
					pos = new_p
					group_counter = new_c
					parsed_nodes << Node{
						typ:                 .group
						nodes:               sub
						group_capture_index: idx
					}
				}
			}
			`[` {
				pos += char_len
				inv := pos < pattern.len && pattern[pos] == `^`
				if inv {
					pos++
				}
				mut class := Node{
					typ:         .char_class
					inverted:    inv
					ignore_case: current_flags.ignore_case
				}
				for {
					if pos >= pattern.len {
						return error('Unclosed character class')
					}
					if pattern[pos] == `]` {
						pos++
						break
					}
					c, next, is_class := read_class_atom(pattern, pos, mut class)!
					pos = next
					if is_class {
						continue
					}
					if pos + 1 < pattern.len && pattern[pos] == `-` && pattern[pos + 1] != `]` {
						ec, after, end_is_class := read_class_atom(pattern, pos + 1, mut class)!
						pos = after
						if end_is_class {
							// a class escape cannot end a range, so '-' is literal
							class.char_set << c
							class.char_set << `-`
							continue
						}
						if ec < c {
							return error('Invalid character class range')
						}
						for r := c; r <= ec; r++ {
							class.char_set << r
						}
						continue
					}
					class.char_set << c
				}
				parsed_nodes << class
			}
			`\\` {
				pos += char_len
				if pos >= pattern.len {
					return error('Trailing backslash')
				}
				esc, el := read_rune_at(pattern.str, pattern.len, pos)
				pos += el
				match esc {
					`w` {
						parsed_nodes << Node{
							typ: .word_char
						}
					}
					`W` {
						parsed_nodes << Node{
							typ: .non_word_char
						}
					}
					`d` {
						parsed_nodes << Node{
							typ: .digit
						}
					}
					`D` {
						parsed_nodes << Node{
							typ: .non_digit
						}
					}
					`s` {
						parsed_nodes << Node{
							typ: .whitespace
						}
					}
					`S` {
						parsed_nodes << Node{
							typ: .non_whitespace
						}
					}
					`n` {
						parsed_nodes << Node{
							typ:         .chr
							chr:         `\n`
							ignore_case: current_flags.ignore_case
						}
					}
					`r` {
						parsed_nodes << Node{
							typ:         .chr
							chr:         `\r`
							ignore_case: current_flags.ignore_case
						}
					}
					`t` {
						parsed_nodes << Node{
							typ:         .chr
							chr:         `\t`
							ignore_case: current_flags.ignore_case
						}
					}
					`b` {
						parsed_nodes << Node{
							typ: .word_boundary
						}
					}
					`B` {
						parsed_nodes << Node{
							typ: .non_word_boundary
						}
					}
					`a` {
						parsed_nodes << Node{
							typ: .lowercase_char
						}
					}
					`A` {
						parsed_nodes << Node{
							typ: .uppercase_char
						}
					}
					`x`, `X` {
						val, next := parse_hex_escape(pattern, pos, esc)!
						pos = next
						parsed_nodes << Node{
							typ:         .chr
							chr:         val
							ignore_case: current_flags.ignore_case
						}
					}
					else {
						parsed_nodes << Node{
							typ:         .chr
							chr:         esc
							ignore_case: current_flags.ignore_case
						}
					}
				}
			}
			else {
				pos += char_len
				parsed_nodes << Node{
					typ:         .chr
					chr:         chr
					ignore_case: current_flags.ignore_case
				}
			}
		}

		if parsed_nodes.len > 0 {
			mut q := Quantifier{1, 1, true}
			if pos < pattern.len {
				peek := pattern[pos]
				match peek {
					`*` {
						q = Quantifier{0, -1, true}
						pos++
					}
					`+` {
						q = Quantifier{1, -1, true}
						pos++
					}
					`?` {
						q = Quantifier{0, 1, true}
						pos++
					}
					`{` {
						end := pattern.index_after('}', pos) or { -1 }
						if end == -1 {
							return error('Unclosed quantifier')
						}
						parts := pattern[pos + 1..end].split(',')
						if parts.len > 2 || (parts[0] == '' && (parts.len == 1 || parts[1] == '')) {
							return error('Invalid quantifier')
						}
						min := if parts[0] == '' { 0 } else { repetition_count(parts[0])! }
						max := if parts.len == 1 {
							min
						} else if parts[1] == '' {
							-1
						} else {
							repetition_count(parts[1])!
						}
						if max != -1 && max < min {
							return error('Invalid quantifier range {${min},${max}}')
						}
						q = Quantifier{min, max, true}
						pos = end + 1
					}
					else {}
				}

				if pos < pattern.len && pattern[pos] == `?` {
					q.greedy = false
					pos++
				}
			}
			parsed_nodes.last().quant = q
		}
		current_sequence << parsed_nodes
	}

	if in_group {
		return error('Missing closing parenthesis')
	}
	if alternatives.len > 0 {
		if current_sequence.len == 0 {
			return error('Empty alternative at end of pattern')
		}
		alternatives << current_sequence
		return [
			Node{
				typ:          .alternation
				alternatives: alternatives
				quant:        Quantifier{1, 1, true}
			},
		], pos, group_counter
	}
	return current_sequence, pos, group_counter
}

/******************************************************************************
*
* Virtual Machine Execution Engine (Highly Optimized)
*
******************************************************************************/

// vm_match executes the bytecode against the input string using the provided Machine state.
// OPTIMIZATION: Uses raw pointers for instruction and stack access to bypass bounds checking.
@[direct_array_access]
fn (r &Regex) vm_match(text string, start_pos int, mut m Machine) !(Match, bool) {
	unsafe {
		// Optimization: Cast voidptr to typed pointer for direct indexing
		mut cap_ptr := &int(m.captures.data)
		cap_len := m.captures.len

		// Fast clear of captures using pointer arithmetic (memset-like)
		for i := 0; i < cap_len; i++ {
			cap_ptr[i] = -1
		}

		mut sp := start_pos // String Pointer Index
		mut stack_ptr := 0 // Stack Pointer Offset

		cap_size := r.total_groups * 2 + r.loop_slots
		frame_size := cap_size + 2 // [captures..., saved_sp, saved_pc]

		// Raw pointers for hot path access
		prog_start := &Inst(r.prog.data)
		mut inst_ptr := prog_start // PC as a pointer

		str_ptr := text.str
		str_len := text.len

		// Cache stack data pointer (cast to typed pointer)
		stack_data := &int(m.stack.data)
		stack_max := m.stack.len

		for {
			// Check if we walked off the program (should be caught by match inst)
			// Using pointer arithmetic: offset = (inst_ptr - prog_start)

			match inst_ptr.typ {
				.match {
					// A full match backtracks into the other paths when it ends early, so
					// `a|ab` matches all of `ab`.
					if m.anchor_end && sp != str_len {
						goto backtrack
					}
					// Only allocate result strings on successful match
					mut s_groups := []string{cap: r.total_groups}
					for i := 0; i < r.total_groups; i++ {
						s, e := cap_ptr[i * 2], cap_ptr[i * 2 + 1]
						s_groups << if s != -1 && e >= s { text[s..e] } else { '' }
					}
					return Match{
						text:   text[start_pos..sp]
						start:  start_pos
						end:    sp
						groups: s_groups
					}, true
				}
				.char {
					if sp >= str_len {
						goto backtrack
					}
					curr_byte := str_ptr[sp]

					// Fast ASCII path
					if curr_byte < 128 && inst_ptr.val < 128 {
						mut c1, mut c2 := curr_byte, u8(inst_ptr.val)
						if inst_ptr.ignore_case {
							if c1 >= `a` && c1 <= `z` {
								c1 -= 32
							}
							if c2 >= `a` && c2 <= `z` {
								c2 -= 32
							}
						}
						if c1 == c2 {
							sp++
							inst_ptr++
							continue
						}
						goto backtrack
					}

					// UTF-8 Path
					rn, l := read_rune_at(str_ptr, str_len, sp)
					if l == 0 {
						goto backtrack
					}

					mut match_ok := false
					if inst_ptr.ignore_case {
						r1 := if rn >= `a` && rn <= `z` { rn - 32 } else { rn }
						r2 := if inst_ptr.val >= `a` && inst_ptr.val <= `z` {
							inst_ptr.val - 32
						} else {
							inst_ptr.val
						}
						if r1 == r2 {
							match_ok = true
						}
					} else if rn == inst_ptr.val {
						match_ok = true
					}

					if match_ok {
						sp += l
						inst_ptr++
					} else {
						goto backtrack
					}
				}
				.string {
					if sp + inst_ptr.val_len > str_len {
						goto backtrack
					}
					// Inline memcmp
					v_str := inst_ptr.val_str.str
					for i in 0 .. inst_ptr.val_len {
						if str_ptr[sp + i] != v_str[i] {
							goto backtrack
						}
					}
					sp += inst_ptr.val_len
					inst_ptr++
				}
				.class {
					if sp >= str_len {
						goto backtrack
					}
					c_byte := str_ptr[sp]
					mut matched := false
					mut cl := 1

					// Optimization: Bitmap lookup for ASCII
					if c_byte < 128 {
						if (inst_ptr.bitmap[c_byte >> 5] & (u32(1) << (c_byte & 31))) != 0 {
							matched = true
						}
					} else {
						rn, l := read_rune_at(str_ptr, str_len, sp)
						if l <= 0 {
							goto backtrack
						}
						cl = l
						if inst_ptr.non_ascii {
							matched = true
						} else {
							for cr in inst_ptr.char_class {
								if cr == rn {
									matched = true
									break
								}
							}
						}
					}

					if matched != inst_ptr.inverted {
						sp += cl
						inst_ptr++
					} else {
						goto backtrack
					}
				}
				.any {
					if sp >= str_len {
						goto backtrack
					}
					if inst_ptr.dot_all || str_ptr[sp] != `\n` {
						_, cl := read_rune_at(str_ptr, str_len, sp)
						if cl == 0 {
							goto backtrack
						}
						sp += cl
						inst_ptr++
					} else {
						goto backtrack
					}
				}
				.save {
					cap_ptr[inst_ptr.group_idx] = sp
					inst_ptr++
				}
				.split {
					if stack_max - stack_ptr < frame_size {
						if m.fail_on_stack_overflow {
							return StackOverflowError{
								max_stack_depth: r.max_stack_depth
							}
						}
						goto backtrack
					}

					// Optimization: Unrolled stack push
					stack_offset := stack_ptr
					for i in 0 .. cap_size {
						stack_data[stack_offset + i] = cap_ptr[i]
					}
					stack_data[stack_offset + cap_size] = sp
					// Save backtrack target PC index
					stack_data[stack_offset + cap_size + 1] = inst_ptr.target_y

					stack_ptr += frame_size
					// Jump to primary target (convert index to pointer)
					// FIX: Use pointer indexing instead of addition to avoid type mismatch
					inst_ptr = &prog_start[inst_ptr.target_x]
				}
				.repeat_tail {
					// The preceding split pushed [captures..., saved_sp, saved_pc].
					stack_data[stack_ptr - 2] = sp
					inst_ptr = &prog_start[inst_ptr.target_x]
				}
				.jmp {
					inst_ptr = &prog_start[inst_ptr.target_x]
				}
				.loop_check {
					if sp != cap_ptr[inst_ptr.group_idx] {
						inst_ptr = &prog_start[inst_ptr.target_x]
					} else {
						inst_ptr = &prog_start[inst_ptr.target_y]
					}
				}
				.assert_start {
					if sp == 0 {
						inst_ptr++
					} else {
						goto backtrack
					}
				}
				.assert_end {
					if sp == str_len {
						inst_ptr++
					} else {
						goto backtrack
					}
				}
				.assert_line_start {
					if sp == 0 || (sp > 0 && str_ptr[sp - 1] == `\n`) {
						inst_ptr++
					} else {
						goto backtrack
					}
				}
				.assert_line_end {
					if sp == str_len || str_ptr[sp] == `\n` {
						inst_ptr++
					} else {
						goto backtrack
					}
				}
				.assert_bound, .assert_nbound {
					l := if sp > 0 { is_word_char(str_ptr[sp - 1]) } else { false }
					r_ := if sp < str_len { is_word_char(str_ptr[sp]) } else { false }
					if (inst_ptr.typ == .assert_bound && l != r_)
						|| (inst_ptr.typ == .assert_nbound && l == r_) {
						inst_ptr++
					} else {
						goto backtrack
					}
				}
			}

			continue

			backtrack:
			if stack_ptr <= 0 {
				return Match{}, false
			}

			stack_ptr -= frame_size
			stack_offset := stack_ptr

			// Restore captures
			for i in 0 .. cap_size {
				cap_ptr[i] = stack_data[stack_offset + i]
			}
			sp = stack_data[stack_offset + cap_size]
			// Restore PC from index (explicit cast for pointer arithmetic)
			// FIX: Use pointer indexing instead of addition
			inst_ptr = &prog_start[stack_data[stack_offset + cap_size + 1]]
		}
	}
	return Match{}, false
}

/******************************************************************************
*
* Public API
*
******************************************************************************/

// find returns the first match of the regex in text.
// Preserves legacy backtracking behavior on stack exhaustion;
// use `find_checked` to fail closed with `StackOverflowError`.
pub fn (r &Regex) find(text string) ?Match {
	return r.find_from(text, 0)
}

// find_checked returns the first match of the regex in text, along with whether a match was found.
// Returns `StackOverflowError` if the backtracking stack reaches `max_stack_depth`.
pub fn (r &Regex) find_checked(text string) !(Match, bool) {
	return r.find_from_checked(text, 0)
}

// find_from returns the first match starting from start_index.
// Optimized with fast prefix skipping and anchor checks.
// Preserves legacy backtracking behavior on stack exhaustion;
// use `find_from_checked` to fail closed with `StackOverflowError`.
pub fn (r &Regex) find_from(text string, start_index int) ?Match {
	res, matched := r.find_from_internal(text, start_index, false) or { return none }
	if !matched {
		return none
	}
	return res
}

// find_from_checked returns the first match starting from start_index, along with whether a match was found.
// Returns `StackOverflowError` if the backtracking stack reaches `max_stack_depth`.
pub fn (r &Regex) find_from_checked(text string, start_index int) !(Match, bool) {
	return r.find_from_internal(text, start_index, true)
}

fn (r &Regex) find_from_internal(text string, start_index int, fail_on_overflow bool) !(Match, bool) {
	if start_index < 0 || start_index > text.len {
		return Match{}, false
	}
	mut m := r.new_machine()
	m.fail_on_stack_overflow = fail_on_overflow

	// Optimization: Anchored pattern (^) only checks the start
	if r.anchored {
		if start_index == 0 {
			return r.vm_match(text, 0, mut m)
		}
		// If multiline mode is NOT enabled, ^ only matches index 0.
		// If multiline is enabled, we need to check every newline, handled by logic below.
		// Note: The compiler sets anchored=true only for ^ at start.
		// If multiline flag is set dynamically inside pattern, strict anchoring logic might differ,
		// but standard ^ usage benefits here.
	}

	// Optimization: Boyer-Moore-like literal prefix skip
	if r.has_prefix {
		mut i := text.index_after(r.prefix_lit, start_index) or { -1 }
		for i != -1 {
			res, matched := r.vm_match(text, i, mut m)!
			if matched {
				return res, true
			}
			i = text.index_after(r.prefix_lit, i + 1) or { -1 }
		}
		return Match{}, false
	}

	for i := start_index; i <= text.len; i++ {
		// Skip UTF-8 continuation bytes to ensure we only match at rune boundaries
		// 0xC0 (11000000) is the start of a multi-byte sequence, 0x80 (10000000) is a continuation
		if i > 0 && i < text.len && (text[i] & 0xC0) == 0x80 {
			continue
		}
		res, matched := r.vm_match(text, i, mut m)!
		if matched {
			return res, true
		}
	}
	return Match{}, false
}

// find_all returns all non-overlapping matches in text.
// Preserves legacy backtracking behavior on stack exhaustion;
// use `find_all_checked` to fail closed with `StackOverflowError`.
pub fn (r &Regex) find_all(text string) []Match {
	return r.find_all_internal(text, false) or { return []Match{} }
}

// find_all_checked returns all non-overlapping matches in text.
// Returns `StackOverflowError` if the backtracking stack reaches `max_stack_depth`.
pub fn (r &Regex) find_all_checked(text string) ![]Match {
	return r.find_all_internal(text, true)
}

fn (r &Regex) find_all_internal(text string, fail_on_overflow bool) ![]Match {
	mut matches := []Match{}
	mut m := r.new_machine()
	m.fail_on_stack_overflow = fail_on_overflow
	mut i := 0
	for i <= text.len {
		if i > 0 && i < text.len && (text[i] & 0xC0) == 0x80 {
			i++
			continue
		}
		res, matched := r.vm_match(text, i, mut m)!
		if matched {
			matches << res
			if res.end > i {
				i = res.end
			} else {
				// Empty match: advance by one full rune to avoid infinite loop
				_, rune_len := read_rune_at(text.str, text.len, i)
				i += if rune_len > 0 { rune_len } else { 1 }
			}
		} else {
			i++
		}
	}
	return matches
}

// replace replaces the first match using repl. $0 expands to the whole match,
// $1 through $9 to captured groups, and missing groups to an empty string.
pub fn (r &Regex) replace(text string, repl string) string {
	res := r.find(text) or { return text }
	mut sb := strings.new_builder(text.len + repl.len)
	sb.write_string(text[0..res.start])
	mut i := 0
	for i < repl.len {
		if repl[i] == `$` && i + 1 < repl.len {
			next_char := repl[i + 1]
			if next_char >= `0` && next_char <= `9` {
				if value := res.get(int(next_char - `0`)) {
					sb.write_string(value)
				}
				i += 2
				continue
			}
		}
		sb.write_u8(repl[i])
		i++
	}
	sb.write_string(text[res.end..])
	return sb.str()
}

// fullmatch returns a Match only if the pattern matches the entire text.
// Preserves legacy backtracking behavior on stack exhaustion;
// use `fullmatch_checked` to fail closed with `StackOverflowError`.
pub fn (r &Regex) fullmatch(text string) ?Match {
	mut m := r.new_machine()
	m.anchor_end = true
	res, matched := r.vm_match(text, 0, mut m) or { return none }
	if !matched {
		return none
	}
	return res
}

// fullmatch_checked returns a Match only if the pattern matches the entire text, along with whether a match was found.
// Returns `StackOverflowError` if the backtracking stack reaches `max_stack_depth`.
pub fn (r &Regex) fullmatch_checked(text string) !(Match, bool) {
	mut m := r.new_machine()
	m.anchor_end = true
	m.fail_on_stack_overflow = true
	return r.vm_match(text, 0, mut m)
}

// group_by_name retrieves text captured by a named group.
pub fn (r &Regex) group_by_name(m Match, name string) string {
	idx := r.group_map[name] or { return '' }
	return if idx < m.groups.len { m.groups[idx] } else { '' }
}

/******************************************************************************
*
* Compatibility Layer
*
******************************************************************************/

// new_regex is a helper wrapper to compile a regex pattern.
pub fn new_regex(pattern string, _ int) !Regex {
	return compile(pattern)
}

// match_str is a compatibility alias for find_from.
pub fn (r &Regex) match_str(text string, start_index int, _ int) ?Match {
	return r.find_from(text, start_index)
}

// get returns the matched text for a specific group index.
// Index 0 returns the full match, 1..n returns capture groups.
pub fn (m Match) get(idx int) ?string {
	if idx == 0 {
		return m.text
	}
	if idx > 0 && idx <= m.groups.len {
		return m.groups[idx - 1]
	}
	return none
}

// get_all returns a list of all captured strings, starting with the full match at index 0.
pub fn (m Match) get_all() []string {
	mut res := [m.text]
	res << m.groups
	return res
}
