// Copyright (c) 2019-2024 Alexander Medvednikov. All rights reserved.
// Use of this source code is governed by an MIT license
// that can be found in the LICENSE file.
module main

import os
import term
import rand
import readline
import replcmd
import os.cmdline
import v.util.version

struct Repl {
mut:
	readline     readline.Readline
	indent       int    // indentation level
	in_func      bool   // inside function decl
	in_struct    bool   // inside struct decl
	in_enum      bool   // inside enum decl
	in_interface bool   // inside interface decl
	line         string // the current line entered by the user
	is_pin       bool   // does the repl 'pin' entered source code
	folder       string // the folder in which the repl will write its temporary source files
	last_output  string // the last repl output

	modules         map[string][]string // all the import modules
	alias           map[string]string   // all the alias used in the import
	includes        []string            // all the #include statements
	functions       []string            // all the user function declarations
	functions_name  []string            // all the user function names
	structs         []string            // all the struct definitions
	enums           []string            // all the enum definitions
	consts          []string            // all the const definitions
	types           []string            // all the type definitions
	interfaces      []string            // all the interface definitions
	lines           []string            // all the other lines/statements
	exec_lines      []string            // executable statements with restored runtime values
	temp_lines      []string            // all the temporary expressions/printlns
	vstartup_lines  []string            // lines in the `VSTARTUP` file
	eval_func_lines []string            // same line of the `VSTARTUP` file, but used to test fn type
}

const is_stdin_a_pipe = os.is_atty(0) == 0
const vexe = os.getenv('VEXE')
const vquiet = os.getenv('VQUIET') != ''
const vstartup = os.getenv('VSTARTUP')
const repl_folder = os.join_path(os.vtmp_dir(), 'repl')

const possible_statement_patterns = [
	'++',
	'--',
	'/*',
	'assert ',
	'fn ',
	'pub ',
	'mut ',
	'enum ',
	'const ',
	'struct ',
	'interface ',
	'import ',
	'#include ',
	'for ',
	'if ',
	'or ',
	' as ',
]

enum FnType {
	none
	void
	fn_type
}

enum DeclType {
	include   // #include ...
	const     // const ...
	type      // type ...
	enum      // enum ...
	fn        // fn ...
	struct    // struct ...
	interface // interface ...
	stmt      // statement
}

struct SnapshotAssignment {
	lhs  string
	name string
	op   string
}

struct TimeSnapshot {
	unix       i64
	nanosecond int
	is_local   bool
}

fn new_repl(folder string) Repl {
	vstartup_source := os.read_file(vstartup) or { '' }.trim_right('\n\r').split_into_lines()
	os.mkdir_all(folder) or {}
	return Repl{
		readline:        readline.Readline{
			skip_empty: true
		}
		folder:          folder
		modules:         {
			'os':   []
			'time': []
			'math': []
		}
		vstartup_lines:  vstartup_source
		// Test file used to check if a function as a void return or a value return.
		eval_func_lines: vstartup_source
	}
}

fn endline_if_missed(line string) string {
	if line.ends_with('\n') {
		return line
	}
	return line + '\n'
}

fn starts_with_type_decl(line string, type_name string) bool {
	if line.starts_with(type_name + ' ') || line.starts_with(type_name + '\t') {
		return true
	}
	if line.starts_with('pub ') || line.starts_with('pub\t') {
		substring := line[3..].trim_space()
		if substring.starts_with(type_name + ' ') || substring.starts_with(type_name + '\t') {
			return true
		}
	}
	return false
}

fn repl_help() {
	println(version.full_v_version(false))
	println('
	|help                   Displays this information.
	|list                   Show the program so far.
	|reset                  Clears the accumulated program, so you can start a fresh.
	|Ctrl-C, Ctrl-D, exit   Exits the REPL.
	|clear                  Clears the screen.
	|pin                    Pins the entered program to the top.
	|os.input(prompt)       Read a literal answer, e.g. n := os.input("n: ").int()
	|!sh COMMAND            Run a shell command.
	|!sh cd DIRECTORY       Change the REPL directory. Quote paths with spaces.
'.strip_margin())
}

fn run_shell(command string) {
	trimmed := command.trim_left(' \t')
	if trimmed == 'cd' || trimmed.starts_with('cd ') || trimmed.starts_with('cd\t') {
		dir := replcmd.cd_directory(trimmed[2..], os.user_os() == 'windows') or {
			eprintln('`${command}` failed, err: ${err}')
			return
		}
		os.chdir(dir) or { eprintln('`${command}` failed, err: ${err}') }
	} else {
		os.system_args(if os.user_os() == 'windows' {
			['cmd.exe', '/d', '/s', '/c', command]
		} else {
			['sh', '-c', command]
		})
	}
}

fn (mut r Repl) checks() bool {
	mut quote := u8(0)
	mut raw := false
	was_indent := r.indent > 0
	for i := 0; i < r.line.len; i++ {
		ch := r.line[i]
		if quote != 0 {
			if !raw && ch == `\\` {
				i++
			} else if ch == quote {
				quote = 0
			}
			continue
		}
		if ch in [`'`, `"`, `\``] {
			raw = i > 0 && r.line[i - 1] == `r` && (i == 1 || !is_repl_ident_char(r.line[i - 2]))
			quote = ch
			continue
		}
		if r.line[i] == `{` {
			r.line = r.line[..i + 1] + '\n' + r.line[i + 1..]
			i++
			r.indent++
		}
		if r.line[i] == `}` {
			r.line = r.line[..i] + '\n' + r.line[i..]
			i++
			r.indent--
			if r.indent == 0 {
				r.in_func = false
				r.in_struct = false
				r.in_enum = false
				r.in_interface = false
			}
		}
	}
	return (was_indent && r.indent <= 0) || r.indent > 0
}

fn (r &Repl) function_call(line string) (bool, FnType) {
	for function in r.functions_name {
		is_function_definition := line.replace(' ', '').starts_with('${function}:=')
		if line.starts_with(function) && !is_function_definition {
			// TODO(vincenzopalazzo) store the type of the function here
			fntype := r.check_fn_type_kind(line)
			return true, fntype
		}
	}

	if line.contains(':=') {
		// an assignment to a variable:
		// `z := abc()`
		return false, FnType.none
	}

	// Check if it is a Vlib call
	// TODO(vincenzopalazzo): auto import the module?
	if r.is_function_call(line) {
		fntype := r.check_fn_type_kind(line)
		return true, fntype
	}
	return false, FnType.none
}

// TODO(vincenzopalazzo) Remove this fancy check and add a regex
fn (r &Repl) is_function_call(line string) bool {
	return !line.starts_with('[') && line.contains('.') && line.contains('(')
		&& (line.ends_with(')') || line.ends_with('?') || line.ends_with('!'))
}

// Convert the list of modules that we parsed already,
// to a sequence of V source code lines
fn (r &Repl) import_to_source_code() []string {
	mut imports_line := []string{}
	for mod, value in r.modules {
		mut import_str := 'import ${mod}'
		if mod in r.alias {
			import_str += ' as ${r.alias[mod]}'
		}
		if value.len > 0 {
			import_str += '{ '
			for val in value {
				import_str += '${val}, '
			}
			import_str += '}'
		}
		imports_line << endline_if_missed(import_str)
	}
	return imports_line
}

fn (r &Repl) current_source_code(should_add_temp_lines bool, not_add_print bool) string {
	mut all_lines := r.import_to_source_code()

	if vstartup != '' {
		mut lines := []string{}
		if !not_add_print {
			lines = r.vstartup_lines.filter(!it.starts_with('print'))
		} else {
			lines = r.vstartup_lines.clone()
		}
		all_lines << lines
	}
	all_lines << r.includes
	all_lines << r.types
	all_lines << r.enums
	all_lines << r.consts
	all_lines << r.structs
	all_lines << r.interfaces
	all_lines << r.functions
	all_lines << r.exec_lines

	if should_add_temp_lines {
		all_lines << r.temp_lines
	}
	return all_lines.join('\n')
}

fn (r &Repl) insert_source_code(typ DeclType, lines []string) string {
	mut all_lines := r.import_to_source_code()

	if vstartup != '' {
		all_lines << r.vstartup_lines.filter(!it.starts_with('print'))
	}
	all_lines << r.includes
	if typ == .include {
		all_lines << lines
	}
	all_lines << r.types
	if typ == .type {
		all_lines << lines
	}
	all_lines << r.enums
	if typ == .enum {
		all_lines << lines
	}
	all_lines << r.consts
	if typ == .const {
		all_lines << lines
	}
	all_lines << r.structs
	if typ == .struct {
		all_lines << lines
	}
	all_lines << r.interfaces
	if typ == .interface {
		all_lines << lines
	}
	all_lines << r.functions
	if typ == .fn {
		all_lines << lines
	}
	all_lines << r.exec_lines
	if typ == .stmt {
		all_lines << lines
	}
	return all_lines.join('\n')
}

fn (r &Repl) current_display_source_code(should_add_temp_lines bool, not_add_print bool) string {
	mut all_lines := r.import_to_source_code()
	if vstartup != '' {
		mut lines := []string{}
		if !not_add_print {
			lines = r.vstartup_lines.filter(!it.starts_with('print'))
		} else {
			lines = r.vstartup_lines.clone()
		}
		all_lines << lines
	}
	all_lines << r.includes
	all_lines << r.types
	all_lines << r.enums
	all_lines << r.consts
	all_lines << r.structs
	all_lines << r.interfaces
	all_lines << r.functions
	all_lines << r.lines
	if should_add_temp_lines {
		all_lines << r.temp_lines
	}
	return all_lines.join('\n')
}

// the new_line is probably a function call, but some function calls
// do not return anything, while others return results.
// This function checks which one we have:
fn (r &Repl) check_fn_type_kind(new_line string) FnType {
	source_code := r.current_source_code(true, false) + '\nprintln(${new_line})'
	check_file := os.join_path(r.folder, '${rand.ulid()}.vrepl.check.v')
	os.write_file(check_file, source_code) or { panic(err) }
	defer {
		os.rm(check_file) or {}
	}
	// Default module caching keeps repeated REPL checks responsive by reusing cached modules.
	// -w suppresses warnings from this synthetic println probe.
	// -check just does syntax and checker analysis without generating/running code.
	os_response := execute_repl_v_command(vexe, ['-w', '-check', check_file]) or {
		return FnType.none
	}
	str_response := convert_output(os_response.output)
	if os_response.exit_code != 0 && str_response.contains('can not print void expressions') {
		return FnType.void
	}
	return FnType.fn_type
}

// parse the import statement in `line`, updating the Repl alias maps
fn (mut r Repl) parse_import(line string) {
	if !line.contains('import') {
		eprintln("the line doesn't contain an `import` keyword")
		return
	}
	tokens := r.line.fields()
	// module name
	mod := tokens[1]
	// set alias
	if line.contains('as ') && tokens.len >= 4 {
		alias := tokens[3]
		if mod !in r.alias {
			r.alias[mod] = alias
		}
	}

	// set value
	if line.contains('{') && line.contains('}') {
		if mod !in r.modules {
			r.modules[mod] = []string{}
		}
		values := line.split('{')[1].split('}')[0]
		for value in values.split(',') {
			r.modules[mod] << value
		}
	} else {
		if mod !in r.modules {
			r.modules[mod] = []string{}
		}
	}
}

// clear the screen, then list source code
fn (mut r Repl) pin() {
	term.erase_clear()
	r.list_source()
}

// print source code
fn (mut r Repl) list_source() {
	source_code := r.current_display_source_code(true, true)
	println('\n${source_code.replace('\n\n', '\n')}')
}

fn highlight_console_command(command string) string {
	return term.bright_white(term.bright_bg_black(' ${command} '))
}

fn highlight_repl_command(command string) string {
	return term.bright_white(term.bg_blue(' ${command} '))
}

fn print_welcome_screen() {
	if vquiet {
		return
	}
	cmd_exit := highlight_repl_command('exit')
	cmd_list := highlight_repl_command('list')
	cmd_help := highlight_repl_command('help')
	cmd_v_help := highlight_console_command('v help')
	cmd_v_run := highlight_console_command('v run main.v')
	file_main := highlight_console_command('main.v')
	vbar := term.bright_green('|')
	width, _ := term.get_terminal_size() // get the size of the terminal
	vlogo := [
		term.bright_blue(r' ____    ____ '),
		term.bright_blue(r' \   \  /   / '),
		term.bright_blue(r'  \   \/   /  '),
		term.bright_blue(r'   \      /   '),
		term.bright_blue(r'    \    /    '),
		term.bright_blue(r'     \__/     '),
	]
	help_text := [
		'Welcome to the V REPL (for help with V itself, type ${cmd_exit}, then run ${cmd_v_help}).',
		'Note: the REPL is highly experimental. For best V experience, use a text editor, ',
		'save your code in a ${file_main} file and execute: ${cmd_v_run}',
		'${version.full_v_version(false)} . Use ${cmd_list} to see the accumulated program so far.',
		'Use Ctrl-C or ${cmd_exit} to exit, or ${cmd_help} to see other available commands.',
	]
	if width >= 97 {
		eprintln('${vlogo[0]}')
		eprintln('${vlogo[1]} ${vbar}  ${help_text[0]}')
		eprintln('${vlogo[2]} ${vbar}  ${help_text[1]}')
		eprintln('${vlogo[3]} ${vbar}  ${help_text[2]}')
		eprintln('${vlogo[4]} ${vbar}  ${help_text[3]}')
		eprintln('${vlogo[5]} ${vbar}  ${help_text[4]}')
		eprintln('')
	} else {
		if width >= 14 {
			left_margin := ' '.repeat(int(width / 2 - 7))
			for l in vlogo {
				println(left_margin + l)
			}
		}
		println(help_text.join('\n'))
	}
}

fn remove_comment(oline string) string {
	mut inside_string := false
	mut escaped := false
	mut maybe_comment := false

	mut string_delim := 0

	mut i := 0
	for i < oline.len {
		match oline[i] {
			`"`, `'` {
				if !escaped {
					if inside_string && string_delim == oline[i] {
						inside_string = false
					} else if !inside_string {
						inside_string = true
						maybe_comment = false
						string_delim = oline[i]
					}
				} else {
					escaped = false
				}
			}
			`\\` {
				if inside_string {
					escaped = !escaped
				}
			}
			`/` {
				if maybe_comment {
					i--
					break
				} else if !inside_string {
					maybe_comment = true
				}
			}
			else {
				escaped = false
				maybe_comment = false
			}
		}

		i++
	}

	return oline[..i]
}

fn is_repl_ident_start(ch u8) bool {
	return (`a` <= ch && ch <= `z`) || (`A` <= ch && ch <= `Z`) || ch == `_`
}

fn is_repl_ident_char(ch u8) bool {
	return is_repl_ident_start(ch) || (`0` <= ch && ch <= `9`)
}

fn is_repl_ident(name string) bool {
	if name.len == 0 || !is_repl_ident_start(name[0]) {
		return false
	}
	for i := 1; i < name.len; i++ {
		if !is_repl_ident_char(name[i]) {
			return false
		}
	}
	return true
}

fn find_assignment_operator(line string) (int, string) {
	mut inside_string := false
	mut escaped := false
	mut string_delim := u8(0)
	for i := 0; i < line.len; i++ {
		match line[i] {
			`"`, `'` {
				if !escaped {
					if inside_string && string_delim == line[i] {
						inside_string = false
					} else if !inside_string {
						inside_string = true
						string_delim = line[i]
					}
				} else {
					escaped = false
				}
			}
			`\\` {
				if inside_string {
					escaped = !escaped
				} else {
					escaped = false
				}
			}
			`:` {
				if !inside_string && i + 1 < line.len && line[i + 1] == `=` {
					return i, ':='
				}
				escaped = false
			}
			`=` {
				prev_is_assignment_op := i > 0
					&& line[i - 1] in [`!`, `<`, `>`, `=`, `:`, `+`, `-`, `*`, `/`, `%`, `&`, `|`,
						`^`]
				next_is_assignment_op := i + 1 < line.len && line[i + 1] == `=`
				if !inside_string && !prev_is_assignment_op && !next_is_assignment_op {
					return i, '='
				}
				escaped = false
			}
			else {
				escaped = false
			}
		}
	}
	return -1, ''
}

fn parse_simple_assignment(line string) ?SnapshotAssignment {
	idx, op := find_assignment_operator(line)
	if idx < 1 {
		return none
	}
	rhs_idx := idx + op.len
	if rhs_idx >= line.len || line[rhs_idx..].trim_space().len == 0 {
		return none
	}
	lhs := line[..idx].trim_space()
	if lhs.len == 0 {
		return none
	}
	mut name := lhs
	if lhs.starts_with('mut ') {
		name = lhs[4..].trim_space()
	}
	if name.len == 0 || name.contains_any(',.[({}: ') || !is_repl_ident(name) {
		return none
	}
	return SnapshotAssignment{
		lhs:  lhs
		name: name
		op:   op
	}
}

fn repl_string_literal(s string) string {
	escaped := s.replace_each(['\\', '\\\\', "'", "\\'", '\n', '\\n', '\r', '\\r', '\t', '\\t',
		'$', r'\$'])
	return "'${escaped}'"
}

// Replace complete os.input calls with literal answers before evaluating
// the line. Scan the original text so an answer is never treated as a call.
fn (mut r Repl) read_input_calls(line string) ?string {
	mut result := ''
	mut copied := 0
	mut quote := u8(0)
	mut raw := false
	mut start := 0
	mut depth := 0
	mut comment_depth := 0
	for i := 0; i < line.len; i++ {
		ch := line[i]
		if quote != 0 {
			if !raw && ch == `\\` {
				i++
			} else if ch == quote {
				quote = 0
			}
			continue
		}
		if ch == `/` && line[i..].starts_with('/*') {
			comment_depth++
			i++
			continue
		}
		if comment_depth > 0 {
			if ch == `*` && line[i..].starts_with('*/') {
				comment_depth--
				i++
			}
			continue
		}
		if ch in [`'`, `"`, `\``] {
			raw = i > 0 && line[i - 1] == `r` && (i == 1 || !is_repl_ident_char(line[i - 2]))
			quote = ch
			continue
		}
		if ch == `/` && line[i..].starts_with('//') {
			break
		}
		if depth == 0 {
			if ch == `o` && (i == 0 || (!is_repl_ident_char(line[i - 1]) && line[i - 1] != `.`))
				&& line[i..].starts_with('os.input(') {
				start = i
				i += 'os.input('.len - 1
				depth = 1
			}
		} else if ch == `(` {
			depth++
		} else if ch == `)` {
			depth--
			if depth == 0 {
				arg := line[start + 'os.input('.len..i].trim_space()
				prompt := if arg.starts_with("r'") || arg.starts_with('r"') {
					arg[2..arg.len - 1]
				} else {
					arg.trim('\'"')
				}
				answer := r.get_one_line(prompt)?
				result += line[copied..start] + repl_string_literal(answer.trim_right('\r\n'))
				copied = i + 1
			}
		}
	}
	return result + line[copied..]
}

const vrepl_i64_max = '9223372036854775807'
const vrepl_u64_max = '18446744073709551615'
const vrepl_u128_max = '340282366920938463463374607431768211455'

// decimal_within reports whether a positive decimal number fits under `max`. The lengths are
// compared first, so a 39-digit literal never has to be parsed.
fn decimal_within(value string, max string) bool {
	if value.len != max.len {
		return value.len < max.len
	}
	return value <= max
}

// repl_digit_of_base reports whether a character can appear in a literal of that base.
fn repl_digit_of_base(c u8, base int) bool {
	return match base {
		2 { c == `0` || c == `1` }
		8 { c >= `0` && c <= `7` }
		16 { (c >= `0` && c <= `9`) || (c >= `a` && c <= `f`) || (c >= `A` && c <= `F`) }
		else { c >= `0` && c <= `9` }
	}
}

// repl_literal_is_negated reports whether the literal at `start` has a minus in front of it.
fn repl_literal_is_negated(line string, start int) bool {
	mut k := start - 1
	for k >= 0 && line[k] == ` ` {
		k--
	}
	return k >= 0 && line[k] == `-`
}

// repl_literal_carries_its_type reports whether the literal is already the argument of a
// conversion, since the type that conversion names is the one that governs.
fn repl_literal_carries_its_type(line string, start int) bool {
	names := ['u8', 'u16', 'u32', 'u64', 'u128', 'i8', 'i16', 'i32', 'i64', 'i128', 'int', 'uint',
		'usize', 'isize', 'rune', 'char', 'f32', 'f64']
	mut k := start - 1
	for k >= 0 && line[k] == ` ` {
		k--
	}
	if k < 0 || line[k] != `(` {
		return false
	}
	mut b := k
	for b > 0 && is_repl_ident_char(line[b - 1]) {
		b--
	}
	return b < k && line[b..k] in names
}

// widen_oversized_literals gives an integer literal beyond `int`'s range the narrowest type
// that holds it. A bare integer literal is typed `int`, so the REPL either refuses a value a
// user typed only to look at, or, under `-repl run`, keeps its low bits and prints a
// different number. The REPL compiles a program it wrote itself, so it can name the type.
fn widen_oversized_literals(line string) string {
	mut out := []u8{}
	mut i := 0
	for i < line.len {
		ch := line[i]
		if ch == `'` || ch == `"` {
			out << ch
			i++
			for i < line.len {
				out << line[i]
				if line[i] == `\\` && i + 1 < line.len {
					out << line[i + 1]
					i += 2
					continue
				}
				if line[i] == ch {
					i++
					break
				}
				i++
			}
			continue
		}
		if ch == `/` && i + 1 < line.len && line[i + 1] == `/` {
			out << line[i..].bytes()
			break
		}
		if !(ch >= `0` && ch <= `9`) || (i > 0 && is_repl_ident_char(line[i - 1])) {
			out << ch
			i++
			continue
		}
		mut base := 10
		mut j := i
		if ch == `0` && i + 1 < line.len
			&& (line[i + 1] == `x` || line[i + 1] == `X` || line[i + 1] == `b` || line[i + 1] == `B`
				|| line[i + 1] == `o` || line[i + 1] == `O`) {
			base = if line[i + 1] == `x` || line[i + 1] == `X` {
				16
			} else if line[i + 1] == `b` || line[i + 1] == `B` {
				2
			} else {
				8
			}
			j = i + 2
		}
		for j < line.len && (line[j] == `_` || repl_digit_of_base(line[j], base)) {
			j++
		}
		digits := line[i..j].replace('_', '').trim_left('0')
		mut typ := ''
		part_of_a_bigger_token := j < line.len && (is_repl_ident_char(line[j])
			|| (line[j] == `.` && j + 1 < line.len && line[j + 1] >= `0` && line[j + 1] <= `9`))
		if !part_of_a_bigger_token && !repl_literal_carries_its_type(line, i) {
			n := digits.len
			negated := repl_literal_is_negated(line, i)
			if base == 10 {
				if !decimal_within(digits, vrepl_i64_max) {
					if decimal_within(digits, vrepl_u64_max) {
						typ = if negated { 'i128' } else { 'u64' }
					} else if decimal_within(digits, vrepl_u128_max) {
						typ = if negated { 'i128' } else { 'u128' }
					}
				}
			} else if base == 16 {
				if n == 16 && digits[0] > `7` {
					typ = if negated { 'i128' } else { 'u64' }
				} else if n > 16 && n <= 32 {
					typ = if negated { 'i128' } else { 'u128' }
				}
			} else if base == 2 {
				if n == 64 && digits[0] == `1` {
					typ = if negated { 'i128' } else { 'u64' }
				} else if n > 64 && n <= 128 {
					typ = if negated { 'i128' } else { 'u128' }
				}
			} else {
				if n > 21 && n <= 42 {
					typ = if negated { 'i128' } else { 'u128' }
				}
			}
		}
		if typ.len == 0 {
			out << line[i..j].bytes()
		} else {
			out << typ.bytes()
			out << `(`
			out << line[i..j].bytes()
			out << `)`
		}
		i = j
	}
	return out.bytestr()
}

fn (mut r Repl) add_statement_line(display_line string, exec_line string) {
	r.lines << display_line
	r.exec_lines << exec_line
}

fn (mut r Repl) add_statement_lines(lines []string) {
	r.lines << lines
	r.exec_lines << lines
}

// Snapshot time.Time assignments so rerunning the accumulated source
// keeps the original timestamp instead of calling time.now() again.
fn (r &Repl) capture_time_snapshot(source_code string, assignment SnapshotAssignment) ?TimeSnapshot {
	marker := '__vrepl_time_snapshot__${rand.ulid()}'
	mut probe_source := source_code
	probe_source += "\nprintln(${repl_string_literal(marker)} + '\\t' + typeof(${assignment.name}).name + '\\t' + ${assignment.name}.unix().str() + '\\t' + ${assignment.name}.nanosecond.str() + '\\t' + ${assignment.name}.is_local.str())\n"
	probe_file := os.join_path(r.folder, '${rand.ulid()}.vrepl.time_snapshot.v')
	os.write_file(probe_file, probe_source) or { return none }
	defer {
		os.rm(probe_file) or {}
	}
	result := repl_run_vfile(probe_file) or { return none }
	if result.exit_code != 0 {
		return none
	}
	lines := convert_output(result.output).trim_right('\n\r').split_into_lines()
	prefix := '${marker}\t'
	for i := lines.len - 1; i >= 0; i-- {
		if !lines[i].starts_with(prefix) {
			continue
		}
		parts := lines[i][prefix.len..].split('\t')
		if parts.len != 4 || parts[0] != 'time.Time' {
			return none
		}
		return TimeSnapshot{
			unix:       parts[1].i64()
			nanosecond: parts[2].int()
			is_local:   parts[3] == 'true'
		}
	}
	return none
}

fn snapshot_time_expr(snapshot TimeSnapshot) string {
	base := 'time.unix_nanosecond(${snapshot.unix}, ${snapshot.nanosecond})'
	if snapshot.is_local {
		return base + '.as_local()'
	}
	return base + '.as_utc()'
}

fn (r &Repl) snapshot_assignment_line(source_code string, line string) string {
	assignment := parse_simple_assignment(line) or { return line }
	snapshot := r.capture_time_snapshot(source_code, assignment) or { return line }
	return '${assignment.lhs} ${assignment.op} ${snapshot_time_expr(snapshot)}'
}

fn skip_string_literal(line string, start int) (int, bool) {
	quote := line[start]
	raw := quote != `\`` && start > 0 && line[start - 1] == `r`
		&& (start == 1 || !is_repl_ident_char(line[start - 2]))
	mut i := start + 1
	for i < line.len {
		ch := line[i]
		if !raw && ch == `\\` {
			i += 2
			continue
		}
		if !raw && quote != `\`` && ch == `$` && i + 1 < line.len && line[i + 1] == `{` {
			i += 2
			mut brace_depth := 1
			for i < line.len && brace_depth > 0 {
				ich := line[i]
				if ich in [`'`, `"`, `\``] {
					i, _ = skip_string_literal(line, i)
					continue
				}
				if ich == `{` {
					brace_depth++
				} else if ich == `}` {
					brace_depth--
				}
				i++
			}
			continue
		}
		if ch == quote {
			return i + 1, true
		}
		i++
	}
	return line.len, false
}

// strip_string_contents clears the interiors of all quoted strings and rune literals so
// statement detection ignores literal text without merging adjacent tokens.
fn strip_string_contents(line string) string {
	mut out := []u8{cap: line.len}
	mut i := 0
	for i < line.len {
		ch := line[i]
		if ch in [`'`, `"`, `\``] {
			out << ch
			end, closed := skip_string_literal(line, i)
			if closed {
				out << ch
			}
			i = end
			continue
		}
		out << ch
		i++
	}
	return out.bytestr()
}

fn run_repl(workdir string, vrepl_prefix string) int {
	os.mkdir_all(workdir) or {
		rerror('Could not create the REPL working folder `${workdir}`: ${err}')
		return 1
	}
	os.chdir(workdir) or {
		rerror('Could not change the REPL working folder to `${workdir}`: ${err}')
		return 1
	}
	if !is_stdin_a_pipe {
		print_welcome_screen()
	}

	if vstartup != '' {
		result := repl_run_vfile(vstartup) or {
			os.Result{
				output: '${vstartup} file not found'
			}
		}
		print('\n')
		print_output(result.output)
	}
	temp_file := os.join_path(workdir, '.${vrepl_prefix}vrepl_temp.v')
	mut prompt := '>>> '
	defer {
		if !is_stdin_a_pipe {
			println('')
		}
		cleanup_files(temp_file)
	}
	mut r := new_repl(workdir)

	for {
		if r.indent == 0 {
			prompt = '>>> '
		} else {
			prompt = '... '
		}

		oline := r.get_one_line(prompt) or { break }
		// `oline` stays as typed, for the two-space escape and the echo; the widened line is
		// what the REPL writes into the program it compiles.
		line := widen_oversized_literals(remove_comment(oline).trim_space())

		if line == '' {
			continue
		}
		if line.len <= -1 || line == 'exit' {
			break
		}
		r.line = line
		if r.line == 'clear' {
			term.erase_clear()
			continue
		}
		if r.line == 'help' {
			repl_help()
			continue
		}

		if r.line.len > 4 && r.line[0..3] == '!sh' {
			run_shell(r.line[4..r.line.len])
			continue
		}

		if r.line.contains(':=') && r.line.contains('fn(') {
			r.in_func = true
			r.functions_name << r.line.all_before(':= fn(').trim_space()
		}

		starts_with_fn := starts_with_type_decl(r.line, 'fn')
		if starts_with_fn {
			r.in_func = true
			// Methods start with their receiver. Dotted calls are recognized separately.
			name := r.line.all_after('fn').all_before('(').trim_space()
			if name != '' {
				r.functions_name << name
			}
		}
		was_func := r.in_func

		starts_with_struct := starts_with_type_decl(r.line, 'struct')
		if starts_with_struct {
			r.in_struct = true
		}
		was_struct := r.in_struct

		starts_with_enum := starts_with_type_decl(r.line, 'enum')
		if starts_with_enum {
			r.in_enum = true
		}
		was_enum := r.in_enum

		starts_with_interface := starts_with_type_decl(r.line, 'interface')
		if starts_with_interface {
			r.in_interface = true
		}
		was_interface := r.in_interface

		if r.checks() {
			for rline in r.line.split('\n') {
				r.temp_lines << rline
			}
			if r.indent > 0 {
				continue
			}
			r.line = ''
		}
		if r.line == 'debug_repl' {
			eprintln('repl: ${r}')
			continue
		}
		if r.line == 'reset' {
			r = new_repl(workdir)
			continue
		}
		if r.line == 'list' {
			r.list_source()
			continue
		}
		if r.line == 'pin' {
			r.is_pin = !r.is_pin
			if r.is_pin {
				r.pin()
				println('')
			}
			continue
		}
		if r.line.starts_with('=') {
			r.line = 'println(' + r.line[1..] + ')'
		}
		if r.line.contains('os.input(') {
			r.line = r.read_input_calls(r.line) or { break }
		}
		if r.line.starts_with('print(') || r.line.starts_with('println(') {
			// >>> println('hello')
			source_code := r.current_source_code(false, false) + '\n${r.line}\n'
			os.write_file(temp_file, source_code) or { panic(err) }
			s := repl_run_vfile(temp_file) or { return 1 }
			if s.output.len > r.last_output.len {
				cur_line_output := s.output[r.last_output.len..]
				print_output(cur_line_output)
				if s.exit_code == 0 && !cur_line_output.contains('warning:') {
					r.last_output = s.output.clone()
					r.add_statement_line(r.line, r.line)
				}
			}
		} else {
			func_call, fntype := r.function_call(r.line)
			filter_line := strip_string_contents(r.line)
			mut is_statement := false
			if filter_line.count('=') % 2 == 1
				&& (filter_line.count('!=') + filter_line.count('>=') + filter_line.count('<=')) == 0 {
				is_statement = true
			} else {
				for pattern in possible_statement_patterns {
					if filter_line.contains(pattern) {
						is_statement = true
						break
					}
				}
			}
			// Note: starting a line with 2 spaces escapes the println heuristic
			if oline.starts_with('  ') {
				is_statement = true
			}
			// The parentheses do not match
			if r.line.count('(') != r.line.count(')') {
				is_statement = true
			}

			if !is_statement && (!func_call || fntype == FnType.fn_type) && r.line != '' {
				print_line := 'println(${r.line})'
				source_code := r.current_source_code(false, false) + '\n${print_line}\n'
				os.write_file(temp_file, source_code) or { panic(err) }
				s := repl_run_vfile(temp_file) or { return 1 }
				if s.exit_code == 0 {
					if s.output.len > r.last_output.len {
						cur_line_output := s.output[r.last_output.len..]
						print_output(cur_line_output)
						if !cur_line_output.contains('warning:') {
							r.last_output = s.output.clone()
							r.add_statement_line(print_line, print_line)
						}
					}
					continue
				} else {
					if s.output.len > r.last_output.len {
						cur_line_output := s.output[r.last_output.len..]
						if cur_line_output.contains('undefined ident:') {
							print_output(cur_line_output)
							continue
						}
					}
				}
			}

			starts_with_const := starts_with_type_decl(r.line, 'const')
			starts_with_type := starts_with_type_decl(r.line, 'type')
			starts_with_import := r.line.starts_with('import ') || r.line.starts_with('import\t')
			starts_with_include := r.line.starts_with('#include ')
				|| r.line.starts_with('#include\t')
			mut temp_source_code := ''

			if starts_with_import {
				mod := r.line.fields()[1]
				if mod !in r.modules {
					temp_source_code = '${r.line}\n' + r.current_source_code(false, true)
				}
			} else if r.line.len == 0 {
				if was_func {
					temp_source_code = r.insert_source_code(DeclType.fn, r.temp_lines)
				} else if was_struct {
					temp_source_code = r.insert_source_code(DeclType.struct, r.temp_lines)
				} else if was_enum {
					temp_source_code = r.insert_source_code(DeclType.enum, r.temp_lines)
				} else if was_interface {
					temp_source_code = r.insert_source_code(DeclType.interface, r.temp_lines)
				} else {
					temp_source_code = r.insert_source_code(DeclType.stmt, r.temp_lines)
				}
			} else if starts_with_include {
				temp_source_code = r.insert_source_code(DeclType.include, [r.line])
			} else if starts_with_fn {
				temp_source_code = r.insert_source_code(DeclType.fn, [r.line])
			} else if starts_with_const {
				temp_source_code = r.insert_source_code(DeclType.const, [r.line])
			} else if starts_with_enum {
				temp_source_code = r.insert_source_code(DeclType.enum, [r.line])
			} else if starts_with_struct {
				temp_source_code = r.insert_source_code(DeclType.struct, [r.line])
			} else if starts_with_interface {
				temp_source_code = r.insert_source_code(DeclType.interface, [r.line])
			} else if starts_with_type {
				temp_source_code = r.insert_source_code(DeclType.type, [r.line])
			} else {
				temp_source_code = r.current_source_code(true, false) + '\n${r.line}\n'
			}
			os.write_file(temp_file, temp_source_code) or { panic(err) }
			check_only := starts_with_import || starts_with_include || starts_with_fn
				|| starts_with_const || starts_with_enum || starts_with_struct
				|| starts_with_interface || starts_with_type
				|| (r.line.len == 0 && (was_func || was_struct || was_enum || was_interface))
			mut s := os.Result{}
			if check_only {
				s = repl_check_vfile(temp_file) or { return 1 }
			} else {
				s = repl_run_vfile(temp_file) or { return 1 }
			}
			if s.exit_code == 0 {
				if starts_with_import {
					r.parse_import(r.line)
				} else if r.line.len == 0 {
					if was_func {
						r.functions << r.temp_lines
					} else if was_struct {
						r.structs << r.temp_lines
					} else if was_enum {
						r.enums << r.temp_lines
					} else if was_interface {
						r.interfaces << r.temp_lines
					} else {
						r.add_statement_lines(r.temp_lines)
					}
				} else if starts_with_include {
					r.includes << r.line
				} else if starts_with_fn {
					r.functions << r.line
				} else if starts_with_const {
					r.consts << r.line
				} else if starts_with_enum {
					r.enums << r.line
				} else if starts_with_type {
					r.types << r.line
				} else if starts_with_struct {
					r.structs << r.line
				} else if starts_with_interface {
					r.interfaces << r.line
				} else {
					exec_line := r.snapshot_assignment_line(temp_source_code, r.line)
					r.add_statement_line(r.line, exec_line)
				}
			}
			r.temp_lines.clear()
			if r.is_pin {
				r.pin()
				println('')
			}
			if s.output.len > r.last_output.len {
				len := r.last_output.len
				if s.exit_code == 0 {
					r.last_output = s.output.clone()
				}
				cur_line_output := s.output[len..]
				print_output(cur_line_output)
			}
		}
	}
	return 0
}

fn convert_output(os_result string) string {
	lines := os_result.trim_right('\n\r').split_into_lines()
	mut content := ''
	for line in lines {
		if line.contains('.vrepl_temp.v:') {
			// Hide the temporary file name
			sline := line.all_after('.vrepl_temp.v:')
			idx := sline.index(' ') or {
				content += endline_if_missed(sline)
				return content
			}
			content += endline_if_missed(sline[idx + 1..])
		} else {
			content += endline_if_missed(line)
		}
	}
	return content
}

fn print_output(os_result string) {
	content := convert_output(os_result)
	print(content)
}

fn main() {
	// Support for the parameters replfolder and replprefix is needed
	// so that the repl can be launched in parallel by several different
	// threads by the REPL test runner.
	args := cmdline.options_after(os.args, ['repl'])
	replfolder := os.real_path(cmdline.option(args, '-replfolder', repl_folder))
	replprefix := cmdline.option(args, '-replprefix', 'noprefix.${rand.ulid()}.')
	if !os.exists(os.getenv('VEXE')) {
		println('Usage:')
		println('  VEXE=vexepath vrepl\n')
		println('  ... where vexepath is the full path to the v executable file')
		return
	}
	if !is_stdin_a_pipe {
		os.setenv('VCOLORS', 'always', true)
	}
	exit(run_repl(replfolder, replprefix))
}

fn rerror(s string) {
	println('V repl error: ${s}')
	os.flush()
}

fn (mut r Repl) get_one_line(prompt string) ?string {
	if is_stdin_a_pipe {
		iline := os.get_raw_line()
		if iline.len == 0 {
			return none
		}
		return iline
	}
	rline := r.readline.read_line(prompt) or { return none }
	return rline
}

fn cleanup_files(file string) {
	os.rm(file) or {}
	$if windows {
		os.rm(file[..file.len - 2] + '.exe') or {}
		$if msvc {
			os.rm(file[..file.len - 2] + '.ilk') or {}
			os.rm(file[..file.len - 2] + '.pdb') or {}
		}
	} $else {
		os.rm(file[..file.len - 2]) or {}
	}
}

fn execute_repl_v_command(v_path string, args []string) !os.Result {
	$if windows {
		mut process := os.new_process(v_path)
		process.set_args(args)
		process.set_redirect_stdio()
		process.create_no_window = true
		process.wait()
		stdout_output := process.stdout_slurp()
		stderr_output := process.stderr_slurp()
		exit_code := process.code
		process.close()
		return os.Result{
			exit_code: exit_code
			output:    stdout_output + stderr_output
		}
	} $else {
		return os.exec([v_path, ...args])
	}
}

fn repl_run_vfile(file string) !os.Result {
	$if trace_repl_temp_files ? {
		eprintln('>> repl_run_vfile file: ${file}')
	}
	s := execute_repl_v_command(vexe, ['-message-limit', '1', '-repl', 'run', file])!
	if s.exit_code < 0 {
		rerror(s.output)
		return error(s.output)
	}
	return s
}

fn repl_check_vfile(file string) !os.Result {
	$if trace_repl_temp_files ? {
		eprintln('>> repl_check_vfile file: ${file}')
	}
	// Declaration-only REPL lines do not need code generation or execution.
	// Cached checks keep repeated imports and definitions responsive.
	s :=
		execute_repl_v_command(vexe, ['-message-limit', '1', '-repl', '-check', file])!
	if s.exit_code < 0 {
		rerror(s.output)
		return error(s.output)
	}
	return s
}
