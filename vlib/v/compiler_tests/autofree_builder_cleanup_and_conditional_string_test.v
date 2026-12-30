import os
import v.tempname

const autofree_builder_cleanup_source = 'import strings

fn simple() {
	mut builder := strings.new_builder(8)
	builder.write_string("ab")
	value := builder.str()
	assert value == "ab"
}

fn empty() {
	mut builder := strings.new_builder(8)
	value := builder.str()
	assert value == ""
	assert builder.len == 0
}

fn reuse() {
	mut builder := strings.new_builder(16)
	builder.write_string("first")
	first := builder.str()
	assert builder.len == 0
	builder.write_string("second")
	second := builder.str()
	assert first == "first"
	assert second == "second"
}

fn make_builder() strings.Builder {
	return strings.new_builder(16)
}

fn make_text() string {
	mut builder := make_builder()
	builder.write_string("returned")
	return builder.str()
}

fn returned() {
	value := make_text()
	assert value == "returned"
}

fn check_builder_cleanup() {
	eprintln("BEGIN simple")
	simple()
	eprintln("END simple")
	eprintln("BEGIN empty")
	empty()
	eprintln("END empty")
	eprintln("BEGIN reuse")
	reuse()
	eprintln("END reuse")
	eprintln("BEGIN returned")
	returned()
	eprintln("END returned")
}
'

const autofree_string_trace_main = '
fn main() {
	match arguments()[1] {
		"builder" { check_builder_cleanup() }
		"conditional" { check_conditional_strings() }
		else { panic("unknown string cleanup case") }
	}
}
'

const autofree_string_trace_root = os.join_path(os.vtmp_dir(), 'autofree_string_traces_${tempname.unique_token()}')

const builder_modes = [['-no-parallel'], []string{}]

fn testsuite_end() {
	os.rmdir_all(autofree_string_trace_root) or {}
}

fn run_builder_commands(commands [][]string) []os.Result {
	mut jobs := []thread os.Result{cap: commands.len}
	for command in commands {
		jobs << spawn os.exec(command)
	}
	return jobs.wait()
}

// Build once per compiler mode and collect each case's free trace in its own process.
fn trace_autofree_modes(name string) ![]os.Result {
	source := os.join_path(autofree_string_trace_root, 'main.v')
	if !os.is_file(source) {
		os.mkdir_all(autofree_string_trace_root)!
		os.write_file(source, autofree_builder_cleanup_source + autofree_conditional_string_source +
			autofree_string_trace_main)!
	}
	mut extra_args := []string{}
	if os.getenv('VTEST_AUTOFREE_ASAN') == '1' {
		extra_args << ['-cflags', '-fsanitize=address -g']
	}
	mut commands := [][]string{}
	for i, mode in builder_modes {
		output := os.join_path(autofree_string_trace_root, 'program_${i}' + $if windows { '.exe' } $else { '' })
		if os.is_file(output) {
			commands << [output, name]
			continue
		}
		commands << [@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', ...mode, ...extra_args, '-o', output, 'run', source,
			name]
	}
	return run_builder_commands(commands)
}

fn test_autofree_releases_builder_and_independent_str_results() {
	for i, out in trace_autofree_modes('builder')! {
		mode := builder_modes[i]
		assert out.exit_code == 0, '${mode}: ${out.output}'
		for region, expected in {
			'simple':   2
			'empty':    2
			'reuse':    3
			'returned': 2
		} {
			trace := out.output.all_after('BEGIN ${region}\n').all_before('END ${region}\n')
			assert trace.count('free ptr:') == expected, '${mode} ${region}: ${out.output}'
		}
	}
}

const builder_str_escape_source = 'module main

import os
import strings as text

fn builder_direct() string {
	mut sb := text.new_builder(10)
	sb.write_string("x")
	return sb.str()
}

fn builder_temporary() string {
	mut sb := text.new_builder(10)
	sb.write_string("x")
	result := sb.str()
	return result
}

@[manualfree]
fn builder_manualfree() string {
	mut sb := text.new_builder(10)
	sb.write_string("x")
	result := sb.str()
	// The result owns a separate copy of the builder contents.
	unsafe { sb.free() }
	return result
}

fn builder_string_length(value string) !int {
	return value.len
}

fn builder_consumed_result() int {
	mut sb := text.new_builder(10)
	value := sb.str()
	length := builder_string_length(value) or { return -1 }
	return length
}

struct BorrowedBuilder {
	data [2]u8
}

fn (value &BorrowedBuilder) str() string {
	// This deliberately returns a view into receiver storage.
	return unsafe { tos(&value.data[0], 1) }
}

fn borrowed_builder_string() string {
	value := BorrowedBuilder{data: [u8(120), 0]!}
	return value.str()
}

fn escaping_builder() &text.Builder {
	mut sb := text.new_builder(10)
	sb.write_string("x")
	return &sb
}
'

const builder_str_escape_main = '
fn main() {
	for _ in 0 .. 3 {
		assert builder_direct() == "x"
		assert builder_temporary() == "x"
		assert builder_manualfree() == "x"
		assert builder_consumed_result() == 0
		assert os.join_path("a", "b") == "a" + os.path_separator + "b"
		assert os.join_path_single("a", "b") == "a" + os.path_separator + "b"
	}
}
'

const builder_str_escape_negative_main = '
fn main() {
	assert borrowed_builder_string() == "x"
	escaped := escaping_builder()
	assert escaped.len == 1
}
'

fn builder_str_escape_function_body(generated string, name string) string {
	headers := generated.split_into_lines().filter((it.contains(' ${name}(')
		|| it.contains(' main__${name}(')) && it.ends_with(' {'))
	assert headers.len == 1, name
	return generated.all_after(headers[0]).all_before('\n}')
}

fn test_builder_str_returns_do_not_promote_receiver_storage() {
	root := os.join_path(os.vtmp_dir(), 'builder_str_escape_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	os.write_file(os.join_path(root, 'v.mod'), 'Module { name: "builder_str_escape" }')!
	source := os.join_path(root, 'main.v')
	os.write_file(source, builder_str_escape_source + builder_str_escape_main)!
	// Generate C for the negative cases without executing the borrowed string
	// or leaking the escaped builder.
	negative_source := os.join_path(root, 'negative.v')
	os.write_file(negative_source, builder_str_escape_source + builder_str_escape_negative_main)!
	mut commands := [][]string{}
	mut programs := []string{}
	for i, mode in builder_modes {
		program := os.join_path(root, 'builder_str_escape_${i}')
		programs << program
		flags := [@VEXE, '-cc', @CCOMPILER, '-no-retry-compilation', '-nocache', '-autofree', '-gc',
			'none', '-b', 'c', ...mode, '-o']
		run_args := [...flags, program, 'run', source]
		negative_args := [...flags, '${program}_negative.c', negative_source]
		commands << run_args
		commands << negative_args
	}
	results := run_builder_commands(commands)
	for i, mode in builder_modes {
		program := programs[i]
		run := results[2 * i]
		assert run.exit_code == 0, '${mode}: ${run.output}'
		generated := os.read_file('${program}.c')!
		for name in ['builder_direct', 'builder_temporary', 'builder_manualfree',
			'builder_consumed_result', 'os__join_path', 'os__join_path_single'] {
			body := builder_str_escape_function_body(generated, name)
			assert !body.contains('memdup'), '${mode} ${name}: ${body}'
		}

		compile := results[2 * i + 1]
		assert compile.exit_code == 0, '${mode}: ${compile.output}'
		negative := os.read_file('${program}_negative.c')!
		// The fixed array holds no pointers; the escaping builder holds its buffer.
		for name, helper in {
			'borrowed_builder_string': 'memdup_noscan('
			'escaping_builder':        'memdup('
		} {
			body := builder_str_escape_function_body(negative, name)
			assert body.contains(helper), '${mode} ${name}: ${body}'
		}
	}
}

const autofree_conditional_string_source = 'struct Label {
	text string
}

fn label(big bool, n int) Label {
	s := if big { "" } else { "VALUE \${n}" }
	return Label{text: s}
}

fn direct(big bool, n int) string {
	s := if big { "" } else { "VALUE \${n}" }
	return s
}

fn nested(n int) string {
	return if n == 0 { "zero" } else if n == 1 { "one" } else { "VALUE \${n}" }
}

fn nested_then(outer bool, inner bool, n int) string {
	s := if outer {
		if inner { "VALUE \${n}" } else { "" }
	} else {
		""
	}
	return s
}

fn cloned(flag bool) string {
	s := if flag { "cloned".clone() } else { "" }
	return s
}

fn use_fresh_strings() {
	a := label(false, 3)
	b := label(true, 3)
	c := direct(false, 4)
	d := nested(5)
	assert a.text == "VALUE 3"
	assert b.text == ""
	assert c == "VALUE 4"
	assert d == "VALUE 5"
	assert direct(true, 4) == ""
	assert nested(0) == "zero"
	assert nested(1) == "one"
}

fn use_nested_and_cloned_strings() {
	a := nested_then(true, true, 6)
	b := nested_then(true, false, 6)
	c := nested_then(false, true, 6)
	d := cloned(true)
	e := cloned(false)
	assert a == "VALUE 6"
	assert b == ""
	assert c == ""
	assert d == "cloned"
	assert e == ""
}

fn use_borrowed_strings(text string, flag bool) {
	s := if flag { text } else { text }
	assert s == "borrowed"
	mixed := if flag { text } else { "literal" }
	assert mixed == if flag { "borrowed" } else { "literal" }
}

fn check_conditional_strings() {
	eprintln("BEGIN fresh")
	use_fresh_strings()
	eprintln("END fresh")
	eprintln("BEGIN nested")
	use_nested_and_cloned_strings()
	eprintln("END nested")
	text := "borrowed".clone()
	eprintln("BEGIN borrowed")
	use_borrowed_strings(text, true)
	use_borrowed_strings(text, false)
	assert text == "borrowed"
	eprintln("END borrowed")
}
'

fn test_autofree_owns_conditional_strings_with_fresh_or_literal_arms() {
	for i, out in trace_autofree_modes('conditional')! {
		mode := builder_modes[i]
		assert out.exit_code == 0, '${mode}: ${out.output}'
		fresh := out.output.all_after('BEGIN fresh\n').all_before('END fresh\n')
		assert fresh.count('free ptr:') == 3, '${mode}: ${out.output}'
		nested := out.output.all_after('BEGIN nested\n').all_before('END nested\n')
		assert nested.count('free ptr:') == 2, '${mode}: ${out.output}'
		borrowed := out.output.all_after('BEGIN borrowed\n').all_before('END borrowed\n')
		assert !borrowed.contains('free ptr:'), '${mode}: ${out.output}'
	}
}
