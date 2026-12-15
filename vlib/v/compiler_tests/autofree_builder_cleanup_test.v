import os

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

fn main() {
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

fn test_autofree_releases_builder_and_independent_str_results() {
	root := os.join_path(os.vtmp_dir(), 'autofree_builder_cleanup_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_builder_cleanup_source)!
	mut extra_args := []string{}
	if os.getenv('VTEST_AUTOFREE_ASAN') == '1' {
		extra_args << ['-cflags', '-fsanitize=address -g']
	}
	for mode in [['-no-parallel'], []string{}] {
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', ...mode, ...extra_args, 'run', source])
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
	program := os.join_path(root, 'builder_str_escape')
	for mode in [['-no-parallel'], []string{}] {
		os.write_file(source, builder_str_escape_source + builder_str_escape_main)!
		run := os.exec([@VEXE, '-cc', @CCOMPILER, '-no-retry-compilation', '-nocache', '-autofree',
			'-gc', 'none', '-b', 'c', ...mode, '-o', program, 'run', source])
		assert run.exit_code == 0, '${mode}: ${run.output}'
		generated := os.read_file('${program}.c')!
		for name in ['builder_direct', 'builder_temporary', 'builder_manualfree',
			'builder_consumed_result', 'os__join_path', 'os__join_path_single'] {
			body := builder_str_escape_function_body(generated, name)
			assert !body.contains('memdup('), '${mode} ${name}: ${body}'
		}

		// These cases require durable receiver storage. Generate their C without
		// executing the borrowed string or leaking the escaped builder.
		os.write_file(source, builder_str_escape_source + builder_str_escape_negative_main)!
		negative_c := os.join_path(root, 'builder_str_escape_negative.c')
		compile := os.exec([@VEXE, '-cc', @CCOMPILER, '-no-retry-compilation', '-nocache', '-autofree',
			'-gc', 'none', '-b', 'c', ...mode, '-o', negative_c, source])
		assert compile.exit_code == 0, '${mode}: ${compile.output}'
		negative := os.read_file(negative_c)!
		for name in ['borrowed_builder_string', 'escaping_builder'] {
			body := builder_str_escape_function_body(negative, name)
			assert body.contains('memdup('), '${mode} ${name}: ${body}'
		}
	}
}
