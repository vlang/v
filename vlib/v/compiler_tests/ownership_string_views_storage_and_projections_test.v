import arrays.parallel
import json2
import os
import v.cmdexec
import v.tempname

struct OwnershipStringViewRejection {
	body                    string
	expected                string
	standalone_declarations ?string
	unexpected              string
}

struct OwnershipStringViewDiagnostic {
	file     string
	severity string
	message  string
}

const ownership_string_view_args = [@VEXE, '-nocache', '-ownership', '-d', 'ownership']
const ownership_string_view_consume = 'fn consume(value string) { _ = value }\n'
const ownership_string_fallback_loan_error = 'cannot assign to `original`'
// Keep the loan cases' identity function separate from the owning call cases.
const ownership_string_view_identity = 'fn view_identity(value string) string { return value }\n'
const ownership_string_returned_fallback_body = '	mut original := "fallback".to_owned()
	mut result := "".to_owned()
	{
		view := original.substr_unsafe(1, 4)
		result = "abc".substr_or(0, 4, view)
		assert view == "all"
		assert unsafe { result.str != view.str }
	}
	original = "replacement".to_owned()'
const ownership_string_returned_fallback_check = '
fn check_cloned_returned_fallback() {
${ownership_string_returned_fallback_body}
	assert result == "all"
	println("fallback")
}
'

fn check_ownership_string_view_rejections(root string, declarations string, cases []OwnershipStringViewRejection, mode []string) ! {
	os.mkdir_all(root)!
	main := os.join_path(root, 'main.v')
	// Custom flags can limit diagnostics or change how a project is resolved.
	if os.getenv('VFLAGS').trim_space() !in ['', '-gc none'] {
		for case in cases {
			case_declarations := case.standalone_declarations or { declarations }
			os.write_file(main, case_declarations + 'fn main() {\n${case.body}\n}\n')!
			out := os.exec([...ownership_string_view_args, ...mode, '-check', main])
			if case.unexpected != '' {
				assert !out.output.contains(case.unexpected), '${mode}: ${case.body}\n${out.output}'
			}
			assert out.exit_code != 0, '${mode}: ${case.body}\n${out.output}'
			assert out.output.contains(case.expected), '${mode}: ${case.body}\n${out.output}'
		}
		return
	}
	mut calls := []string{cap: cases.len}
	for i, case in cases {
		name := 'view_case_${i}'
		os.write_file(os.join_path(root, '${name}.v'), 'module main\n\nfn ${name}() {\n${case.body}\n}\n')!
		calls << '\t${name}()'
	}
	os.write_file(main, 'module main\n\n' + declarations + 'fn main() {\n${calls.join('\n')}\n}\n')!
	// JSON includes every error even when the batch exceeds the text diagnostic limit.
	out := os.exec([...ownership_string_view_args, ...mode, '-json-errors', '-check', root])
	assert out.exit_code != 0, '${mode}: ${out.output}'
	mut diagnostics := []OwnershipStringViewDiagnostic{}
	for line in out.output.split_into_lines() {
		if line.starts_with('{') {
			diagnostics << json2.decode[OwnershipStringViewDiagnostic](line)!
		}
	}
	for i, case in cases {
		filename := 'view_case_${i}.v'
		if case.unexpected != '' {
			assert !diagnostics.any(os.file_name(it.file) == filename
				&& it.message.contains(case.unexpected)), '${mode}: ${case.body}\n${out.output}'
		}
		assert diagnostics.any(it.severity == 'error' && os.file_name(it.file) == filename
			&& it.message.contains(case.expected)), '${mode}: ${case.body}\n${out.output}'
	}
}

fn compile_string_views(root string, serial_code string, parallel_code string, run_fixture bool) ![]os.Result {
	// The fallback check belongs to a different compiler mode in each test.
	mut commands := [][]string{}
	for mode in storage_modes {
		output := storage_executable(root, mode)
		source := output + '.v'
		os.write_file(source, if mode == '' { parallel_code } else { serial_code })!
		mut args := [...ownership_string_view_args, '-cc', 'clang']
		if mode != '' {
			args << mode
		}
		args << ['-o', output]
		if run_fixture {
			args << 'run'
		}
		args << source
		commands << args
	}
	return parallel.amap(commands, fn (args []string) os.Result {
		return os.exec(args)
	}, workers: 2)
}

fn test_ownership_string_views_and_returned_fallbacks_preserve_storage() {
	root := os.join_path(os.vtmp_dir(), 'ownership_string_views_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	views := 'import os
import encoding.utf8

fn read_view(value &string) int {
	return value.len
}

fn normalize_view(value string) string {
	return value
}

fn independent_copy(value &string) string {
	return *value
}

struct Holder {
	name string
}

struct Payload implements IClone {
mut:
	values []int
}

fn (value &Payload) clone() Payload {
	return Payload{values: value.values.clone()}
}

fn path_view[\'a](path &\'a string) string {
	return normalize_view(*path)
}

fn escaped_view() (string, voidptr) {
	local := "owned local".to_owned()
	ptr := &local
	return normalize_view(*ptr), unsafe { voidptr(local.str) }
}

fn escaped_unsafe_view() (string, voidptr) {
	local := "owned local".to_owned()
	return unsafe { local.substr_unsafe(1, 5) }, unsafe { voidptr(local.str + 1) }
}

fn main() {
	text := "prefix/filename".to_owned()
	mut view := text[7..]
	assert read_view(&view) == 8
	assert utf8.validate_str(view.clone())
	assert view.to_owned() == "filename"
	view = view[..4]
	assert read_view(&view) == 4
	assert view == "file"
	assert text == "prefix/filename"
	path := path_view(&text)
	assert path == text
	assert unsafe { path.str != text.str }
	assert read_view(&path) == text.len
	ptr := &text
	normalized := normalize_view(*ptr)
	assert read_view(&normalized) == text.len
	assert normalized == text
	dereferenced := *ptr
	assert unsafe { dereferenced.str == text.str }
	assert read_view(&dereferenced) == text.len
	assert dereferenced == text
	unsafe_view := unsafe { text.substr_unsafe(7, text.len) }
	assert unsafe { unsafe_view.str == text.str + 7 }
	assert read_view(&unsafe_view) == 8
	assert unsafe_view == "filename"
	independent := independent_copy(ptr)
	assert unsafe { independent.str != text.str }
	assert read_view(&independent) == text.len
	assert text == "prefix/filename"
	stored := Holder{name: *ptr}
	assert unsafe { stored.name.str != text.str }
	assert stored.name == text
	payload := Payload{values: [1, 2]}
	payload_ptr := &payload
	mut payload_copy := *payload_ptr
	payload_copy.values[0] = 9
	assert payload.values[0] == 1
	escaped, source_ptr := escaped_view()
	assert escaped == "owned local"
	assert unsafe { voidptr(escaped.str) != source_ptr }
	escaped_unsafe, unsafe_source_ptr := escaped_unsafe_view()
	assert escaped_unsafe == "wned"
	assert unsafe { voidptr(escaped_unsafe.str) != unsafe_source_ptr }
	owner := "independent".to_owned()
	independent_slice := owner[..3]
	assert read_view(&owner) == 11
	assert independent_slice == "ind"
	assert os.join_path(view, "child") == "file/child"
	assert view == "file"
	println("ok")
	CHECK_FALLBACK
}
'
	serial_views := views.replace('\tCHECK_FALLBACK\n', '\tcheck_cloned_returned_fallback()\n') +
		ownership_string_returned_fallback_check
	parallel_views := views.replace('\tCHECK_FALLBACK\n', '')
	results := compile_string_views(root, serial_views, parallel_views, true)!
	for i, out in results {
		mode := storage_modes[i]
		serial := mode != ''
		assert out.exit_code == 0, '${mode}: ${out.output}'
		expected := if serial { ['ok', 'fallback'] } else { ['ok'] }
		assert out.output.trim_space().split_into_lines() == expected, out.output
	}
}

fn ownership_string_view_copy_and_loan_cases(consume string) []OwnershipStringViewRejection {
	declarations := consume + ownership_string_view_identity
	mut cases := []OwnershipStringViewRejection{}
	for creation in ['"abcd".to_owned()', '"abcd"[1..].to_owned()', '(*ptr).to_owned()',
		'original.clone()'] {
		body := '
	original := "abcd".to_owned()
	ptr := &original
	owned := ${creation}
	consume(owned)
	println(owned)'
		cases << OwnershipStringViewRejection{
			body:                    body
			expected:                'use of moved value: `owned`'
			standalone_declarations: consume
		}
	}

	for expr in ['*ptr', 'unsafe { original.substr_unsafe(0, 2) }', 'view_identity(*ptr)'] {
		for invalid_action, expected in {
			'consume(original)':                   'cannot move `original` because it is borrowed'
			'original = "replacement".to_owned()': 'cannot assign to `original` because it is borrowed'
		} {
			body := '
	mut original := "abcd".to_owned()
	mut view := ""
	{
		ptr := &original
		view = ${expr}
	}
	${invalid_action}
	assert view.len > 0'
			cases << OwnershipStringViewRejection{
				body:                    body
				expected:                expected
				standalone_declarations: declarations
			}
		}
	}
	return cases
}

fn test_ownership_string_call_boundaries_and_fallback_preserve_storage() {
	root := os.join_path(os.vtmp_dir(), 'ownership_string_view_mixed_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	declarations := 'fn identity(value string) string { return value }
fn read(value string) (int, voidptr) {
	return value.len, unsafe { voidptr(value.str) }
}
fn read_many(values ...string) voidptr {
	return unsafe { voidptr(values[0].str) }
}
fn read_spread(values ...string) (int, voidptr) {
	return values[0].len, unsafe { voidptr(values[0].str) }
}
fn escape() (string, voidptr) {
	local := "local owner".to_owned()
	ptr := &local
	return identity(*ptr), unsafe { voidptr(local.str) }
}
'
	borrowed_calls := '	local := "second owner".to_owned()
	ptr := &local
	borrowed := *ptr
	alias := borrowed
	view_len, read_ptr := read(alias)
	assert view_len == local.len
	assert unsafe { read_ptr != voidptr(local.str) }
	assert borrowed == "second owner"
	assert alias == "second owner"
	variadic_ptr := read_many(alias)
	assert unsafe { variadic_ptr != voidptr(local.str) }
	assert alias == "second owner"
	spread_len, spread_ptr := read_spread(alias)
	assert spread_len == local.len
	assert unsafe { spread_ptr != voidptr(local.str) }
	assert alias == "second owner"
	conditional_len, conditional_ptr := read(if borrowed.len > 0 { borrowed } else { "empty" })
	assert conditional_len == local.len
	assert unsafe { conditional_ptr != voidptr(local.str) }
	assert borrowed == "second owner"
	match_len, match_ptr := read(match borrowed.len {
		0 { "empty" }
		else { borrowed }
	})
	assert match_len == local.len
	assert unsafe { match_ptr != voidptr(local.str) }
	assert borrowed == "second owner"
	view := identity(*ptr)
	assert unsafe { view.str != local.str }
	assert view == "second owner"
	assert local == "second owner"
	escaped, original := escape()
	assert escaped == "local owner"
	assert unsafe { voidptr(escaped.str) != original }
	literal_len, _ := read("literal")
	assert literal_len == 7
	slice := local[..3]
	slice_len, slice_ptr := read(slice.clone())
	assert slice_len == 3
	assert unsafe { slice_ptr != voidptr(slice.str) }
	assert slice == "sec"
	assert local == "second owner"'
	owned_calls := '	taken := identity("owned argument".to_owned())
	assert taken == "owned argument"
	owned_len, _ := read("owned reader".to_owned())
	assert owned_len == 12
	_ = read_many("owned variadic".to_owned())
	owned_args := ["owned argument".to_owned()]
	array_len, _ := read_spread(...owned_args)
	assert array_len == 14'
	fixture := declarations + '
fn check_owned_first() {
${owned_calls}
${borrowed_calls}
	println("owned first")
}

fn check_owned_last() {
${borrowed_calls}
${owned_calls}
	println("owned last")
}

fn main() {
	check_owned_first()
	check_owned_last()
}
'
	parallel_fixture := fixture.replace_once('fn main() {\n', 'fn main() {
	if arguments().len > 1 {
		check_cloned_returned_fallback()
		return
	}
') + ownership_string_returned_fallback_check
	builds := compile_string_views(root, fixture, parallel_fixture, false)!
	for i, build in builds {
		mode := storage_modes[i]
		serial := mode != ''
		executable := storage_executable(root, mode)
		assert build.exit_code == 0, '${mode}: ${build.output}'
		out := os.exec([executable])
		assert out.exit_code == 0, '${mode}: ${out.output}'
		assert out.output.trim_space().split_into_lines() == ['owned first', 'owned last'], '${mode}: ${out.output}'
		if !serial {
			assert !build.output.contains(ownership_string_fallback_loan_error), build.output
			fallback := os.exec([executable, 'fallback'])
			assert fallback.exit_code == 0, fallback.output
			assert fallback.output.trim_space() == 'fallback', fallback.output
		}
	}
}

fn test_ownership_string_view_and_call_rejections() {
	root := os.join_path(os.vtmp_dir(), 'ownership_string_rejections_${os.getpid()}')
	defer { os.rmdir_all(root) or {} }
	identity := 'fn identity(value string) string { return value }\n'
	consume := ownership_string_view_consume
	consume_many := 'fn consume_many(values ...string) int { return values.len }\n'
	first_value := 'fn first(values ...string) string { return values[0] }\n'
	user_method := 'struct Source {}
fn (source Source) substr_unsafe() string { return "independent".to_owned() }
'
	pointer_calls := 'fn pointer(value &string) &string { return value }\nfn forward(value &string) &string { return value }\n'
	declarations := identity + consume + consume_many + first_value + user_method + pointer_calls
	moved_result := 'use of moved value: `result`'
	moved_owned := 'use of moved value: `owned`'
	mut cases := [
		OwnershipStringViewRejection{
			body:                    '
	owned := identity("owned argument".to_owned())
	assert owned.len > 0
	original := "borrowed argument".to_owned()
	ptr := &original
	result := identity(*ptr)
	consume(result)
	println(result)'
			expected:                moved_result
			standalone_declarations: identity + consume
		},
		OwnershipStringViewRejection{
			body:                    '
	owned := ["owned argument".to_owned()]
	assert consume_many(...owned) == 1
	println(owned.len)'
			expected:                moved_owned
			standalone_declarations: consume_many
		},
		OwnershipStringViewRejection{
			body:                    '
	owned := ["owned argument".to_owned()]
	result := first(...owned)
	consume(result)
	println(result)'
			expected:                moved_result
			standalone_declarations: first_value + consume
		},
		OwnershipStringViewRejection{
			body:                    '
	result := Source{}.substr_unsafe()
	consume(result)
	println(result)'
			expected:                moved_result
			standalone_declarations: user_method + consume
		},
	]

	for first in ['owned', 'if owned.len > 0 { owned } else { "fallback" }'] {
		for next in ['consume(owned)', 'consume(if owned.len > 0 { owned } else { "fallback" })'] {
			body := '
	owned := "owned argument".to_owned()
	consume(${first})
	${next}'
			cases << OwnershipStringViewRejection{
				body:                    body
				expected:                moved_owned
				standalone_declarations: consume
			}
		}
	}
	for expression in ['*pointer(&original)', '*forward(pointer(&original))'] {
		for action, diagnostic in {
			'original = "replacement".to_owned()': 'cannot assign to `original` because it is borrowed'
			'consume(original)':                   'cannot move `original` because it is borrowed'
		} {
			body := '
	mut original := "owned text".to_owned()
	view := ${expression}
	${action}
	assert view == "owned text"'
			cases << OwnershipStringViewRejection{
				body:                    body
				expected:                diagnostic
				standalone_declarations: pointer_calls + consume
			}
		}
	}
	cases << OwnershipStringViewRejection{
		body:                    '${ownership_string_returned_fallback_body}\n\tconsume(result)\n\tprintln(result)'
		expected:                moved_result
		standalone_declarations: consume
		unexpected:              ownership_string_fallback_loan_error
	}
	check_ownership_string_view_rejections(os.join_path(root, 'serial'), declarations, cases, [
		'-no-parallel',
	])!
	mut default_cases := ownership_string_view_copy_and_loan_cases(consume)
	default_cases << cases
	check_ownership_string_view_rejections(os.join_path(root, 'default'), declarations +
		ownership_string_view_identity, default_cases, [])!
}

const borrowed_projection_uncloneable_source = r'
interface Drop {
mut:
	drop()
}

struct Resource implements Drop {
mut:
	values []string
}

fn (mut value Resource) drop() {
	value.values = []
}

struct Holder {
	value Resource
}

fn copy_borrowed_field(holder &Holder) {
	copied := holder.value
	_ = copied
}

fn check_borrowed_field() {
	holder := &Holder{
		value: Resource{
			values: ["owned"]
		}
	}
	copy_borrowed_field(holder)
}

fn (holder &Holder) take(value Resource) {
	_ = holder
	_ = value
}

struct OptionalHolder {
mut:
	value ?Resource
}

fn copy_borrowed_guard(mut holder OptionalHolder) {
	if copied := holder.value {
		_ = copied
	}
}

fn main() {
	check_borrowed_field()
	holder := Holder{
		value: Resource{
			values: ["owned"]
		}
	}
	holder.take(holder.value)
	mut optional := OptionalHolder{value: Resource{values: ["owned"]}}
	copy_borrowed_guard(mut optional)
}
'

const storage_modes = ['-no-parallel', '']

fn storage_executable(root string, mode string) string {
	name := if mode == '' { 'program_parallel' } else { 'program_serial' }
	return os.join_path(root, name + $if windows { '.exe' } $else { '' })
}

fn test_uncloneable_borrowed_projection_copies_are_rejected() {
	shared := os.getenv('V3_TEST_UNIT_SHARED_V3_OWNERSHIP')
	v_src := os.join_path(os.dir(@FILE), '../v.v')
	compiler := if os.is_file(shared) && os.is_executable(shared)
		&& os.real_path(os.getenv('V3_TEST_UNIT_V3_SRC')) == os.real_path(v_src) {
		os.real_path(shared)
	} else {
		@VEXE
	}

	root := os.join_path(os.vtmp_dir(), 'v_borrowed_projection_error_${tempname.unique_token()}')
	os.mkdir(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, borrowed_projection_uncloneable_source)!
	lines := borrowed_projection_uncloneable_source.split_into_lines()
	expected := {
		'\tcopied := holder.value':      'cannot copy borrowed `Resource` value'
		'\tholder.take(holder.value)':   'cannot copy receiver-aliased `Resource` value'
		'\tif copied := holder.value {': 'cannot copy borrowed `?Resource` value'
	}
	reason := ': `Resource` requires ownership destruction but has no compatible `clone()` method; implement `IClone` or use a pointer'
	results := parallel.amap(storage_modes, fn [root, source, compiler] (mode string) os.Result {
		output := storage_executable(root, mode)
		return cmdexec.run_in_merged_with_env(compiler, ['-nocache', '-ownership', '-d', 'ownership',
			'-nocolor', ...(os.split_args(mode) or { panic(err) }), '-o', output, 'run', source], '', {
			'VFLAGS':               ''
			'VTOOLS_CACHE_VERBOSE': ''
		})
	}, workers: 2)
	for i, out in results {
		mode := storage_modes[i]
		assert out.exit_code != 0, '${mode}: ${out.output}'
		diagnostics := out.output.split_into_lines()
		for statement, message in expected {
			line := lines.index(statement) + 1
			assert line > 0, statement
			assert diagnostics.any(it.contains('main.v:${line}:')
				&& it.ends_with(': error: ' + message + reason)), '${mode}: ${message}\n${out.output}'
		}
	}
}

const borrowed_projection_fixture_dir = os.join_path(os.dir(@FILE), 'testdata', 'ownership_borrowed_projection')

fn compile_borrowed_projection_fixture(compiler string, mode string, root string, output string) os.Result {
	return cmdexec.run_in_merged_with_env(compiler, ['-nocache', '-ownership', '-d', 'ownership',
		...(os.split_args(mode) or { panic(err) }), '-o', output, root], '', {
		'VFLAGS':               ''
		'VTOOLS_CACHE_VERBOSE': ''
	})
}

fn test_borrowed_projection_regressions_by_context() {
	shared := os.getenv('V3_TEST_UNIT_SHARED_V3_OWNERSHIP')
	v_src := os.join_path(os.dir(@FILE), '../v.v')
	compiler := if os.is_file(shared) && os.is_executable(shared)
		&& os.real_path(os.getenv('V3_TEST_UNIT_V3_SRC')) == os.real_path(v_src) {
		os.real_path(shared)
	} else {
		@VEXE
	}
	root := os.join_path(os.vtmp_dir(), 'v_borrowed_projection_${tempname.unique_token()}')
	os.mkdir(root)!
	defer { os.rmdir_all(root) or {} }
	common := os.read_file(os.join_path(borrowed_projection_fixture_dir, 'common.v.txt'))!
	mut parts := [common]
	mut checks := []string{}
	for name in ['assignments', 'calls_and_conversions', 'collections', 'array_initializers',
		'indexed_aliases', 'constants'] {
		fragment := os.read_file(os.join_path(borrowed_projection_fixture_dir, '${name}.v.txt'))!
		parts << fragment.replace_once('\nfn main() {', '\nfn check_${name}() {')
		checks << '\tcheck_${name}()'
	}
	files := os.join_path(borrowed_projection_fixture_dir, 'imported_const')
	for module_name in ['cachemod', 'imported_const'] {
		os.mkdir(os.join_path(root, module_name))!
	}
	os.cp(os.join_path(files, 'v.mod.txt'), os.join_path(root, 'v.mod'))!
	os.cp(os.join_path(files, 'cachemod.v.txt'), os.join_path(root, 'cachemod', 'cachemod.v'))!
	imported := os.read_file(os.join_path(files, 'main.v.txt'))!
	os.write_file(os.join_path(root, 'imported_const', 'projection.v'),
		imported.replace_once('module main', 'module imported_const').replace_once('fn main()',
			'pub fn check()'))!

	parts << 'fn check_contexts() {\n${checks.join('\n')}\n}\n'
	os.write_file(os.join_path(root, 'contexts.v'), parts.join('\n'))!
	os.write_file(os.join_path(root, 'main.v'), "module main

import imported_const

fn main() {
	match arguments()[1] {
		'contexts' { check_contexts() }
		'imported_const' { imported_const.check() }
		else { panic('unknown fixture') }
	}
}
")!
	results := parallel.amap(storage_modes, fn [root, compiler] (mode string) os.Result {
		output := storage_executable(root, mode)
		return compile_borrowed_projection_fixture(compiler, mode, root, output)
	}, workers: 2)
	for i, compile in results {
		mode := storage_modes[i]
		output := storage_executable(root, mode)
		assert compile.exit_code == 0, '${mode}: ${compile.output}'
		contexts := os.exec([output, 'contexts'])
		assert contexts.exit_code == 0, '${mode}: ${contexts.output}'
		const_projection := os.exec([output, 'imported_const'])
		assert const_projection.exit_code == 0, '${mode}: ${const_projection.output}'
		assert const_projection.output.count('clone') == 1, '${mode}: ${const_projection.output}'
	}
}

fn test_ownership_allocating_string_ranges_free_each_buffer_once() {
	root := os.join_path(os.vtmp_dir(), 'ownership_string_range_cleanup_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, 'struct Holder { text string }
fn field_slice(holder &Holder) string { return holder.text[1..4] }
fn literal_slice() string { return "abcdef"[1..4] }
fn direct_slice(text &string) string { return (*text)[1..4] }
fn named_slice(text &string) string {
	slice := (*text)[1..4]
	return slice
}
fn consume(value string) { assert value.len > 0 }
fn main() {
	owner := "abcdef".to_owned()
	eprintln("BEGIN loops")
	for _ in 0 .. 3 {
		slice := owner[1..4]
		assert slice == "bcd"
		assert unsafe { slice.str != owner.str + 1 }
	}
	eprintln("END loops")
	eprintln("BEGIN returns")
	{
		direct := direct_slice(&owner)
		named := named_slice(&owner)
		holder := Holder{text: "abcdef"}
		field := field_slice(&holder)
		literal := literal_slice()
		assert direct == "bcd"
		assert named == "bcd"
		assert field == "bcd"
		assert literal == "bcd"
		assert unsafe { direct.str != owner.str + 1 && named.str != owner.str + 1 }
	}
	eprintln("END returns")
	eprintln("BEGIN calls")
	consume(owner[1..4])
	consume(direct_slice(&owner))
	eprintln("END calls")
	eprintln("BEGIN reassignment")
	{
		mut slice := owner[1..4]
		slice = owner[2..5]
		assert slice == "cde"
	}
	eprintln("END reassignment")
	eprintln("BEGIN reslice")
	{
		mut slice := owner[1..4]
		slice = slice[..2]
		assert slice == "bc"
	}
	eprintln("END reslice")
	eprintln("BEGIN conditional")
	{
		slice := if owner.len > 0 { owner[1..4] } else { owner[2..5] }
		assert slice == "bcd"
	}
	eprintln("END conditional")
	eprintln("BEGIN gated")
	{
		slice := owner#[-4..-1]
		assert slice == "cde"
	}
	eprintln("END gated")
	eprintln("BEGIN literal")
	{
		slice := "abcdef"[1..4]
		assert slice == "bcd"
	}
	eprintln("END literal")
	eprintln("BEGIN borrowed")
	{
		view := owner.substr_unsafe(1, 4)
		reference := &owner[1..4]
		assert view == "bcd"
		assert *reference == "bcd"
		assert unsafe { view.str == owner.str + 1 && reference.str == owner.str + 1 }
	}
	eprintln("END borrowed")
	eprintln("BEGIN source_move")
	{
		original := "abcdef".to_owned()
		slice := original[1..4]
		consume(original)
		assert slice == "bcd"
	}
	eprintln("END source_move")
	assert owner == "abcdef"
}
')!
	results := parallel.amap(storage_modes, fn [root, source] (mode string) os.Result {
		output := storage_executable(root, mode)
		return os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-ownership',
			'-gc', 'none', '-cc', 'clang', '-d', 'trace_free',
			...(os.split_args(mode) or { panic(err) }), '-o', output, 'run', source])
	}, workers: 2)
	for i, out in results {
		mode := storage_modes[i]
		assert out.exit_code == 0, '${mode}: ${out.output}'
		for region, expected in {
			'loops':        3
			// Literal slices fold to static strings; runtime slices still own allocations.
			'returns':      3
			'calls':        2
			'reassignment': 2
			'reslice':      2
			'conditional':  1
			'gated':        1
			'literal':      0
			'borrowed':     0
			'source_move':  2
		} {
			trace := out.output.all_after('BEGIN ${region}\n').all_before('END ${region}\n')
			assert trace.count('free ptr:') == expected, '${mode} ${region}: ${out.output}'
		}
	}
}

const string_range_move_args = [@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache',
	'-ownership', '-gc', 'none', '-cc', 'clang']
const string_range_move_error = 'use of moved value: `slice`'
const string_range_move_declarations = 'fn direct_slice(text &string) string { return (*text)[1..4] }
fn named_slice(text &string) string {
	slice := (*text)[1..4]
	return slice
}
fn consume(value string) { _ = value }
'

fn string_range_move_fixture(name string, creation string) string {
	return 'fn ${name}() {
	owner := "abcdef".to_owned()
	slice := ${creation}
	consume(slice)
	println(slice)
}
'
}

fn check_string_range_modes(source string) []os.Result {
	return parallel.amap(storage_modes, fn [source] (mode string) os.Result {
		mut args := string_range_move_args.clone()
		if mode != '' {
			args << mode
		}
		return os.exec([...args, '-check', source])
	}, workers: 2)
}

fn test_ownership_allocating_string_ranges_transfer_ownership() {
	root := os.join_path(os.vtmp_dir(), 'ownership_string_range_moves_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	creations := ['owner[1..4]', 'owner#[-4..-1]', 'direct_slice(&owner)', 'named_slice(&owner)']
	// Custom flags can limit diagnostics or change their format.
	if os.getenv('VFLAGS').trim_space() in ['', '-gc none'] {
		check_string_range_moves_batched(root, creations)!
		return
	}
	source := os.join_path(root, 'main.v')
	for creation in creations {
		os.write_file(source, string_range_move_declarations +
			string_range_move_fixture('main', creation))!
		for i, out in check_string_range_modes(source) {
			mode := storage_modes[i]
			assert out.exit_code != 0, '${creation} ${mode}: ${out.output}'
			assert out.output.contains(string_range_move_error), '${creation} ${mode}: ${out.output}'
		}
	}
}

fn check_string_range_moves_batched(root string, creations []string) ! {
	mut calls := []string{cap: creations.len}
	for i, creation in creations {
		name := 'range_case_${i}'
		os.write_file(os.join_path(root, '${name}.v'), 'module main\n\n' +
			string_range_move_fixture(name, creation))!
		calls << '\t${name}()'
	}
	os.write_file(os.join_path(root, 'main.v'), 'module main\n\n' +
		string_range_move_declarations + 'fn main() {\n${calls.join('\n')}\n}\n')!
	for mode_index, out in check_string_range_modes(root) {
		mode := storage_modes[mode_index]
		assert out.exit_code != 0, '${mode}: ${out.output}'
		diagnostics := out.output.split_into_lines().filter(it.contains('error: ${string_range_move_error}'))
		for i, creation in creations {
			assert diagnostics.any(it.contains('range_case_${i}.v:')), '${creation} ${mode}: ${out.output}'
		}
	}
}

fn check_string_storage_modes(source string, flags ...string) []os.Result {
	return parallel.amap(storage_modes, fn [source, flags] (mode string) os.Result {
		return run_owned_string_storage(source, mode, '-check', ...flags)
	}, workers: 2)
}

fn test_ownership_stack_string_receiver_views_keep_local_storage_diagnostics() {
	root := os.join_path(os.vtmp_dir(), 'ownership_stack_string_receivers_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	fixtures := {
		'direct.v': 'fn escaped_vstring() string {
 local := [u8(97), 98, 99, 0]!
 return unsafe { (&local[0]).vstring() }
}
'
		'view.v':   'fn escaped_view() string {
 local := [u8(97), 98, 99, 0]!
 view := unsafe { (&local[0]).vstring() }
 return view
}
'
		'holder.v': 'struct Holder { text string }
fn escaped_holder() Holder {
 local := [u8(97), 98, 99, 0]!
 holder := Holder{text: unsafe { (&local[0]).vstring() }}
 return holder
}
'
	}
	expected := 'cannot return a reference to local storage `local`'
	// Custom flags can limit diagnostics or change their format.
	if os.getenv('VFLAGS').trim_space() !in ['', '-gc none'] {
		source := os.join_path(root, 'main.v')
		for _, fixture in fixtures {
			os.write_file(source, fixture + 'fn main() {}\n')!
			for result in check_string_storage_modes(source) {
				assert result.exit_code != 0, result.output
				assert result.output.contains(expected), result.output
			}
		}
		return
	}
	os.write_file(os.join_path(root, 'main.v'), 'fn main() {}\n')!
	for file, fixture in fixtures {
		os.write_file(os.join_path(root, file), fixture)!
	}
	for result in check_string_storage_modes(root, '-nocolor') {
		assert result.exit_code != 0, result.output
		diagnostics := result.output.split_into_lines()
		for file, _ in fixtures {
			assert diagnostics.any(it.contains('${file}:') && it.ends_with(': error: ' + expected)), result.output
		}
	}
}

fn test_ownership_copied_string_carriers_and_receiver_results_keep_clones() {
	root := os.join_path(os.vtmp_dir(), 'ownership_copied_string_receivers_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, "struct Holder { text string }
fn (holder &Holder) view() string { return holder.text }
fn carrier() (Holder, voidptr) {
 local := 'carrier'.to_owned()
 ptr := &local
 return Holder{text: *ptr}, unsafe { voidptr(local.str) }
}
fn wrapper() (string, voidptr) {
 local := Holder{text: 'wrapper'.to_owned()}
 return local.view(), unsafe { voidptr(local.text.str) }
}
fn sliced() (string, voidptr) {
 local := 'prefix/suffix'.to_owned()
 return unsafe { local.substr_unsafe(7, local.len) }, unsafe { voidptr(local.str + 7) }
}
fn main() {
 held, carrier_source := carrier()
 assert held.text == 'carrier'
 assert unsafe { voidptr(held.text.str) != carrier_source }
 wrapped, wrapper_source := wrapper()
 assert wrapped == 'wrapper'
 assert unsafe { voidptr(wrapped.str) != wrapper_source }
 escaped, slice_source := sliced()
 assert escaped == 'suffix'
 assert unsafe { voidptr(escaped.str) != slice_source }
 println('ok')
}
")!
	results := parallel.amap(storage_modes, fn [root, source] (mode string) os.Result {
		output := storage_executable(root, mode)
		return run_owned_string_storage(source, mode, 'run', '-o', output)
	}, workers: 2)
	for i, result in results {
		mode := storage_modes[i]
		assert result.exit_code == 0, '${mode}: ${result.output}'
		assert result.output.trim_space() == 'ok', result.output
	}
}

fn run_owned_string_storage(source string, mode string, command string, flags ...string) os.Result {
	mut args := [@VEXE, '-no-retry-compilation', '-nocache', '-ownership', '-d', 'ownership']
	if mode != '' { args << mode }
	args << [...flags, command, source]
	return os.exec(args)
}
