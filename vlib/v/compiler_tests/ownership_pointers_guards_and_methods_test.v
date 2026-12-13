// vtest ownership
import os
import v.cmdexec
import v.tempname

fn test_concrete_pointer_forwarded_to_interface_pointer_is_boxed_once() {
	shared := os.getenv('V3_TEST_UNIT_SHARED_V3_OWNERSHIP')
	v3_src := os.join_path(os.dir(@FILE), '../v.v')
	compiler := if os.is_file(shared) && os.is_executable(shared)
		&& os.real_path(os.getenv('V3_TEST_UNIT_V3_SRC')) == os.real_path(v3_src) {
		os.real_path(shared)
	} else {
		@VEXE
	}
	root := os.join_path(os.vtmp_dir(), 'v3_interface_pointer_forward_${tempname.unique_token()}')
	os.mkdir(root)!
	defer { os.rmdir_all(root) or {} }
	project := os.join_path(root, 'v3_interface_pointer_forward_project')
	output := os.join_path(root, 'v3_interface_pointer_forward_program')
	os.mkdir_all(os.join_path(project, 'matcher')) or { panic(err) }
	os.mkdir_all(os.join_path(project, 'printer')) or { panic(err) }
	os.write_file(os.join_path(project, 'v.mod'), "Module { name: 'interface_pointer_forward' }\n") or {
		panic(err)
	}
	os.write_file(os.join_path(project, 'matcher', 'matcher.v'), 'module matcher

pub interface Finder {
	find_at(n int) !int
}

pub fn find_iter_at(finder &Finder, n int, found fn (int) bool) ! {
	value := finder.find_at(n)!
	_ = found(value)
}
') or {
		panic(err)
	}
	os.write_file(os.join_path(project, 'printer', 'printer.v'), 'module printer

import matcher

pub struct Concrete {}

fn (c &Concrete) find_at(n int) !int {
	return n + 1
}

pub fn forward(finder &Concrete, n int) !int {
	matcher.find_iter_at(finder, n, fn (value int) bool {
		return value > 0
	})!
	return 42
}
') or {
		panic(err)
	}
	os.write_file(os.join_path(project, 'main.v'), "module main

import printer

fn main() {
	finder := &printer.Concrete{}
	assert printer.forward(finder, 41) or { 0 } == 42
	println('ok')
}
") or {
		panic(err)
	}
	compile := cmdexec.run_in_merged_with_env(compiler, ['-ownership', '-d', 'ownership', '-nocache',
		'-no-parallel', '-o', output, os.join_path(project, 'main.v')], '', {
		'VFLAGS':               ''
		'VTOOLS_CACHE_VERBOSE': ''
	})
	assert compile.exit_code == 0, compile.output
	run := os.exec([output])
	assert run.exit_code == 0, run.output
	assert run.output.trim_space() == 'ok', run.output
}

fn test_map_address_fallbacks_and_contextual_enum_branches() {
	root := os.join_path(os.vtmp_dir(), 'map_address_or_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, 'interface Decoder { decode() int }
struct Simple {}
fn (s Simple) decode() int { return 42 }
struct Calls {
mut:
	key int
	fallback int
}
fn address(values &map[string]int, key string, fallback &int) &int {
	return unsafe { &values[key] or { fallback } }
}
fn next_key(mut calls Calls) string {
	calls.key++
	return "found".clone()
}
fn use_fallback(mut calls Calls, value &int) &int {
	calls.fallback++
	return value
}
fn main() {
	check_contextual_enum_branch()
	decoders := {"x": Decoder(Simple{})}
	decoder := unsafe { &decoders["x"] or { panic("missing") } }
	assert decoder.decode() == 42
	assert decoders["x"].decode() == 42
	mut values := {"found": 7}
	mut fallback := 11
	mut found := address(&values, "found", &fallback)
	assert *found == 7
	unsafe { *found = 9 }
	assert values["found"] == 9
	missing := address(&values, "missing", &fallback)
	assert voidptr(missing) == voidptr(&fallback)
	mut calls := Calls{}
	computed := unsafe {
		&values[next_key(mut calls)] or { use_fallback(mut calls, &fallback) }
	}
	assert *computed == 9
	assert calls.key == 1
	assert calls.fallback == 0
	computed_missing := unsafe {
		&values["missing"] or { use_fallback(mut calls, &fallback) }
	}
	assert voidptr(computed_missing) == voidptr(&fallback)
	assert calls.fallback == 1
	nil_value := unsafe { &values["missing"] or { nil } }
	assert nil_value == unsafe { nil }
}
')!
	os.write_file(os.join_path(root, 'enum_branch.v'), 'enum Choice { never auto always }
struct Args { mut: choice Choice }
fn choose(value string, mut args Args) ! {
	args.choice = match value {
		"never" { .never }
		"auto" { .auto }
		"always" { .always }
		else { return error("unrecognized") }
	}
}
fn check_contextual_enum_branch() {
	mut args := Args{}
	choose("always", mut args) or { panic(err) }
	assert args.choice == .always
	choose("invalid", mut args) or { assert err.msg() == "unrecognized" }
}
')!
	for ownership in [[]string{}, ['-ownership', '-d', 'ownership']] {
		for mode in [[]string{}, ['-no-parallel']] {
			result := os.exec([@VEXE, '-nocache', ...ownership, ...mode, 'run', root])
			assert result.exit_code == 0, '${ownership} ${mode}: ${result.output}'
		}
	}
}

// An `?T` field (T in another module) must not be expanded into a runtime
// default of its base struct when generating the default element of a
// `[]Outer{cap: n}` array. Cross-module `normalize_type_alias` used to strip
// the `?`, emitting `(__v_option_ig__IErr){<IErr fields>}` — invalid C, since the
// optional wrapper has fields `ok`/`err`/`value`, not the base struct's fields.
fn test_optional_field_runtime_default_is_none_cross_module() {
	shared := os.getenv('V3_TEST_UNIT_SHARED_V3_OWNERSHIP')
	v3_src := os.join_path(os.dir(@FILE), '../v.v')
	compiler := if os.is_file(shared) && os.is_executable(shared)
		&& os.real_path(os.getenv('V3_TEST_UNIT_V3_SRC')) == os.real_path(v3_src) {
		os.real_path(shared)
	} else {
		@VEXE
	}
	root := os.join_path(os.vtmp_dir(), 'v3_opt_default_${tempname.unique_token()}')
	os.mkdir(root)!
	defer { os.rmdir_all(root) or {} }
	os.mkdir(os.join_path(root, 'ig'))!
	out := os.join_path(root, 'program')

	os.write_file(os.join_path(root, 'v.mod'), "Module { name: 'v3optdefault' }\n") or {
		panic(err)
	}
	os.write_file(os.join_path(root, 'ig', 'ig.v'), 'module ig

pub struct IErr implements IClone {
pub mut:
	message string
	nested  []IErr
}
') or {
		panic(err)
	}
	os.write_file(os.join_path(root, 'main.v'), 'module main
import ig

struct Mid implements IClone {
pub mut:
	err  ?ig.IErr
	name string
}

struct Outer implements IClone {
pub mut:
	mid Mid
}

fn build(n int) []Outer {
	return []Outer{cap: n}
}

fn main() {
	assert build(3).len == 0
}
') or {
		panic(err)
	}

	compile := cmdexec.run_in_merged_with_env(compiler, [os.join_path(root, 'main.v'), '-d', 'ownership',
		'-b', 'c', '-o', out], '', {
		'VFLAGS':               ''
		'VTOOLS_CACHE_VERBOSE': ''
	})
	assert compile.exit_code == 0, compile.output
	run := os.exec([out])
	assert run.exit_code == 0, run.output
}

fn test_optional_guard_clears_only_moved_source_wrapper() {
	shared := os.getenv('V3_TEST_UNIT_SHARED_V3_OWNERSHIP')
	v3_src := os.join_path(os.dir(@FILE), '../v.v')
	compiler := if os.is_file(shared) && os.is_executable(shared)
		&& os.real_path(os.getenv('V3_TEST_UNIT_V3_SRC')) == os.real_path(v3_src) {
		os.real_path(shared)
	} else {
		@VEXE
	}
	root := os.join_path(os.vtmp_dir(), 'v3_optional_guard_move_${tempname.unique_token()}')
	os.mkdir(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'v3_optional_guard_move_input.v')
	output := os.join_path(root, 'v3_optional_guard_move_program')
	os.write_file(source, "interface Drop {
mut:
\tdrop()
}

struct Holder implements Drop {
mut:
\tvalue ?[]u8
}

struct GenericHolder[T] {
mut:
\tvalue ?T
}

struct Cursor {
mut:
\tcalls int
}

fn (mut c Cursor) next() int {
\tindex := c.calls
\tc.calls++
\treturn index
}

fn (mut h Holder) drop() {
\t_ = h
}

fn (h &Holder) borrowed_len() int {
\tif bytes := h.value {
\t\treturn bytes.len
\t}
\treturn 0
}

fn (mut h Holder) clear() {
\tif bytes := h.value {
\t\tunsafe { bytes.free() }
\t\th.value = none
\t}
}

@[manualfree]
fn (mut h GenericHolder[T]) clear[T]() {
\tif bytes := h.value {
\t\tunsafe { bytes.free() }
\t\th.value = none
\t}
}

fn main() {
\tmut holder := Holder{
\t\tvalue: [u8(1), 2]
\t}
\tassert holder.borrowed_len() == 2
\tassert holder.value != none
\tholder.clear()
\tassert holder.value == none
\tmut generic_holder := GenericHolder[[]u8]{
\t\tvalue: [u8(3), 4]
\t}
\tgeneric_holder.clear()
\tassert generic_holder.value == none
\tmut holders := [Holder{
\t\tvalue: [u8(5), 6]
\t}, Holder{
\t\tvalue: [u8(7), 8]
\t}]
\tmut cursor := Cursor{}
\tif bytes := holders[cursor.next()].value {
\t\tassert bytes == [u8(5), 6]
\t}
\tassert cursor.calls == 1
\tprintln('ok')
}
") or {
		panic(err)
	}
	compile :=
		cmdexec.run_in_merged_with_env(compiler, ['-ownership', '-d', 'ownership', '-nocache',
			'-no-parallel', '-o', output, source], '', {
			'VFLAGS':               ''
			'VTOOLS_CACHE_VERBOSE': ''
		})
	assert compile.exit_code == 0, compile.output
	run := os.exec([output])
	assert run.exit_code == 0, run.output
	assert run.output.trim_space() == 'ok', run.output
}

fn test_ownership_arc_optional_guard_and_borrowed_array_fields() {
	root := os.join_path(os.vtmp_dir(), 'ownership_arc_guard_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, 'module main

import sync.arc

struct Config {
	replacement arc.Arc[?[]u8]
}

struct Printer[W] {
	config Config
	writer W
}

struct Sink[\'a, W] {
	printer &\'a Printer[W]
}

fn (sink &Sink[\'a, W]) replacement_len[\'a]() int {
	if replacement := (*sink.printer.config.replacement.get()) {
		return replacement.len
	}
	return 0
}

fn main() {
	printer := Printer[int]{
		config: Config{replacement: arc.new(?[]u8([u8(4), 2]))}
	}
	sink := Sink{printer: &printer}
	assert sink.replacement_len() == 2
	empty_printer := Printer[int]{
		config: Config{replacement: arc.new(?[]u8(none))}
	}
	empty_sink := Sink{printer: &empty_printer}
	assert empty_sink.replacement_len() == 0
	println("ok")
	check_borrowed_array_fields()
}
')!
	os.write_file(os.join_path(root, 'borrowed_array.v'), r'
struct Worker[T] {
	value T
}

struct Factory[T] {
	workers &[]Worker[T]
}

fn (factory &Factory[T]) get(index int) T {
	return factory.workers[index].value
}

fn check_borrowed_array_fields() {
	workers := [Worker[int]{value: 7}, Worker[int]{value: 11}]
	factory := Factory[int]{workers: &workers}
	assert factory.get(0) == 7
	assert factory.get(1) == 11
	assert workers[0].value == 7
	println("borrowed array fields")
}
')!
	for mode in [['-no-parallel'], []string{}] {
		out := os.exec([@VEXE, '-nocache', '-ownership', '-d', 'ownership', '-cc', 'clang', ...mode,
			'run', root])
		assert out.exit_code == 0, '${mode}: ${out.output}'
		assert out.output.split_into_lines() == ['ok', 'borrowed array fields'], out.output
	}
}

fn test_ownership_if_guard_rejects_dereferenced_nonoptional_value() {
	root := os.join_path(os.vtmp_dir(), 'ownership_arc_guard_invalid_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, 'fn main() {
	value := 7
	ptr := &value
	if item := (*ptr) {
		println(item)
	}
}
')!
	out := os.exec([@VEXE, '-nocache', '-ownership', '-d', 'ownership', '-check', source])
	assert out.exit_code != 0, out.output
	assert out.output.contains('expression should either return an Option or a Result'), out.output
}

fn test_generic_alias_call_returns_reject_unknown_members() {
	root := os.join_path(os.vtmp_dir(), 'generic_alias_missing_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, 'type Span = i64
fn (span Span) seconds() f64 { return f64(span) }
fn new_span() Span { return Span(3) }
fn invalid[T](value T) f64 { _ = value; span := new_span(); return span.missing_method() }
fn main() { _ = invalid(1) }
')!
	for ownership in ['', '-ownership'] {
		compiler := if ownership.len > 0 {
			os.getenv_opt('VTEST_OWNERSHIP_COMPILER') or { @VEXE }
		} else {
			@VEXE
		}
		for parallel in ['', '-no-parallel'] {
			flags := '-no-memory-limit -nocache -gc none ${ownership} ${parallel}'
			check := os.execute('${os.quoted_path(compiler)} ${flags} -check ${os.quoted_path(source)}')
			assert check.exit_code != 0, '${flags}: ${check.output}'
			assert check.output.contains('unknown method or field:'), check.output
			assert check.output.contains('.missing_method`'), check.output
		}
	}
}
