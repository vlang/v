// vtest ownership
import arrays.parallel
import os
import v.cmdexec
import v.tempname

fn test_concrete_pointer_forwarded_to_interface_pointer_is_boxed_once() {
	shared := os.getenv('V3_TEST_UNIT_SHARED_V3_OWNERSHIP')
	v_src := os.join_path(os.dir(@FILE), '../v.v')
	compiler := if os.is_file(shared) && os.is_executable(shared)
		&& os.real_path(os.getenv('V3_TEST_UNIT_V3_SRC')) == os.real_path(v_src) {
		os.real_path(shared)
	} else {
		@VEXE
	}
	root := os.join_path(os.vtmp_dir(), 'v_interface_pointer_forward_${tempname.unique_token()}')
	os.mkdir(root)!
	defer { os.rmdir_all(root) or {} }
	project := os.join_path(root, 'v_interface_pointer_forward_project')
	output := os.join_path(root, 'v_interface_pointer_forward_program')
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
	mut commands := [][]string{}
	for ownership in [[]string{}, ['-ownership', '-d', 'ownership']] {
		for mode in [[]string{}, ['-no-parallel']] {
			output := os.join_path(root, 'program_${commands.len}')
			commands << [@VEXE, '-nocache', ...ownership, ...mode, '-o', output, 'run', root]
		}
	}
	for i, result in run_ownership_commands(commands) {
		assert result.exit_code == 0, '${commands[i]}: ${result.output}'
	}
}

// An `?T` field (T in another module) must not be expanded into a runtime
// default of its base struct when generating the default element of a
// `[]Outer{cap: n}` array. Cross-module `normalize_type_alias` used to strip
// the `?`, emitting `(__Vo_ig__IErr){<IErr fields>}` — invalid C, since the
// optional wrapper has fields `ok`/`err`/`value`, not the base struct's fields.
fn test_optional_field_runtime_default_is_none_cross_module() {
	shared := os.getenv('V3_TEST_UNIT_SHARED_V3_OWNERSHIP')
	v_src := os.join_path(os.dir(@FILE), '../v.v')
	compiler := if os.is_file(shared) && os.is_executable(shared)
		&& os.real_path(os.getenv('V3_TEST_UNIT_V3_SRC')) == os.real_path(v_src) {
		os.real_path(shared)
	} else {
		@VEXE
	}
	root := os.join_path(os.vtmp_dir(), 'v_opt_default_${tempname.unique_token()}')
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
	v_src := os.join_path(os.dir(@FILE), '../v.v')
	compiler := if os.is_file(shared) && os.is_executable(shared)
		&& os.real_path(os.getenv('V3_TEST_UNIT_V3_SRC')) == os.real_path(v_src) {
		os.real_path(shared)
	} else {
		@VEXE
	}
	root := os.join_path(os.vtmp_dir(), 'v_optional_guard_move_${tempname.unique_token()}')
	os.mkdir(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'v_optional_guard_move_input.v')
	output := os.join_path(root, 'v_optional_guard_move_program')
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
	mut commands := [][]string{}
	for mode in [['-no-parallel'], []string{}] {
		output := os.join_path(root, 'program_${commands.len}')
		commands << [@VEXE, '-nocache', '-ownership', '-d', 'ownership', '-cc', 'clang', ...mode,
			'-o', output, 'run', root]
	}
	for i, out in run_ownership_commands(commands) {
		assert out.exit_code == 0, '${commands[i]}: ${out.output}'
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

fn run_ownership_commands(commands [][]string) []os.Result {
	return parallel.amap(commands, fn (args []string) os.Result {
		return os.exec(args)
	}, workers: 4)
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
	mut commands := [][]string{}
	for ownership in [[]string{}, ['-ownership']] {
		compiler := if ownership.len > 0 {
			os.getenv_opt('VTEST_OWNERSHIP_COMPILER') or { @VEXE }
		} else {
			@VEXE
		}
		for mode in [[]string{}, ['-no-parallel']] {
			commands << [compiler, '-no-memory-limit', '-nocache', '-gc', 'none', ...ownership,
				...mode, '-check', source]
		}
	}
	for i, check in run_ownership_commands(commands) {
		assert check.exit_code != 0, '${commands[i]}: ${check.output}'
		assert check.output.contains('unknown method or field:'), check.output
		assert check.output.contains('.missing_method`'), check.output
	}
}

fn run_mut_receiver_reference_return(name string, source string, ownership bool, compiler_flags ...string) os.Result {
	root := os.join_path(os.vtmp_dir(),
		'v_mut_receiver_reference_return_${name}_${ownership}_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	path := os.join_path(root, 'main.v')
	out := os.join_path(root, 'out')
	os.write_file(path, source) or { panic(err) }
	flags := if ownership { ['-d', 'ownership', '-ownership'] } else { []string{} }
	return os.exec([@VEXE, '-no-memory-limit', '-nocache', ...flags, ...compiler_flags, '-o', out,
		'run', path])
}

fn test_mut_receiver_reference_return_is_borrowed_in_ownership_mode() {
	source := '
struct Builder {
mut:
	value int
}

fn (mut builder Builder) set(value int) &Builder {
	builder.value = value
	return builder
}

fn (mut builder Builder) increment() &Builder {
	builder.value++
	return builder
}

fn main() {
	mut builder := Builder{}
	builder.set(41).increment()
	assert builder.value == 42
	mut reference := builder.increment()
	assert voidptr(reference) == voidptr(&builder)
	reference.value = 44
	assert builder.value == 44
}
'
	for ownership in [false, true] {
		result := run_mut_receiver_reference_return('builder', source, ownership)
		if ownership {
			assert result.exit_code == 0, result.output
		} else {
			assert result.exit_code != 0, result.output
			assert result.output.contains('might be stored on stack'), result.output
		}
	}
}

fn test_generic_mut_receiver_reference_return_is_borrowed_in_ownership_mode() {
	source := '
struct Builder[T] {
mut:
	value T
}

fn (mut builder Builder[T]) set(value T) &Builder[T] {
	builder.value = value
	return builder
}

fn main() {
	mut builder := Builder[int]{}
	mut reference := builder.set(42)
	assert voidptr(reference) == voidptr(&builder)
	reference.value = 43
	assert builder.value == 43
}
'
	for ownership in [false, true] {
		result := run_mut_receiver_reference_return('generic', source, ownership)
		assert result.exit_code == 0, result.output
	}
}

fn test_mut_receiver_reference_return_keeps_restrictions() {
	source := '
struct ParameterBuilder {
mut:
	value int
}

fn reference(mut builder ParameterBuilder) &ParameterBuilder {
	return builder
}

fn check_parameter() {
	mut builder := ParameterBuilder{}
	_ = reference(mut builder)
}

struct Builder {
mut:
	value int
}

fn (mut builder Builder) set(value int) &Builder {
	builder.value = value
	return builder
}

fn check_immutable() {
	builder := Builder{}
	_ = builder.set(42)
}

fn main() {
	check_parameter()
	check_immutable()
}
'
	for ownership in [false, true] {
		// Keep both diagnostics visible if VFLAGS supplies a lower limit.
		result := run_mut_receiver_reference_return('restrictions', source, ownership, '-message-limit',
			'-1')
		assert result.exit_code != 0, result.output
		assert result.output.contains('might be stored on stack. Consider declaring `ParameterBuilder` as `@[heap]`'), result.output
		assert result.output.contains('`builder` is immutable, declare it with `mut`'), result.output
	}
}

fn test_reassign_from_mut_parameter_return_does_not_drop_aliased_storage() {
	shared := os.getenv('V3_TEST_UNIT_SHARED_V3_OWNERSHIP')
	v_src := os.join_path(os.dir(@FILE), '../v.v')
	compiler := if os.is_file(shared) && os.is_executable(shared)
		&& os.real_path(os.getenv('V3_TEST_UNIT_V3_SRC')) == os.real_path(v_src) {
		os.real_path(shared)
	} else {
		@VEXE
	}
	root := os.join_path(os.vtmp_dir(), 'v_mut_param_return_reassign_${tempname.unique_token()}')
	os.mkdir(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'v_mut_param_return_reassign_input.v')
	output := os.join_path(root, 'v_mut_param_return_reassign_program')
	os.write_file(source, "struct Owned implements IClone {
mut:
	values []int
}

struct Extender {}

struct Parser {
	extender Extender
}

fn (extender Extender) extend(mut value Owned, mut other Owned) Owned {
	_ = extender
	_ = other
	value.values << 2
	return value
}

fn main() {
	mut value := Owned{
		values: [1]
	}
	mut other := Owned{}
	parser := Parser{}
	value = parser.extender.extend(mut value, mut other)
	assert value.values == [1, 2]
	println('ok')
}
") or {
		panic(err)
	}
	compile :=
		cmdexec.run_in_merged_with_env(compiler, ['-ownership', '-d', 'ownership', '-nocache',
			'-no-parallel', source, '-b', 'c', '-keepc', '-o', output], '', {
			'VFLAGS':               ''
			'VTOOLS_CACHE_VERBOSE': ''
		})
	assert compile.exit_code == 0, compile.output
	c_source := os.read_file(output + '.c') or { panic(err) }
	assert !c_source.contains('main__Owned __drop_assign'), c_source
	run := os.exec([output])
	assert run.exit_code == 0, run.output
	assert run.output.trim_space() == 'ok', run.output
}

const interface_pointer_args_vexe = @VEXE
const interface_pointer_args_v_dir = os.dir(os.dir(@FILE))
const interface_pointer_args_vlib_dir = os.dir(interface_pointer_args_v_dir)
const interface_pointer_args_v_src = os.join_path(interface_pointer_args_v_dir, 'v.v')

fn interface_pointer_args_compiler(work_dir string) string {
	if os.getenv('VFLAGS') == '' {
		shared := os.getenv('V3_TEST_UNIT_SHARED_V3_OWNERSHIP')
		if os.is_file(shared) && os.is_executable(shared)
			&& os.real_path(os.getenv('V3_TEST_UNIT_V3_SRC')) == os.real_path(interface_pointer_args_v_src) {
			return os.real_path(shared)
		}
		// Uncached dispatch would build the ownership compiler for each fixture.
		if os.getenv('VTOOLS_NO_CACHE').trim_space().to_lower() !in ['1', 'true', 'yes', 'on'] {
			return interface_pointer_args_vexe
		}
	}
	v_bin := os.join_path(work_dir, 'v3') + $if windows { '.exe' } $else { '' }
	build := os.exec([interface_pointer_args_vexe, '-gc', 'none', '-d', 'ownership', '-path',
		'${interface_pointer_args_vlib_dir}' + '|@vlib|@vmodules', '-o', v_bin,
		interface_pointer_args_v_src])
	assert build.exit_code == 0, build.output
	return v_bin
}

fn test_interface_pointer_arguments_preserve_value_and_storage_types() {
	work_dir := os.join_path(os.temp_dir(), 'v_interface_pointer_args_${os.getpid()}')
	os.mkdir_all(work_dir) or { panic(err) }
	defer {
		os.rmdir_all(work_dir) or {}
	}
	v_bin := interface_pointer_args_compiler(work_dir)

	// #28734: a value cast passed to &Iface must not gain an extra address-of.
	interface_pointer_args_run(v_bin, work_dir, 'value_cast', "interface Widget {
	x int
}

struct Label {
	x int
}

fn addr(w &Widget) voidptr {
	return voidptr(w)
}

fn read_x(w &Widget) int {
	return w.x
}

struct Counter {
mut:
	calls int
}

fn make_label(mut counter Counter) &Label {
	counter.calls++
	return &Label{ x: 42 }
}

fn main() {
	probe := &Label{ x: 42 }
	assert addr(Widget(probe)) != unsafe { nil }
	assert read_x(Widget(probe)) == 42
	assert read_x(&Widget(probe)) == 42
	assert read_x(probe) == 42
	value := Widget(probe)
	assert read_x(value) == 42
	mut counter := Counter{}
	assert read_x(Widget(make_label(mut counter))) == 42
	assert counter.calls == 1
	println('ok')
}
")

	// #28733: the loop binding has &&Widget storage, but reads as &Widget.
	interface_pointer_args_run(v_bin, work_dir, 'mutable_pointer_loop', "interface Widget {
mut:
	draw()
}

interface Sized {
mut:
	set_size(n int)
}

struct Label {
mut:
	size int
}

fn (mut l Label) draw() {}

fn (mut l Label) set_size(n int) {
	l.size = n
}

fn resize(mut w Widget, n int) {
	if mut w is Sized {
		w.set_size(n)
	}
}

fn forward(mut w &Widget, n int) {
	resize(mut w, n)
}

fn main() {
	mut widgets := []&Widget{}
	mut first := &Label{}
	mut second := &Label{}
	widgets << first
	widgets << second
	for mut w in widgets {
		resize(mut w, 5)
	}
	assert first.size == 5
	assert second.size == 5
	mut boxed := &Widget(first)
	forward(mut boxed, 9)
	assert first.size == 9
	assert second.size == 5
	println('ok')
}
")

	// Keep module-qualified interface types and struct-field array iteration covered.
	module_dir := os.join_path(work_dir, 'qualified', 'widgets')
	os.mkdir_all(module_dir) or { panic(err) }
	os.write_file(os.join_path(module_dir, 'widgets.v'), 'module widgets

pub interface Widget {
mut:
	draw()
}

pub interface Sized {
mut:
	set_size(n int)
}

pub struct Label {
pub mut:
	size int
}

pub fn (mut l Label) draw() {}

pub fn (mut l Label) set_size(n int) {
	l.size = n
}

pub fn resize(mut w Widget, n int) {
	if mut w is Sized {
		w.set_size(n)
	}
}

pub fn addr(w &Widget) voidptr {
	return voidptr(w)
}

pub struct Window {
pub mut:
	children []&Widget
}

pub fn (mut window Window) arrange(n int) {
	for mut child in window.children {
		resize(mut child, n)
	}
}
') or {
		panic(err)
	}
	interface_pointer_args_run(v_bin, work_dir, 'qualified', "module main

import widgets

fn main() {
	mut label := &widgets.Label{}
	mut window := widgets.Window{}
	window.children << label
	window.arrange(7)
	assert label.size == 7
	mut children := []&widgets.Widget{}
	children << label
	for mut child in children {
		widgets.resize(mut child, 11)
	}
	assert label.size == 11
	assert widgets.addr(widgets.Widget(label)) != unsafe { nil }
	println('ok')
}
")
}

fn interface_pointer_args_run(v_bin string, work_dir string, name string, source string) {
	project := os.join_path(work_dir, name)
	os.mkdir_all(project) or { panic(err) }
	os.write_file(os.join_path(project, 'v.mod'), "Module { name: 'interface_pointer_arguments' }\n") or {
		panic(err)
	}
	main_file := os.join_path(project, 'main.v')
	os.write_file(main_file, source) or { panic(err) }
	output := os.join_path(project, 'program')
	compile := cmdexec.run_in_merged_with_env(v_bin, ['-ownership', '-d', 'ownership', '-nocache',
		'-no-parallel', '-o', output, main_file], '', {
		'VFLAGS': ''
	})
	assert compile.exit_code == 0, '${name}: ${compile.output}'
	run := os.exec([output])
	assert run.exit_code == 0, '${name}: ${run.output}'
	assert run.output.trim_space() == 'ok', '${name}: ${run.output}'
}

fn test_borrowed_string_iteration_and_mut_interface_pointer_field_call() {
	root := os.join_path(os.vtmp_dir(), 'mut_interface_pointer_field_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, 'import io

struct Source {
mut:
 pos int
}

fn (mut src Source) read(mut buf []u8) !int {
 if src.pos > 0 { return io.Eof{} }
 src.pos++
 buf[0] = `x`
 return 1
}

struct Holder {
mut:
 reader &io.Reader
}

fn consume(mut reader &io.Reader) !int {
 mut buf := []u8{len: 1}
 n := reader.read(mut buf)!
 assert buf[0] == `x`
 return n
}

fn replace(mut reader &io.Reader, replacement &io.Reader) {
 reader = replacement
}

fn (mut holder Holder) replace(replacement &io.Reader) {
 replace(mut holder.reader, replacement)
}

fn (mut holder Holder) consume() !int {
 return consume(mut holder.reader)!
}

fn main() {
 mut src := Source{}
 mut reader := io.Reader(&src)
 mut holder := Holder{reader: &reader}
 assert holder.consume()! == 1
 assert src.pos == 1
 mut second := Source{}
 mut replacement := io.Reader(&second)
 holder.replace(&replacement)
 assert voidptr(holder.reader) == voidptr(&replacement)
 assert holder.consume()! == 1
 assert src.pos == 1
 assert second.pos == 1
 check_borrowed_string_iteration()
}
')!
	os.write_file(os.join_path(root, 'string_iteration.v'), 'type Text = string

struct TextHolder {
 text &string
}

fn has_meta(pattern &string) bool {
 for ch in pattern {
  if ch == `[` { return true }
 }
 return false
}

fn bytes(value &string) []u8 {
 mut result := []u8{}
 for i, ch in (value) {
  assert i == result.len
  result << ch
 }
 return result
}

fn alias_sum(value &Text) int {
 mut total := 0
 for ch in value { total += int(ch) }
 return total
}

fn counted(value &string, calls &int) &string {
 unsafe { *calls += 1 }
 return value
}

fn check_borrowed_string_iteration() {
 pattern := $if ownership ? { "[abc]".to_owned() } $else { "[abc]".clone() }
 assert has_meta(pattern)
 assert bytes(pattern) == pattern.bytes()
 holder := TextHolder{text: &pattern}
 mut field_bytes := []u8{}
 for ch in holder.text { field_bytes << ch }
 assert field_bytes == pattern.bytes()
 empty := ""
 assert bytes(empty).len == 0
 utf8 := "é€"
 assert bytes(utf8) == [u8(0xc3), 0xa9, 0xe2, 0x82, 0xac]
 alias := Text("ab")
 assert alias[1] == `b`
 assert alias_sum(alias) == int(`a`) + int(`b`)
 mut calls := 0
 mut call_bytes := []u8{}
 for i, ch in counted(pattern, &calls) {
  assert i == call_bytes.len
  call_bytes << ch
 }
 assert calls == 1
 assert call_bytes == pattern.bytes()
 assert pattern == "[abc]"
}
')!
	mut commands := [][]string{}
	mut outputs := []string{}
	for mode in [['-no-parallel'], []string{}] {
		for ownership in [[]string{}, ['-ownership', '-d', 'ownership']] {
			output := os.join_path(root, 'program_${mode.len}_${ownership.len}')
			outputs << output
			commands << [@VEXE, '-no-memory-limit', '-nocache', '-cc', 'clang', ...mode, ...ownership,
				'-o', output, root]
		}
	}
	for i, compile in run_ownership_commands(commands) {
		assert compile.exit_code == 0, '${commands[i]}: ${compile.output}'
		run := os.exec([outputs[i]])
		assert run.exit_code == 0, '${commands[i]}: ${run.output}'
	}
}
