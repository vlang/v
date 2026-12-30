// vtest ownership
import arrays.parallel
import os
import sync

const borrowed_range_compiler_args = [@VEXE, '-no-memory-limit', '-nocache', '-ownership']

struct BorrowedRangeRejection {
	source   string
	expected string
}

fn borrowed_array_range_fixture() string {
	return '__global global_bytes = [u8(5), 6, 7]

struct Buffer implements IClone {
mut:
 bytes []u8
}

fn (value &\'a Buffer) buffer[\'a](start int, end int) &\'a []u8 {
 return &value.bytes[start..end]
}

fn (mut value \'a Buffer) free_buffer[\'a](start int) &\'a []u8 {
 return &value.bytes[start..]
}

fn forwarded[\'a](value &\'a Buffer, start int, end int) &\'a []u8 {
 return value.buffer(start, end)
}

fn global_view(start int, end int) &[]u8 {
 return unsafe { &global_bytes[start..end] }
}

fn heap_view() &[]u8 {
 owner := &Buffer{bytes: [u8(4), 5, 6]}
 return owner.buffer(1, 3)
}

fn (value &Buffer) copy() []u8 {
 return value.bytes[1..3]
}

fn fill_range(mut bytes []u8, value u8) {
 bytes[0] = value
}

fn disturb_stack(seed int) int {
 values := [seed, seed + 1, seed + 2, seed + 3]!
 return values[0] + values[3]
}

fn check_range_owner() {
 mut owner := Buffer{bytes: [u8(1), 2, 3, 4]}
 address := unsafe { uint(owner.bytes.data) }
 {
  mut first := owner.free_buffer(1)
  assert unsafe { uint(first.data) == address + 1 }
  assert first.len == 3
  assert disturb_stack(5) == 13
  {
   mut second := owner.free_buffer(0)
   assert unsafe { uint(second.data) == address }
   fill_range(mut second, 8)
   assert owner.bytes[0] == 8
   assert second.len == 4
  }
  assert owner.bytes[0] == 8
  fill_range(mut first, 9)
  assert owner.bytes[1] == 9
  assert first.len == 3
 }
 assert owner.bytes == [u8(8), 9, 3, 4]
 assert unsafe { uint(owner.bytes.data) == address }
 {
  read := forwarded(owner, 1, 3)
  zero := owner.buffer(0, 2)
  empty := owner.buffer(2, 2)
  assert disturb_stack(9) == 21
  assert read.len == 2
  assert zero.len == 2
  assert empty.len == 0
  assert unsafe { uint(read.data) == address + 1 }
  assert unsafe { uint(zero.data) == address }
  assert unsafe { uint(empty.data) == address + 2 }
  assert unsafe { (*read)[0] == 9 }
  assert unsafe { (*zero)[0] == 8 }
 }
 assert owner.bytes == [u8(8), 9, 3, 4]
 global_address := unsafe { uint(global_bytes.data) }
 global_range := global_view(1, 3)
 assert unsafe { uint(global_range.data) == global_address + 1 }
 assert unsafe { (*global_range)[0] == 6 }
 heap_range := heap_view()
 assert disturb_stack(12) == 27
 assert unsafe { (*heap_range)[0] == 5 }
 assert heap_range.len == 2
 mut copied := owner.copy()
 assert unsafe { uint(copied.data) != address + 1 }
 copied[0] = 7
 assert owner.bytes[1] == 9
 assert copied[0] == 7
}

fn fill(mut dst []u8) {
 dst_ptr := &dst
 callback := fn [dst_ptr] () {
  unsafe { (*dst_ptr)[0] = u8(9) }
  for value in 0 .. 100 { unsafe { (*dst_ptr) << u8(value) } }
 }
 callback()
 assert dst.len == 101
 assert dst[0] == 9
}
fn parameter_reference[\'a](mut values \'a []u8) &\'a []u8 { return &values }
struct Resource implements IClone, Drop { value int }
fn (mut value Resource) drop() {}
fn resource_reference[\'a](mut values \'a []Resource) &\'a []Resource { return &values }
fn fill_slice(mut dst []u8) {
 dst_ptr := &dst
 callback := fn [dst_ptr] () { unsafe { (*dst_ptr)[0] = u8(8) } }
 callback()
}

fn check_parameter_header() {
 mut dst := [u8(1)]
 {
  reference := parameter_reference(mut dst)
  assert voidptr(reference) == voidptr(&dst)
  assert unsafe { reference.data == dst.data }
 }
 fill(mut dst)
 assert dst.len == 101
 assert dst[0] == 9
 assert dst[100] == 99
 fill_slice(mut dst[1..2])
 assert dst[1] == 8
 mut fixed := [u8(1), 2]!
 fill_slice(mut fixed[..])
 assert fixed[0] == 8
 mut resources := [Resource{1}]
 {
  view := resource_reference(mut resources)
  assert voidptr(view) == voidptr(&resources)
  assert unsafe { view.data == resources.data }
  assert unsafe { (*view)[0].value == 1 }
 }
 assert resources[0].value == 1
}

fn check_array_ranges() {
 check_range_owner()
 println("range owner")
 check_parameter_header()
 println("parameter header")
}
'
}

fn build_ownership_fixtures(root string, input string, extra_flags []string) []string {
	mut outputs := []string{}
	mut commands := [][]string{}
	for mode in [['-no-parallel'], []string{}] {
		name := if mode.len > 0 { 'program_serial' } else { 'program_parallel' }
		output := os.join_path(root, name + $if windows { '.exe' } $else { '' })
		outputs << output
		args := [...borrowed_range_compiler_args, ...extra_flags, '-cc', 'clang', ...mode, '-o',
			output, input]
		commands << args
	}
	results := parallel.amap(commands, fn (args []string) os.Result {
		return os.exec(args)
	}, workers: 2)
	for i, result in results {
		assert result.exit_code == 0, '${commands[i]}: ${result.output}'
	}
	return outputs
}

fn test_borrowed_array_and_string_range_references() {
	root := os.join_path(os.vtmp_dir(), 'borrowed_range_references_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, '@[has_globals]\nmodule main\n\n' +
		borrowed_array_range_fixture() + '\n' + borrowed_string_range_fixture())!
	for output in build_ownership_fixtures(root, source, []string{}) {
		array_run := os.exec([output, 'arrays'])
		assert array_run.exit_code == 0, '${output}: ${array_run.output}'
		assert array_run.output.trim_space().split_into_lines() == ['range owner', 'parameter header'], '${output}: ${array_run.output}'
		run := os.exec([output])
		assert run.exit_code == 0, '${output}: ${run.output}'
		assert run.output.trim_space().split_into_lines() == ['headers', 'evaluation order'], '${output}: ${run.output}'
		valid := os.exec([output, '1', '3'])
		assert valid.exit_code == 0, '${output}: ${valid.output}'
		assert valid.output.trim_space() == 'bounds', '${output}: ${valid.output}'
		for bounds in [[-1, 2], [0, 5], [3, 2], [5, 5], [0, -1]] {
			start, end := bounds[0], bounds[1]
			invalid := os.exec([output, start.str(), end.str()])
			assert invalid.exit_code != 0, '${output}: ${bounds}: ${invalid.output}'
			assert invalid.output.contains('substr(${start}, ${end}) out of bounds (len=4) s=abcd'), '${output}: ${bounds}: ${invalid.output}'
		}
	}
}

fn test_borrowed_ranges_reject_local_escapes_and_live_loan_mutations() {
	root := os.join_path(os.vtmp_dir(), 'borrowed_range_rejections_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	cases := [
		"fn escaped['a]() &'a []u8 { values := [u8(1), 2]; return &values[1..] }",
		"fn escaped['a](values []u8) &'a []u8 { return &values[1..] }",
		'fn parameter_reference(mut values []u8) &[]u8 { return &values }
fn escaped() &[]u8 { mut values := [u8(1), 2]; return parameter_reference(mut values) }',
		'fn parameter_reference(mut values []u8) &[]u8 { return &values }
fn forwarded(mut values []u8) &[]u8 { return parameter_reference(mut values) }
fn escaped() &[]u8 { mut values := [u8(1), 2]; return forwarded(mut values) }',
		'fn parameter_reference(mut values []u8) &[]u8 { return &values }
struct Holder { mut: values []u8 }
fn escaped() &[]u8 { mut holder := Holder{values: [u8(1), 2]}; return parameter_reference(mut holder.values) }',
		'fn parameter_reference(mut values []u8) &[]u8 { return &values }
fn escaped() &[]u8 { mut values := [u8(1), 2]; reference := parameter_reference(mut values); return reference }',
		'fn parameter_reference(mut values []u8) &[]u8 { return &values }
fn escaped(choose bool) &[]u8 { return if choose { mut local := [u8(1), 2]; parameter_reference(mut local) } else { mut local := [u8(3), 4]; parameter_reference(mut local) } }',
		'fn choose_view(mut values []string, whole bool) &[]string { values_ref := &values; if whole { return &values }; return &(*values_ref)[1..] }
fn escaped() &[]string { mut owner := ["first".to_owned(), "second".to_owned()]; return choose_view(mut owner[..], false) }',
		'fn choose_view(mut values []string, whole bool) &[]string { values_ref := &values; if whole { return &values }; view := &(*values_ref)[1..]; return view }
fn escaped() &[]string { mut owner := ["first".to_owned(), "second".to_owned()]; return choose_view(mut owner[..], false) }',
		'struct Resource implements IClone, Drop { value int }
fn (mut value Resource) drop() {}
fn parameter_reference(mut values []Resource) &[]Resource { return &values }
fn escaped() &[]Resource { mut values := [Resource{1}, Resource{2}]; return parameter_reference(mut values) }',
		"fn escaped['a]() &'a []u8 { values := [u8(1), 2]; view := &values[1..]; return view }",
		"fn escaped['a]() &'a []u8 { values := [u8(1), 2]; return &(values[1..]) }",
		"fn escaped['a](choose bool) &'a []u8 { values := [u8(1), 2]; return if choose { &values[1..] } else { &values[..] } }",
		"struct Resource implements IClone, Drop { value int }
fn (mut value Resource) drop() {}
fn escaped['a]() &'a []Resource { values := [Resource{1}, Resource{2}]; return &values[1..] }",
		"struct Resource implements IClone, Drop { value int }
fn (mut value Resource) drop() {}
fn escaped['a](values []Resource) &'a []Resource { return &values[1..] }",
		'fn escaped[\'a]() &\'a string { value := "ab".repeat(3); return &value[1..] }',
		"fn escaped['a](value string) &'a string { return &value[1..] }",
		'fn escaped(choose bool) &string { return if choose { local := "abcdef".to_owned(); &local[1..] } else { local := "ghijkl".to_owned(); &local[1..] } }',
		'fn escaped(choose bool) &string { return match choose { true { local := "abcdef".to_owned(); &local[1..] } false { local := "ghijkl".to_owned(); &local[1..] } } }',
	]
	escapes := cases.map(BorrowedRangeRejection{
		source:   it + '\nfn main() {}\n'
		expected: 'cannot return a reference to local storage'
	})
	check_borrowed_range_rejections(root, [...escapes, ...borrowed_range_source_loan_rejections()])!
}

const ownership_check_modes = [['-no-parallel'], []string{}]

fn check_ownership_modes(args []string, input string) []os.Result {
	return parallel.amap(ownership_check_modes, fn [args, input] (mode []string) os.Result {
		return os.exec([...args, ...mode, '-check', input])
	}, workers: 2)
}

fn check_borrowed_range_rejections(root string, cases []BorrowedRangeRejection) ! {
	// Custom flags can change import resolution or limit diagnostics.
	if os.getenv('VFLAGS').trim_space() !in ['', '-gc none'] {
		source := os.join_path(root, 'main.v')
		for case in cases {
			os.write_file(source, case.source)!
			for i, compile in check_ownership_modes(borrowed_range_compiler_args, source) {
				mode := ownership_check_modes[i]
				assert compile.exit_code != 0, '${mode}: ${case.source}\n${compile.output}'
				assert compile.output.contains(case.expected), '${mode}: ${case.source}\n${compile.output}'
			}
		}
		return
	}
	// Keep the original fixture declarations isolated in separate modules.
	mut imports := []string{cap: cases.len}
	for i, case in cases {
		name := 'range_case_${i}'
		dir := os.join_path(root, name)
		os.mkdir(dir)!
		os.write_file(os.join_path(dir, '${name}.v'), 'module ${name}\n\n${case.source}')!
		imports << 'import ${name} as _'
	}
	os.write_file(os.join_path(root, 'main.v'), 'module main\n\n${imports.join('\n')}\n\nfn main() {}\n')!
	// A single check must report every fixture's error past the default display limit.
	args := [...borrowed_range_compiler_args, '-message-limit', '100']
	for mode_index, compile in check_ownership_modes(args, root) {
		mode := ownership_check_modes[mode_index]
		assert compile.exit_code != 0, '${mode}: ${compile.output}'
		diagnostics := compile.output.split_into_lines().filter(it.contains('error: '))
		for i, case in cases {
			assert diagnostics.any(it.contains('range_case_${i}.v:')
				&& it.all_after('error: ').contains(case.expected)), '${mode}: ${case.source}\n${compile.output}'
		}
	}
}

fn borrowed_string_range_fixture() string {
	return '__global calls = 0
__global ordered_text = "abcdef"
fn source() &string { assert calls == 0; calls++; return &ordered_text }
fn ordered_start() int { assert calls == 1; calls++; return 1 }
fn ordered_end() int { assert calls == 2; calls++; return 4 }

fn split[\'a](text &\'a string) []&\'a string {
 mut result := []&\'a string{}
 for start in [0, 4] {
  end := if start == 0 { 4 } else { text.len }
  result << &(*text)[start..end]
 }
 return result
}
fn header_view[\'a](text &\'a string, start int, end int) &\'a string {
 return &((*text)[start..end])
}
fn check_headers() {
 text := "abc\\nxyz".to_owned()
 address := unsafe { uint(text.str) }
 {
  parts := split(text)
  first := header_view(text, 0, 4)
  full := header_view(text, 0, text.len)
  last := header_view(text, 4, text.len)
  empty := header_view(text, 2, 2)
  assert disturb_stack(3) == 9
  assert *parts[0] == "abc\\n"
  assert *parts[1] == "xyz"
  assert unsafe { uint(parts[0].str) == address }
  assert unsafe { uint(parts[1].str) == address + 4 }
  assert voidptr(parts[0]) != voidptr(parts[1])
  assert *full == text
  assert unsafe { uint(full.str) == address }
  assert *first == "abc\\n"
  assert *last == "xyz"
  assert empty.len == 0
  assert unsafe { uint(empty.str) == address + 2 }
 }
 assert text == "abc\\nxyz"
 assert unsafe { uint(text.str) == address }
}

fn check_bounds(args []string) {
 start := args[1].int()
 end := args[2].int()
 text := "abcd".to_owned()
 view := &text[start..end]
 assert view.len == end - start
}

fn check_evaluation_order() {
 view := &(*source())[ordered_start()..ordered_end()]
 assert calls == 3
 assert *view == "bcd"
 assert unsafe { view.str == ordered_text.str + 1 }
}

fn main() {
 args := arguments()
 if args.len == 2 && args[1] == "arrays" {
  check_array_ranges()
  return
 }
 if args.len == 1 {
  check_headers()
  println("headers")
  check_evaluation_order()
  println("evaluation order")
 } else {
  check_bounds(args)
  println("bounds")
 }
}
'
}

fn borrowed_range_source_loan_rejections() []BorrowedRangeRejection {
	mut cases := []BorrowedRangeRejection{}
	for mutation, expected in {
		'text = "replacement".to_owned()': 'cannot assign to `text` because `text[1]` is borrowed by `view`'
		'take(text)':                      'cannot move `text` because `text[1]` is borrowed by `view`'
	} {
		fixture := 'fn take(value string) { _ = value.to_owned() }
fn main() {
 mut text := "original".to_owned()
 view := &text[1..]
 ' + mutation + '\n assert *view == "riginal"
}
'
		cases << BorrowedRangeRejection{fixture, expected}
	}
	for argument in ['owner', 'owner[..]'] {
		for mutation in ['drop_owned(owner)', 'owner = ["replacement".to_owned()]'] {
			fixture := 'fn choose_view(mut values []string, whole bool) &[]string {
 if whole { return &values }
 values_ref := &values
 return &(*values_ref)[1..]
}
fn main() {
 mut owner := ["first".to_owned(), "second".to_owned()]
 result := choose_view(mut ' + argument + ', false)
 ' + mutation + '\n assert (*result)[0] == "second"
}
'
			cases << BorrowedRangeRejection{fixture, 'borrowed by `result`'}
		}
	}
	return cases
}

fn test_default_clone_qualifies_imported_fields_and_reads_heap_receivers_once() {
	root := os.join_path(os.vtmp_dir(), 'default_clone_imported_generic_${os.getpid()}')
	os.mkdir_all(os.join_path(root, 'leaf'))!
	os.mkdir_all(os.join_path(root, 'wrapper'))!
	defer { os.rmdir_all(root) or {} }
	os.write_file(os.join_path(root, 'v.mod'), "Module { name: 'default_clone_imported_generic' }")!
	os.write_file(os.join_path(root, 'leaf', 'leaf.v'), 'module leaf

pub struct Box[T] implements IClone, Drop {
pub mut:
	values []T
	clones &int
	drops &int
}

pub fn (value &Box[T]) clone() Box[T] {
	unsafe { *value.clones += 1 }
	return Box[T]{
		values: value.values.clone()
		clones: value.clones
		drops: value.drops
	}
}

pub fn (mut value Box[T]) drop() {
	unsafe {
		*value.drops += 1
		value.values.free()
	}
	value.values = []T{}
}
')!
	os.write_file(os.join_path(root, 'wrapper', 'wrapper.v'), 'module wrapper

import leaf

struct Payload implements IClone {
mut:
	value int
}

pub struct Config implements IClone {
mut:
	inner leaf.Box[Payload]
}

pub struct Holder implements IClone {
mut:
	config Config
}

pub fn new(clones &int, drops &int) Config {
	return Config{
		inner: leaf.Box[Payload]{
			values: [Payload{value: 7}]
			clones: clones
			drops: drops
		}
	}
}

fn Holder.new(config &Config) Holder {
	return Holder{config: config.clone()}
}

pub struct Factory[T] {
	token T
}

pub fn factory[T](token T) Factory[T] {
	return Factory[T]{token: token}
}

pub fn (factory &Factory[T]) build(config &Config) Holder {
	return Holder.new(config)
}

pub fn copy(config &Config) Config {
	return *config
}

pub fn (mut holder Holder) set(value int) {
	holder.config.inner.values[0].value = value
}

pub fn (config &Config) value() int {
	return config.inner.values[0].value
}

pub fn (holder &Holder) value() int {
	return holder.config.value()
}
')!
	source := os.join_path(root, 'main.v')
	os.write_file(source, 'import wrapper

fn main() {
	mut clones := 0
	mut drops := 0
	{
		original := wrapper.new(&clones, &drops)
		factory := wrapper.factory(1)
		{
			mut holder := factory.build(&original)
			assert clones == 1
			assert holder.value() == 7
			holder.set(9)
			assert holder.value() == 9
			assert original.value() == 7
		}
		assert drops == 1
		{
			copied := wrapper.copy(&original)
			assert clones == 2
			assert copied.value() == 7
		}
		assert drops == 2
		assert original.value() == 7
	}
	assert drops == 3
	check_heap_receivers()
}
')!
	os.write_file(os.join_path(root, 'heap_receivers.v'), '@[heap]
struct HeapValue implements IClone, Drop {
mut:
 bytes []u8
 drops &int
}

fn (mut value HeapValue) drop() {
 unsafe {
  *value.drops += 1
  value.bytes.free()
 }
 value.bytes = []u8{}
}

struct PromotedValue implements IClone, Drop {
mut:
 bytes []u8
 drops &int
}

fn (mut value PromotedValue) drop() {
 unsafe {
  *value.drops += 1
  value.bytes.free()
 }
 value.bytes = []u8{}
}

fn (mut value PromotedValue) reference() &PromotedValue {
 return value
}

fn clone_mutable(mut value HeapValue) HeapValue {
 return value.clone()
}

fn check_heap_receivers() {
 mut drops := 0
 {
  value := HeapValue{bytes: [u8(1), 2], drops: &drops}
  mut cloned := value.clone()
  assert cloned.bytes == [u8(1), 2]
  assert unsafe { uint(cloned.bytes.data) != uint(value.bytes.data) }
  cloned.bytes[0] = 3
  assert value.bytes[0] == 1
 }
 assert drops == 2
 {
  mut value := HeapValue{bytes: [u8(4), 5], drops: &drops}
  first := (value).clone()
  assert first.bytes == [u8(4), 5]
  assert unsafe { uint(first.bytes.data) != uint(value.bytes.data) }
  third := clone_mutable(mut value)
  assert third.bytes == [u8(4), 5]
  assert unsafe { uint(third.bytes.data) != uint(value.bytes.data) }
  pointer := &value
  second := pointer.clone()
  assert second.bytes == [u8(4), 5]
  assert unsafe { uint(second.bytes.data) != uint(value.bytes.data) }
 }
 assert drops == 6
 {
  mut value := PromotedValue{bytes: [u8(6), 7], drops: &drops}
  pointer := value.reference()
  assert unsafe { uint(pointer.bytes.data) == uint(value.bytes.data) }
  mut cloned := value.clone()
  assert cloned.bytes == [u8(6), 7]
  assert unsafe { uint(cloned.bytes.data) != uint(value.bytes.data) }
  cloned.bytes[0] = 8
  assert pointer.bytes[0] == 6
 }
 assert drops == 8
}
')!
	for output in build_ownership_fixtures(root, root, ['-d', 'ownership']) {
		run := os.exec([output])
		assert run.exit_code == 0, '${output}: ${run.output}'
	}
}

fn imported_stats_fixture_vexe() string {
	return os.getenv_opt('VTEST_OWNERSHIP_COMPILER') or { @VEXE }
}

fn write_imported_stats_fixture(root string, marker string) {
	write_imported_stats_model(root, 'model', marker)
	os.write_file(os.join_path(root, 'v.mod'), "Module { name: 'imported_stats_return' }") or {
		panic(err)
	}
}

fn write_imported_stats_model(root string, name string, marker string) {
	dir := os.join_path(root, name)
	os.mkdir_all(dir) or { panic(err) }
	os.write_file(os.join_path(dir, '${name}.v'), 'module ${name}

pub struct Stats ${marker} {
pub mut:
 value int
 bytes []u8
}

pub struct Sink[T] {
 stats_ Stats
 token T
}

pub fn new_sink[T](token T) Sink[T] {
 return Sink[T]{stats_: Stats{value: 42, bytes: [u8(2), 3]}, token: token}
}

pub fn (sink &\'a Sink[T]) stats[\'a]() &\'a Stats {
 return &sink.stats_
}
') or { panic(err) }
}

const imported_stats_named_cast_fixture = 'struct Box[T] { value T }
fn main() {
 owner := Box[int]{value: 42}
 copied := Box[int](owner)
 assert copied.value == 42
}
'

const named_generic_cast_check = imported_stats_named_cast_fixture.replace_once('fn main()', 'fn check_named_generic_type_cast()')

const alias_call_returns_fixture = 'import time

type Span = i64

fn (span Span) seconds() f64 { return f64(span) }
fn new_span() Span { return Span(3) }
fn optional_span() ?Span { return Span(5) }
fn result_span() !Span { return Span(7) }

fn total[T](value T) f64 {
 _ = value
 span := new_span()
 copied := span
 optional := optional_span() or { Span(0) }
 result := result_span() or { Span(0) }
 elapsed := time.since(time.now())
 assert elapsed.seconds() >= 0
 return span.seconds() + copied.seconds() + optional.seconds() + result.seconds()
}

fn check_generic_alias_call_returns() {
 assert total(1) == 18
 assert total(true) == 18
}
'

struct GenericFixtureBuild {
	commands [][]string
	results  []os.Result
	outputs  []string
}

fn build_generic_fixture(compiler string, input string, ownership []string) GenericFixtureBuild {
	dir := if os.is_dir(input) { input } else { os.dir(input) }
	mut commands := [][]string{}
	mut outputs := []string{}
	for mode in ownership_check_modes {
		flags := ['-no-memory-limit', '-nocache', '-gc', 'none', ...ownership, ...mode]
		output := os.join_path(dir, 'program_${mode.len}')
		outputs << output
		commands << [compiler, ...flags, '-check', input]
		commands << [compiler, ...flags, '-cc', 'clang', '-o', output, input]
	}
	results := parallel.amap(commands, fn (args []string) os.Result {
		return os.exec(args)
	}, workers: 4)
	return GenericFixtureBuild{
		commands: commands
		results:  results
		outputs:  outputs
	}
}

fn (build GenericFixtureBuild) run(args ...string) {
	for i, result in build.results {
		assert result.exit_code == 0, '${build.commands[i]}: ${result.output}'
	}
	for output in build.outputs {
		run := os.exec([output, ...args])
		assert run.exit_code == 0, '${output} ${args}: ${run.output}'
	}
}

const regular_generic_source = alias_call_returns_fixture + '\n' + named_generic_cast_check + "
fn main() {
	match arguments()[1] {
		'alias' { check_generic_alias_call_returns() }
		'cast' { check_named_generic_type_cast() }
		else { panic('unknown generic fixture') }
	}
}
"

const regular_generic_dir = os.join_path(os.vtmp_dir(), 'regular_generic_returns_${os.getpid()}')

const regular_generic_build = sync.new_once_lock[GenericFixtureBuild]()

fn build_regular_generic_fixture() GenericFixtureBuild {
	os.mkdir_all(regular_generic_dir) or { panic(err) }
	source := os.join_path(regular_generic_dir, 'main.v')
	os.write_file(source, regular_generic_source) or { panic(err) }
	return build_generic_fixture(@VEXE, source, []string{})
}

fn testsuite_end() {
	os.rmdir_all(regular_generic_dir) or {}
}

fn test_generic_call_returns_keep_borrowed_and_nominal_types() {
	mut regular := regular_generic_build
	regular.get_or_init(build_regular_generic_fixture).run('alias')

	dir := os.join_path(os.vtmp_dir(), 'generic_call_returns_${os.getpid()}')
	defer { os.rmdir_all(dir) or {} }
	write_imported_stats_fixture(dir, 'implements IClone')
	os.write_file(os.join_path(dir, 'main.v'), 'import model

struct Stats {
 unrelated bool
}

fn clone_stats[T](sink &model.Sink[T]) model.Stats {
 return sink.stats().clone()
}

fn main() {
 _ = Stats{}
 owner := model.new_sink(7)
 mut copied := clone_stats(&owner)
 assert copied.value == 42
 assert copied.bytes == [u8(2), 3]
 assert unsafe { copied.bytes.data != owner.stats().bytes.data }
 copied.bytes[0] = 9
 assert owner.stats().bytes[0] == 2
 assert copied.bytes[0] == 9
 check_named_generic_type_cast()
 check_generic_alias_call_returns()
}

' + named_generic_cast_check)!
	os.write_file(os.join_path(dir, 'alias_returns.v'), alias_call_returns_fixture)!
	build_generic_fixture(imported_stats_fixture_vexe(), dir, ['-ownership']).run()
}

fn test_imported_generic_borrowed_return_rejects_missing_method_and_clone() {
	root := os.join_path(os.vtmp_dir(), 'imported_stats_rejections_${os.getpid()}')
	defer { os.rmdir_all(root) or {} }
	write_imported_stats_fixture(root, '')
	write_imported_stats_model(root, 'marked_model', 'implements IClone')
	compiler := imported_stats_fixture_vexe()
	os.write_file(os.join_path(root, 'main.v'), 'import model
struct Stats implements IClone { value int }
fn invalid[T](sink &model.Sink[T]) int {
 copied := sink.stats().clone()
 return copied.value
}
fn main() { _ = Stats{}; owner := model.new_sink(7); _ = invalid(&owner); check_missing_method() }
')!
	os.write_file(os.join_path(root, 'missing_method.v'), 'import marked_model
fn invalid_missing_method[T](sink &marked_model.Sink[T]) int { return sink.stats().missing_method() }
fn check_missing_method() { owner := marked_model.new_sink(7); _ = invalid_missing_method(&owner) }
')!
	args := [compiler, '-no-memory-limit', '-nocache', '-gc', 'none', '-ownership']
	for i, check in check_ownership_modes(args, root) {
		mode := ownership_check_modes[i]
		assert check.exit_code != 0, '${mode}: ${check.output}'
		diagnostics := check.output.split_into_lines().filter(it.contains('error: unknown method or field:'))
		assert diagnostics.any(it.contains('main.v:') && it.contains('.clone`')), '${mode}: ${check.output}'
		assert diagnostics.any(it.contains('missing_method.v:') && it.contains('.missing_method`')), '${mode}: ${check.output}'
	}
}

fn test_named_generic_type_cast_retains_cast_behavior() {
	if regular := regular_generic_build.get() {
		regular.run('cast')
		return
	}
	// When selected alone, the cast needs neither the alias fixture nor its time import.
	root := os.join_path(os.vtmp_dir(), 'named_generic_cast_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, imported_stats_named_cast_fixture)!
	build_generic_fixture(@VEXE, source, []string{}).run()
}

struct BorrowedViewCase {
	name           string
	source         string
	expected_error string
}

struct BorrowedViewChecks {
	accepted_files []string
	accepted       []os.Result
	rejected       []os.Result
}

const borrowed_view_checks = sync.new_lazy_lock[BorrowedViewChecks](fn () BorrowedViewChecks {
	mut cases := borrowed_field_cases()
	cases << unwrapped_view_cases()
	valid := cases.filter(it.expected_error == '')
	accepted := spawn check_borrowed_view_project('accepted', valid)
	rejected := check_borrowed_view_project('rejected', cases.filter(it.expected_error != ''))
	return BorrowedViewChecks{
		accepted_files: valid.map(it.name + '.v:')
		accepted:       accepted.wait()
		rejected:       rejected
	}
})

fn check_borrowed_view_project(group string, cases []BorrowedViewCase) []os.Result {
	root := os.join_path(os.vtmp_dir(), 'borrowed_views_${group}_${os.getpid()}')
	defer { os.rmdir_all(root) or {} }
	mut imports := []string{}
	mut calls := []string{}
	for fixture in cases {
		name := fixture.name
		dir := os.join_path(root, name)
		os.mkdir_all(dir) or { panic(err) }
		source := fixture.source.replace_once('fn main()', 'pub fn exercise()')
		os.write_file(os.join_path(dir, '${name}.v'), 'module ${name}\n\n${source}') or { panic(err) }
		imports << 'import ${name}'
		calls << '\t${name}.exercise()'
	}
	os.write_file(os.join_path(root, 'main.v'), '${imports.join('\n')}\n\nfn main() {\n${calls.join('\n')}\n}\n') or { panic(err) }
	return check_ownership_modes(borrowed_range_compiler_args, root)
}

fn check_borrowed_views(cases []BorrowedViewCase) ! {
	// Custom flags can change import resolution or limit diagnostics.
	if os.getenv('VFLAGS').trim_space() !in ['', '-gc none'] {
		check_borrowed_views_separately(cases)!
		return
	}
	mut checks := borrowed_view_checks
	results := checks.get()
	for fixture in cases {
		filename := '${fixture.name}.v:'
		if fixture.expected_error == '' {
			for i, result in results.accepted {
				// Retry alone only if another fixture prevented this one from being checked.
				if result.exit_code != 0 && !result.output.contains(filename)
					&& results.accepted_files.any(result.output.contains(it)) {
					check_borrowed_views_separately([fixture])!
					break
				}
				assert result.exit_code == 0, '${ownership_check_modes[i]}: ${result.output}'
			}
			continue
		}
		for i, result in results.rejected {
			mode := ownership_check_modes[i]
			assert result.exit_code != 0, '${mode}: ${fixture.source}'
			diagnostics := result.output.split_into_lines().filter(it.contains(filename))
			assert diagnostics.any(it.contains('error: ') && it.contains(fixture.expected_error)), '${mode}: ${fixture.source}\n${result.output}'
		}
	}
}

fn check_borrowed_views_separately(cases []BorrowedViewCase) ! {
	root := os.join_path(os.vtmp_dir(), 'borrowed_views_single_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	mut commands := [][]string{}
	for i, fixture in cases {
		dir := os.join_path(root, 'case_${i}')
		os.mkdir(dir)!
		source := os.join_path(dir, 'main.v')
		os.write_file(source, fixture.source)!
		for mode in ownership_check_modes {
			args := [...borrowed_range_compiler_args, ...mode, '-check', source]
			commands << args
		}
	}
	results := parallel.amap(commands, fn (args []string) os.Result {
		return os.exec(args)
	}, workers: 4)
	for i, result in results {
		fixture := cases[i / ownership_check_modes.len]
		if fixture.expected_error == '' {
			assert result.exit_code == 0, '${commands[i]}: ${result.output}'
		} else {
			assert result.exit_code != 0, '${commands[i]}: ${fixture.source}'
			assert result.output.contains(fixture.expected_error), '${commands[i]}: ${result.output}'
		}
	}
}

fn borrowed_field_cases() []BorrowedViewCase {
	buffer_code := "
struct Buffer {
mut:
 bytes []u8
 reads int
}

fn (buffer &'a Buffer) as_slice['a]() &'a []u8 {
 return &buffer.bytes
}

fn (mut buffer Buffer) clear() {
 buffer.bytes.clear()
}

fn (buffer &'a Buffer) forwarded['a]() &'a []u8 {
 return buffer.as_slice()
}

struct BufferRef['a] {
 buffer &'a Buffer
}

fn (reference BufferRef['a]) as_slice['a]() &'a []u8 {
 return reference.buffer.as_slice()
}
"
	return [
		BorrowedViewCase{
			name:           'field_escape'
			source:         buffer_code + "
fn escaped['a]() &'a []u8 {
 buffer := Buffer{bytes: [u8(1)]}
 return buffer.forwarded()
}

fn main() { println(escaped().len) }
"
			expected_error: 'cannot return a reference to local storage `buffer`'
		},
		BorrowedViewCase{
			name:           'field_mutation'
			source:         buffer_code + '
fn main() {
 mut buffer := Buffer{bytes: [u8(1)]}
 view := buffer.as_slice()
 buffer.clear()
 assert view.len == 1
}
'
			expected_error: 'borrowed as immutable'
		},
		BorrowedViewCase{
			name:   'field_scope'
			source: buffer_code + '
fn main() {
 mut buffer := Buffer{bytes: [u8(1)]}
 {
  view := buffer.forwarded()
  reference := BufferRef{buffer: &buffer}
  assert reference.as_slice().len == 1
  buffer.reads++
  assert view.len == 1
 }
 buffer.clear()
}
'
		},
	]
}

fn unwrapped_view_cases() []BorrowedViewCase {
	view_code := "
struct View['a] {
 bytes &'a []u8
}

fn view['a](bytes &'a []u8) ?View['a] {
 if bytes.len == 0 { return none }
 return View{bytes: bytes}
}
"
	return [
		BorrowedViewCase{
			name:           'option_mutation'
			source:         view_code + '
fn main() {
 mut bytes := [u8(1)]
 text := view(&bytes) or { panic("missing view") }
 bytes[0] = 2
 assert text.bytes.len == 1
}
'
			expected_error: '`bytes` is borrowed by `text.bytes`'
		},
		BorrowedViewCase{
			name:   'option_scope'
			source: view_code + '
fn main() {
 mut bytes := [u8(1)]
 {
  text := view(&bytes) or { panic("missing view") }
  assert text.bytes.len == 1
 }
 bytes[0] = 2
}
'
		},
	]
}

fn test_borrowed_field_returns_keep_their_source_live() {
	check_borrowed_views(borrowed_field_cases())!
}

fn test_unwrapped_views_keep_their_input_borrowed() {
	check_borrowed_views(unwrapped_view_cases())!
}
