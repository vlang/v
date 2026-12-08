import os

struct CheckerDiagnostic {
	file       string
	first_line int
	last_line  int
	column     int
	messages   []string
	any_of     []string
}

struct ReportedCheckerDiagnostic {
	line   int
	column int
	text   string
}

struct CheckerDiagnosticBatch {
	root string
mut:
	entries  []string
	expected []CheckerDiagnostic
}

fn (mut batch CheckerDiagnosticBatch) add(name string, source string, entry string) ! {
	os.write_file(os.join_path(batch.root, name), source)!
	if entry != '' {
		batch.entries << entry
	}
}

fn (batch &CheckerDiagnosticBatch) write_entrypoint() ! {
	os.write_file(os.join_path(batch.root, 'main.v'), 'fn main() {\n' +
		batch.entries.map('\t${it}()').join('\n') + '\n}\n')!
}

fn (mut batch CheckerDiagnosticBatch) expect_line(name string, line int, messages ...string) {
	batch.expected << CheckerDiagnostic{
		file:       name
		first_line: line
		last_line:  line
		messages:   messages
	}
}

fn (batch &CheckerDiagnosticBatch) check_output(output string) {
	mut diagnostics := map[string][]ReportedCheckerDiagnostic{}
	for raw_line in output.split_into_lines() {
		line := raw_line.replace(': cgen error: ', ': error: ')
		location, _ := line.split_once(': error: ') or { continue }
		parts := location.split(':')
		if parts.len < 3 {
			continue
		}
		file := parts[parts.len - 3].replace('\\', '/').all_after_last('/')
		diagnostics[file] << ReportedCheckerDiagnostic{
			line:   parts[parts.len - 2].int()
			column: parts.last().int()
			text:   line
		}
	}
	for expectation in batch.expected {
		lines := diagnostics[expectation.file]
		assert lines.any(matches_checker_diagnostic(it, expectation)), 'missing ${expectation}\n${output}'
	}
}

fn matches_checker_diagnostic(line ReportedCheckerDiagnostic, expected CheckerDiagnostic) bool {
	return (expected.first_line == 0
		|| line.line >= expected.first_line && line.line <= expected.last_line)
		&& (expected.column == 0 || line.column == expected.column)
		&& expected.messages.all(line.text.contains(it))
		&& (expected.any_of.len == 0 || expected.any_of.any(line.text.contains(it)))
}

fn run_checker_fixture(args []string) os.Result {
	mut command := [@VEXE]
	$if linux {
		if os.getenv('GITHUB_JOB') == 'sanitize-memory-clang' {
			// The Ubuntu shard uses glibc for these compiler probes.
			command << ['-d', 'glibc']
		}
	}
	command << args
	return os.exec(command)
}

fn test_checker_diagnostics_for_independent_fixtures() ! {
	root := os.join_path(os.vtmp_dir(), 'checker_diagnostic_batch_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	mut batch := CheckerDiagnosticBatch{ root: root }
	add_alias_rejection(mut batch)!
	add_int128_overflow_rejections(mut batch)!
	add_enum_member_rejections(mut batch)!
	add_arity_rejections(mut batch)!
	add_forwarded_storage_rejections(mut batch)!
	add_tuple_rejection(mut batch)!
	add_veb_method_rejections(mut batch)!
	add_escaped_c_field_rejections(mut batch)!
	add_mut_interface_rejections(mut batch)!
	add_pointer_return_rejections(mut batch)!
	add_translated_assert_rejections(mut batch)!
	add_iife_rejections(mut batch)!
	batch.write_entrypoint()!
	module_path := [root, '@vlib', '@vmodules'].join(os.path_delimiter)
	// Match every error to the source that triggered it, including separate errors with the same text.
	result := run_checker_fixture(['-b', 'c', '-path', module_path, '-message-limit', '1000',
		'-no-retry-compilation', '-nocache', '-cc', 'clang', '-check', root])
	assert result.exit_code == 1, result.output
	batch.check_output(result.output)
	forwarded := result.output.split_into_lines().filter(it.contains('forwarded_pointer_errors.v:')
		&& it.contains(': error: '))
	assert forwarded.len == 4, result.output
}

fn test_c_output_reports_checker_diagnostics() ! {
	root := os.join_path(os.vtmp_dir(), 'c_output_diagnostics_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	mut batch := CheckerDiagnosticBatch{ root: root }
	add_inherited_return_rejection(mut batch)!
	add_recursive_interface_rejections(mut batch)!
	add_parallel_immutable_assignment(mut batch)!
	$if !windows {
		batch.add('windows_system_info.c.v', 'fn probe_windows_system_info() {\n\tx := C.SYSTEM_INFO{}\n\tdump(x)\n}\n',
			'probe_windows_system_info')!
		batch.expect_line('windows_system_info.c.v', 2, 'unknown type `C.SYSTEM_INFO`')
	}
	batch.write_entrypoint()!
	result := run_checker_fixture(['-no-retry-compilation', '-o', os.join_path(root, 'main.c'),
		root])
	assert result.exit_code != 0, result.output
	assert !result.output.contains('C compilation error'), result.output
	assert !result.output.contains('builder error'), result.output
	batch.check_output(result.output)
}

fn add_parallel_immutable_assignment(mut batch CheckerDiagnosticBatch) ! {
	$if macos || linux {
		source := $embed_file('../../gen/fastc/testdata/parallel_immutable_assignment.vv').to_string()
			.replace_once('fn main()', 'fn check_parallel_immutable_assignment()')
		batch.add('parallel_assignment.v', source, 'check_parallel_immutable_assignment')!
		batch.expect_line('parallel_assignment.v', 4, 'third', 'immutable')
	}
}

fn add_inherited_return_rejection(mut batch CheckerDiagnosticBatch) ! {
	source := "module main

type Value = int | string

fn rows() bool { return false }

interface Base {
mut:
    rows() ![][]Value
}
interface Child { Base }
interface Leaf { Child }

struct Backend {}
fn (mut backend Backend) rows() ![][]Value {
    return [[Value(42), Value('row')]]
}

struct Holder {
mut:
    conn Leaf
}

fn (mut holder Holder) forward() ![][]bool {
    return holder.conn.rows()
}
fn check_inherited_return_mismatch() {
    mut holder := Holder{conn: Backend{}}
    _ := holder.forward() or { panic(err) }
}
"
	batch.add('inherited_interface_return.v', source, 'check_inherited_return_mismatch')!
	batch.expect_line('inherited_interface_return.v', 0,
		'cannot use `![][]Value` as type `![][]bool` in return argument')
}

fn add_recursive_interface_rejections(mut batch CheckerDiagnosticBatch) ! {
	source := "interface Incomplete {
	clone() Incomplete
	tag() string
}

struct Complete {}

fn (c Complete) clone() Incomplete {
	return Complete{}
}

fn (c Complete) tag() string {
	return 'complete'
}

struct Partial {}

fn (p Partial) clone() Incomplete {
	return Complete{}
}

interface Cloner {
	clone() Cloner
}

interface OtherCloner {
	clone() OtherCloner
}

struct Leaf {}

fn (l Leaf) clone() Cloner {
	return Leaf{}
}

fn check_recursive_interface_conversions() {
	println(Incomplete(Partial{}))
	c := Cloner(Leaf{})
	println(OtherCloner(c))
	println(Cloner('abc'))
}
"
	batch.add('recursive_interfaces.v', source, 'check_recursive_interface_conversions')!
	// A recursive match must check the remaining methods and preserve each interface's type.
	batch.expect_line('recursive_interfaces.v', 0, '`Partial`', "doesn't implement method `tag`")
	batch.expect_line('recursive_interfaces.v', 0, '`Cloner`', '`OtherCloner`')
	batch.expect_line('recursive_interfaces.v', 0, '`string`',
		'incorrectly implements method `clone` of interface `Cloner`')
}

fn add_alias_rejection(mut batch CheckerDiagnosticBatch) ! {
	source := 'type Mapper = fn ([]int) []int
type MapperOrInt = Mapper | int
fn helper(values []int) []int { return values.clone() }
fn passthrough(values []int) []int { return values }
fn gate() !bool { return error("closed") }
fn nested_and(values []int, helper MapperOrInt) []int {
	if helper is Mapper && (gate() or { return helper(values) }) {}
	return values.clone()
}
fn nested_or(values []int, helper MapperOrInt) []int {
	if helper !is Mapper || (gate() or { return helper(values) }) {}
	return values.clone()
}
fn check_alias_return() {
	and_original := [1, 2]
	mut and_alias := nested_and(and_original, MapperOrInt(Mapper(passthrough)))
	and_alias[0] = 9
	or_original := [1, 2]
	mut or_alias := nested_or(or_original, MapperOrInt(Mapper(passthrough)))
	or_alias[0] = 9
}
'

	batch.add('alias_return.v', source, 'check_alias_return')!
	for assignment in ['and_alias[0] = 9', 'or_alias[0] = 9'] {
		offset := source.index(assignment) or { panic('missing assignment in the fixture') }
		batch.expect_line('alias_return.v', source[..offset].count('\n') + 1, 'immutable')
	}
}

fn add_int128_overflow_rejections(mut batch CheckerDiagnosticBatch) ! {
	binary := '0b1' + '0'.repeat(128)
	cases := {
		'0x100000000000000000000000000000000':     'u128'
		// 2^128 - 1 used to be accepted as -1.
		'0xffffffffffffffffffffffffffffffff':      'i128'
		'340282366920938463463374607431768211456': 'u128'
		binary:                                    'u128'
		'0x200000000000000000000000000000000':     'u128'
	}
	mut lines := ['fn check_wide_overflow() {']
	for literal, target in cases {
		value := 'value_${lines.len}'
		lines << ['\t${value} := ${target}(${literal})', '\tprintln(${value})']
	}
	lines << '}'

	batch.add('overflow.v', lines.join('\n') + '\n', 'check_wide_overflow')!
	for literal, target in cases {
		batch.expect_line('overflow.v', 0, 'value `${literal}` overflows `${target}`')
	}
}

fn add_enum_member_rejections(mut batch CheckerDiagnosticBatch) ! {
	mut lines := [
		'enum Choice { none @none }',
		'enum Kind { none = 2 @none = 4 }',
		'enum PlainKind { left struct }',
	]
	mut expected := map[int]string{}
	for source, message in {
		'fn implicit_values(value Choice) int { match value { .@none { return 1 } } }':                           'missing return'
		'fn shorthand(value Kind) int { match value { .@none { return 4 } } }':                                   'missing return'
		'fn qualified(value Kind) int { match value { Kind.@none { return 4 } } }':                               'missing return'
		'fn check_enum_members() { println(shorthand(.none)); println(qualified(.none)); _ := PlainKind.@left }': 'only escape keyword enum members'
	} {
		lines << source
		expected[lines.len] = message
	}
	batch.add('enum_members.v', lines.join('\n') + '\n', 'check_enum_members')!
	for line, message in expected {
		batch.expect_line('enum_members.v', line, message)
	}
}

fn add_arity_rejections(mut batch CheckerDiagnosticBatch) ! {
	mut lines := ['type MaybeInt = ?int', 'type NestedMaybeInt = MaybeInt']
	mut expected := map[int]string{}
	mut calls := []string{}
	for i, parameter in ['MaybeInt', 'NestedMaybeInt'] {
		counter_type := '${parameter}Counter'
		lines << '
struct ${counter_type} {
mut:
  hits int
}
fn (mut counter ${counter_type}) touch(value ${parameter}) { _ = value; counter.hits++ }
fn call_alias_${i}() {
  mut counter := ${counter_type}{}
  \$for method in ${counter_type}.methods {'.split_into_lines()
		expected[lines.len + 1] = 'expected 1 arguments to method ${counter_type}.touch, but got 0'
		lines << '    counter.\$method()
  }
  assert counter.hits == 1
}'.split_into_lines()
		calls << '  call_alias_${i}()'
	}

	lines << ['struct App {}', 'fn (app App) zero() int { return 1 }']
	for i, condition in ['', 'if method.name == "zero"', 'if app.\$method() == 1',
		'if app.\$(method.name)() == 1'] {
		call := 'app.\$method(1)'
		body := if condition == '' { call } else { '${condition} { ${call} }' }
		lines << ['fn invalid_call_${i}() {', '  app := App{}', '  \$for method in App.methods {']
		expected[lines.len + 1] = 'expected 0 arguments to method App.zero, but got 1'
		lines << ['    ${body}', '  }', '}']
	}
	lines << 'struct BranchApp {}
fn (app BranchApp) zero() int { return 1 }
fn (app BranchApp) one(value int) int { return value }
fn check_always_selected() {
  app := BranchApp{}
  enabled := false
  \$for method in BranchApp.methods {
    if method.name == "zero" || enabled {'.split_into_lines()
	expected[lines.len + 1] = 'expected 0 arguments to method BranchApp.zero, but got 1'
	lines << ['      app.\$method(1)', '    }', '  }', '}']

	lines << 'struct Counter { value int }
struct PointerApp {}
fn (app PointerApp) change(mut pointer &Counter) {}'.split_into_lines()
	for i, argument in ['mut value', 'pointer'] {
		lines << 'fn invalid_pointer_${i}(app PointerApp, enabled bool) {
  mut value := Counter{}
  mut pointer := &value
  \$for method in PointerApp.methods {
    if method.name == "change" && enabled {'.split_into_lines()
		expected[lines.len + 1] = 'method `change` parameter `pointer` is `mut'
		lines << ['      app.\$method(${argument})', '    }', '  }', '}']
	}
	lines << 'fn check_arity() {'
	lines << calls
	lines << '  check_always_selected()
  invalid_pointer_0(PointerApp{}, true)
  invalid_pointer_1(PointerApp{}, true)
}'.split_into_lines()
	batch.add('arity.v', lines.join('\n') + '\n', 'check_arity')!
	for line, message in expected {
		batch.expect_line('arity.v', line, message)
	}
}

fn add_tuple_rejection(mut batch CheckerDiagnosticBatch) ! {
	batch.add('tuple.v', 'fn check_tuple() { a, b := match true { true { none, 1 } else { none, 2 } }; _ = a; _ = b }\n', 'check_tuple')!
	batch.expect_line('tuple.v', 1, 'cannot assign a `none` value to a variable')
}

fn add_veb_method_rejections(mut batch CheckerDiagnosticBatch) ! {
	// Implicit context depends on the qualified veb.Result type. Supply that API
	// locally so these checker cases do not load the server and its dependencies.
	veb_dir := os.join_path(batch.root, 'veb')
	os.mkdir(veb_dir)!
	os.write_file(os.join_path(veb_dir, 'result.v'), 'module veb

@[noinit]
pub struct Result {}

pub fn no_result() Result {
	return Result{}
}
')!
	batch.add('veb_method.v', 'import veb
struct Context {}
struct VebApp {}
fn (app VebApp) index() veb.Result { return veb.no_result() }
fn missing_mut(app VebApp) {
  mut ctx := Context{}
  \$for method in VebApp.methods {
    \$if method.name == "index" {
      app.\$method(ctx)
    }
  }
}
fn wrong_type(app VebApp) {
  mut number := 1
  \$for method in VebApp.methods {
    \$if method.name == "index" {
      app.\$method(mut number)
    }
  }
}
fn check_veb_arguments() {
  missing_mut(VebApp{})
  wrong_type(VebApp{})
}
', 'check_veb_arguments')!

	batch.expect_line('veb_method.v', 9, 'method `index` parameter `ctx` is `mut')
	batch.expect_line('veb_method.v', 17, 'cannot use `int`', 'in argument 1 to `VebApp.index`')
}

fn add_escaped_c_field_rejections(mut batch CheckerDiagnosticBatch) ! {
	batch.add('native_init.c.v', '#include "@VEXEROOT/vlib/v/tests/testdata/c_escaped_fields.h"
@[typedef]
struct C.EscapedFieldRecord {
pub mut:
	type u32
}
struct VPart {
mut:
	type string
}
struct NativeWrapper {
	VPart
	C.EscapedFieldRecord
}
fn invalid_native_init() { _ := NativeWrapper{ @type: "text" } }
', '')!
	batch.add('plain_access.v', 'struct S { type int }
fn invalid_plain_access() { s := S{type: 1}; _ := s.@type }
', '')!
	batch.add('promoted_init.v', 'struct C.Record { type u32 }
struct PlainPart { type string }
struct PromotedWrapper {
	PlainPart
	C.Record
}
fn invalid_promoted_init() { _ := PromotedWrapper{ @type: "text" } }
', '')!

	batch.add('c_fields.v', 'fn check_c_fields() { invalid_native_init(); invalid_plain_access(); invalid_promoted_init() }\n',
		'check_c_fields')!
	batch.expect_line('native_init.c.v', 0, 'expected `u32`, not `string`')
	batch.expect_line('plain_access.v', 0, 'no field named `@type`')
	batch.expect_line('promoted_init.v', 0, 'expected `u32`, not `string`')
}

fn add_mut_interface_rejections(mut batch CheckerDiagnosticBatch) ! {
	mut lines := 'interface Storage { label string }
struct Cell { label string }
fn replace(mut cell &Cell) { cell = &Cell{ label: "replacement" } }
fn check_interface_slots() {'.split_into_lines()
	mut call_lines := []int{}
	for pattern in ['Cell', '&Cell'] {
		lines << ['\t{', '\t\tmut item := Storage(&Cell{ label: "original" })']
		call_lines << lines.len + 1
		lines << ['\t\tif mut item is ${pattern} { replace(mut item) }', '\t}']
	}
	lines << '}'

	batch.add('interface_slots.v', lines.join('\n') + '\n', 'check_interface_slots')!
	for line in call_lines {
		batch.expect_line('interface_slots.v', line, 'cannot use', 'argument 1 to `replace`')
	}
}

fn wrapped_pointer_return_cases() ([]string, map[int]string) {
	mut lines := 'struct Item {}
interface WrappedNamed { name() string }
struct WrappedRecord {}
fn (_ &WrappedRecord) name() string { return "record" }'.split_into_lines()
	cases := [
		[
			'(flag bool) Item { return if flag { &Item{} } else { &Item{} } }',
			'(flag bool) Item { return match flag { true { &Item{} } else { &Item{} } } }',
		],
		[
			'(flag bool) ?Item { return match flag { true { &Item{} } else { none } } }',
			"(flag bool) !Item { return if flag { &Item{} } else { error('missing') } }",
			"(flag bool) !Item { return match flag { true { &Item{} } else { error('missing') } } }",
		],
		[
			'(item WrappedNamed) WrappedRecord { if item is &WrappedRecord { return item } return WrappedRecord{} }',
			'(item WrappedNamed) WrappedRecord { return if item is &WrappedRecord { item } else { WrappedRecord{} } }',
		],
	]
	mut expected := map[int]string{}
	for group, functions in cases {
		message := if group == 1 { '&Item' } else { 'non reference type' }
		for i, body in functions {
			lines << 'fn invalid_${group}_${i}${body}'
			expected[lines.len] = message
		}
	}
	return lines, expected
}

fn append_pointer_return_functions(mut lines []string, functions []string) []int {
	mut first_lines := []int{cap: functions.len}
	for i, function in functions {
		first_lines << lines.len + 1
		lines << function.replace_once('fn value(', 'fn value_${i}(').split_into_lines()
	}
	return first_lines
}

fn pointer_return_fixtures() ([]string, [][]string) {
	preamble := 'interface Named { name() string }
struct Record { label string }
fn (r &Record) name() string { return r.label }
struct Holder { item Named }'.split_into_lines()
	mut functions := [][]string{len: 3}
	for body in [
		'Record { if item is PATTERN { return VALUE }; return Record{} }',
		'Record { return if item is PATTERN { VALUE } else { Record{} } }',
		'?Record { if item is PATTERN { return VALUE }; return none }',
		"!Record { if item is PATTERN { return VALUE }; return error('missing') }",
		'?Record { return if item is PATTERN { VALUE } else { none } }',
		"!Record { return if item is PATTERN { VALUE } else { error('missing') } }",
		'Record { if item is PATTERN { return match flag { true { VALUE } else { Record{} } } }; return Record{} }',
		'?Record { if item is PATTERN { return match flag { true { VALUE } else { none } } }; return none }',
		"!Record { if item is PATTERN { return match flag { true { VALUE } else { error('missing') } } }; return error('missing') }",
		'Record { assert item is PATTERN; return VALUE }',
		'Record { for flag { assert item is PATTERN; return VALUE }; return Record{} }',
		'Record { for _ in [flag] { assert item is PATTERN; return VALUE }; return Record{} }',
		'Record { select { else { assert item is PATTERN; return VALUE } }; return Record{} }',
		'Record { if item !is PATTERN { return Record{} }; return VALUE }',
		'Record { if item !is PATTERN { return Record{} } else { return VALUE } }',
		'Record { for item is PATTERN { return VALUE }; return Record{} }',
		'Record { if item is PATTERN && flag { return VALUE }; return Record{} }',
		'Record { is_record := item is PATTERN; if is_record { return VALUE }; return Record{} }',
		'Record { if item !is PATTERN || !flag { return Record{} }; return VALUE }',
		'Record { if item is PATTERN { if flag { return VALUE } }; return Record{} }',
		'Record { if item is PATTERN { reader := fn [item] () Record { return VALUE }; return reader() }; return Record{} }',
		'Record { assert item is PATTERN; reader := fn [item] () Record { return VALUE }; return reader() }',
		'Record { is_record := item is PATTERN; if is_record { reader := fn [item] () Record { return VALUE }; return reader() }; return Record{} }',
		'Record { if item !is PATTERN { return Record{} }; reader := fn [item] () Record { return VALUE }; return reader() }',
		'Record { if item is PATTERN { reader := fn [item] () Record { nested := fn [item] () Record { return VALUE }; return nested() }; return reader() }; return Record{} }',
	] {
		for mode in 0 .. 3 {
			pattern := if mode == 2 { 'Record' } else { '&Record' }
			value := if mode == 1 { '*item' } else { 'item' }
			functions[mode] << 'fn value(item Named, flag bool) ${body.replace('PATTERN', pattern).replace('VALUE', value)}'
		}
	}
	for receiver in ['holder.item', 'items[0]'] {
		capture := receiver.all_before('.').all_before('[')
		for tail in [
			'if ${receiver} is PATTERN { return VALUE }; return Record{}',
			'if ${receiver} is PATTERN { reader := fn [${capture}] () Record { return VALUE }; return reader() }; return Record{}',
		] {
			for mode in 0 .. 3 {
				pattern := if mode == 2 { 'Record' } else { '&Record' }
				value := if mode == 1 { '*${receiver}' } else { receiver }
				functions[mode] << 'fn value(item Named) Record { holder := Holder{item}\nitems := [item]\n${tail.replace('PATTERN', pattern).replace('VALUE', value)} }'
			}
		}
	}
	return preamble, functions
}

fn test_explicit_pointer_patterns_accept_dereferenced_value_returns() ! {
	root := os.join_path(os.vtmp_dir(), 'checker_accepted_pointer_returns_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	path := os.join_path(root, 'pointer_returns.v')
	preamble, functions := pointer_return_fixtures()
	// Explicit dereferences and implicit value patterns must both compile.
	mut valid := functions[1].clone()
	valid << functions[2]
	mut accepted_lines := preamble.clone()
	append_pointer_return_functions(mut accepted_lines, valid)
	accepted_lines << 'fn main() {}'
	os.write_file(path, accepted_lines.join('\n') + '\n')!
	accepted := run_checker_fixture(['-message-limit', '1000', '-check', path])
	assert accepted.exit_code == 0, accepted.output
}

fn add_pointer_return_rejections(mut batch CheckerDiagnosticBatch) ! {
	preamble, functions := pointer_return_fixtures()
	mut rejected_lines, wrapped_errors := wrapped_pointer_return_cases()
	rejected_lines << preamble
	mut first_lines := append_pointer_return_functions(mut rejected_lines, functions[0])
	first_lines << rejected_lines.len + 1
	rejected_lines << 'fn check_pointer_returns() { _ = invalid_0_0(true); _ = invalid_0_1(true) }'
	batch.add('pointer_returns.v', rejected_lines.join('\n') + '\n', 'check_pointer_returns')!
	for line, message in wrapped_errors {
		batch.expect_line('pointer_returns.v', line, message)
	}
	for i in 0 .. functions[0].len {
		batch.expected << CheckerDiagnostic{
			file:       'pointer_returns.v'
			first_line: first_lines[i]
			last_line:  first_lines[i + 1] - 1
			messages:   ['&Record']
			any_of:     ['non reference type', 'return type mismatch', 'cannot use']
		}
	}
}

fn add_translated_assert_rejections(mut batch CheckerDiagnosticBatch) ! {
	plain_header := 'module main
enum Flag { zero one }
fn callback() {}
'
	translated_header := '@[translated]
module main
struct TranslatedAssertRecord { value int }
fn translated_marker() {}
fn optional_number() ?int { return 1 }
fn optional_flag() ?bool { return true }
'
	ordinary_cases := ['assert 1', 'assert 0.5', 'assert Flag.one', 'value := 1; assert &value',
		'assert callback']
	translated_cases := ['assert "text"', 'assert [1]', 'assert [1]!', 'assert {"key": 1}',
		'assert TranslatedAssertRecord{value: 1}', 'assert optional_number()', 'assert optional_flag()']
	mut calls := []string{}
	mut conditions := map[string]string{}
	mut message_location := ''
	// Keep both source modes in the same module so translation stays scoped to its file.
	for translated in [false, true] {
		mode := if translated { 'translated' } else { 'plain' }
		filename := '${mode}.v'
		header := if translated { translated_header } else { plain_header }
		cases := if translated { translated_cases } else { ordinary_cases }
		mut functions := []string{}
		first_line := header.count('\n') + 1
		for i, body in cases {
			name := '${mode}_case_${i}'
			functions << 'fn ${name}() { translated_marker(); ${body} }'
			calls << '${name}()'
			conditions['${filename}:${first_line + i}:'] = body
		}
		if translated {
			message_location = '${filename}:${first_line + functions.len}:'
			functions << 'fn invalid_assert_message() { assert 1, 42 }'
			calls << 'invalid_assert_message()'
		}
		batch.add(filename, header + functions.join('\n') + '\n', '')!
	}

	batch.add('translated_dispatch.v', 'module main\nfn check_translated_asserts() { ${calls.join('; ')} }\n',
		'check_translated_asserts')!
	for location, _ in conditions {
		fields := location.split(':')
		batch.expect_line(fields[0], fields[1].int(), 'assert can be used only with `bool` expressions')
	}
	fields := message_location.split(':')
	batch.expect_line(fields[0], fields[1].int(), 'assert allows only a single string')
}

fn test_translated_assert_rules_preserve_invalid_condition_checks() ! {
	root := os.join_path(os.vtmp_dir(), 'checker_serial_translated_asserts_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	mut batch := CheckerDiagnosticBatch{ root: root }
	add_translated_assert_rejections(mut batch)!
	os.write_file(os.join_path(root, 'main.v'), 'module main\nfn main() { check_translated_asserts() }\n')!
	result := run_checker_fixture(['-no-retry-compilation', '-no-parallel', '-check', root])
	assert result.exit_code != 0, result.output
	batch.check_output(result.output)
}

fn add_iife_rejections(mut batch CheckerDiagnosticBatch) ! {
	os.mkdir_all(os.join_path(batch.root, 'nums'))!
	os.write_file(os.join_path(batch.root, 'nums', 'nums.v'), 'module nums\npub struct Number {\npub:\n width f64\n}\n')!
	mut lines := ['module main', 'import nums']
	mut expected := map[int]string{}
	for value_type, value in {
		'bool':   'false'
		'string': "'12'"
	} {
		app_type := '${value_type.capitalize()}App'
		lines << [
			'struct ${app_type} { checked ${value_type} }',
			'fn check_${value_type}() {',
			'mut app := &${app_type}{checked: ${value}}',
			'_ = ((fn [mut app] () f64 {',
		]
		expected[lines.len + 1] = value_type
		lines << ['return nums.Number{width: app.checked}.width', '}))()', '}']
	}
	lines << 'fn check_iife_fields() { check_bool(); check_string() }'

	batch.add('iife.v', lines.join('\n') + '\n', 'check_iife_fields')!
	for line, value_type in expected {
		batch.expected << CheckerDiagnostic{
			file:       'iife.v'
			first_line: line
			last_line:  line
			column:     20
			messages:   ['cannot assign to field `width`: expected `f64`, not `${value_type}`']
		}
	}
}

fn test_parenthesized_iife_checks_field_values_in_its_body() ! {
	root := os.join_path(os.vtmp_dir(), 'checker_iife_codegen_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	os.write_file(os.join_path(root, 'v.mod'), "Module { name: 'iife' }\n")!
	mut batch := CheckerDiagnosticBatch{ root: root }
	add_iife_rejections(mut batch)!
	os.write_file(os.join_path(root, 'main.v'), 'module main\nfn main() { check_iife_fields() }\n')!
	module_path := [root, '@vlib', '@vmodules'].join(os.path_delimiter)
	mut args := ['-b', 'c', '-path', module_path]
	$if linux {
		if os.getenv('GITHUB_JOB') == 'sanitize-memory-clang' {
			// This diagnostic does not depend on the GC runtime.
			args << ['-gc', 'none']
		}
	}
	result := run_checker_fixture([...args, '-o', os.join_path(root, 'invalid'), root])
	assert result.exit_code != 0, result.output
	batch.check_output(result.output)
}

const forwarded_pointer_error_prelude = 'module main

struct ForwardedContext {
mut:
	value int
}

struct ForwardedApp {}

fn (_ ForwardedApp) index(mut ctx &ForwardedContext) {
	ctx.value++
}

'

struct ForwardedPointerErrorCase {
	name   string
	source string
}

fn add_forwarded_storage_rejections(mut batch CheckerDiagnosticBatch) ! {
	cases := [
		ForwardedPointerErrorCase{
			name:   'direct'
			source: 'fn OUTER[A](app A, mut ctx ForwardedContext) {
	INNER[A](app, mut ctx)
}

fn ENTRY() {
	mut ctx := ForwardedContext{}
	OUTER(ForwardedApp{}, mut ctx)
}
'
		},
		ForwardedPointerErrorCase{
			name:   'deep'
			source: 'fn middle[A](apps A, mut ctx ForwardedContext) {
	INNER(apps[0], mut ctx)
}

fn OUTER[A](app A, mut ctx ForwardedContext) {
	middle[[]A]([app], mut ctx)
}

fn ENTRY() {
	mut ctx := ForwardedContext{}
	OUTER(ForwardedApp{}, mut ctx)
}
'
		},
		ForwardedPointerErrorCase{
			name:   'recursive'
			source: 'fn OUTER[A](app A, mut ctx ForwardedContext, depth int) {
	if depth > 0 {
		OUTER[A](app, mut ctx, depth - 1)
	} else {
		INNER[A](app, mut ctx)
	}
}

fn ENTRY() {
	mut ctx := ForwardedContext{}
	OUTER(ForwardedApp{}, mut ctx, 3)
}
'
		},
		ForwardedPointerErrorCase{
			name:   'generic_method'
			source: 'struct ForwardingApp {}

fn (_ ForwardingApp) index(mut ctx &ForwardedContext) {
	ctx.value++
}

fn (app ForwardingApp) forward[X](mut ctx ForwardedContext) {
	INNER[ForwardingApp](app, mut ctx)
}

fn OUTER[A](app A, mut ctx ForwardedContext) {
	app.forward[int](mut ctx)
}

struct HealthyApp {}

fn (_ HealthyApp) forward[X](mut ctx ForwardedContext) {
	ctx.value++
}

fn ENTRY() {
	mut ctx := ForwardedContext{}
	OUTER(HealthyApp{}, mut ctx)
	OUTER(ForwardingApp{}, mut ctx)
}
'
		},
	]
	mut lines := forwarded_pointer_error_prelude.split_into_lines()
	mut calls := []string{}
	mut expected_lines := []int{}
	for case in cases {
		// Give each case a separate generic instantiation and diagnostic location.
		inner := 'inner_${case.name}'
		entry := 'check_${case.name}'
		lines << [
			'fn ${inner}[A](app A, mut user_context ForwardedContext) {',
			'\t\$for method in A.methods {',
			"\t\t\$if method.name == 'index' {",
		]
		expected_lines << lines.len + 1
		lines << ['\t\t\tapp.\$method(mut user_context)', '\t\t}', '\t}', '}']
		lines << case.source.replace_each(['INNER', inner, 'OUTER', 'outer_${case.name}', 'ENTRY',
			entry]).split_into_lines()
		calls << '\t${entry}()'
	}
	lines << 'fn check_forwarded_storage() {'
	lines << calls
	lines << '}'

	batch.add('forwarded_pointer_errors.v', lines.join('\n') + '\n', 'check_forwarded_storage')!
	for line in expected_lines {
		batch.expect_line('forwarded_pointer_errors.v', line,
			'method `index` parameter `ctx` is `mut ctx &ForwardedContext`',
			'pass `mut` of a `&ForwardedContext` variable')
	}
}
