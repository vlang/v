// vtest ownership
import arrays.parallel
import os
import v.cmdexec
import v.tempname

const autofree_interpolation_temporary_source = r"import time

struct Word {
	count int
}

fn (word Word) str() string {
	return 'c'.repeat(word.count)
}

struct View {
	text string
}

fn (view View) str() string {
	return view.text
}

fn cols(n int) string {
	return 'c'.repeat(n)
}

fn identity(text string) string {
	return text
}

fn copied(text string) string {
	return text.clone()
}

fn literal() string {
	return 'literal'
}

// Keep result cleanup separate from the temporary parts under test.
fn direct(n int) {
	eprintln('BEGIN direct')
	value := 'x ${cols(n)} y'
	eprintln('END direct')
	assert value == 'x ccc y'
	unsafe { value.free() }
}

fn two_parts(n int) {
	eprintln('BEGIN two_parts')
	value := 'x ${cols(n)}'
	eprintln('END two_parts')
	assert value == 'x ccc'
	unsafe { value.free() }
}

fn parenthesized(n int) {
	eprintln('BEGIN parenthesized')
	value := 'x ${(cols(n))} y'
	eprintln('END parenthesized')
	assert value == 'x ccc y'
	unsafe { value.free() }
}

fn converted(n int) {
	word := Word{n}
	eprintln('BEGIN converted')
	value := 'x ${word} y'
	eprintln('END converted')
	assert value == 'x ccc y'
	unsafe { value.free() }
}

fn duration(n int) {
	d := time.Duration(n)
	eprintln('BEGIN duration')
	value := 'x ${d} y'
	eprintln('END duration')
	assert value == 'x 3ns y'
	unsafe { value.free() }
}

fn cloned(text string) {
	eprintln('BEGIN cloned')
	value := 'x ${text.clone()} y'
	eprintln('END cloned')
	assert value == 'x cc y'
	assert text == 'cc'
	unsafe { value.free() }
}

fn borrowed(text string) {
	view := View{text}
	eprintln('BEGIN borrowed')
	a := 'x ${text} y'
	eprintln('END borrowed')
	// Autofree clones returned by-value parameters and receiver fields.
	eprintln('BEGIN returned_param')
	b := 'x ${identity(text)} y'
	eprintln('END returned_param')
	eprintln('BEGIN returned_field')
	c := 'x ${view} y'
	eprintln('END returned_field')
	assert a == 'x cc y'
	assert b == a
	assert c == a
	assert text == 'cc'
	unsafe {
		a.free()
		b.free()
		c.free()
	}
}

fn callback(copied fn (string) string, text string) {
	eprintln('BEGIN callback')
	value := 'x ${copied(text)} y'
	eprintln('END callback')
	assert value == 'x cc y'
	assert text == 'cc'
	unsafe { value.free() }
}

fn nonallocating(n int) {
	eprintln('BEGIN nonallocating')
	a := 'x ${n} y'
	b := 'x ${n:04} y'
	c := 'x ${literal()} y'
	eprintln('END nonallocating')
	assert a == 'x 3 y'
	assert b == 'x 0003 y'
	assert c == 'x literal y'
	unsafe {
		a.free()
		b.free()
		c.free()
	}
}

fn marked(label string, n int) string {
	eprintln(label)
	return cols(n)
}

struct Name {
	schema string
	entity string
}

fn (n Name) str() string {
	return '${n.schema}.${n.entity}'
}

fn describe(name Name) string {
	return 'table ${name}'
}

fn interpolated_param(n int) {
	eprintln('BEGIN interpolated_param')
	value := describe(Name{
		schema: 'x'.repeat(n)
		entity: 'y'.repeat(n)
	})
	eprintln('END interpolated_param')
	assert value == 'table x.y'
	unsafe { value.free() }
}

fn ordered() {
	eprintln('BEGIN ordered')
	value := 'x ${marked('LEFT', 1)} ${marked('RIGHT', 2)} y'
	eprintln('END ordered')
	assert value == 'x c cc y'
	unsafe { value.free() }
}

fn main() {
	direct(3)
	two_parts(3)
	parenthesized(3)
	converted(3)
	duration(3)
	text := cols(2)
	cloned(text)
	borrowed(text)
	callback(identity, text)
	assert text == 'cc'
	nonallocating(3)
	ordered()
	interpolated_param(1)
	unsafe { text.free() }
}
"

fn run_interpolation_commands(commands [][]string) []os.Result {
	return parallel.amap(commands, fn (args []string) os.Result {
		return os.exec(args)
	}, workers: 2)
}

fn test_autofree_releases_owned_interpolation_parts_after_joining() {
	root := os.join_path(os.vtmp_dir(), 'autofree_interpolation_temporary_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_interpolation_temporary_source)!
	mut extra_args := []string{}
	if os.getenv('VTEST_AUTOFREE_ASAN') == '1' {
		extra_args << ['-cc', 'clang', '-cflags', '-fsanitize=address -g']
	}
	mut commands := [][]string{}
	for mode in [['-no-parallel'], []string{}] {
		output := os.join_path(root, if mode.len > 0 { 'serial' } else { 'parallel' })
		commands << [@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', ...mode, ...extra_args, '-o', output, 'run', source]
	}
	for i, out in run_interpolation_commands(commands) {
		mode := commands[i]
		assert out.exit_code == 0, '${mode}: ${out.output}'
		for region, expected in {
			'direct':         1
			'two_parts':      1
			'parenthesized':  1
			'converted':      1
			'duration':       1
			'cloned':         1
			'borrowed':       0
			'returned_param': 1
			'returned_field': 1
			'callback':       0
			'nonallocating':      0
			'ordered':            2
			'interpolated_param': 3
		} {
			assert out.output.contains('BEGIN ${region}\n'), out.output
			assert out.output.contains('END ${region}\n'), out.output
			trace := out.output.all_after('BEGIN ${region}\n').all_before('END ${region}\n')
			assert trace.count('free ptr:') == expected, '${mode} ${region}: ${out.output}'
			if region == 'ordered' {
				assert trace.starts_with('LEFT\nRIGHT\n'), '${mode}: ${out.output}'
			}
		}
	}
}

fn test_interpolation_part_cleanup_respects_manualfree_and_default_mode() {
	root := os.join_path(os.vtmp_dir(), 'interpolation_temporary_opt_out_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	body := r"fn cols(n int) string {
	return 'c'.repeat(n)
}

fn main() {
	n := 3
	value := 'x ${cols(n)} y'
	assert value == 'x ccc y'
}
"
	mut commands := [][]string{}
	mut outputs := []string{}
	for manual in [false, true] {
		name := if manual { 'manual' } else { 'default' }
		source := os.join_path(root, '${name}.v')
		output := os.join_path(root, '${name}.c')
		outputs << output
		program := if manual { body.replace('fn main()', '@[manualfree]\nfn main()') } else { body }
		os.write_file(source, program)!
		flags := if manual { ['-autofree'] } else { []string{} }
		commands << [@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-gc', 'none',
			...flags, '-o', output, source]
	}
	for i, compiled in run_interpolation_commands(commands) {
		assert compiled.exit_code == 0, '${commands[i]}: ${compiled.output}'
		output := outputs[i]
		generated := os.read_file(output)!
		mut main_lines := []string{}
		mut in_main := false
		for line in generated.split_into_lines() {
			// The C `main` can contain the body of V's `main` instead of calling `main__main`.
			if (line.contains('main__main(') || line.starts_with('int main('))
				&& line.trim_space().ends_with('{') {
				in_main = true
			}
			if in_main {
				main_lines << line
				if line == '}' {
					break
				}
			}
		}
		assert main_lines.len > 0, generated
		main_body := main_lines.join('\n')
		assert !main_body.contains('v_free(__j'), main_body
	}
}

fn test_autofree_releases_map_defaults_and_loop_copies() {
	root := os.join_path(os.vtmp_dir(), 'autofree_temporary_owners_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.c.v')
	os.cp(os.join_path(@VMODROOT, 'vlib/v/compiler_tests/testdata/autofree_temporary_owners.vv'),
		source)!
	for mode in [['-no-parallel'], []string{}] {
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'track_heap', ...mode, '-o', os.join_path(root, 'program'), 'run',
			source])
		assert out.exit_code == 0, '${mode}: ${out.output}'
		assert out.output.trim_space() == 'ok', out.output
	}
}

const capture_root = os.dir(os.dir(os.dir(os.dir(@FILE))))
const capture_tmp = os.join_path(os.vtmp_dir(), 'ownership_capture_${tempname.unique_token()}')

fn testsuite_begin() {
	os.mkdir_all(capture_tmp) or { panic(err) }
}

fn testsuite_end() {
	os.rmdir_all(capture_tmp) or {}
}

fn check_capture(name string, code string, mode string) []os.Result {
	source := os.join_path(capture_tmp, '${name}.v')
	os.write_file(source, code) or { panic(err) }
	return run_capture(source, mode)
}

fn run_capture(source string, mode string, flags ...string) []os.Result {
	shared := os.getenv('V3_TEST_UNIT_SHARED_V3_OWNERSHIP')
	v_src := os.join_path(os.dir(@FILE), '../v.v')
	compiler := if os.is_file(shared) && os.is_executable(shared)
		&& os.real_path(os.getenv('V3_TEST_UNIT_V3_SRC')) == os.real_path(v_src) {
		os.real_path(shared)
	} else {
		@VEXE
	}
	vlib := os.join_path(capture_root, 'vlib')
	mut commands := [][]string{}
	for serial in [true, false] {
		mut args := ['-nocache', mode, '-d', 'ownership', '-path', '${vlib}|@vlib|@vmodules']
		if serial {
			args << '-no-parallel'
		}
		output := os.join_path(capture_tmp, '${os.file_name(source)}_${serial}')
		args << [...flags, '-o', output, 'run', source]
		commands << args
	}
	return parallel.amap(commands, fn [compiler] (args []string) os.Result {
		return cmdexec.run_in_merged_with_env(compiler, args, '', {
			'VFLAGS':               ''
			'VTOOLS_CACHE_VERBOSE': ''
		})
	}, workers: 2)
}

fn nested_array_lambda_capture(name string) string {
	return 'fn ${name}() {
 first := [["one".to_owned()], ["two".to_owned()]]
 assert invoke(|| first[0][0] + first[1][0]) == "onetwo"
 second := [["three".to_owned()], ["four".to_owned()]]
 assert invoke(|| second[0][0] + second[1][0]) == "threefour"
}'
}

fn test_autofree_nested_array_lambda_capture_can_be_regenerated_for_assertions() {
	code := 'fn invoke(callback fn () string) string { return callback() }\n' +
		nested_array_lambda_capture('main')
	for result in check_capture('nested_array_lambda', code, '-autofree') {
		assert result.exit_code == 0, result.output
	}
}

fn test_aggregate_capture_checks_the_whole_source_before_transferring_it() {
	declarations := r'
fn take_map(entries map[string][]string) { assert entries.len == 2 }
fn take_items(items []string) { assert items.len == 1 }
fn invoke(callback fn () string) string { return callback() }
'
	mut accepted := declarations
	mut calls := []string{}
	mut rejections := []CaptureRejection{}
	for lambda in [false, true] {
		capture := if lambda {
			'assert invoke(|| entries["one"][0]) == "one"'
		} else {
			'callback := fn [entries] () string { return entries["one"][0] }
assert callback() == "one"'
		}
		for kind, before in ['', 'take_map(entries)', 'take_items(entries["one"])',
			'borrowed := &entries', ''] {
			after := match kind {
				3 { 'assert borrowed.len == 2' }
				4 { 'assert entries.len == 2' }
				else { '' }
			}
			body := 'entries := {"one": ["one".to_owned()], "two": ["two".to_owned()]}
${before}
${capture}
${after}'
			if kind == 0 {
				name := if lambda { 'check_lambda_capture' } else { 'check_literal_capture' }
				accepted += '\nfn ${name}() {\n${body}\n}\n'
				calls << '\t${name}()'
				continue
			}
			expected := if kind == 3 {
				'cannot move `entries` because it is borrowed by `borrowed`'
			} else {
				'use of moved value: `entries'
			}
			rejections << CaptureRejection{'source_${lambda}_${kind}', body, expected}
		}
	}
	accepted += '\n' + nested_array_lambda_capture('check_nested_array_lambda_capture') + '\n'
	calls << '\tcheck_nested_array_lambda_capture()'
	accepted += '\nfn main() {\n${calls.join('\n')}\n}\n'
	for result in check_capture('aggregate_capture', accepted, '-ownership') {
		assert result.exit_code == 0, result.output
	}
	rejections << capture_descendant_rejections()
	check_capture_rejections(declarations + '
struct Bundle { values []string }
fn invoke_int(callback fn () int) int { return callback() }
', rejections)!
}

fn test_captured_aggregate_descendants_are_released_once() {
	code := r'@[has_globals]
module main
import builtin.closure

__global next_id = 0
__global dropped = map[int]bool{}

struct Resource implements IClone, Drop {
 id int
}

fn fresh() Resource {
 next_id++
 return Resource{next_id}
}

fn (resource &Resource) clone() Resource { return fresh() }

fn (mut resource Resource) drop() {
 assert !dropped[resource.id], "resource dropped twice"
 dropped[resource.id] = true
}

fn invoke(callback fn ()) { callback() }

fn literal_capture() {
 entries := {"one": [fresh()], "two": [fresh()]}
 callback := fn [entries] () {
  assert !dropped[entries["one"][0].id]
  assert !dropped[entries["two"][0].id]
 }
 callback()
}

fn lambda_capture() {
 entries := {"one": [fresh()], "two": [fresh()]}
 invoke(|| {
  assert !dropped[entries["one"][0].id]
  assert !dropped[entries["two"][0].id]
 })
}

fn main() {
 mut lifetime := closure.new_lifetime()
 lifetime.frame(fn () { literal_capture(); lambda_capture() }) or { panic(err) }
 lifetime.dispose() or { panic(err) }
 assert next_id >= 4
 assert dropped.len == next_id
 println("ok")
}
'
	for result in check_capture('drop_descendants', code, '-ownership') {
		assert result.exit_code == 0, result.output
		assert result.output.trim_space().ends_with('ok'), result.output
	}
}

struct CaptureRejection {
	name     string
	body     string
	expected string
}

fn capture_descendant_rejections() []CaptureRejection {
	mut cases := []CaptureRejection{}
	for lambda in [false, true] {
		for map_root in [false, true] {
			initial := if map_root {
				'{"one": ["one".to_owned()]}'
			} else {
				'Bundle{["one".to_owned()]}'
			}
			member := if map_root { 'entries["one"]' } else { 'entries.values' }
			capture := if lambda {
				'assert invoke_int(|| ${member}.len) == 1'
			} else {
				// Explicitly capture without reading the moved child inside the body.
				'callback := fn [entries] () {}\ncallback()'
			}
			body := 'entries := ${initial}\ntake_items(${member})\n${capture}'
			cases << CaptureRejection{'last_descendant_${lambda}_${map_root}', body, 'use of moved value: `entries'}
		}
		capture := if lambda {
			'assert invoke_int(|| entries.values.len) == 1'
		} else {
			'callback := fn [entries] () {}\ncallback()'
		}
		for borrowed in [false, true] {
			before := if borrowed {
				'borrowed := &entries.values'
			} else {
				capture.replace('callback', 'first')
			}
			after := if borrowed { 'assert borrowed.len == 1' } else { '' }
			body := 'entries := Bundle{["one".to_owned()]}\n${before}\n${capture}\n${after}'
			expected := if borrowed {
				'is borrowed by `borrowed`'
			} else {
				'use of moved value: `entries'
			}
			cases << CaptureRejection{'overlap_${lambda}_${borrowed}', body, expected}
		}
	}
	return cases
}

fn check_capture_rejections(declarations string, cases []CaptureRejection) ! {
	batch := os.join_path(capture_tmp, 'rejections')
	os.mkdir(batch)!
	mut calls := []string{cap: cases.len}
	for case in cases {
		os.write_file(os.join_path(batch, '${case.name}.v'), 'module main\n\nfn ${case.name}() {\n${case.body}\n}\n')!
		calls << '\t${case.name}()'
	}
	os.write_file(os.join_path(batch, 'main.v'), 'module main\n\n${declarations}\nfn main() {\n${calls.join('\n')}\n}\n')!
	for result in run_capture(batch, '-ownership', '-nocolor') {
		assert result.exit_code != 0, result.output
		diagnostics := result.output.split_into_lines().filter(it.contains(': error: '))
		assert diagnostics.len == cases.len, result.output
		for case in cases {
			assert diagnostics.any(it.all_before(': error: ').contains('${case.name}.v:')
				&& it.all_after(': error: ').contains(case.expected)), '${case.name}: ${result.output}'
		}
	}
}

fn test_nested_local_shadowing_remains_an_error() {
	for result in check_capture('local_shadow', r'fn main() {
 value := "outer"
 { value := "inner"; assert value == "inner" }
 assert value == "outer"
}', '-ownership') {
		assert result.exit_code != 0, result.output
		assert result.output.contains('redefinition of `value`'), result.output
	}
}
