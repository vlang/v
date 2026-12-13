import os
import v.cmdexec
import v.tempname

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

fn test_uncloneable_borrowed_projection_copies_are_rejected() {
	shared := os.getenv('V3_TEST_UNIT_SHARED_V3_OWNERSHIP')
	v3_src := os.join_path(os.dir(@FILE), '../v.v')
	compiler := if os.is_file(shared) && os.is_executable(shared)
		&& os.real_path(os.getenv('V3_TEST_UNIT_V3_SRC')) == os.real_path(v3_src) {
		os.real_path(shared)
	} else {
		@VEXE
	}

	root := os.join_path(os.vtmp_dir(), 'v3_borrowed_projection_error_${tempname.unique_token()}')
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
	for mode in ['-no-parallel', ''] {
		out := cmdexec.run_in_merged_with_env(compiler, ['-nocache', '-ownership', '-d', 'ownership',
			'-nocolor', ...(os.split_args(mode) or { panic(err) }), 'run', source], '', {
			'VFLAGS':               ''
			'VTOOLS_CACHE_VERBOSE': ''
		})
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
	v3_src := os.join_path(os.dir(@FILE), '../v.v')
	compiler := if os.is_file(shared) && os.is_executable(shared)
		&& os.real_path(os.getenv('V3_TEST_UNIT_V3_SRC')) == os.real_path(v3_src) {
		os.real_path(shared)
	} else {
		@VEXE
	}
	root := os.join_path(os.vtmp_dir(), 'v3_borrowed_projection_${tempname.unique_token()}')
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
	for mode in ['-no-parallel', ''] {
		name := if mode == '' { 'program_parallel' } else { 'program_serial' }
		output := os.join_path(root, name + $if windows { '.exe' } $else { '' })
		compile := compile_borrowed_projection_fixture(compiler, mode, root, output)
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
	for mode in ['-no-parallel', ''] {
		out := os.execute('${os.quoted_path(@VEXE)} -no-retry-compilation -no-memory-limit -nocache -ownership -gc none -cc clang -d trace_free ${mode} run ${os.quoted_path(source)}')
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
		for mode in [['-no-parallel'], []string{}] {
			out := os.exec([...string_range_move_args, ...mode, '-check', source])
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
	for mode in [['-no-parallel'], []string{}] {
		out := os.exec([...string_range_move_args, ...mode, '-check', root])
		assert out.exit_code != 0, '${mode}: ${out.output}'
		diagnostics := out.output.split_into_lines().filter(it.contains('error: ${string_range_move_error}'))
		for i, creation in creations {
			assert diagnostics.any(it.contains('range_case_${i}.v:')), '${creation} ${mode}: ${out.output}'
		}
	}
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
			for mode in ['-no-parallel', ''] {
				result := run_owned_string_storage(source, mode, '-check')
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
	for mode in ['-no-parallel', ''] {
		result := run_owned_string_storage(root, mode, '-check', '-nocolor')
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
	for mode in ['-no-parallel', ''] {
		result := run_owned_string_storage(source, mode, 'run')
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
