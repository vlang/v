module parser

import os
import time
import v.flat
import v.pref

fn translated_sizeof_compiler(compares_c_output bool) []string {
	mut args := [@VEXE]
	no_gc_job := $if linux {
		os.getenv('GITHUB_JOB') in ['sanitize-address-clang-without-gc', 'sanitize-memory-clang']
	} $else {
		false
	}
	// vtest-self removes VFLAGS before running tests. Keep the nested Ubuntu musl
	// compiler and GC settings consistent with the outer test invocation.
	if os.getenv('V_CI_UBUNTU_MUSL') != '' {
		args << ['-cc', 'musl-gcc', '-gc', 'none', '-d', 'use_bundled_libgc']
	} else if no_gc_job {
		args << ['-gc', 'none']
		if compares_c_output {
			args << ['-cc', @CCOMPILER]
		}
	}
	if no_gc_job || compares_c_output {
		$if linux && glibc ? {
			args << '-glibc'
		} $else $if linux && musl ? {
			args << '-musl'
		}
	}
	return args
}

fn test_translated_expressions_and_file_scope() {
	root := os.join_path(os.vtmp_dir(), 'translated_expressions_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	mut p := Parser.new(pref.new_preferences())
	source := 'const translated_regs = [3, 12, 13]!
fn main() {
 value := true
 if if value { true } else { false } { println(13 - - -5) }
 regs := [3, 12, 13]!
 _ = sizeof(translated_regs) / sizeof(translated_regs[0])
 i := 0
 if !value {
  for i = 0; i < sizeof(regs) / sizeof(regs[0]); i++ { println(regs[i]) }
 } else { println(0) }
 mut values := [1, 2]
 ptr := &values[0]
 dst := &values[1]
 ch := *ptr++
 *dst++ = ch
 *dst++ += ch
 result := i++
  + 2
 _ = result
}
'
	translated := os.join_path(root, 'translated.v')
	os.write_file(translated, '@[translated]\nmodule main\n' + source)!
	p.parse_file(translated)
	assert p.diagnostics.len == 0, p.diagnostics.str()
	ordinary := os.join_path(root, 'ordinary.v')
	os.write_file(ordinary, 'module main\nfn main() {\nif if true {}\nprintln(13 - - -5)\n}\n')!
	p.parse_file(ordinary)
	assert p.diagnostics.any(it.message.contains('did you write `if` twice'))
	assert p.diagnostics.any(it.message == 'invalid expression: unexpected token `-`')
}

fn test_translated_sizeof_constant_in_later_file() {
	root := os.join_path(os.vtmp_dir(), 'translated_sizeof_later_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	os.write_file(os.join_path(root, 'a.v'), '@[translated]
module main
fn main() {
 assert sizeof(later_regs) == sizeof([3]int)
 assert sizeof(LaterRegs) == sizeof([3]int)
 assert sizeof(LocalRegs) == sizeof([3]int)
 assert sizeof(my_type) == sizeof(int)
}

type my_type = int
const LocalRegs = [3, 12, 13]!
')!
	os.write_file(os.join_path(root, 'z.v'), '@[translated]
module main
const later_regs = [3, 12, 13]!
const LaterRegs = [3, 12, 13]!
')!
	// Cross the dispatch threshold so the first pass also exercises worker batches.
	for name in ['padding_a.v', 'padding_b.v'] {
		os.write_file(os.join_path(root, name), 'module main\n//' + ' '.repeat(70000) + '\n')!
	}
	for flags in ['', '-no-parallel'] {
		result := os.exec([@VEXE, ...(os.split_args(flags) or { panic(err) }), '-check', root])
		assert result.exit_code == 0, result.output
	}
}

fn test_translated_sizeof_cross_output_matches_selected_declarations() {
	root := os.join_path(os.vtmp_dir(), 'translated_sizeof_cross_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	path := os.join_path(root, 'main.v')
	os.write_file(path, '@[translated]
module main
fn main() {
 assert sizeof(ConstOnLinux) == expected_const_linux
 assert sizeof(ConstOnOther) == expected_const_other
 assert sizeof(GlobalOnLinux) == expected_global_linux
 assert sizeof(GlobalOnOther) == expected_global_other
}
$if linux {
 const ConstOnLinux = [2]u64{}
 type ConstOnOther = u8
 __global GlobalOnLinux = [3]u64{}
 type GlobalOnOther = u16
 const expected_const_linux = 16
 const expected_const_other = 1
 const expected_global_linux = 24
 const expected_global_other = 2
} $else {
 type ConstOnLinux = u8
 const ConstOnOther = [2]u64{}
 type GlobalOnLinux = u16
 __global GlobalOnOther = [3]u64{}
 const expected_const_linux = 1
 const expected_const_other = 16
 const expected_global_linux = 2
 const expected_global_other = 24
}
')!
	for target in ['macos', 'linux'] {
		mut prefs := pref.new_preferences()
		prefs.output_cross_c = true
		prefs.target = pref.target_from(target, pref.host_arch())!
		mut p := Parser.new(prefs)
		a := p.parse_file(path)
		assert p.diagnostics.len == 0, p.diagnostics.str()
		// Portable output keeps target guards for directives and statements, but
		// top-level declarations still select one branch before C generation.
		assert !a.nodes.any(it.kind == .comptime_if)
		sizes := a.nodes.filter(it.kind == .sizeof_expr)
		assert sizes.len == 4
		for i, name in ['ConstOnLinux', 'ConstOnOther', 'GlobalOnLinux', 'GlobalOnOther'] {
			is_value := (target == 'linux') == (i % 2 == 0)
			assert sizes[i].children_count == if is_value { 1 } else { 0 }
			if is_value {
				assert a.nodes[int(a.child(&sizes[i], 0))].value == name
				assert !a.nodes.any(it.kind == .type_decl && it.value == name)
			} else {
				assert sizes[i].value_text() == name
				assert a.nodes.any(it.kind == .type_decl && it.value == name)
			}
		}
		out := os.join_path(root, '${target}.c')
		result := os.exec([@VEXE, '-enable-globals', '-gc', 'none', '-cross', '-os', '${target}',
			'-o', '${out}', path])
		assert result.exit_code == 0, result.output
		c_code := os.read_file(out)!
		selected := if target == 'linux' { 'Linux' } else { 'Other' }
		inactive := if target == 'linux' { 'Other' } else { 'Linux' }
		assert c_code.contains('sizeof(main__ConstOn${selected})')
		assert c_code.contains('(sizeof(GlobalOn${selected})')
		assert !c_code.contains('sizeof(main__ConstOn${inactive})')
		assert !c_code.contains('(sizeof(GlobalOn${inactive})')
		assert c_code.contains('sizeof(u8)')
		assert c_code.contains('sizeof(u16)')
	}
	result := os.exec([@VEXE, '-enable-globals', '-gc', 'none', '-os', 'cross', 'run', path])
	assert result.exit_code == 0, result.output
}

fn write_translated_sizeof_location_case(root string, declared_in_sibling bool) ! {
	name := if declared_in_sibling { 'sibling' } else { 'same' }
	suffix := name.capitalize()
	use_file := os.join_path(root, 'a_location_${name}.v')
	declaration_file := if declared_in_sibling {
		os.join_path(root, 'z_location_${name}.v')
	} else {
		use_file
	}
	header := '@[translated]\nmodule main\n'
	source := header + 'fn check_location_${name}() {
 assert sizeof(FileValue${suffix}) == sizeof([2]u64)
 assert sizeof(FileType${suffix}) == sizeof(u8)
 assert sizeof(FunctionValue${suffix}) == sizeof([3]u16)
 assert sizeof(LineValue${suffix}) == sizeof([3]u32)
 assert sizeof(FollowingValue${suffix}) == sizeof([4]u16)
}
'
	declaration_path := declaration_file.replace('\\', '\\\\').replace('"', '\\"')
	declarations := '
$if @FILE == "${declaration_path}" {
 const FileValue${suffix} = [2]u64{}
 type FileType${suffix} = u8
 const enabled_${name} = true
} $else {
 type FileValue${suffix} = u8
 const FileType${suffix} = [2]u64{}
 const enabled_${name} = false
}
$if @FN == "" {
 const FunctionValue${suffix} = [3]u16{}
} $else { type FunctionValue${suffix} = u8 }
$if @LINE == "__LINE__" {
 __global LineValue${suffix} = [3]u32{}
} $else { type LineValue${suffix} = u8 }
$if enabled_${name} {
 const FollowingValue${suffix} = [4]u16{}
} $else { type FollowingValue${suffix} = u8 }
'
	// Compute the location from the complete source of the file containing the declarations.
	prefix := if declared_in_sibling { header } else { source }
	contents := prefix + declarations
	line_start := contents.index('\$if @LINE') or { panic('missing line condition') }
	line := contents[..line_start].count('\n') + 1
	os.write_file(declaration_file, contents.replace('__LINE__', line.str()))!
	if declared_in_sibling {
		os.write_file(use_file, source)!
	}
}

fn write_translated_sizeof_global_import_case(root string) ! {
	os.mkdir_all(os.join_path(root, 'dependency'))!
	os.mkdir_all(os.join_path(root, 'values'))!
	os.write_file(os.join_path(root, 'v.mod'), "Module { name: 'sizeof_global_modules' }")!
	dependency := os.join_path(root, 'dependency', 'dependency.v')
	values := os.join_path(root, 'values', 'values.v')
	main_file := os.join_path(root, 'imported_globals.v')
	os.write_file(dependency, '@[translated]
module dependency
__global Item = [1, 2]!
__global foo = 1
pub fn touch() {}
')!
	os.write_file(values, 'module values\npub type Count = u32\n')!
	os.write_file(main_file, '@[translated]
module main
import dependency
import values as foo
type Item = int
fn check_imported_globals() {
 dependency.touch()
 assert sizeof(Item) == sizeof(int)
 assert sizeof(foo.Count) == sizeof(u32)
}
')!
	mut p := Parser.new(pref.new_preferences())
	p.parse_file(dependency)
	p.parse_file(values)
	p.parse_file(main_file)
	assert p.diagnostics.len == 0, p.diagnostics.str()
	sizes := p.a.nodes.filter(it.kind == .sizeof_expr)
	assert sizes.len == 4
	assert sizes[0].value_text() == 'Item'
	assert sizes[0].children_count == 0
	assert sizes[2].value_text() == 'foo.Count'
}

fn write_translated_sizeof_selected_siblings(root string) ! {
	os.write_file(os.join_path(root, 'selected.v'), '@[translated]\nmodule main\nfn check_selected_siblings() { assert sizeof(SelectedItem) > 0 }\n')!
	os.write_file(os.join_path(root, 'item_notd_feature.v'), '@[translated]\nmodule main\ntype SelectedItem = int\n')!
	os.write_file(os.join_path(root, 'item_d_feature.v'), '@[translated]\nmodule main\nconst SelectedItem = [3, 4]!\n')!
}

fn test_translated_sizeof_globals_and_location_conditions_after_use() {
	// `@FILE` uses the resolved path, e.g. /private/tmp instead of /tmp on macOS.
	root := os.join_path(os.real_path(os.vtmp_dir()), 'translated_sizeof_globals_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	write_translated_sizeof_location_case(root, false)!
	write_translated_sizeof_location_case(root, true)!
	write_translated_sizeof_global_import_case(root)!
	write_translated_sizeof_selected_siblings(root)!
	os.write_file(os.join_path(root, 'a.v'), '@[translated]
module main
fn main() {
 assert sizeof(LocalRegs[0]) == sizeof(int)
 assert sizeof(LocalRegs) == sizeof([2]int)
 assert sizeof(LaterRegs[0]) == sizeof(int)
 assert sizeof(LaterRegs) == sizeof([3]int)
 assert sizeof(GroupedRegs[0][0]) == sizeof(int)
 assert sizeof(GroupedRegs[0]) == sizeof([2]int)
 assert sizeof(ConditionalRegs[0]) == sizeof(int)
 assert sizeof(DisabledRegs) == sizeof(int)
 check_location_same()
 check_location_sibling()
 check_imported_globals()
 check_selected_siblings()
}
__global LocalRegs = [1, 2]!
type DisabledRegs = int
@[if false]
__global DisabledRegs = [1, 2]!
')!
	os.write_file(os.join_path(root, 'z.v'), '@[translated]
module main
__global LaterRegs = [1, 2, 3]!
__global (
 UnusedValue = 3
 GroupedRegs [1][2]int = [[1, 2]!]!
)
$if feature ? {
 __global ConditionalRegs = [1, 2]!
} $else {
 __global (
  ConditionalRegs [3]int = [1, 2, 3]!
 )
}
')!
	for name in ['padding_a.v', 'padding_b.v'] {
		os.write_file(os.join_path(root, name), 'module main\n//' + ' '.repeat(70000) + '\n')!
	}
	compiler := translated_sizeof_compiler(false)
	for flags in [[]string{}, ['-d', 'feature'], ['-no-parallel'], ['-no-parallel', '-d', 'feature']] {
		result := os.exec([...compiler, ...flags, '-enable-globals', 'run', root])
		assert result.exit_code == 0, result.output
	}
}

fn test_translated_sizeof_ignores_unparsed_siblings() ! {
	for flags in [[]string{}, ['-no-parallel']] {
		run_translated_sizeof_cases(flags, 'check_unparsed_sibling')!
	}
}

const translated_sizeof_batch_root = os.join_path(os.vtmp_dir(),
	'translated_sizeof_batch_${os.getpid()}_${time.now().unix_nano()}')

const translated_sizeof_feature_modes = [
	[]string{},
	['-d', 'feature'],
	['-no-parallel'],
	['-no-parallel', '-d', 'feature'],
]

fn testsuite_end() {
	os.rmdir_all(translated_sizeof_batch_root) or {}
}

fn write_translated_sizeof_batch_source(path string, include_deferred bool) ! {
	// Keep every probe in one translated input file while giving its declarations unique names.
	mut source := '@[translated]\nmodule main\nimport os\n' + translated_sizeof_active_source +
		translated_sizeof_attributes_source + translated_sizeof_metadata_else_source +
		translated_sizeof_local_source.replace_once('\nfn main() {', '\nfn check_local() {')
	for index, condition in ['sizeof(int) > 0', 'int is $int'] {
		source += translated_sizeof_metadata_source(index, condition)
	}
	source += 'type UnparsedItem = int
fn check_unparsed_sibling() { assert sizeof(UnparsedItem) == sizeof(int) }
'
	mut deferred_dispatch := ''
	if include_deferred {
		source += translated_sizeof_selected_kind_source() + translated_sizeof_compound_source
		deferred_dispatch = '
			"check_selected_kind" { check_selected_kind() }
			"check_compound" { check_compound() }'
	}
	source += 'fn main() {
	for name in os.args[1..] {
		match name {
			"check_active" { check_active() }
			"check_attributes" { check_attributes() }
			"check_metadata_0" { check_metadata_0() }
			"check_metadata_1" { check_metadata_1() }
			"check_metadata_else" { check_metadata_else() }
			"check_local" { check_local() }
			"check_unparsed_sibling" { check_unparsed_sibling() }${deferred_dispatch}
			else { panic("unknown translated sizeof case") }
		}
	}
}
'
	os.write_file(path, source)!
}

fn run_translated_sizeof_cases(flags []string, names ...string) ! {
	with_feature := 'feature' in flags
	serial := '-no-parallel' in flags
	root := os.join_path(translated_sizeof_batch_root, if with_feature {
		'feature'
	} else {
		'default'
	})
	suffix := $if windows { '.exe' } $else { '' }
	program := os.join_path(root, 'program_${flags.join('_')}${suffix}')
	is_filtered := os.getenv('VTEST_ONLY_FN') != ''
	mut shared_cases := ['check_active', 'check_attributes']
	if !with_feature {
		shared_cases << ['check_unparsed_sibling', 'check_metadata_0', 'check_metadata_1',
			'check_selected_kind', 'check_compound']
		if !serial {
			shared_cases << ['check_local', 'check_metadata_else']
		}
	}
	assert is_filtered || names.all(it in shared_cases), 'missing cases in ${flags}: ${names}'
	verified := '${program}.verified'
	if !is_filtered && os.is_file(verified) {
		return
	}
	if !os.is_file(program) {
		path := os.join_path(root, 'main.v')
		if !os.is_file(path) {
			os.mkdir_all(root)!
			os.write_file(os.join_path(root, 'unused.v'), '@[translated]\nmodule main\nconst UnparsedItem = [3, 4]!\n')!
			write_translated_sizeof_batch_source(path, !with_feature)!
		}
		pending := os.join_path(root, 'pending' + suffix)
		build := os.exec([...translated_sizeof_compiler(false), ...flags, '-o', pending, path])
		assert build.exit_code == 0, build.output
		os.mv(pending, program)!
	}
	if is_filtered {
		result := os.exec([program, ...names])
		assert result.exit_code == 0, '${names} ${flags}: ${result.output}'
		return
	}
	if serial {
		parallel_flags := flags.filter(it != '-no-parallel')
		parallel := os.join_path(root, 'program_${parallel_flags.join('_')}${suffix}')
		// The parallel run also checks the cases that the serial mode exercises.
		if os.is_file('${parallel}.verified') && os.read_bytes(program)! == os.read_bytes(parallel)! {
			os.write_file(verified, '')!
			return
		}
	}
	result := os.exec([program, ...shared_cases])
	if result.exit_code != 0 {
		return error('${shared_cases} ${flags}: ${result.output}')
	}
	os.write_file(verified, '')!
}

const translated_sizeof_active_source = 'type Item = int
fn check_active() {
 assert sizeof(Regs) == sizeof([2]int)
 assert sizeof(NestedRegs) == sizeof([3]int)
 assert sizeof(Item) == sizeof(int)
}
$if feature ? {
 const Regs = [1, 2]!
 $if true {
  const NestedRegs = [1, 2, 3]!
 }
} $else $if false {
 const Item = [1, 2]!
} $else {
 const Regs = [3, 4]!
 $if false {
  const Item = [1, 2]!
 } $else {
  const NestedRegs = [4, 5, 6]!
 }
}
'

fn test_translated_sizeof_respects_comptime_branches_and_attributes() ! {
	for flags in translated_sizeof_feature_modes {
		run_translated_sizeof_cases(flags, 'check_active', 'check_attributes')!
	}
}

fn write_translated_sizeof_lowercase_case(root string) ! {
	use_types := '@[translated]
module main
fn main() {
 assert sizeof(c_record) > 0
 assert sizeof(c_enum) > 0
 assert sizeof(c_interface) > 0
 assert sizeof(c_union) > 0
 assert sizeof(c_box[int]) == sizeof(int)
 assert sizeof(c_box[[2]int]) == sizeof([2]int)
}
'
	definitions := '
struct c_record { value int }
enum c_enum { zero }
interface c_interface { value() int }
union c_union { first int second i64 }
struct c_box[T] { value T }
'
	main_file := os.join_path(root, 'a_lowercase.v')
	os.write_file(main_file, use_types + definitions)!
	mut p := Parser.new(pref.new_preferences())
	p.parse_file(main_file)
	assert p.diagnostics.len == 0, p.diagnostics.str()
	sizes := p.a.nodes.filter(it.kind == .sizeof_expr)
	assert sizes.len == 8
	assert sizes.all(it.children_count == 0)
	result := os.exec([...translated_sizeof_compiler(false), 'run', main_file])
	assert result.exit_code == 0, result.output
	os.write_file(main_file, use_types.replace_once('fn main()', 'fn check_lowercase()'))!
	os.write_file(os.join_path(root, 'z_lowercase.v'), '@[translated]\nmodule main\n' + definitions)!
}

fn test_translated_sizeof_matches_and_lowercase_declarations() {
	// `@FILE` is the resolved path, e.g. /private/tmp instead of /tmp on macOS.
	root := os.join_path(os.real_path(os.vtmp_dir()), 'translated_sizeof_match_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	main_file := os.join_path(root, 'a.v')
	source := '@[translated]
module main
fn main() {
 assert sizeof(Regs) == sizeof([2]int)
 assert sizeof(NestedRegs) == sizeof([3]int)
 assert sizeof(Choice) == sizeof([1]int)
 assert sizeof(Fallback) == sizeof([4]int)
 assert sizeof(DeferredRegs) == sizeof([5]int)
 assert sizeof(EnabledRegs) == sizeof([2]int)
 assert sizeof(FileRegs) == sizeof([2]int)
 assert sizeof(Item) == sizeof(int)
}
'
	declarations := '
type Item = int
const chosen = "active"
$match @OS {
 "unsupported" { const Item = [1, 2]! }
 @OS {
  const enabled = true
  const Regs = [1, 2]!
  $if true {
   $match "nested" {
    "unused" { const Item = [1, 2]! }
    "nested" { const NestedRegs = [1, 2, 3]! }
   }
  }
 }
 $else {
  const Item = [1, 2]!
  fn unused() { println(@FILE) }
 }
}
$if enabled { const EnabledRegs = [1, 2]! }
$match chosen {
 "unused" { const Item = [1, 2]! }
 "active", "also" { const Choice = [1]! }
 $else { const Item = [1, 2]! }
}
$match false {
 true { const Item = [1, 2]! }
 $else { const Fallback = [1, 2, 3, 4]! }
}
$match int {
 int { const DeferredRegs = [1, 2, 3, 4, 5]! }
 $else { const OtherRegs = [6, 7]! }
}
$match @FILE {
 "__DECL_FILE__" { const FileRegs = [1, 2]! }
 $else { type FileRegs = int }
}
'
	os.write_file(main_file, source + declarations.replace('__DECL_FILE__',
		main_file.replace('\\', '\\\\').replace('"', '\\"')))!
	mut p := Parser.new(pref.new_preferences())
	p.parse_file(main_file)
	assert !p.diagnostics.any(it.severity == 'error:'), p.diagnostics.str()
	sizes := p.a.nodes.filter(it.kind == .sizeof_expr)
	assert sizes.len == 16
	for i in [0, 2, 4, 6, 8, 10] {
		assert sizes[i].children_count == 1
	}
	assert !p.translated_sizeof_const_names[p.translated_sizeof_declaration_key('Item')]
	assert p.translated_sizeof_const_names[p.translated_sizeof_declaration_key('OtherRegs')]
	compiler := translated_sizeof_compiler(false)
	single := os.exec([...compiler, 'run', main_file])
	assert single.exit_code == 0, single.output
	write_translated_sizeof_lowercase_case(root)!
	os.write_file(main_file, source.replace_once('fn main()', 'fn check_matches()'))!
	os.write_file(os.join_path(root, 'main.v'), 'module main\nfn main() { check_matches(); check_lowercase() }\n')!
	later_file := os.join_path(root, 'z.v')
	os.write_file(later_file, '@[translated]\nmodule main\n' + declarations.replace('__DECL_FILE__',
		later_file.replace('\\', '\\\\').replace('"', '\\"')))!
	for name in ['padding_a.v', 'padding_b.v'] {
		os.write_file(os.join_path(root, name), 'module main\n//' + ' '.repeat(70000) + '\n')!
	}
	for flags in [[]string{}, ['-no-parallel']] {
		result := os.exec([...compiler, ...flags, 'run', root])
		assert result.exit_code == 0, result.output
	}
}

fn test_translated_sizeof_ignores_constants_from_other_modules() {
	root := os.join_path(os.vtmp_dir(), 'translated_sizeof_modules_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	dependency := os.join_path(root, 'dependency.v')
	main_file := os.join_path(root, 'main.v')
	os.write_file(dependency, 'module dependency\npub const item = [1, 2]!\n')!
	os.write_file(main_file, '@[translated]\nmodule main\ntype item = int\nfn main() { assert sizeof(item) == sizeof(int) }\n')!
	mut p := Parser.new(pref.new_preferences())
	p.parse_file(dependency)
	p.parse_file(main_file)
	assert p.diagnostics.len == 0, p.diagnostics.str()
	sizes := p.a.nodes.filter(it.kind == .sizeof_expr)
	assert sizes.len == 2
	assert sizes[0].value_text() == 'item'
	assert sizes[0].children_count == 0
}

fn test_translated_postfix_before_complex_dereference_assignments() {
	root := os.join_path(os.vtmp_dir(), 'translated_deref_assignment_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	for target in ['*state.dst++', '*state.dst[0]++', '*(state.dst)++', '*targets[0]++',
		'*get_target()++', '*(*cursor)++', '*dst'] {
		main_file := os.join_path(root, 'main.v')
		os.write_file(main_file, '@[translated]\nmodule main\nfn main() {\nch := *src++\n${target} = ch\n}\n')!
		mut p := Parser.new(pref.new_preferences())
		p.parse_file(main_file)
		assert p.diagnostics.len == 0, '${target}: ${p.diagnostics}'
	}
}

const translated_sizeof_local_source = 'const c_record = [1, 2]!
fn main() {
 assert sizeof(c_record) > 0
 struct c_record { value int }
 assert sizeof(c_record) > 0
 if true {
  assert sizeof(c_union) > 0
  union c_union { first int second i64 }
 }
 other()
}
fn other() {
 c_union := [1, 2]!
 assert sizeof(c_union) == sizeof([2]int)
 assert sizeof(c_record) == sizeof([2]int)
}
'

fn test_translated_sizeof_function_local_types_keep_their_scope() ! {
	root := os.join_path(os.vtmp_dir(), 'translated_sizeof_local_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	path := os.join_path(root, 'main.v')
	os.write_file(path, '@[translated]\nmodule main\n' + translated_sizeof_local_source)!
	mut p := Parser.new(pref.new_preferences())
	p.parse_file(path)
	assert p.diagnostics.len == 0, p.diagnostics.str()
	sizes := p.a.nodes.filter(it.kind == .sizeof_expr)
	assert sizes[0].value_text().contains('c_record@local@')
	assert sizes[1].value_text() == sizes[0].value_text()
	assert sizes[2].value_text().contains('c_union@local@')
	assert sizes[3].children_count == 1
	assert sizes[5].children_count == 1
	run_translated_sizeof_cases([]string{}, 'check_local')!
}

fn test_translated_sizeof_declaration_cache_is_scoped_and_refreshed() {
	root := os.join_path(os.vtmp_dir(), 'translated_sizeof_cache_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	mut p := Parser.new(pref.new_preferences())
	for module_index in 0 .. 2 {
		dir := os.join_path(root, 'module_${module_index}')
		os.mkdir_all(dir)!
		mut paths := []string{}
		for i in 0 .. 8 {
			path := os.join_path(dir, 'use_${i}.v')
			os.write_file(path, '@[translated]\nmodule main\nfn use_${i}() { _ = sizeof(c_value) }\n')!
			paths << path
		}
		declaration := os.join_path(dir, 'declaration.v')
		paths << declaration
		for is_type in [true, false] {
			os.write_file(declaration, if is_type {
				'module main\nstruct c_value { value int }\n'
			} else {
				'module main\nconst c_value = 7\n'
			})!
			start := p.a.nodes.len
			p.parse_files(paths)
			assert p.diagnostics.len == 0, p.diagnostics.str()
			sizes := p.a.nodes[start..].filter(it.kind == .sizeof_expr)
			assert sizes.len == 8
			assert sizes.all((it.children_count == 0) == is_type)
			assert p.translated_sizeof_scanned_modules.len == 1
		}
	}
}

const translated_sizeof_attributes_source = 'fn check_attributes() {
 $if feature ? {
  assert sizeof(AttributedItem) == sizeof([2]int)
 } $else {
  assert sizeof(AttributedItem) == sizeof(int)
 }
}
@[if feature ?]
const AttributedItem = [1, 2]!
@[if !feature ?]
type AttributedItem = int
'

fn translated_sizeof_metadata_source(index int, condition string) string {
	return 'fn check_metadata_${index}() {
 assert sizeof(MetadataRegs${index}) == sizeof([2]int)
 assert sizeof(MetadataItem${index}) == sizeof(int)
 assert sizeof(metadata_item_${index}) == sizeof(int)
}
$if ${condition} {
 const MetadataRegs${index} = [1, 2]!
 type MetadataItem${index} = int
 type metadata_item_${index} = int
} $else {
 const MetadataOtherRegs${index} = [1, 2, 3]!
 const MetadataItem${index} = [1, 2, 3]!
 const metadata_item_${index} = [1, 2, 3]!
}
'
}

const translated_sizeof_metadata_else_source = 'fn check_metadata_else() { assert sizeof(MetadataElseRegs) == sizeof([2]int) }
$if sizeof(int) == 0 {
 const MetadataElseOtherRegs = [1, 2, 3]!
} $else {
 const MetadataElseRegs = [1, 2]!
}
'

fn test_translated_sizeof_resolves_deferred_constants_and_types() ! {
	for flags in [[]string{}, ['-no-parallel']] {
		run_translated_sizeof_cases(flags, 'check_metadata_0', 'check_metadata_1',
			'check_selected_kind', 'check_compound')!
	}
}

fn test_translated_sizeof_indexes_constants_in_the_deferred_else_branch() ! {
	run_translated_sizeof_cases([]string{}, 'check_metadata_else')!
}

fn write_translated_sizeof_enum_cases(root string, declared_in_sibling bool) ! {
	name := if declared_in_sibling { 'sibling' } else { 'same' }
	suffix := name.capitalize()
	alias := 'color_${name}'
	declarations := 'enum Color${suffix} as u16 { red }
type Alias${suffix} = Color${suffix}
type ${alias} = Color${suffix}
@[flag]
enum Permission${suffix} { read write }
struct Record${suffix} { red [2]u8 }
'
	source := '@[translated]
module main
import definitions as imported
const color_size_${name} = sizeof(Color${suffix}.red)
fn shadow_${name}(${alias} Record${suffix}) { assert sizeof(${alias}.red) == sizeof([2]u8) }
fn check_enum_${name}() {
 assert sizeof(Color${suffix}.red) == sizeof(Color${suffix})
 assert color_size_${name} == sizeof(Color${suffix})
 assert sizeof(Alias${suffix}.red) == sizeof(Color${suffix})
 assert sizeof(${alias}.red) == sizeof(Color${suffix})
 assert sizeof(Permission${suffix}.read | Permission${suffix}.write) == sizeof(Permission${suffix})
 assert sizeof(imported.Imported.red) == sizeof(imported.Imported)
 assert sizeof(imported.Record) == sizeof(i64)
 shadow_${name}(Record${suffix}{})
}
'
	if declared_in_sibling {
		os.write_file(os.join_path(root, 'z_enum_${name}.v'), '@[translated]\nmodule main\n' +
			declarations)!
	}
	os.write_file(os.join_path(root, 'a_enum_${name}.v'), source + if declared_in_sibling {
		''
	} else {
		declarations
	})!
}

fn test_translated_sizeof_enum_members_and_qualified_operands() {
	root := os.join_path(os.vtmp_dir(), 'translated_sizeof_enum_members_${os.getpid()}')
	os.mkdir_all(os.join_path(root, 'definitions'))!
	os.mkdir_all(os.join_path(root, 'values'))!
	defer { os.rmdir_all(root) or {} }
	os.write_file(os.join_path(root, 'v.mod'), "Module { name: 'sizeof_enum_members' }")!
	os.write_file(os.join_path(root, 'definitions', 'color.v'), 'module definitions
pub enum Imported as u32 { red }
pub struct Record { value i64 }
')!
	write_translated_sizeof_enum_cases(root, false)!
	write_translated_sizeof_enum_cases(root, true)!
	os.write_file(os.join_path(root, 'values', 'values.v'), '@[translated]
module values
pub const regs = [1, 2]!
pub const Regs = [1, 2, 3]!
pub type count = u16
pub type Count = u32
pub struct Box[T] { value T }
$if int is $int { pub const Chosen = [1, 2]! } $else { pub type Chosen = int }
')!
	os.write_file(os.join_path(root, 'qualified.v'), '@[translated]
module main
import values as foo
const count_bytes = sizeof(foo.Count)
const regs_bytes = sizeof(foo.regs)
fn check_qualified() {
	_ = foo.Box[u64]{}
 assert sizeof(foo.regs) == sizeof([2]int)
 assert sizeof(foo.Regs) == sizeof([3]int)
 assert sizeof(foo.Chosen) == sizeof([2]int)
 assert sizeof(foo.regs[0]) == sizeof(int)
 assert sizeof(foo.count) == sizeof(u16)
 assert sizeof(foo.Count) == sizeof(u32)
 assert sizeof(foo.Box[u64]) == sizeof(u64)
 assert count_bytes == sizeof(u32)
 assert regs_bytes == sizeof([2]int)
}

')!
	os.write_file(os.join_path(root, 'main.v'), 'module main
fn main() { check_enum_same(); check_enum_sibling(); check_qualified() }
')!
	for name in ['padding_a.v', 'padding_b.v'] {
		os.write_file(os.join_path(root, name), 'module main\n//' + ' '.repeat(70000) + '\n')!
	}
	compiler := translated_sizeof_compiler(false)
	for flags in [[]string{}, ['-no-parallel']] {
		result := os.exec([...compiler, ...flags, 'run', root])
		assert result.exit_code == 0, result.output
	}
}

fn translated_sizeof_deferred_case(index int, condition string, then_decl string, else_decl string,
	expected string) string {
	// Give each case its own names and keep the declarations after the sizeof uses.
	return 'const chosen_size_${index} = sizeof(Item${index})
fn check_${index}(int string) {
 assert sizeof(Item${index}) == chosen_size_${index}
 assert sizeof(int) == sizeof(string)
}
fn run_${index}() {
 assert sizeof(Item${index}) == sizeof(${expected})
 assert chosen_size_${index} == sizeof(${expected})
 check_${index}("")
}
$if ${condition} { ${then_decl} } $else { ${else_decl} }
'
}

fn translated_sizeof_selected_kind_source() string {
	mut source := ''
	mut calls := []string{cap: 4}
	for condition in ['int is $int', 'int is $float'] {
		for const_in_then in [true, false] {
			index := calls.len
			constant := 'const Item${index} = [1, 2]!'
			alias := 'type Item${index} = int'
			then_decl := if const_in_then { constant } else { alias }
			else_decl := if const_in_then { alias } else { constant }
			expected := if (condition == 'int is $int') == const_in_then {
				'[2]int'
			} else {
				'int'
			}
			source += translated_sizeof_deferred_case(index, condition, then_decl, else_decl,
				expected)
			calls << 'run_${index}()'
		}
	}
	return source + 'fn check_selected_kind() { ${calls.join('; ')} }\n'
}

fn write_translated_sizeof_typed_only_case(root string) ! {
	os.write_file(os.join_path(root, 'typed_only.h'), '#include <stdint.h>
#define Earlier ((uint16_t)0)
#define Foo ((intptr_t)0)
#define Grouped ((uint64_t[2]){0, 0})
#define Callback ((intptr_t (*)(intptr_t))0)
')!
	main_file := os.join_path(root, 'a_typed_only.c.v')
	source := '@[translated]
module main
#include "@VMODROOT/typed_only.h"
const Earlier u16
type Disabled = int
fn main() {
 assert sizeof(Earlier) == sizeof(u16)
 assert sizeof(Foo) == sizeof(int)
 assert sizeof(Grouped) == sizeof([2]u64)
 assert sizeof(Callback) == sizeof(fn (int) int)
 assert sizeof(Mixed) == sizeof([2]int)
 assert sizeof(Disabled) == sizeof(int)
}
'
	declarations := '
const Foo int
const (
 Grouped [2]u64
 Callback fn (int) int
 Mixed = [1, 2]!
)
@[if false]
const Disabled [2]int
'
	os.write_file(main_file, source + declarations)!
	mut p := Parser.new(pref.new_preferences())
	p.parse_file(main_file)
	assert p.diagnostics.len == 0, p.diagnostics.str()
	sizes := p.a.nodes.filter(it.kind == .sizeof_expr)
	assert sizes.len == 12
	for i in [0, 2, 4, 6, 8] {
		assert sizes[i].children_count == 1
	}
	assert sizes[10].children_count == 0
	single := os.exec([...translated_sizeof_compiler(false), 'run', main_file])
	assert single.exit_code == 0, single.output
	os.write_file(main_file, source.replace_once('fn main()', 'fn check_typed_only()'))!
	os.write_file(os.join_path(root, 'z_typed_only.c.v'), '@[translated]\nmodule main\n' + declarations)!
}

fn test_translated_sizeof_selects_deferred_header_constant_or_type() {
	root := os.join_path(os.vtmp_dir(), 'translated_sizeof_header_kind_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	os.write_file(os.join_path(root, 'v.mod'), "Module { name: 'sizeof_header_kind' }")!
	write_translated_sizeof_typed_only_case(root)!
	path := os.join_path(root, 'a.c.v')
	later := os.join_path(root, 'z.c.v')
	for name in ['padding_a.v', 'padding_b.v'] {
		os.write_file(os.join_path(root, name), 'module main\n//' + ' '.repeat(70000) + '\n')!
	}
	mut header := '#include <stdint.h>\n'
	mut constants := ''
	mut assertions := ''
	mut same_file := ''
	mut sibling_file := ''
	mut index := 0
	for in_same_file in [true, false] {
		for condition in ['int is $int', 'int is $float'] {
			for const_in_then in [true, false] {
				header += '#define Item${index} ((int64_t)0)\n#define Pair${index} ((int64_t[2]){0, 0})\n'
				constant := 'const Item${index} i64\nconst (\n Pair${index} [2]i64\n)'
				alias := 'type Item${index} = u8\ntype Pair${index} = u16'
				then_decl := if const_in_then { constant } else { alias }
				else_decl := if const_in_then { alias } else { constant }
				selected := (condition == 'int is $int') == const_in_then
				expected_item := if selected { 'i64' } else { 'u8' }
				expected_pair := if selected { '[2]i64' } else { 'u16' }
				constants += 'const chosen_size_${index} = sizeof(Item${index})\n'
				assertions += ' assert sizeof(Item${index}) == sizeof(${expected_item})
 assert chosen_size_${index} == sizeof(${expected_item})
 assert sizeof(Pair${index}) == sizeof(${expected_pair})
'
				block := '
$if ${condition} {
${then_decl}
} $else {
${else_decl}
}
'
				if in_same_file {
					same_file += block
				} else {
					sibling_file += block
				}
				index++
			}
		}
	}
	os.write_file(os.join_path(root, 'header.h'), header)!
	source := '@[translated]
module main
#include "@VMODROOT/header.h"
${constants}
fn main() {
 check_typed_only()
${assertions}
}
'
	os.write_file(path, source + same_file)!
	os.write_file(later, '@[translated]\nmodule main\n' + sibling_file)!
	binary := os.join_path(root, 'sizeof_header')
	c_file := '${binary}.c'
	args := [...translated_sizeof_compiler(true), '-nocache', '-b', 'c']
	mut checked_c := ''
	for flags in [[]string{}, ['-no-parallel']] {
		if flags.len > 0 {
			generated := os.exec([...args, ...flags, '-o', c_file, root])
			assert generated.exit_code == 0, generated.output
			if os.read_file(c_file)! == checked_c {
				continue
			}
		}
		result := os.exec([...args, ...flags, '-o', binary, 'run', root])
		assert result.exit_code == 0, result.output
		if flags.len == 0 {
			checked_c = os.read_file(c_file)!
		}
	}
}

const translated_sizeof_compound_source = 'fn check_compound() {
 assert sizeof(ItemThen + 0) == sizeof(i64)
 assert sizeof(ItemThen * 2) == sizeof(i64)
 assert sizeof(ItemElse + 0) == sizeof(i64)
 assert sizeof(ItemElse * 2) == sizeof(i64)
}
$if int is $int { const ItemThen = i64(1) } $else { type ItemThen = u8 }
$if int is $float { type ItemElse = u8 } $else { const ItemElse = i64(1) }
'

fn test_translated_sizeof_selects_deferred_global_or_type() {
	root := os.join_path(os.vtmp_dir(), 'translated_sizeof_global_kind_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	path := os.join_path(root, 'main.v')
	mut source := '@[translated]\nmodule main\n'
	mut calls := []string{cap: 4}
	for condition in ['int is $int', 'int is $float'] {
		for global_in_then in [true, false] {
			index := calls.len
			global := '__global Item${index} = [2]i64{}'
			alias := 'type Item${index} = u8'
			then_decl := if global_in_then { global } else { alias }
			else_decl := if global_in_then { alias } else { global }
			expected := if (condition == 'int is $int') == global_in_then { '[2]i64' } else { 'u8' }
			source += translated_sizeof_deferred_case(index, condition, then_decl, else_decl,
				expected)
			calls << 'run_${index}()'
		}
	}
	os.write_file(path, source + 'fn main() { ${calls.join('; ')} }\n')!
	compiler := translated_sizeof_compiler(false)
	for flags in [[]string{}, ['-no-parallel']] {
		result := os.exec([...compiler, ...flags, '-enable-globals', 'run', path])
		assert result.exit_code == 0, result.output
	}
}

fn test_shared_sizeof_scan_preserves_deferred_sibling_constant_context() {
	root := os.join_path(os.vtmp_dir(), 'translated_sizeof_shared_context_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	path := os.join_path(root, 'sibling.v')
	os.write_file(path, 'module main\n$if enabled {\n const Choice = [2]u64{}\n} $else {\n type Choice = u8\n}\n')!
	shared := TranslatedSizeofShared.new()
	for share in [false, true, true] {
		mut p := Parser.new(pref.new_preferences())
		p.cur_module = 'main'
		if share { p.translated_sizeof_shared = shared }
		enabled_key := p.translated_sizeof_declaration_key('enabled')
		p.translated_sizeof_const_names[enabled_key] = true
		assert p.comptime_value('enabled') == none
		p.scan_translated_sizeof_sibling(path)
		choice_key := p.translated_sizeof_declaration_key('Choice')
		assert p.translated_sizeof_const_names[enabled_key]
		assert p.translated_sizeof_const_names[choice_key]
		assert p.translated_sizeof_type_names[p.translated_sizeof_type_key(flat.source_type_id('Choice'))]
	}
}
