module fastc

import os
import strings
import time
import v.cmdexec
import v.flat
import v.pref

fn declaration_abi_run_c(name string, source string) {
	root := os.join_path(os.vtmp_dir(), 'fastc_declaration_abi_${name}_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	path := os.join_path(root, 'main.c')
	program := os.join_path(root, 'program')
	os.write_file(path, source) or { panic(err) }
	build := cmdexec.run('cc', ['-std=gnu11', '-pthread', '-Werror=incompatible-pointer-types',
		'-o', program, path])
	assert build.exit_code == 0, build.output
	run := cmdexec.run(program, [])
	assert run.exit_code == 0, run.output
}

fn test_fastc_target_globals_initialize_only_when_vinit_is_called() {
	$if !macos && !linux {
		return
	}
	mut prefs := pref.new_preferences()
	prefs.target_libc_headers = true
	definition := fastc_target_startup_definition(prefs, true)
	declaration_abi_run_c('startup', '#include <stddef.h>\n#include <stdlib.h>\n' + r'
static int allocations_ready;
static int initialized;
void v_fastc_init_globals(void) {
	if (!allocations_ready) abort();
	initialized = 42;
}
' + definition + r'
int main(void) {
	if (initialized != 0) abort();
	allocations_ready = 1;
	_vinit(0, NULL);
	if (initialized != 42) abort();
	return 0;
}
')
}

const declaration_target_abi_root = os.join_path(os.vtmp_dir(),
	'fastc_target_abi_${os.getpid()}_${time.now().unix_nano()}')

const declaration_abi_ptrdiff_source = $embed_file('testdata/declaration_abi/target_ptrdiff.vv').to_string()

fn testsuite_end() {
	os.rmdir_all(declaration_target_abi_root) or {}
}

fn declaration_target_abi_program() !string {
	root := declaration_target_abi_root
	program := os.join_path(root, 'program')
	if os.is_executable(program) {
		return program
	}
	os.mkdir_all(root)!
	for name, fixture in {
		'target_constness': $embed_file('testdata/declaration_abi/target_constness.vv').to_string()
		'target_write':     $embed_file('testdata/declaration_abi/target_write.vv').to_string()
		'target_ptrdiff':   declaration_abi_ptrdiff_source
	} {
		os.write_file(os.join_path(root, '${name}.v'), fixture.replace_once('fn main() {',
			'fn check_${name}() {'))!
	}
	os.write_file(os.join_path(root, 'main.v'), 'module main
fn C.getenv(&char) &char
fn main() {
	selected := unsafe { C.getenv(c"FASTC_TARGET_ABI_CASE") }
	if selected == unsafe { nil } { panic("missing target ABI test case") }
	match unsafe { cstring_to_vstring(selected) } {
		"target_constness" { check_target_constness() }
		"target_write" { check_target_write() }
		"target_ptrdiff" { check_target_ptrdiff() }
		"all_cases" {
			check_target_constness()
			println("target_constness")
			check_target_write()
			println("target_write")
			check_target_ptrdiff()
			println("target_ptrdiff")
		}
		else { panic("unknown target ABI test case") }
	}
}
')!
	mut prefs := pref.new_preferences()
	prefs.vroot = @VEXEROOT
	prefs.building_v = true
	prefs.backend = 'fastc'
	prefs.ccompiler = 'clang'
	prefs.target_libc_headers = true
	prefs.user_defines = ['gc_none', 'no_backtrace', 'v3_backend']
	source := generate_files([root], prefs)!
	// Vinix's VINIX_V_RUNTIME declarations intentionally omit const on V definitions.
	contract := '#include <stddef.h>\nvoid *native_copy(void *, void *, size_t);\n'
	support := $embed_file('testdata/declaration_abi/target_constness.c').to_string()
	generated := os.join_path(root, 'main.c')
	os.write_file(generated, contract + source + support +
		'\nptrdiff_t native_difference(void) { return -15; }\n')!
	build := cmdexec.run('cc', ['-std=gnu11', '-pthread', '-Werror=incompatible-pointer-types',
		'-o', program, generated])
	assert build.exit_code == 0, build.output
	return program
}

fn run_declaration_target_abi_case(name string) {
	program := declaration_target_abi_program() or { panic(err) }
	batch := os.getenv('VTEST_ONLY_FN') == ''
	completed := '${program}.passed'
	if batch && os.is_file(completed) {
		return
	}
	run := cmdexec.run_in_merged_with_env(program, [], '', {
		'FASTC_TARGET_ABI_CASE': if batch { 'all_cases' } else { name }
	})
	assert run.exit_code == 0, '${name}: ${run.output}'
	if batch {
		assert run.output.split_into_lines() == ['target_constness', 'target_write', 'target_ptrdiff'], run.output
		os.write_file(completed, '') or { panic(err) }
	}
}

fn test_fastc_target_exports_match_unqualified_target_header_prototypes() {
	$if macos || linux {
		run_declaration_target_abi_case('target_constness')
	}
}

fn test_fastc_target_native_prototypes_match_exported_write_constness_and_abi() {
	$if macos || linux {
		program := declaration_target_abi_program() or { panic(err) }
		source := os.read_file(os.join_path(os.dir(program), 'main.c')) or { panic(err) }
		assert source.contains('extern ptrdiff_t write(i32, voidptr, usize);'), source
		assert !source.contains('extern ptrdiff_t write(i32, const void*'), source
		run_declaration_target_abi_case('target_write')
	}
}

fn test_fastc_interpolates_native_pointer_differences() {
	$if macos || linux {
		mut prefs := pref.new_preferences()
		prefs.vroot = @VEXEROOT
		source := generate(declaration_abi_ptrdiff_source, 'ptrdiff.c.v', prefs) or { panic(err) }
		assert source.contains('extern ptrdiff_t native_difference('), source
		declaration_abi_run_c('ptrdiff', '#include <stddef.h>\n' + source +
			'\nptrdiff_t native_difference(void) { return -15; }\n')
		program := declaration_target_abi_program() or { panic(err) }
		target := os.read_file(os.join_path(os.dir(program), 'main.c')) or { panic(err) }
		assert target.contains('extern ptrdiff_t native_difference('), target
		run_declaration_target_abi_case('target_ptrdiff')
	}
}

// fastc_emit_attribute_reset_source runs the type emitter on `source`, so every host
// checks it and the `$if` branch is reached: a small main-module program with a top-level
// `$if` before a struct does not build under FastC, with or without an attribute.
fn fastc_emit_attribute_reset_source(source string) (string, map[string]bool) {
	prefs := pref.new_preferences()
	source_file := FastcSourceFile{
		path:   'attribute_reset.v'
		source: source
		header: FastcSourceHeader{
			module_name: 'main'
		}
	}
	mut struct_fields := map[string]flat.TypeTextBindings{}
	mut struct_field_info := map[string][]FastcStructField{}
	mut composite_types := map[string]bool{}
	mut alias_base_types := flat.TypeTextBindings{}
	mut fn_alias_return_types := flat.TypeTextBindings{}
	mut sum_types := map[string]bool{}
	mut sum_type_variants := map[u64]bool{}
	mut thread_types := map[string]bool{}
	mut heap_structs := map[string]bool{}
	mut enum_infos := []FastcEnumInfo{}
	mut out := strings.new_builder(1024)
	fastc_emit_source_type_declarations(source_file, prefs, map[u32]bool{}, map[u32]FastcDeclaredTypeKind{},
		map[string]string{}, map[string]bool{}, mut struct_fields, mut struct_field_info, mut
		composite_types, mut alias_base_types, mut fn_alias_return_types, mut sum_types, mut
		sum_type_variants, mut thread_types, mut heap_structs, mut enum_infos, mut out) or {
		panic(err)
	}
	return out.str(), heap_structs
}

fn test_fastc_struct_attributes_do_not_leak_past_other_declarations() {
	attributes := ['packed', 'aligned: 64', 'heap']
	kinds := ['enum', 'interface', 'type', 'skipped', 'comptime']
	mut source := strings.new_builder(4096)
	mut after_names := []string{}
	for a, attribute in attributes {
		for kind in kinds {
			id := '${kind}_${a}'
			match kind {
				'enum' {
					source.writeln('@[${attribute}]\nenum Enum_${id} {\n\tred\n}')
				}
				'interface' {
					source.writeln('@[${attribute}]\ninterface Iface_${id} {}')
				}
				'type' {
					source.writeln('@[${attribute}]\ntype Alias_${id} = int')
				}
				'skipped' {
					source.writeln('@[if never_defined_fastc_flag ?]\n@[${attribute}]\nstruct Skipped_${id} {\n\tvalue u8\n}')
				}
				else {
					source.writeln('@[${attribute}]\n\$if never_defined_fastc_flag ? {\n}')
				}
			}
			source.writeln('struct After_${id} {\n\tcode  u8\n\tvalue u32\n}')
			after_names << 'After_${id}'
		}
	}
	// A union takes the same branch as a struct.
	source.writeln('@[packed]\ntype UnionAlias = int\nunion AfterUnion {\n\tcode  u8\n\tvalue u32\n}')
	// Controls: attributes written right above a struct, also after another declaration, still apply.
	source.writeln('@[packed]\nstruct KeptPacked {\n\tvalue u8\n}')
	source.writeln('@[aligned: 64]\nstruct KeptAligned {\n\tvalue u8\n}')
	source.writeln('@[heap]\nstruct KeptHeap {\n\tvalue u8\n}')
	source.writeln('type BeforeKept = int\n@[packed]\nstruct KeptAfterAlias {\n\tvalue u8\n}')
	// A disabling attribute skips the type whichever side of it the other attribute is on.
	source.writeln('@[packed]\n@[if never_defined_fastc_flag ?]\nstruct SkippedLate {\n\tvalue u8\n}')
	// The selected `$if` branch is scanned for types in the same module.
	source.writeln('\$if !never_defined_fastc_flag ? {\nstruct InBranch {\n\tvalue u8\n}\n}')
	// `@[flag]` stays set when another attribute follows it.
	source.writeln('@[flag]\n@[packed]\nenum FlagEnum {\n\tfirst\n\tsecond\n}')
	// A `const` line is not a function header.
	source.writeln('const reset_const = 1\nstruct AfterConst {\n\tvalue u8\n}')
	emitted, heap_structs := fastc_emit_attribute_reset_source(source.str())
	assert !emitted.contains('Skipped'), emitted
	in_branch := fastc_c_declared_type_name(fastc_type_key('main', 'InBranch'))
	assert emitted.contains('\nstruct ${in_branch} {\n'), emitted
	flag_enum := fastc_c_declared_type_name(fastc_type_key('main', 'FlagEnum'))
	assert emitted.contains('#define ${flag_enum}__second ((${flag_enum})(((u64)1) << (1)))'), emitted
	after_const := fastc_c_declared_type_name(fastc_type_key('main', 'AfterConst'))
	assert emitted.contains('\nstruct ${after_const} {\n'), emitted
	kept_packed := fastc_c_declared_type_name(fastc_type_key('main', 'KeptPacked'))
	kept_aligned := fastc_c_declared_type_name(fastc_type_key('main', 'KeptAligned'))
	kept_heap := fastc_c_declared_type_name(fastc_type_key('main', 'KeptHeap'))
	kept_after_alias := fastc_c_declared_type_name(fastc_type_key('main', 'KeptAfterAlias'))
	assert emitted.contains('\nstruct __attribute__((packed)) ${kept_packed} {\n'), emitted
	assert emitted.contains('\nstruct __attribute__((aligned(64))) ${kept_aligned} {\n'), emitted
	assert heap_structs[kept_heap], heap_structs.str()
	assert emitted.contains('\nstruct __attribute__((packed)) ${kept_after_alias} {\n'), emitted
	mut leaked := []string{}
	for name in after_names {
		c_name := fastc_c_declared_type_name(fastc_type_key('main', name))
		if !emitted.contains('\nstruct ${c_name} {\n') || c_name in heap_structs {
			leaked << name
		}
	}
	after_union := fastc_c_declared_type_name(fastc_type_key('main', 'AfterUnion'))
	if !emitted.contains('\nunion ${after_union} {\n') {
		leaked << 'AfterUnion'
	}
	assert leaked == [], '${leaked}\n${emitted}'
}
