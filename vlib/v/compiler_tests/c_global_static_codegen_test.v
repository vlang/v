import os
import v.flat
import v.gen.c as cgen
import v.markused
import v.parser
import v.pref
import v.transform
import v.types

// gen_c_for_source emits c for source output for v3 tests.
fn gen_c_for_source(name string, source string) string {
	src := os.join_path(os.temp_dir(), 'v3_${name}.v')
	os.write_file(src, source) or { panic(err) }
	prefs := pref.new_preferences()
	mut p := parser.Parser.new(prefs)
	mut a := p.parse_file(src)
	mut tc := types.TypeChecker.new(a)
	tc.collect(a)
	tc.enable_globals = true
	tc.diagnose_unknown_calls = true
	tc.diagnostic_files[src] = true
	tc.check_semantics()
	assert tc.errors.len == 0, tc.errors.str()
	transform.transform(mut a, &tc)
	tc.annotate_types()
	used_fns := markused.mark_used(a, tc)
	mut g := cgen.FlatGen.new()
	return g.gen_with_used_options(a, used_fns, &tc, true)
}

// gen_c_for_sources emits c for sources output for v3 tests.
fn gen_c_for_sources(name string, files map[string]string) string {
	root := os.join_path(os.temp_dir(), 'v3_${name}')
	if os.exists(root) {
		os.rmdir_all(root) or { panic(err) }
	}
	os.mkdir_all(root) or { panic(err) }
	mut paths := []string{}
	mut rels := files.keys()
	rels.sort()
	for rel in rels {
		path := os.join_path(root, rel)
		os.mkdir_all(os.dir(path)) or { panic(err) }
		os.write_file(path, files[rel]) or { panic(err) }
		paths << path
	}
	prefs := pref.new_preferences()
	mut p := parser.Parser.new(prefs)
	mut a := p.parse_files(paths)
	mut tc := types.TypeChecker.new(a)
	tc.collect(a)
	tc.enable_globals = true
	tc.diagnose_unknown_calls = true
	for path in paths {
		tc.diagnostic_files[path] = true
	}
	tc.check_semantics()
	assert tc.errors.len == 0, tc.errors.str()
	transform.transform(mut a, &tc)
	tc.annotate_types()
	used_fns := markused.mark_used(a, tc)
	mut g := cgen.FlatGen.new()
	return g.gen_with_used_options(a, used_fns, &tc, true)
}

// gen_c_for_source_with_scalar_zero_decl supports gen_c_for_source_with_scalar_zero_decl handling.
fn gen_c_for_source_with_scalar_zero_decl(name string, source string, decl_name string, decl_type string) string {
	src := os.join_path(os.temp_dir(), 'v3_${name}.v')
	os.write_file(src, source) or { panic(err) }
	prefs := pref.new_preferences()
	mut p := parser.Parser.new(prefs)
	mut a := p.parse_file(src)
	mut tc := types.TypeChecker.new(a)
	tc.collect(a)
	tc.enable_globals = true
	tc.diagnose_unknown_calls = true
	tc.diagnostic_files[src] = true
	tc.check_semantics()
	assert tc.errors.len == 0, tc.errors.str()
	transform.transform(mut a, &tc)
	tc.annotate_types()
	zero_id := a.add_node(flat.Node{
		kind:  .int_literal
		value: '0'
	})
	mut patched := false
	for i, node in a.nodes {
		if node.kind != .decl_assign || node.children_count != 2 {
			continue
		}
		lhs_id := a.child(&node, 0)
		lhs := a.nodes[int(lhs_id)]
		if lhs.kind == .ident && lhs.value == decl_name {
			a.nodes[i].typ = flat.source_type_id(decl_type)
			a.children[int(node.children_start) + 1] = zero_id
			patched = true
		}
	}
	assert patched
	used_fns := markused.mark_used(a, tc)
	mut g := cgen.FlatGen.new()
	return g.gen_with_used_options(a, used_fns, &tc, true)
}

// test_c_global_pointer_arg_is_not_addressed_again validates this v3 regression case.
fn test_c_global_pointer_arg_is_not_addressed_again() {
	c_code := gen_c_for_source('c_global_stdout_arg', '__global C.stdout &C.FILE

fn set_stream_unbuffered(stream &C.FILE) {}

fn main() {
	set_stream_unbuffered(C.stdout)
}
')
	assert c_code.contains('set_stream_unbuffered(stdout);')
	assert !c_code.contains('set_stream_unbuffered(&stdout);')
}

// test_mut_static_local_decl_codegen validates this v3 regression case.
fn test_mut_static_local_decl_codegen() {
	c_code := gen_c_for_source('static_local_decl', '@[translated]
module main

fn next_value() int {
	mut static x := 0
	x++
	return x
}

fn main() {
	_ := next_value()
}
')
	// Translated `int` stores keep C's 32-bit `int` conversion.
	assert c_code.contains('static i64 x = ((i32)(0));'), c_code
}

// test_aggregate_globals_are_brace_zero_initialized validates this v3 regression case.
fn test_aggregate_globals_are_brace_zero_initialized() {
	c_code := gen_c_for_source('aggregate_global_zero_init', 'const zero_len = 1 - 1

struct Box {
	value int
}

struct ZeroLeading {
	z [0]int
	value int
}

struct NestedZeroLeading {
	zero ZeroLeading
	value int
}

struct ZeroLeadingConst {
	z [zero_len]int
	value int
}

__global (
	names []string
	lookup map[string]int
	box Box
	empty [0]int
	slots [2]int
	zero ZeroLeading
	nested NestedZeroLeading
	zero_slots [2]ZeroLeading
	const_empty [zero_len]int
	const_zero ZeroLeadingConst
	const_zero_slots [2]ZeroLeadingConst
)

fn main() {}
')
	assert c_code.contains('Array names = {0};')
	assert c_code.contains('map lookup = {0};')
	assert c_code.contains('names = array_new(sizeof(string), 0, 0);')
	assert c_code.contains('lookup = new_map_noscan_value(')
	assert c_code.contains('Box box = {0};')
	assert c_code.contains('i64 empty[0];')
	assert c_code.contains('i64 slots[2] = {0};')
	assert c_code.contains('\nmain__ZeroLeading zero;\n')
	assert c_code.contains('\nmain__NestedZeroLeading nested;\n')
	assert c_code.contains('\nmain__ZeroLeading zero_slots[2];\n')
	assert c_code.contains('\ni64 const_empty[0];\n')
	assert c_code.contains('\nmain__ZeroLeadingConst const_zero;\n')
	assert c_code.contains('\nmain__ZeroLeadingConst const_zero_slots[2];\n')
	assert !c_code.contains('Array names = 0;')
	assert !c_code.contains('map lookup = 0;')
	assert !c_code.contains('Box box = 0;')
	assert !c_code.contains('i64 empty[0] = {0};')
	assert !c_code.contains('ZeroLeading zero = {0};')
	assert !c_code.contains('NestedZeroLeading nested = {0};')
	assert !c_code.contains('ZeroLeading zero_slots[2] = {0};')
	assert !c_code.contains('\ni64 const_empty[0] = {0};\n')
	assert !c_code.contains('ZeroLeadingConst const_zero = {0};')
	assert !c_code.contains('ZeroLeadingConst const_zero_slots[2] = {0};')
}

// test_imported_zero_length_leading_field_global_uses_decl_only validates this v3 regression case.
fn test_imported_zero_length_leading_field_global_uses_decl_only() {
	c_code := gen_c_for_sources('imported_zero_leading_global', {
		'main.v':      'module main

import moda

__global imported moda.ImportedZero
__global imported_slots [2]moda.ImportedZero

fn main() {}
'
		'moda/moda.v': 'module moda

const zero_len = 1 - 1

pub struct ImportedZero {
	z [zero_len]int
	value int
}
'
	})
	assert c_code.contains('\nmoda__ImportedZero imported;\n')
	assert c_code.contains('\nmoda__ImportedZero imported_slots[2];\n')
	assert !c_code.contains('moda__ImportedZero imported = {0};')
	assert !c_code.contains('moda__ImportedZero imported_slots[2] = {0};')
}

fn test_exported_module_global_uses_explicit_c_name() {
	c_code := gen_c_for_sources('exported_module_global', {
		'main.v':              'module main

import counters

fn main() {
	counters.set()
}
'
		'counters/counters.v': "@[has_globals]
module counters

@[export: 'bare_counter']
__global counter = i64(0)

pub fn set() {
	counter = 1
}
"
	})
	assert c_code.contains('\ni64 bare_counter = ((i64)(0));\n'), c_code
	assert c_code.contains('\tbare_counter = 1;'), c_code
	assert !c_code.contains('counters__counter'), c_code
}

fn test_scalar_global_constant_initializer_is_emitted_at_file_scope() {
	c_code := gen_c_for_source('scalar_global_static_initializer', '__global page_size = u64(0x1000)

fn main() {
	assert page_size == 4096
}
')
	assert c_code.contains('\nu64 page_size = ((u64)(0x1000));\n'), c_code
	assert !c_code.contains('\tpage_size = (u64)(0x1000);'), c_code
}

fn test_nil_pointer_global_initializer_is_emitted_at_file_scope() {
	c_code := gen_c_for_source('nil_pointer_global_static_initializer', '__global early_state = unsafe { nil }

fn use_before_vinit() {
	early_state = voidptr(uint(0x1000))
}

fn main() {}
')
	assert c_code.contains('\nvoid* early_state = V_NULL;\n'), c_code
	assert !c_code.contains('\tearly_state = V_NULL;'), c_code
}

fn test_fixed_array_global_constant_initializer_is_emitted_at_file_scope() {
	c_code := gen_c_for_source('fixed_array_global_static_initializer', '__global table = [u32(1), 2, 3, 4]!

fn main() {
	assert table[3] == 4
}
')
	assert c_code.contains('\nu32 table[4] = {((u32)(1)), 2, 3, 4};\n'), c_code
	assert !c_code.contains('memmove(table,'), c_code
}

fn test_fixed_array_const_initializer_is_emitted_at_file_scope() {
	c_code := gen_c_for_source('fixed_array_const_static_initializer', 'const table = [u32(1), 2, 3, 4]!

fn main() {
	assert table[3] == 4
}
')
	assert c_code.contains('\nconst u32 main__table[4] = {((u32)(1)), 2, 3, 4};\n'), c_code
	assert !c_code.contains('memmove(main__table,'), c_code
}

fn test_cinit_global_keeps_linker_section_and_static_initializer() {
	c_code := gen_c_for_source('cinit_linker_section_global', "struct Request {
	id       [4]u64 = [u64(0x11), 0x22, 0x33, 0x44]!
	revision u64
	response voidptr
}


@[_linker_section: '.requests']
@[cinit]
@[export: 'boot_request']
__global (
	volatile request = Request{
		revision: 2
	}
)

fn main() {}
")
	assert c_code.contains('__attribute__ ((section (".requests"))) volatile main__Request boot_request = (main__Request){.revision = 2, .id = {((u64)(0x11)), 0x22, 0x33, 0x44}};'), c_code
	assert !c_code.contains('boot_request = ({'), c_code
	assert !c_code.contains('memmove(boot_request'), c_code
}

// test_aggregate_decl_with_scalar_zero_uses_brace_initializer validates this v3 regression case.
fn test_aggregate_decl_with_scalar_zero_uses_brace_initializer() {
	c_code := gen_c_for_source_with_scalar_zero_decl('aggregate_decl_scalar_zero', 'struct Box {
	value int
}

fn main() {
	box := Box{}
	_ = box.value
}
',
		'box', 'Box')
	assert c_code.contains('Box box = {0};'), c_code
	assert !c_code.contains('Box box = 0;')
}

// test_defer_capture_aggregate_decl_with_scalar_zero_uses_compound_literal
// validates this v3 regression case.
fn test_defer_capture_aggregate_decl_with_scalar_zero_uses_compound_literal() {
	c_code := gen_c_for_source_with_scalar_zero_decl('defer_capture_aggregate_decl_scalar_zero', 'struct Box {
	value int
}

fn main() {
	box := Box{}
	defer(fn) {
		_ = box.value
	}
}
',
		'box', 'Box')
	assert c_code.contains('box = (main__Box){0};'), c_code
	assert !c_code.contains('box = {0};')
}

fn test_initialized_thread_local_globals_keep_storage_and_constant_values() {
	c_code := gen_c_for_source('initialized_thread_locals', 'struct TlsPair {
	first i32
	second i32
}
__global test__anon_fn_tls_zero = i32(0)
__global test__anon_fn_tls_scalar = i32(17)
__global test__anon_fn_tls_fixed = [i32(19), 23, 29]!
@[cinit]
__global test__anon_fn_tls_pair = TlsPair{first: 31, second: 37}
@[cinit]
__global test__anon_fn_tls_cinit_fixed = [i32(41), 43]!
__global test__anon_fn_tls_uninitialized [3]i32
fn main() {
	_ = test__anon_fn_tls_zero
	_ = test__anon_fn_tls_scalar
	_ = test__anon_fn_tls_fixed
	_ = test__anon_fn_tls_pair
	_ = test__anon_fn_tls_cinit_fixed
	_ = test__anon_fn_tls_uninitialized
}
')
	for name, values in {
		'test__anon_fn_tls_zero':          ['0']
		'test__anon_fn_tls_scalar':        ['17']
		'test__anon_fn_tls_fixed':         ['19', '23', '29']
		'test__anon_fn_tls_pair':          ['31', '37']
		'test__anon_fn_tls_cinit_fixed':   ['41', '43']
		'test__anon_fn_tls_uninitialized': ['{0}']
	} {
		mut found := false
		for line in c_code.split_into_lines() {
			if line.starts_with('_Thread_local ') && line.contains(name) {
				found = true
				for value in values {
					assert line.contains(value), line
				}
			}
		}
		assert found, '${name}: ${c_code}'
	}
	// The hosted TinyCC fallback must initialize a fresh thread's slot too.
	assert c_code.contains('test__anon_fn_tls_scalar_initial_value')
	assert c_code.contains('test__anon_fn_tls_fixed_initial_value')
	assert c_code.contains('test__anon_fn_tls_pair_initial_value')
	assert c_code.contains('if (p) memcpy(p, &')
}
