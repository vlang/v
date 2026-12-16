module main

import os
import v.cmdexec

// Translated C offsets a `voidptr` by bytes with `+=` and `-=`. C has no
// arithmetic on `void*`: GCC, Clang and TinyCC accept it as an extension, MSVC
// rejects it (C2036), so cgen must offset through `u8*`.
const translated_voidptr_offset_source = '@[translated]
module main

struct Holder {
mut:
	p voidptr
}

fn offset_local(p voidptr, n int) {
	mut raw := p
	raw += n
	raw -= true
	println(raw)
}

fn offset_field(mut h Holder) {
	h.p += 4
	h.p -= u8(2)
}

fn offset_elements(p voidptr) {
	mut values := [p]
	values[0] += 2
	mut fixed := [p, p]!
	fixed[1] -= 1
	mut slots := {
		"a": p
	}
	slots["a"] += 3
	mut slot := unsafe { &fixed[0] }
	unsafe {
		slot[0] += 1
	}
	println(values[0] == fixed[1])
	println(slots.len)
}

fn main() {
	x := 0
	offset_local(unsafe { voidptr(&x) }, 1)
	mut h := Holder{}
	offset_field(mut h)
	offset_elements(unsafe { voidptr(&x) })
}
'

fn test_translated_voidptr_offsets_use_byte_pointers() ! {
	root := os.join_path(os.vtmp_dir(), 'translated_voidptr_offset_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'input.v')
	generated := os.join_path(root, 'output.c')
	os.write_file(source, translated_voidptr_offset_source)!
	compiled := cmdexec.run(@VEXE, ['-gc', 'none', '-nocache', '-o', generated, source])
	assert compiled.exit_code == 0, compiled.output
	c := os.read_file(generated)!
	local := translated_voidptr_fn_body(c, 'offset_local')
	assert local.count('(u8*)(') == 2, local
	field := translated_voidptr_fn_body(c, 'offset_field')
	assert field.count('(u8*)(') == 2, field
	elements := translated_voidptr_fn_body(c, 'offset_elements')
	// The dynamic array, fixed array, map value and pointer index updates.
	assert elements.count('(u8*)(') == 4, elements
	cc := os.find_abs_path_of_executable('cc') or { return }
	mut cc_args := ['-std=gnu11', '-fsyntax-only']
	if os.exec([cc, '--version']).output.contains('clang') {
		cc_args << ['-Wno-everything', '-Wpointer-arith', '-Werror=pointer-arith']
	} else {
		cc_args << ['-Wpointer-arith', '-Werror=pointer-arith']
	}
	checked := os.exec([cc, ...cc_args, generated])
	assert checked.exit_code == 0, checked.output
}

fn translated_voidptr_fn_body(c string, name string) string {
	assert c.contains('void ${name}('), 'missing generated function ${name}'
	return c.all_after_last('void ${name}(').all_after('{').all_before('\n}')
}

const auxiliary_c_struct_root = os.join_path(os.vtmp_dir(), 'auxiliary_c_struct_${os.getpid()}')

// A Windows `clang` usually targets the MSVC ABI, which V cannot build Windows
// programs with, so the fixtures use the MinGW gcc there.
const c_struct_fixture_cc = $if windows { 'gcc' } $else { 'clang' }

fn testsuite_begin() {
	if os.exists(auxiliary_c_struct_root) {
		os.rmdir_all(auxiliary_c_struct_root)!
	}
}

fn testsuite_end() {
	os.rmdir_all(auxiliary_c_struct_root) or {}
}

fn run_c_struct_fixture(source string, flags []string) !string {
	binary := os.join_path(os.dir(source), 'main')
	// An explicit C backend keeps the translation unit used for the executable.
	mut compiler_flags := ['-nocache', '-b', 'c']
	$if linux {
		if os.getenv('GITHUB_JOB') in ['sanitize-address-clang-without-gc', 'sanitize-memory-clang'] {
			compiler_flags << ['-gc', 'none']
			$if glibc ? {
				compiler_flags << '-glibc'
			}
		}
	}
	result := cmdexec.run(@VEXE, [...compiler_flags, ...flags, '-o', binary, 'run', source])
	if result.exit_code != 0 {
		return error(result.output)
	}
	return '${binary}.c'
}

fn test_unreferenced_c_struct_binding_does_not_redefine_header_type() ! {
	root := os.join_path(os.vtmp_dir(), 'unreferenced_c_struct_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, 'import net as _
struct C.pollfd {
mut:
 fd i32
 events i16
 revents i16
}
struct C.UnusedInner { value int }
struct C.UnusedOuter { items [1]C.UnusedInner }
struct C.AliasOnly { value int }
type AliasOnlyArray = [1]C.AliasOnly
struct C.UsedInner { value int }
struct C.UsedOuter { items [1]C.UsedInner }
struct C.KeptLayout { value int }
struct C.DirectLayout { value int }
struct C.SizeOnlyLayout { value i64 }
struct C.OffsetOnlyLayout { prefix u8 value i64 }
struct Holder { items [1]C.KeptLayout }
fn main() {
 assert sizeof(C.SizeOnlyLayout) == sizeof(i64)
 assert __offsetof(C.OffsetOnlyLayout, value) >= 1
 direct := C.DirectLayout{7}
 assert direct.value == 7
 used := C.UsedOuter{}
 assert used.items[0].value == 0
 holder := Holder{}
 assert holder.items[0].value == 0
}')!
	output := run_c_struct_fixture(source, [])!
	generated := os.read_file(output)!
	assert !generated.contains('struct pollfd {')
	assert !generated.contains('UnusedInner')
	assert !generated.contains('UnusedOuter')
	assert generated.contains('struct AliasOnly {')
	assert generated.contains('struct UsedInner {')
	assert generated.contains('struct UsedOuter {')
	assert generated.contains('struct KeptLayout {')
	assert generated.contains('struct DirectLayout {')
	assert generated.contains('struct SizeOnlyLayout {')
	assert generated.contains('struct OffsetOnlyLayout {')
}

fn auxiliary_c_struct_declarations() !string {
	root := auxiliary_c_struct_root
	checked := os.join_path(root, 'checked.c')
	if os.is_file(checked) {
		return os.read_file(checked)
	}
	os.mkdir_all(root)!
	source := os.join_path(root, 'main.v')
	os.write_file(source, '
struct C.OptionalItem { value int }
struct C.UnusedAliasItem { value int }
type MaybeItem = ?C.OptionalItem
type UnusedAlias = C.UnusedAliasItem

struct C.CallbackItem { value int }
struct C.UnusedCallbacks { cb fn (&C.CallbackItem) }

struct C.UnusedOptionalFieldItem { value int }
struct C.UnusedOptionalFields { item ?C.UnusedOptionalFieldItem }
struct C.UsedOptionalFieldItem { value int }
struct C.UsedOptionalFields { item ?C.UsedOptionalFieldItem }
struct OptionalFieldHolder { item C.UsedOptionalFields }

struct C.GlobalItem { value int }
__global C.items [1]C.GlobalItem

fn main() {}
')!
	output := run_c_struct_fixture(source, ['-enable-globals', '-cc', c_struct_fixture_cc])!
	// Share the C only after the fixture has also linked and run.
	os.mv(output, checked)!
	return os.read_file(checked)
}

fn check_auxiliary_c_struct_declarations(retained []string, omitted []string) ! {
	generated := auxiliary_c_struct_declarations()!
	for name_to_keep in retained {
		assert generated.contains('struct ${name_to_keep} {'), name_to_keep
	}
	for name_to_omit in omitted {
		assert !generated.contains(name_to_omit), name_to_omit
	}
}

fn test_unused_optional_aliases_keep_c_payloads() ! {
	check_auxiliary_c_struct_declarations(['OptionalItem'], ['UnusedAliasItem'])!
}

fn test_unused_c_struct_callbacks_do_not_emit_signatures() ! {
	check_auxiliary_c_struct_declarations([], ['CallbackItem', 'UnusedCallbacks'])!
}

fn test_unused_c_struct_optional_fields_do_not_emit_payloads() ! {
	check_auxiliary_c_struct_declarations(['UsedOptionalFieldItem', 'UsedOptionalFields'],
		['UnusedOptionalFieldItem', 'UnusedOptionalFields'])!
}

fn test_unused_c_global_fixed_array_keeps_element_layout() ! {
	check_auxiliary_c_struct_declarations(['GlobalItem'], [])!
}

fn test_empty_interface_stringification_omits_unused_c_layouts() ! {
	root := os.join_path(os.vtmp_dir(), 'interface_c_struct_${os.getpid()}')
	os.mkdir_all(root)!
	defer {
		os.rmdir_all(root) or {}
	}
	source := os.join_path(root, 'main.v')
	os.write_file(source, 'struct C.UnusedInterfaceLayout { value int }
struct C.BoxedInterfaceLayout { value int }
interface Empty {}
struct Plain { value int }
fn main() {
	plain := Empty(Plain{7})
	assert "\${plain}".contains("Plain")
	assert plain is Plain
	boxed := Empty(C.BoxedInterfaceLayout{11})
	assert "\${boxed}".contains("BoxedInterfaceLayout")
	assert boxed is C.BoxedInterfaceLayout
}')!
	output := run_c_struct_fixture(source, ['-cc', c_struct_fixture_cc])!
	generated := os.read_file(output)!
	assert !generated.contains('UnusedInterfaceLayout')
	assert generated.contains('struct BoxedInterfaceLayout {')
}
