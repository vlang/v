module main

import os
import time
import v.cmdexec
import v.util.vtest

// windows_header_macro_program returns a program whose identifiers collide with the
// macros of windef.h. `include` is the C directive that brings those macros in.
fn windows_header_macro_program(include string) string {
	return '${include}

struct Values {
	near int
	far int
	pascal int
	cdecl int
	min int
	max int
}

fn near(value int) int { return value + 1 }
fn far(value int) int { return value + 2 }
fn pascal(value int) int { return value + 3 }
fn cdecl(value int) int { return value + 4 }
fn v_near(value int) int { return value + 5 }
fn v_far(value int) int { return value + 6 }
fn v_pascal(value int) int { return value + 7 }
fn v_cdecl(value int) int { return value + 8 }
// The function-like macros reject one parameter here and two in `max`.
fn min(value int) int { return value + 9 }
fn max(value int, other int) int { return value + other + 10 }
fn v_min(value int) int { return value + 11 }
fn v_max(value int) int { return value + 12 }

fn local_values() int {
	near := 1
	far := 2
	pascal := 3
	cdecl := 4
	min := 5
	max := 6
	values := Values{near: near, far: far, pascal: pascal, cdecl: cdecl, min: min, max: max}
	return values.near + values.far + values.pascal + values.cdecl + values.min + values.max
}

fn main() {
	assert near(0) == 1
	assert far(0) == 2
	assert pascal(0) == 3
	assert cdecl(0) == 4
	assert min(0) == 9
	assert max(0, 0) == 10
	assert v_min(0) == 11
	assert v_max(0) == 12
	callbacks := [near, far, pascal, cdecl, v_near, v_far, v_pascal, v_cdecl]
	for i, callback in callbacks { assert callback(0) == i + 1 }
	min_callback := min
	max_callback := max
	assert min_callback(1) == 10
	assert max_callback(1, 2) == 13
	assert local_values() == 21
	println("ok")
}
'
}

// compile_and_run_windows_header_macro_program builds the program with the v3 backend
// only: the legacy fallback compiler prefixes main module functions with `main__` and
// would hide a bare `min(` in the v3 output.
fn compile_and_run_windows_header_macro_program(root string, include string) ! {
	source := os.join_path(root, 'main.v')
	os.write_file(source, windows_header_macro_program(include))!
	executable := os.join_path(root, 'program' + $if windows { '.exe' } $else { '' })
	compiled := cmdexec.run(@VEXE, ['-nocache', '-no-retry-compilation', '-gc', 'none', '-o',
		executable, source])
	assert compiled.exit_code == 0, compiled.output
	executed := cmdexec.run(executable, [])
	assert executed.exit_code == 0, executed.output
	assert executed.output.trim_space() == 'ok', executed.output
}

fn test_windows_header_macro_names_compile_and_run() ! {
	root := os.join_path(os.vtmp_dir(), 'windows_header_macro_names_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	// Reproduce windef.h's macros on every host so this regression runs off Windows too.
	header := os.join_path(root, 'windows_macros.h')
	os.write_file(header, '#ifndef near
#define near
#endif
#ifndef far
#define far
#endif
#ifndef pascal
#define pascal
#endif
#ifndef cdecl
#define cdecl
#endif
#ifndef min
#define min(a, b) (((a) < (b)) ? (a) : (b))
#endif
#ifndef max
#define max(a, b) (((a) > (b)) ? (a) : (b))
#endif
')!
	compile_and_run_windows_header_macro_program(root, '#include "${header.replace('\\', '/')}"')!
}

fn test_windows_header_macro_names_compile_and_run_with_the_windows_sdk() ! {
	$if !windows {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'windows_sdk_macro_names_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	// The real headers: `fn min(tree Tree)` used to fail with `macro 'min' used with too few args`.
	compile_and_run_windows_header_macro_program(root, '#include <windows.h>')!
}

enum SocketCStructMode {
	mock_hostent
	system_in6_addr
}

// socket_header_macro_program returns a program whose V identifiers collide with the
// `h_addr` and `s6_addr` compatibility macros defined by socket headers.
fn socket_header_macro_program(include string, c_mode SocketCStructMode) string {
	c_struct_decls := match c_mode {
		.mock_hostent {
			'struct C.hostent_mock {
	h_addr int
}

fn check_c_struct_fields() {
	mut h := C.hostent_mock{
		h_addr: 42
	}
	assert h.h_addr == 42
	h.h_addr = 77
	assert h.h_addr == 77
}
'
		}
		.system_in6_addr {
			'struct C.in6_addr {
	s6_addr [16]u8
}

fn check_c_struct_fields() {
	mut a := C.in6_addr{}
	a.s6_addr[0] = 9
	a.s6_addr[15] = 15
	assert a.s6_addr[0] == 9
	assert a.s6_addr[15] == 15
}
'
		}
	}
	return '${include}

enum Kind {
	h_addr
	s6_addr
}

struct Packet {
mut:
	h_addr    int
	s6_addr   int
	v_h_addr  int
	v_s6_addr int
}

fn h_addr(value int) int { return value + 1 }
fn s6_addr(value int) int { return value + 2 }
fn v_h_addr(value int) int { return value + 3 }
fn v_s6_addr(value int) int { return value + 4 }
fn main__h_addr(value int) int { return value + 5 }
fn main__s6_addr(value int) int { return value + 6 }
fn __v3_internal_symbol_macro_h_addr(value int) int { return value + 7 }
fn __v3_internal_symbol_macro_s6_addr(value int) int { return value + 8 }

fn combine(h_addr int, s6_addr int, v_h_addr int, v_s6_addr int) int {
	mut p := Packet{
		h_addr:    h_addr
		s6_addr:   s6_addr
		v_h_addr:  v_h_addr
		v_s6_addr: v_s6_addr
	}
	p.h_addr += 10
	p.s6_addr += 20
	return p.h_addr + p.s6_addr + p.v_h_addr + p.v_s6_addr
}

fn local_values() int {
	h_addr := 3
	s6_addr := 4
	v_h_addr := 5
	v_s6_addr := 6
	return combine(h_addr, s6_addr, v_h_addr, v_s6_addr)
}

${c_struct_decls}
fn main() {
	assert h_addr(0) == 1
	assert s6_addr(0) == 2
	assert v_h_addr(0) == 3
	assert v_s6_addr(0) == 4
	assert main__h_addr(0) == 5
	assert main__s6_addr(0) == 6
	assert __v3_internal_symbol_macro_h_addr(0) == 7
	assert __v3_internal_symbol_macro_s6_addr(0) == 8
	callbacks := [h_addr, s6_addr, v_h_addr, v_s6_addr, main__h_addr, main__s6_addr,
		__v3_internal_symbol_macro_h_addr, __v3_internal_symbol_macro_s6_addr]
	for i, callback in callbacks {
		assert callback(0) == i + 1
	}
	assert local_values() == 48
	assert Kind.h_addr != Kind.s6_addr
	check_c_struct_fields()
	println("ok")
}
'
}

fn compile_and_run_socket_header_macro_program(root string, include string, c_mode SocketCStructMode) ! {
	source := os.join_path(root, 'main.v')
	os.write_file(source, socket_header_macro_program(include, c_mode))!
	executable := os.join_path(root, 'program' + $if windows { '.exe' } $else { '' })
	compiled := cmdexec.run(@VEXE, ['-nocache', '-no-retry-compilation', '-gc', 'none', '-o',
		executable, source])
	assert compiled.exit_code == 0, compiled.output
	executed := cmdexec.run(executable, [])
	assert executed.exit_code == 0, executed.output
	assert executed.output.trim_space() == 'ok', executed.output
}

fn system_socket_header_includes() string {
	return $if windows {
		'#include <winsock2.h>\n#include <ws2tcpip.h>'
	} $else {
		'#include <netdb.h>\n#include <netinet/in.h>'
	}
}

fn test_socket_header_macro_names_compile_and_run() ! {
	root := os.join_path(os.vtmp_dir(), 'socket_header_macro_names_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	// Use a synthetic header so the macro collision test runs even where a platform
	// header omits one of the macros; `h_addr_list[0]` matches every platform's `h_addr`.
	header := os.join_path(root, 'socket_macros.h')
	os.write_file(header, 'struct hostent_mock {
	int h_addr_list[1];
};
#ifndef h_addr
#define h_addr h_addr_list[0]
#endif
#ifndef s6_addr
#define s6_addr __u6_addr.__u6_addr8
#endif
')!
	compile_and_run_socket_header_macro_program(root, '#include "${header.replace('\\', '/')}"',
		.mock_hostent)!
}

fn test_socket_header_macro_names_compile_and_run_with_system_headers() ! {
	root := os.join_path(os.vtmp_dir(), 'socket_system_macro_names_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	compile_and_run_socket_header_macro_program(root, system_socket_header_includes(),
		.system_in6_addr)!
}

fn test_socket_header_macro_global_names_compile_and_run() ! {
	root := os.join_path(os.vtmp_dir(), 'socket_global_macro_names_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, '${system_socket_header_includes()}

__global (
	h_addr    = 11
	s6_addr   = 22
	v_h_addr  = 33
	v_s6_addr = 44
)

fn main() {
	h_addr += 1
	s6_addr += 2
	assert h_addr == 12
	assert s6_addr == 24
	assert v_h_addr == 33
	assert v_s6_addr == 44
	println("ok")
}
')!
	executable := os.join_path(root, 'program' + $if windows { '.exe' } $else { '' })
	compiled := cmdexec.run(@VEXE, ['-nocache', '-no-retry-compilation', '-enable-globals', '-gc',
		'none', '-o', executable, source])
	assert compiled.exit_code == 0, compiled.output
	executed := cmdexec.run(executable, [])
	assert executed.exit_code == 0, executed.output
	assert executed.output.trim_space() == 'ok', executed.output
}

// Windows <inaddr.h>, included by <winsock.h> and <winsock2.h>, defines these
// lowercase `struct in_addr` member-access macros (`s_imp` is `S_un.S_un_w.s_w2`).
const in_addr_macro_names = ['s_addr', 's_host', 's_net', 's_imp', 's_impno', 's_lh']

// in_addr_macro_program returns a program whose V identifiers collide with the
// in_addr macros, and which accesses the members of the C struct `c_struct`.
fn in_addr_macro_program(include string, c_struct string) string {
	return '${include}

struct C.${c_struct} {
mut:
	s_addr u32
}

enum InAddrPart {
	s_addr
	s_host
	s_net
	s_imp
	s_impno
	s_lh
}

struct InAddrParts {
mut:
	s_addr  int
	s_host  int
	s_net   int
	s_imp   int
	s_impno int
	s_lh    int
}

fn s_addr(value int) int { return value + 1 }
fn s_host(value int) int { return value + 2 }
fn s_net(value int) int { return value + 3 }
fn s_imp(value int) int { return value + 4 }
fn s_impno(value int) int { return value + 5 }
fn s_lh(value int) int { return value + 6 }

fn sum_parts(s_addr int, s_host int, s_net int, s_imp int, s_impno int, s_lh int) int {
	mut p := InAddrParts{
		s_addr:  s_addr
		s_host:  s_host
		s_net:   s_net
		s_imp:   s_imp
		s_impno: s_impno
		s_lh:    s_lh
	}
	p.s_imp += 10
	return p.s_addr + p.s_host + p.s_net + p.s_imp + p.s_impno + p.s_lh
}

fn local_sum() int {
	s_addr := 1
	s_host := 2
	s_net := 3
	s_imp := 4
	s_impno := 5
	s_lh := 6
	return sum_parts(s_addr, s_host, s_net, s_imp, s_impno, s_lh)
}

fn c_struct_member() u32 {
	mut a := C.${c_struct}{
		s_addr: 7
	}
	a.s_addr += 0x7f000000
	return a.s_addr
}

fn main() {
	callbacks := [s_addr, s_host, s_net, s_imp, s_impno, s_lh]
	for i, callback in callbacks {
		assert callback(0) == i + 1
	}
	assert local_sum() == 31
	assert InAddrPart.s_lh != InAddrPart.s_imp
	assert "\${InAddrPart.s_impno}" == "s_impno"
	assert c_struct_member() == 0x7f000007
	println("ok")
}
'
}

fn in_addr_macro_root(name string) !string {
	root := os.join_path(os.vtmp_dir(), 'winsock_in_addr_macro_names_${name}_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root)!
	return root
}

fn compile_and_run_in_addr_macro_program(root string, program string) ! {
	source := os.join_path(root, 'main.v')
	os.write_file(source, program)!
	executable := os.join_path(root, 'program' + $if windows { '.exe' } $else { '' })
	compiled := cmdexec.run(@VEXE, ['-nocache', '-no-retry-compilation', '-gc', 'none', '-o',
		executable, source])
	assert compiled.exit_code == 0, compiled.output
	executed := cmdexec.run(executable, [])
	assert executed.exit_code == 0, executed.output
	assert executed.output.trim_space() == 'ok', executed.output
}

fn test_windows_in_addr_macro_names_are_escaped_in_generated_c() ! {
	root := in_addr_macro_root('generated')!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, in_addr_macro_program('#include <winsock2.h>', 'in_addr'))!
	c_source := os.join_path(root, 'main.c')
	compiled := cmdexec.run_in_merged_with_env(@VEXE, ['-nocache', '-os', 'windows', '-gc', 'none',
		'-o', c_source, source], '', {
		'VFLAGS': ''
	})
	assert compiled.exit_code == 0, compiled.output
	generated := os.read_file(c_source)!
	for name in in_addr_macro_names {
		escaped := '__v3_internal_symbol_macro_${name}'
		// enum value, struct field, function, parameter and local declarations
		for needle in ['InAddrPart__${escaped}', '\ti64 ${escaped};', 'i64 ${escaped}(i64 value)',
			'i64 ${escaped} = ', 'p.${escaped}'] {
			assert generated.contains(needle), '${name}: ${needle}'
		}
	}
	// No V identifier keeps a macro spelling; only the C struct members do.
	for line in generated.split_into_lines() {
		for use in bare_in_addr_macro_uses(line) {
			assert use in ['{.s_addr', 'a.s_addr'], line
		}
	}
	// The members of the C struct keep their C spelling, so the header macro applies.
	assert generated.contains('(struct in_addr){.s_addr = 7}')
	assert generated.contains('\ta.s_addr += ')
	assert generated.contains('\treturn a.s_addr;')
}

// bare_in_addr_macro_uses returns each in_addr macro name used as a C identifier
// outside string literals in `line`, with the two characters before it.
fn bare_in_addr_macro_uses(line string) []string {
	mut uses := []string{}
	mut in_string := false
	mut i := 0
	for i < line.len {
		c := line[i]
		if in_string {
			if c == `\\` {
				i++
			} else if c == `"` {
				in_string = false
			}
			i++
			continue
		}
		if c == `"` {
			in_string = true
			i++
			continue
		}
		if !(c.is_letter() || c == `_`) {
			i++
			continue
		}
		start := i
		for i < line.len && (line[i].is_alnum() || line[i] == `_`) {
			i++
		}
		if line[start..i] in in_addr_macro_names {
			prefix_start := if start >= 2 { start - 2 } else { 0 }
			uses << line[prefix_start..i]
		}
	}
	return uses
}

fn test_in_addr_macro_names_compile_and_run_with_mock_header() ! {
	root := in_addr_macro_root('mock')!
	defer { os.rmdir_all(root) or {} }
	// The same layout and macros as the Windows SDK and MinGW <inaddr.h>.
	header := os.join_path(root, 'in_addr_mock.h')
	os.write_file(header, 'struct in_addr_mock {
	union {
		struct { unsigned char s_b1, s_b2, s_b3, s_b4; } S_un_b;
		struct { unsigned short s_w1, s_w2; } S_un_w;
		unsigned int S_addr;
	} S_un;
};
#ifndef s_addr
#define s_addr  S_un.S_addr
#define s_host  S_un.S_un_b.s_b2
#define s_net   S_un.S_un_b.s_b1
#define s_imp   S_un.S_un_w.s_w2
#define s_impno S_un.S_un_b.s_b4
#define s_lh    S_un.S_un_b.s_b3
#endif
')!
	compile_and_run_in_addr_macro_program(root, in_addr_macro_program('#include "${header.replace('\\', '/')}"', 'in_addr_mock'))!
}

fn test_in_addr_macro_names_compile_and_run_with_v_defined_c_struct() ! {
	root := in_addr_macro_root('v_defined')!
	defer { os.rmdir_all(root) or {} }
	// Without a header, V defines the C struct itself; its body must use the same
	// member spelling as the accesses.
	compile_and_run_in_addr_macro_program(root, in_addr_macro_program('', 'v_in_addr'))!
}

fn test_in_addr_macro_names_compile_and_run_with_system_headers() ! {
	$if !windows {
		return
	}
	root := in_addr_macro_root('system')!
	defer { os.rmdir_all(root) or {} }
	compile_and_run_in_addr_macro_program(root, in_addr_macro_program('#include <winsock2.h>',
		'in_addr'))!
}

// run_windows_allocator_probe preserves the flags of the requested target compiler.
fn run_windows_allocator_probe(compiler string, args []string) os.Result {
	// The allocator mocks use the GCC-style C output.
	environment := if os.getenv('VFLAGS').contains('msvc') {
		{
			'VFLAGS': ''
		}
	} else {
		map[string]string{}
	}
	return cmdexec.run_in_merged_with_env(compiler, args, '', environment)
}

fn allocator_test_c_function(generated string, signature string) string {
	assert generated.contains(signature), signature
	return signature + generated.all_after(signature).all_before('\n}') + '\n}\n'
}

fn allocator_test_c_drop_helpers(generated string, names []string) string {
	mut prototypes := []string{}
	mut bodies := []string{}
	for name in names {
		prefix := 'static void __v3_ownership_drop_${name}('
		definitions := generated.split_into_lines().filter(it.starts_with(prefix)
			&& it.ends_with(' {'))
		assert definitions.len == 1, '${name}: ${definitions}'
		signature := definitions[0]
		prototypes << signature.all_before(' {') + ';\n'
		bodies << allocator_test_c_function(generated, signature)
	}
	// Nested generic helpers can precede their dependencies in generated C.
	return prototypes.join('') + bodies.join('')
}

fn allocator_test_c_struct(generated string, suffix string) string {
	for line in generated.split_into_lines() {
		if line.starts_with('struct ') && line.ends_with('${suffix} {') {
			name := line.all_after('struct ').all_before(' {')
			tail := generated.all_after(line + '\n')
			body := tail.all_before('\n}')
			closing := tail.all_after('\n}').all_before('\n')
			return 'typedef struct ${name} ${name};\n${line}\n${body}\n}${closing}\n'
		}
	}
	assert false, 'missing generated struct ${suffix}'
	return ''
}

fn allocator_test_mock_runtime(declarations string) string {
	return '#include <assert.h>
#include <stddef.h>
#include <stdbool.h>
#include <stdint.h>
#include <stdlib.h>
#include <string.h>
#ifndef V_NULL
#define V_NULL ((void*)0)
#endif
#ifndef V_ALIGNOF
#define V_ALIGNOF(x) __alignof__(x)
#endif
#define _WIN32 1
#define _aligned_malloc mock_aligned_malloc
#define _aligned_free mock_aligned_free
typedef unsigned char u8;
typedef unsigned int u32;
typedef int64_t i64;
typedef struct { void* _object; } IError;
static IError builtin__none__, builtin__error_sentinel;
// The allocator entry points ask the scoped arenas of the thread first
// (vlib/builtin/arena_notd_no_builtin_arena.c.v). This program creates none.
static u32 g_arena_hooks_ready;
static u8* (*g_arena_alloc_hook)();
static u8* (*g_arena_realloc_hook)();
static bool (*g_arena_owns_hook)();
#define atomic_load_u32(pointer) (*(pointer))
#define _unlikely_(condition) (condition)
${declarations}
static void* live[16];
static void* bases[16];
static int live_count, aligned_allocations, aligned_frees, crt_frees;
static void* _aligned_malloc(size_t size, size_t alignment) {
	if (alignment < sizeof(void*)) alignment = sizeof(void*);
	void* base = malloc(size + alignment - 1);
	assert(base != NULL && live_count < 16);
	void* pointer = (void*)(((uintptr_t)base + alignment - 1) & ~(alignment - 1));
	live[live_count] = pointer; bases[live_count++] = base;
	aligned_allocations++;
	return pointer;
}
static void _aligned_free(void* pointer) {
	if (pointer == NULL) return;
	int index = 0;
	while (index < live_count && live[index] != pointer) index++;
	assert(index < live_count);
	free(bases[index]);
	live[index] = live[--live_count]; bases[index] = bases[live_count];
	aligned_frees++;
}
static void crt_free(void* pointer) {
	for (int index = 0; index < live_count; index++) assert(live[index] != pointer);
	free(pointer); crt_frees++;
}
#define free crt_free
#define _memory_panic(where, size) abort()
static void* vcalloc(size_t size) { return _aligned_malloc(size, 1); }
'
}

fn test_windows_builtin_and_compiler_promoted_pointers_keep_the_v_allocator_family() {
	cc := os.find_abs_path_of_executable('clang') or { return }
	dir := os.join_path(os.vtmp_dir(), 'windows_pointer_allocator_${os.getpid()}')
	os.mkdir_all(dir)!
	defer { os.rmdir_all(dir) or {} }
	source := os.join_path(dir, 'main.c.v')
	c_source := os.join_path(dir, 'main.c')
	os.write_file(source, 'fn C.malloc(size uint) voidptr
fn C.free(value voidptr)
@[aligned: 64]
struct AlignedCell { value int }
struct Holder { values [2]AlignedCell }
@[aligned: 8]
struct NaturalCell { value int }
struct NaturalHolder { values [2]NaturalCell }
fn retain(mut values []AlignedCell) []AlignedCell { return values }
fn promoted() &Holder {
	holder := Holder{}
	_ := retain(mut holder.values)
	return &holder
}
fn release_natural_v(value &NaturalHolder) { unsafe { free(value) } }
fn (value &NaturalHolder) free() { unsafe { free(value) } }
fn release_natural_method(value &NaturalHolder) { unsafe { value.free() } }
fn (value &Holder) free() { unsafe { free(value) } }
fn release_method(value &Holder) { unsafe { value.free() } }
fn release_c(value &NaturalHolder) { unsafe { C.free(value) } }
fn main() {
	ordinary := unsafe { &NaturalHolder(malloc(int(sizeof(NaturalHolder)))) }
	release_natural_v(ordinary)
	seed := NaturalHolder{}
	copied := unsafe { &NaturalHolder(memdup(&seed, int(sizeof(NaturalHolder)))) }
	release_natural_method(copied)
	compiler_owned := promoted()
	release_method(compiler_owned)
	foreign := unsafe { &NaturalHolder(C.malloc(sizeof(NaturalHolder))) }
	release_c(foreign)
}
')!
	generated_result := run_windows_allocator_probe(@VEXE, ['-nocache', '-os', 'windows', '-gc',
		'none', '-manualfree', '-o', c_source, source])
	assert generated_result.exit_code == 0, generated_result.output
	generated := os.read_file(c_source)!
	allocate := allocator_test_c_function(generated, 'u8* v_malloc(i64 n) {')
	copy := allocator_test_c_function(generated, 'void* memdup(void* src, i64 sz) {')
	deallocate := allocator_test_c_function(generated, 'void v_free(void* ptr) {')
	free_impl := allocator_test_c_function(generated, 'void free_impl(void* ptr, bool use_prealloc) {')
	assert allocate.contains('_aligned_malloc(n, 1)'), allocate
	assert copy.contains('v_malloc(sz)'), copy
	assert deallocate.contains('free_impl(ptr, true)'), deallocate
	assert free_impl.contains('_aligned_free(ptr)'), free_impl
	promoted := allocator_test_c_function(generated, 'main__Holder* promoted(void) {')
	promoted_allocation := promoted.split_into_lines()[1].trim_space()
	assert promoted_allocation.contains('v3_aligned_memdup('), promoted_allocation
	assert promoted_allocation.contains('V_ALIGNOF(main__Holder)'), promoted_allocation
	// Run the emitted Windows allocator paths with CRT mocks that reject crossed
	// allocation families, without requiring a Windows SDK on the test host.
	mock_source := os.join_path(dir, 'allocator_mock.c')
	mock_binary := os.join_path(dir, 'allocator_mock.exe')
	os.write_file(mock_source, '${allocator_test_mock_runtime('typedef struct __attribute__((aligned(64))) { int values[32]; } main__Holder;
typedef struct __attribute__((aligned(8))) { int value; } main__NaturalCell;
typedef struct { main__NaturalCell values[2]; } main__NaturalHolder;
')}
${allocate}
${copy}
${free_impl}
${deallocate}
${allocator_test_c_function(generated, 'static inline void* v3_aligned_memdup(void* src, ptrdiff_t sz, size_t alignment) {')}
${allocator_test_c_function(generated, 'static inline void v3_aligned_free(void* p) {')}
${allocator_test_c_function(generated, 'void release_natural_v(main__NaturalHolder* value) {')}
${allocator_test_c_function(generated, 'void NaturalHolder__free(main__NaturalHolder* value) {')}
${allocator_test_c_function(generated, 'void release_natural_method(main__NaturalHolder* value) {')}
${allocator_test_c_function(generated, 'void Holder__free(main__Holder* value) {')}
${allocator_test_c_function(generated, 'void release_method(main__Holder* value) {')}
${allocator_test_c_function(generated, 'void release_c(main__NaturalHolder* value) {')}
int main(int argc, char** argv) {
	(void)argv;
	main__NaturalHolder seed = {{{37}}};
	main__NaturalHolder* ordinary = (main__NaturalHolder*)v_malloc(sizeof(seed));
	main__NaturalHolder* copied = (main__NaturalHolder*)memdup(&seed, sizeof(seed));
	${promoted_allocation}
	assert((uintptr_t)holder % 64 == 0);
	assert(copied->values[0].value == 37);
	if (argc == 2) { release_c((main__NaturalHolder*)ordinary); return 0; }
	if (argc == 3) { release_natural_v((main__NaturalHolder*)malloc(sizeof(seed))); return 0; }
	release_natural_v(ordinary);
	release_natural_method(copied);
	release_method(holder);
	release_c((main__NaturalHolder*)malloc(sizeof(main__NaturalHolder)));
	assert(live_count == 0 && aligned_allocations == 3 && aligned_frees == 3);
	assert(crt_frees == 1);
	return 0;
}
')!
	build := os.exec([cc, '-std=gnu11', mock_source, '-o', mock_binary])
	assert build.exit_code == 0, build.output
	run := os.exec([mock_binary])
	assert run.exit_code == 0, run.output
	for arguments in [['wrong-c-free'], ['wrong-v-free', 'extra']] {
		crossed := os.exec([mock_binary, ...arguments])
		assert crossed.exit_code != 0, 'the allocator mock accepted crossed allocation families'
	}
}

fn test_windows_implicit_pointer_sum_drops_keep_the_v_allocator_family() {
	cc := os.find_abs_path_of_executable('clang') or { return }
	dir := os.join_path(os.vtmp_dir(), 'windows_sum_pointer_allocator_${os.getpid()}')
	os.mkdir_all(dir)!
	defer { os.rmdir_all(dir) or {} }
	source := os.join_path(dir, 'main.v')
	c_source := os.join_path(dir, 'main.c')
	os.write_file(source, '@[aligned: 64]
struct AlignedCell { value int }
struct NaturalCell { value int }
type AlignedValue = int | &AlignedCell
type NaturalValue = int | &NaturalCell
struct AlignedWrapper { value AlignedValue }
type GenericAlignedValue[T] = int | &T
type GenericAlignedLayer[T] = GenericAlignedValue[T] | bool
struct GenericAlignedWrapper[T] { value GenericAlignedValue[T] }
struct GenericAlignedLayerWrapper[T] { value GenericAlignedLayer[T] }
fn implicit_aligned() {
 value := AlignedValue(&AlignedCell{value: 17})
 _ := value
}
fn implicit_natural() {
 value := NaturalValue(&NaturalCell{value: 23})
 _ := value
}
fn implicit_wrapped_aligned() {
 value := AlignedWrapper{value: AlignedValue(&AlignedCell{value: 29})}
 _ := value
}
fn implicit_borrowed_wrapper(seed &AlignedCell) {
 value := AlignedWrapper{value: AlignedValue(seed)}
 _ := value
}
fn implicit_generic_aligned() {
 value := GenericAlignedWrapper[AlignedCell]{value: GenericAlignedValue[AlignedCell](&AlignedCell{value: 41})}
 _ := value
}
fn implicit_generic_nested_aligned() {
 value := GenericAlignedLayerWrapper[AlignedCell]{value: GenericAlignedLayer[AlignedCell](GenericAlignedValue[AlignedCell](&AlignedCell{value: 43}))}
 _ := value
}
fn implicit_generic_borrowed_wrapper(seed &AlignedCell) {
 value := GenericAlignedWrapper[AlignedCell]{value: GenericAlignedValue[AlignedCell](seed)}
 _ := value
}
fn main() { implicit_aligned()
 implicit_natural()
 implicit_wrapped_aligned()
 seed := AlignedCell{value: 31}
 implicit_borrowed_wrapper(&seed)
 implicit_generic_aligned()
 implicit_generic_nested_aligned()
 implicit_generic_borrowed_wrapper(&seed) }
')!
	compiler_cc := $if windows { os.find_abs_path_of_executable('gcc') or { cc } } $else { cc }
	compiler := vtest.build_ownership_compiler(@VEXE, dir, compiler_cc)!
	result := run_windows_allocator_probe(compiler, ['-nocache', '-os', 'windows', '-gc', 'none',
		'-autofree', '-no-closures', '-o', c_source, source])
	assert result.exit_code == 0, result.output
	generated := os.read_file(c_source)!
	root_helpers := ['AlignedValue', 'NaturalValue', 'AlignedValue', 'GenericAlignedValue_AlignedCell',
		'GenericAlignedLayer_AlignedCell']
	for i, name in ['main__implicit_aligned', 'main__implicit_natural', 'main__implicit_wrapped_aligned',
		'main__implicit_generic_aligned', 'main__implicit_generic_nested_aligned'] {
		body := allocator_test_c_function(generated, 'void ${name}(void) {')
		assert body.contains('._pointer_variant_is_owned = true'), body
		assert body.count('__v3_ownership_drop_${root_helpers[i]}(') == 1, body
		assert body.count('__v3_ownership_drop_') == 1, body
		assert !body.contains('\n\tfree('), body
	}
	for name in ['AlignedValue', 'NaturalValue', 'GenericAlignedValue_AlignedCell'] {
		signature := 'static void __v3_ownership_drop_${name}(${name}* _value) {'
		body := allocator_test_c_function(generated, signature)
		assert body.contains('_pointer_variant_is_owned &&'), body
		assert body.contains('!= NULL)'), body
		assert body.count('v3_aligned_free(') == 1, body
		assert body.count('free(') == 1, body
	}
	// Run the real shared cleanup closure, including wrappers and nested sums.
	drop_helpers := allocator_test_c_drop_helpers(generated, ['AlignedCell', 'NaturalCell',
		'AlignedValue', 'NaturalValue', 'AlignedWrapper', 'GenericAlignedValue_AlignedCell',
		'GenericAlignedLayer_AlignedCell', 'GenericAlignedWrapper_AlignedCell',
		'GenericAlignedLayerWrapper_AlignedCell'])
	declarations := allocator_test_c_struct(generated, 'AlignedCell') +
		allocator_test_c_struct(generated, 'NaturalCell') +
		allocator_test_c_struct(generated, 'AlignedValue') +
		allocator_test_c_struct(generated, 'NaturalValue') +
		allocator_test_c_struct(generated, 'AlignedWrapper') +
		allocator_test_c_struct(generated, 'GenericAlignedValue_AlignedCell') +
		allocator_test_c_struct(generated, 'GenericAlignedLayer_AlignedCell') +
		allocator_test_c_struct(generated, 'GenericAlignedWrapper_AlignedCell') +
		allocator_test_c_struct(generated, 'GenericAlignedLayerWrapper_AlignedCell')
	mock_source := os.join_path(dir, 'implicit_sum_mock.c')
	mock_binary := os.join_path(dir, 'implicit_sum_mock.exe')
	os.write_file(mock_source, '${allocator_test_mock_runtime(declarations)}
${allocator_test_c_function(generated, 'u8* v_malloc(i64 n) {')}
${allocator_test_c_function(generated, 'void* memdup(void* src, i64 sz) {')}
${allocator_test_c_function(generated, 'void free_impl(void* ptr, bool use_prealloc) {')}
${allocator_test_c_function(generated, 'void v_free(void* ptr) {')}
${allocator_test_c_function(generated, 'static inline void* v3_aligned_memdup(void* src, ptrdiff_t sz, size_t alignment) {')}
${allocator_test_c_function(generated, 'static inline void v3_aligned_free(void* p) {')}
${drop_helpers}
${allocator_test_c_function(generated, 'void main__implicit_aligned(void) {')}
${allocator_test_c_function(generated, 'void main__implicit_natural(void) {')}
${allocator_test_c_function(generated, 'void main__implicit_wrapped_aligned(void) {')}
${allocator_test_c_function(generated, 'void main__implicit_borrowed_wrapper(main__AlignedCell* seed) {')}
${allocator_test_c_function(generated, 'void main__implicit_generic_aligned(void) {')}
${allocator_test_c_function(generated, 'void main__implicit_generic_nested_aligned(void) {')}
${allocator_test_c_function(generated, 'void main__implicit_generic_borrowed_wrapper(main__AlignedCell* seed) {')}
int main(void) {
 main__implicit_aligned();
 assert(live_count == 0 && aligned_allocations == 1 && aligned_frees == 1);
 main__implicit_natural();
 assert(live_count == 0 && aligned_allocations == 2 && aligned_frees == 2);
 assert(crt_frees == 0);
 main__implicit_wrapped_aligned();
 assert(live_count == 0 && aligned_allocations == 3 && aligned_frees == 3);
 main__AlignedCell seed = {.value = 31};
 main__implicit_borrowed_wrapper(&seed);
 assert(seed.value == 31 && live_count == 0 && aligned_allocations == 3 && aligned_frees == 3);
 assert(crt_frees == 0);
 main__implicit_generic_aligned();
 assert(live_count == 0 && aligned_allocations == 4 && aligned_frees == 4);
 main__implicit_generic_nested_aligned();
 assert(live_count == 0 && aligned_allocations == 5 && aligned_frees == 5);
 main__implicit_generic_borrowed_wrapper(&seed);
 assert(seed.value == 31 && live_count == 0 && aligned_allocations == 5 && aligned_frees == 5);
 assert(crt_frees == 0);
 return 0;
}
')!
	build := os.exec([cc, '-std=gnu11', mock_source, '-o', mock_binary])
	assert build.exit_code == 0, build.output
	run := os.exec([mock_binary])
	assert run.exit_code == 0, run.output
}

fn test_windows_file_and_console_outputs_match_sdk_pointer_types() ! {
	cc_name := $if windows { 'gcc' } $else { 'x86_64-w64-mingw32-gcc' }
	cc := os.find_abs_path_of_executable(cc_name) or { return }
	root := os.join_path(os.vtmp_dir(), 'windows_sdk_outputs_${os.getpid()}_${time.now().unix_nano()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	v_args := ['-gc', 'none', '-nocache', '-os', 'windows', '-arch', 'amd64']
	cc_args := ['-std=gnu11', '-Werror=incompatible-pointer-types', '-fsyntax-only']
	// MinGW checks the generated C with its own SDK and CRT.
	environment := if os.getenv('VFLAGS').contains('msvc') {
		{
			'VFLAGS': ''
		}
	} else {
		map[string]string{}
	}
	// vmcp also captures compiler output through ReadFile.
	vmcp_c := os.join_path(root, 'vmcp.c')
	vmcp := cmdexec.run_in_merged_with_env(@VEXE, [...v_args, '-o', vmcp_c,
		os.join_path(@VEXEROOT, 'cmd', 'tools', 'vmcp')], '', environment)
	assert vmcp.exit_code == 0, vmcp.output
	vmcp_checked := os.exec([cc, ...cc_args, '-I',
		os.join_path(@VEXEROOT, 'thirdparty', 'mbedtls', 'include'), '-I',
		os.join_path(@VEXEROOT, 'thirdparty', 'vschannel'), vmcp_c])
	assert vmcp_checked.exit_code == 0, vmcp_checked.output

	source := os.join_path(root, 'probe.c.v')
	generated := os.join_path(root, 'probe.c')
	os.write_file(source, 'module main
#include <windows.h>
import os
import readline
import term.ui

fn main() {
	mut process := os.new_process("unused")
	process.set_redirect_stdio()
	process.stdin_write("x")

	mut reader := readline.Readline{}
	reader.enable_raw_mode()
	reader.disable_raw_mode()

	mut console := ui.init(ui.Config{})
	console.run() or {}

	mut fifo := os.fifo_client("unused")!
	fifo.write([u8(1)])!
	mut buffer := []u8{len: 1}
	fifo.read(mut buffer)!
	fifo.close()
}
')!
	compiled := cmdexec.run_in_merged_with_env(@VEXE, [...v_args, '-o', generated, source], '', environment)
	assert compiled.exit_code == 0, compiled.output
	checked := os.exec([cc, ...cc_args, generated])
	assert checked.exit_code == 0, checked.output
}
