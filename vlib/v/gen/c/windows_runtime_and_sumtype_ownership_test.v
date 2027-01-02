module main

import os
import time
import v.cmdexec
import v.modulecache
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
fn __internal_symbol_macro_h_addr(value int) int { return value + 7 }
fn __internal_symbol_macro_s6_addr(value int) int { return value + 8 }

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
	assert __internal_symbol_macro_h_addr(0) == 7
	assert __internal_symbol_macro_s6_addr(0) == 8
	callbacks := [h_addr, s6_addr, v_h_addr, v_s6_addr, main__h_addr, main__s6_addr,
		__internal_symbol_macro_h_addr, __internal_symbol_macro_s6_addr]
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
		escaped := '__internal_symbol_macro_${name}'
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
		prefix := 'static void __v_ownership_drop_${name}('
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
	assert promoted_allocation.contains('v_aligned_memdup('), promoted_allocation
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
${allocator_test_c_function(generated, 'static inline void* v_aligned_memdup(void* src, ptrdiff_t sz, size_t alignment) {')}
${allocator_test_c_function(generated, 'static inline void v_aligned_free(void* p) {')}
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

const ownership_build_dir = os.join_path(os.vtmp_dir(), 'sum_ownership_${os.getpid()}_${time.now().unix_nano()}')

fn testsuite_end() {
	os.rmdir_all(ownership_build_dir) or {}
}

// Both sum type probes can reuse the same private compiler when the runner supplies none.
fn sum_ownership_compiler(cc string) !string {
	os.mkdir_all(ownership_build_dir)!
	return vtest.build_ownership_compiler(@VEXE, ownership_build_dir, cc)
}

fn test_sum_storage_acquires_only_active_literal_and_shares_cleanup() {
	if vtest.windows_job_repeats_the_gcc_job() {
		return
	}
	// A Windows `clang` usually targets the MSVC ABI, which V cannot build Windows
	// programs with, so use the MinGW gcc there.
	cc := os.find_abs_path_of_executable($if windows { 'gcc' } $else { 'clang' }) or { return }
	dir := os.join_path(os.vtmp_dir(), 'sum_storage_cleanup_${os.getpid()}')
	os.mkdir_all(dir)!
	defer { os.rmdir_all(dir) or {} }
	compiler := sum_ownership_compiler(cc)!
	source := os.join_path(dir, 'main.v')
	os.write_file(source, 'type Choice = int | string | []int | []string | Box[[2]string]
type Nested = Choice | bool
type Box[T] = T | int
type ChoiceAlias = Choice
@[packed]
struct PackedChoice {
 prefix u8
mut:
 choice Choice
}
@[packed]
struct PackedAlias {
 prefix u8
mut:
 choice ChoiceAlias
}
fn replacement_index(mut calls []int) int {
 calls[0]++
 return 0
}
fn boxed() Box[[2]string] { return 17 }
fn scalar() Choice { return Choice(17) }
fn slice_value() Choice {
	values := [1, 2, 3]
	return Choice(values[1..])
}
fn nested_slice() Nested {
	values := ["first", "second"]
	return Nested(Choice(values[1..]))
}
fn unknown(value Choice) Choice { return value }
fn acquired() Choice { return unknown(Choice([4, 5])) }
fn unknown_nested(value Nested) Nested { return value }
fn acquired_nested() Nested { return unknown_nested(nested_slice()) }
fn main() {
	mut packed := PackedChoice{prefix: 3, choice: Choice("old".clone())}
	packed.choice = Choice(19)
	assert (packed.choice as int) == 19
	packed.choice = Choice("replacement".clone())
	assert (packed.choice as string) == "replacement"
	assert packed.prefix == 3
	mut alias_value := PackedAlias{prefix: 5, choice: ChoiceAlias(Choice("alias".clone()))}
	alias_value.choice = ChoiceAlias(Choice(23))
	assert (Choice(alias_value.choice) as int) == 23
	assert alias_value.prefix == 5
	mut items := [PackedChoice{prefix: 7, choice: Choice("indexed".clone())}]
	mut calls := [0]
	items[replacement_index(mut calls)].choice = Choice(29)
	assert calls[0] == 1
	assert items[0].prefix == 7 && (items[0].choice as int) == 29
	spawn boxed()
	assert (boxed() as int) == 17
	assert (scalar() as int) == 17
	assert (slice_value() as []int) == [2, 3]
	nested := nested_slice() as Choice
	assert (nested as []string) == ["second"]
	assert (acquired() as []int) == [4, 5]
	dynamic := acquired_nested() as Choice
	assert (dynamic as []string) == ["second"]
	assert (unknown(Choice("text")) as string) == "text"
}')!
	// Older gcc has no `-fsanitize-trap=`, and without trap mode gcc links
	// libubsan, which MinGW does not ship.
	sanitize := $if windows {
		'-fsanitize=alignment -fsanitize-undefined-trap-on-error'
	} $else {
		'-fsanitize=alignment -fsanitize-trap=alignment'
	}
	// C-only output and native builds must use the same runtime and libc.
	mut build_args := ['-nocache', '-b', 'c', '-gc', 'none', '-cc', cc, '-cflags', sanitize, '-d',
		'no_backtrace', '-d', 'no_segfault_handler']
	$if linux && glibc ? {
		build_args << '-glibc'
	} $else $if linux && musl ? {
		build_args << '-musl'
	}
	modes := ['-ownership', '-autofree']
	mut checked_c := map[string]string{}
	for jobs in ['1', '2'] {
		environment := {
			'VJOBS': jobs
		}
		// Build the two modes independently, keeping each executable for its second run.
		mut builds := []thread os.Result{}
		for mode in modes {
			binary := os.join_path(dir, 'program${mode}')
			mut args := [...build_args, mode, '-o']
			if jobs == '1' {
				args << [binary, 'run', source]
			} else {
				args << ['${binary}.c', source]
			}
			builds << spawn cmdexec.run_in_merged_with_env(compiler, args, dir, environment)
		}
		for i, build in builds.wait() {
			mode := modes[i]
			label := 'VJOBS=${jobs} ${mode}'
			assert build.exit_code == 0, '${label}: ${build.output}'
			binary := os.join_path(dir, 'program${mode}')
			c_file := '${binary}.c'
			mut csrc := os.read_file(c_file)!
			if jobs == '1' {
				checked_c[mode] = csrc
			} else if csrc != '' && csrc == checked_c[mode] {
				// Keep a fresh alignment-sanitized execution for each worker setting.
				executable := binary + $if windows { '.exe' } $else { '' }
				run := cmdexec.run_in_merged_with_env(executable, [], dir, environment)
				assert run.exit_code == 0, '${label}: ${run.output}'
			} else {
				run := cmdexec.run_in_merged_with_env(compiler, [...build_args, mode, '-o', binary,
					'run', source], dir, environment)
				assert run.exit_code == 0, '${label}: ${run.output}'
				csrc = os.read_file(c_file)!
			}
			// The known scalar payload must bypass unrelated array variants entirely.
			assert csrc.contains('scalar(void) {')
			scalar := csrc.all_after('scalar(void) {').all_before('\n}')
			assert scalar.len > 0
			assert !scalar.contains('owned_sum_array_escape'), scalar
			assert !scalar.contains('is_slice_view'), scalar
			// Serial and parallel support lanes must both enroll transformed cleanup sites.
			lines := csrc.split_into_lines()
			helpers := lines.filter(it.starts_with('static void __v_ownership_drop_'))
			// Match whole helper names: `__v_ownership_drop_PackedChoice(` also contains `Choice(`.
			assert helpers.filter(it.contains('__v_ownership_drop_Choice(')).len == 2, 'VJOBS=${jobs} ${mode}: ${helpers}'
			assert helpers.filter(it.contains('__v_ownership_drop_Nested(')).len == 2, 'VJOBS=${jobs} ${mode}: ${helpers}'
			if mode == '-autofree' {
				// Autofree also releases owned aggregates, such as the elements of `items`.
				assert helpers.filter(it.contains('__v_ownership_drop_PackedChoice(')).len == 2, 'VJOBS=${jobs} ${mode}: ${helpers}'
			}
			// Aggregate helpers must reuse the shared sum cleanup, not expand the variants.
			for name in ['PackedChoice', 'PackedAlias'] {
				signature := lines.filter(it.starts_with('static void __v_ownership_drop_${name}(')
					&& it.ends_with(' {'))
				if signature.len == 0 {
					continue
				}
				body := csrc.all_after(signature[0]).all_before('\n}')
				assert body.contains('__v_ownership_drop_Choice('), body
				assert !body.contains('switch'), body
			}
			sum_header := lines.filter(it.starts_with('struct Box'))
			assert sum_header.len == 1, sum_header.str()
			sum_c_type := sum_header[0].all_after('struct ').all_before(' {')
			assert helpers.filter(it.contains('(${sum_c_type}* _value)')).len == 2, 'VJOBS=${jobs} ${mode}: ${helpers}'
			detached := lines.filter(it.starts_with('static void __v_detached_ownership_drop_'))
			assert detached.filter(it.contains('(${sum_c_type}* _value)')).len == 2, 'VJOBS=${jobs} ${mode}: ${detached}'
		}
	}
}

fn test_windows_implicit_pointer_sum_drops_keep_the_v_allocator_family() {
	if vtest.windows_job_repeats_the_gcc_job() {
		return
	}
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
	compiler := sum_ownership_compiler(compiler_cc)!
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
		assert body.count('__v_ownership_drop_${root_helpers[i]}(') == 1, body
		assert body.count('__v_ownership_drop_') == 1, body
		assert !body.contains('\n\tfree('), body
	}
	for name in ['AlignedValue', 'NaturalValue', 'GenericAlignedValue_AlignedCell'] {
		signature := 'static void __v_ownership_drop_${name}(${name}* _value) {'
		body := allocator_test_c_function(generated, signature)
		assert body.contains('_pointer_variant_is_owned &&'), body
		assert body.contains('!= NULL)'), body
		assert body.count('v_aligned_free(') == 1, body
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
#define vcalloc_noscan vcalloc
${allocator_test_c_function(generated, 'u8* malloc_noscan(i64 n) {')}
${allocator_test_c_function(generated, 'void* memdup_noscan(void* src, i64 sz) {')}
${allocator_test_c_function(generated, 'void free_impl(void* ptr, bool use_prealloc) {')}
${allocator_test_c_function(generated, 'void v_free(void* ptr) {')}
${allocator_test_c_function(generated, 'static inline void* v_aligned_memdup(void* src, ptrdiff_t sz, size_t alignment) {')}
${allocator_test_c_function(generated, 'static inline void v_aligned_free(void* p) {')}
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

// The headerless and non-Windows probes use the default compiler when MSVC is inherited.
fn winapi_names_compile(args []string) os.Result {
	environment := if os.getenv('VFLAGS').contains('msvc') {
		{
			'VFLAGS': ''
		}
	} else {
		map[string]string{}
	}
	return cmdexec.run_in_merged_with_env(@VEXE, args, '', environment)
}

// winapi_names_project writes a program that links C functions of its own which
// share their names with Win32 APIs. The object ships no header, so V writes their
// prototypes itself.
fn winapi_names_project(name string) !string {
	root := os.join_path(os.vtmp_dir(), 'c_extern_winapi_names_${name}_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root)!
	os.write_file(os.join_path(root, 'v.mod'), "Module {\n\tname: 'winapi_names'\n}\n")!
	os.write_file(os.join_path(root, 'winapi_names.c'), 'int Sleep(int ms) { return ms + 1; }
int CloseHandle(int handle) { return handle * 2; }
int CreateFile(int flags) { return flags + 100; }
int GetFileInformationByHandle(void* handle, void* information) { return 42; }
')!
	os.write_file(os.join_path(root, 'main.v'), 'module main

#flag @VMODROOT/winapi_names.o

fn C.Sleep(ms int) int
fn C.CloseHandle(handle int) int
fn C.CreateFile(flags int) int
fn C.GetFileInformationByHandle(handle voidptr, information voidptr) i32

fn main() {
	println(C.Sleep(41))
	println(C.CloseHandle(21))
	println(C.CreateFile(1))
	println(C.GetFileInformationByHandle(unsafe { nil }, unsafe { nil }))
	create_file := voidptr(&C.CreateFile)
	println(create_file != unsafe { nil })
}
')!
	return root
}

fn test_program_owned_winapi_names_keep_their_meaning_off_windows() {
	root := winapi_names_project('generated')!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	targets := ['linux', 'macos']
	mut builds := []thread os.Result{}
	for target_os in targets {
		c_source := os.join_path(root, '${target_os}.c')
		builds << spawn winapi_names_compile(['-nocache', '-os', target_os, '-gc', 'none', '-o',
			c_source, source])
	}
	for i, result in builds.wait() {
		target_os := targets[i]
		c_source := os.join_path(root, '${target_os}.c')
		assert result.exit_code == 0, result.output
		generated := os.read_lines(c_source)!
		// These program-owned names have no Win32 calling convention or suffix.
		for line in ['int Sleep(int ms);', 'int CloseHandle(int handle);', 'int CreateFile(int flags);',
			'i32 GetFileInformationByHandle(void* handle, void* information);',
			'\tprintln(int__str(CreateFile(1)));', '\tvoid* create_file = CreateFile;'] {
			assert line in generated, '${target_os}: ${line}'
		}
	}
}

fn test_windows_winapi_names_respect_sdk_ownership_and_headerless_prototypes() {
	root := os.join_path(os.vtmp_dir(), 'c_extern_real_winapi_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }

	// Windows owns these API names. Unlike the Unix custom-symbol fixture above,
	// these declarations and calls match the SDK ABI and can be syntax checked.
	program := 'module main

fn C.Sleep(ms u32)
fn C.CloseHandle(handle voidptr) i32
fn C.CreateFile(name &u16, desired_access u32, share_mode u32, security voidptr,
	creation u32, flags u32, template_file voidptr) voidptr
fn C.GetFileInformationByHandle(handle voidptr, information voidptr) i32

fn main() {
	C.Sleep(1)
	C.CloseHandle(unsafe { nil })
	C.GetFileInformationByHandle(unsafe { nil }, unsafe { nil })
	file := C.CreateFile(unsafe { nil }, 0, 0, unsafe { nil }, 3, 0, unsafe { nil })
	println(file == unsafe { nil })
	file_proc := voidptr(&C.CreateFile)
	println(file_proc != unsafe { nil })
}
'
	variants := [false, true]
	mut commands := [][]string{}
	for with_headers in variants {
		source := os.join_path(root, 'main_${with_headers}.c.v')
		os.write_file(source, if with_headers {
			'#include <windows.h>\n' + program
		} else {
			program
		})!
		c_source := os.join_path(root, 'windows_${with_headers}.c')
		mut args := ['-nocache', '-os', 'windows', '-gc', 'none']
		if !with_headers {
			// The Windows overflow reporter includes the SDK; disable it to exercise
			// the headerless declarations independently of that runtime helper.
			args << ['-d', 'no_segfault_handler']
		}
		args << ['-o', c_source, source]
		commands << args
	}
	mut builds := []thread os.Result{}
	for args in commands {
		builds << spawn winapi_names_compile(args)
	}
	for i, result in builds.wait() {
		with_headers := variants[i]
		c_source := os.join_path(root, 'windows_${with_headers}.c')
		assert result.exit_code == 0, result.output
		generated := os.read_lines(c_source)!
		for declaration in ['void WINAPI Sleep(u32 ms);', 'i32 WINAPI CloseHandle(void* handle);',
			'void* WINAPI CreateFileW(u16* name, u32 desired_access, u32 share_mode, void* security, ' +
				'u32 creation, u32 flags, void* template_file);',
			'i32 WINAPI GetFileInformationByHandle(void* handle, void* information);'] {
			assert (declaration in generated) == !with_headers, '${with_headers}: ${declaration}'
		}
		assert generated.any(it.starts_with('\tvoid* file = CreateFileW(')), c_source
		assert '\tvoid* file_proc = CreateFileW;' in generated, c_source
		cc_name := $if windows { 'gcc' } $else { 'x86_64-w64-mingw32-gcc' }
		if cc := os.find_abs_path_of_executable(cc_name) {
			checked := os.exec([cc, '-fsyntax-only', c_source])
			assert checked.exit_code == 0, checked.output
		}
	}
}

fn test_program_links_its_own_c_functions_named_like_win32_apis() {
	$if windows {
		// <windows.h> is part of every Windows translation unit and owns these names.
		return
	}
	// Each build writes its own winapi_names.o.
	native_root := winapi_names_project('linked_native')!
	defer { os.rmdir_all(native_root) or {} }
	cross_root := winapi_names_project('linked_cross')!
	defer { os.rmdir_all(cross_root) or {} }
	roots := [native_root, cross_root]
	modes := ['native', 'cross']
	mut builds := []thread os.Result{}
	// Portable output must also keep these program-owned declarations outside
	// Windows guards, or compiling the generated C loses their prototypes.
	for i, mode in modes {
		root := roots[i]
		executable := os.join_path(root, 'program_${mode}')
		mut args := ['-nocache', '-gc', 'none']
		if mode == 'cross' {
			args << '-cross'
		}
		args << ['-o', executable, os.join_path(root, 'main.v')]
		builds << spawn winapi_names_compile(args)
	}
	for i, build in builds.wait() {
		mode := modes[i]
		executable := os.join_path(roots[i], 'program_${mode}')
		assert build.exit_code == 0, '${mode}: ${build.output}'
		run := os.exec([executable])
		assert run.exit_code == 0, '${mode}: ${run.output}'
		assert run.output.split_into_lines() == ['42', '42', '101', '42', 'true'], '${mode}: ${run.output}'
	}
}

fn test_main_functions_compile_with_windows_header_macros() {
	// A Windows `clang` usually targets the MSVC ABI, which V cannot build Windows
	// programs with, so use the MinGW gcc there.
	cc := os.find_abs_path_of_executable($if windows { 'gcc' } $else { 'clang' }) or { return }
	dir := os.join_path(os.vtmp_dir(), 'windows_macro_functions_${os.getpid()}')
	os.mkdir_all(dir)!
	defer { os.rmdir_all(dir) or {} }
	source := os.join_path(dir, 'main.v')
	binary := os.join_path(dir, if os.user_os() == 'windows' { 'main.exe' } else { 'main' })
	os.write_file(source, 'fn near(a f64, b f64) bool { return a - b < 0.001 && b - a < 0.001 }
fn far(a int) int { return a + 1 }
fn pascal(a int) int { return a + 2 }
fn cdecl(a int) int { return a + 3 }
fn small(a int) int { return a + 4 }
struct Sizes { small u32 hyper u32 }
fn total(small u32, hyper u32) u32 { sizes := Sizes{ small: small, hyper: hyper } return sizes.small + sizes.hyper }
fn main__near(a f64, b f64) bool { return a + b > 10.0 }
fn main__far(a int) int { return a + 101 }
fn main__pascal(a int) int { return a + 102 }
fn main__cdecl(a int) int { return a + 103 }
fn __internal_symbol_macro_far(a int) int { return a + 201 }
fn apply(callback fn (int) int, value int) int { return callback(value) }
fn apply_near(callback fn (f64, f64) bool) bool { return callback(1.0, 1.0005) }
fn main() {
	assert near(1.0, 1.0005)
	assert far(1) == 2
	assert pascal(1) == 3
	assert cdecl(1) == 4
	assert small(1) == 5
	assert total(2, 3) == 5
	hyper := u64(7)
	assert hyper == 7
	assert apply_near(near)
	assert apply(far, 2) == 3
	assert apply(pascal, 2) == 4
	assert apply(cdecl, 2) == 5
	assert !main__near(1.0, 1.0005)
	assert main__far(1) == 102
	assert main__pascal(1) == 103
	assert main__cdecl(1) == 104
	assert !apply_near(main__near)
	assert apply(main__far, 2) == 103
	assert apply(main__pascal, 2) == 104
	assert apply(main__cdecl, 2) == 105
	assert __internal_symbol_macro_far(1) == 202
	assert apply(__internal_symbol_macro_far, 2) == 203
	println("ok")
}
')!
	compiled := os.exec([@VEXE, '-nocache', '-gc', 'none', '-cc', cc, '-cflags',
		'-Dnear= -Dfar= -Dpascal=__stdcall -Dcdecl= -Dsmall=char -Dhyper=double', '-o', binary,
		source])
	assert compiled.exit_code == 0, compiled.output
	ran := os.exec([binary])
	assert ran.exit_code == 0, ran.output
	assert ran.output.trim_space() == 'ok', ran.output
}

// run_windows_stack_probe preserves the flags of the requested target compiler.
fn run_windows_stack_probe(args []string) os.Result {
	// The generated C is checked against the MinGW SDK.
	environment := if os.getenv('VFLAGS').contains('msvc') {
		{
			'VFLAGS': ''
		}
	} else {
		map[string]string{}
	}
	return cmdexec.run_in_merged_with_env(@VEXE, args, '', environment)
}

const mock_windows_stack_overflow_api = r'
#define WINAPI
#define CALLBACK
#define NULL ((void*)0)
#define EXCEPTION_STACK_OVERFLOW 0xC00000FD
#define EXCEPTION_CONTINUE_SEARCH 0
#define STD_ERROR_HANDLE ((DWORD)-12)
typedef unsigned long ULONG;
typedef unsigned long DWORD;
typedef ULONG* PULONG;
typedef int BOOL;
typedef long LONG;
typedef void (*FARPROC)(void);
typedef struct { DWORD ExceptionCode; } EXCEPTION_RECORD;
typedef struct { EXCEPTION_RECORD* ExceptionRecord; } EXCEPTION_POINTERS;
static int mock_reservations;
static int mock_registrations;
static LONG (*mock_handler)(EXCEPTION_POINTERS*);
static int mock_writes;
static int mock_message_matches;
static int mock_terminations;
static unsigned mock_exit_code;
static inline BOOL mock_stack_guarantee(PULONG size) {
	if (*size == 64 * 1024) ++mock_reservations;
	return 1;
}
static inline void* GetModuleHandleW(const void* name) { return NULL; }
static inline FARPROC GetProcAddress(void* module, const char* name) {
	return (FARPROC)mock_stack_guarantee;
}
static inline void* AddVectoredExceptionHandler(ULONG first, LONG (*handler)(EXCEPTION_POINTERS*)) {
	if (first == 1 && handler != NULL) {
		++mock_registrations;
		mock_handler = handler;
	}
	return NULL;
}
static inline void* GetStdHandle(DWORD handle) { return NULL; }
static inline BOOL WriteFile(void* handle, const void* buffer, DWORD size, DWORD* written, void* overlapped) {
	static const char expected[] = "V panic: stack overflow\n";
	const char* message = (const char*)buffer;
	++mock_writes;
	mock_message_matches = size == sizeof(expected) - 1;
	for (DWORD i = 0; mock_message_matches && i < size; ++i) {
		if (message[i] != expected[i]) mock_message_matches = 0;
	}
	*written = size;
	return 1;
}
static inline void* GetCurrentProcess(void) { return NULL; }
static inline BOOL TerminateProcess(void* process, unsigned code) {
	++mock_terminations;
	mock_exit_code = code;
	return 1;
}
'

const mock_windows_stack_overflow_program = r'
#include "segfault_handler_windows.h"
int main(void) {
	v_install_windows_stack_overflow_handler();
	v_windows_set_stack_guarantee();
	if (mock_reservations != 2 || mock_registrations != EXPECT_REGISTRATIONS) return 1;
	if (EXPECT_REGISTRATIONS == 1) {
		EXCEPTION_RECORD record = {0xE0123456};
		EXCEPTION_POINTERS exception = {&record};
		if (mock_handler(&exception) != EXCEPTION_CONTINUE_SEARCH) return 2;
		if (mock_writes != 0 || mock_terminations != 0) return 3;
		record.ExceptionCode = EXCEPTION_STACK_OVERFLOW;
		mock_handler(&exception);
		if (mock_writes != 1 || !mock_message_matches) return 4;
		if (mock_terminations != 1 || mock_exit_code != 1) return 5;
	} else if (mock_handler != NULL || mock_writes != 0 || mock_terminations != 0) {
		return 6;
	}
	return 0;
}
'

fn run_preprocessed_stack_probe(cc string, dir string, source string, name string, mut checked_programs map[string]bool) ! {
	if source in checked_programs {
		return
	}
	input := os.join_path(dir, 'installer_${name}.i')
	binary := os.join_path(dir, 'installer_${name}.exe')
	os.write_file(input, source)!
	compiled := os.exec([cc, '-Wall', '-Werror', input, '-o', binary])
	assert compiled.exit_code == 0, '${name}: ${compiled.output}'
	result := os.exec([binary])
	assert result.exit_code == 0, '${name}: ${result.output}'
	checked_programs[source] = true
}

fn test_windows_stack_overflow_installer_leaves_sanitizers_in_control() ! {
	cc_name := $if windows { 'gcc' } $else { 'cc' }
	cc := os.find_abs_path_of_executable(cc_name) or { return }
	dir := os.join_path(os.vtmp_dir(), 'windows_stack_overflow_sanitizers_${os.getpid()}')
	os.mkdir_all(dir)!
	defer { os.rmdir_all(dir) or {} }
	header_dir := os.join_path(@VEXEROOT, 'vlib', 'builtin')
	os.write_file(os.join_path(dir, 'windows.h'), mock_windows_stack_overflow_api)!
	configs := [
		['EXPECT_REGISTRATIONS 1'],
		['EXPECT_REGISTRATIONS 1', 'CUSTOM_DEFINE_no_backtrace 1'],
		['EXPECT_REGISTRATIONS 0', '__SANITIZE_ADDRESS__ 1'],
		['EXPECT_REGISTRATIONS 0', '__SANITIZE_THREAD__ 1'],
		['EXPECT_REGISTRATIONS 0', '__SANITIZE_HWADDRESS__ 1'],
		['EXPECT_REGISTRATIONS 0', '__SANITIZE_ADDRESS__ 1', 'CUSTOM_DEFINE_no_backtrace 1'],
	]
	// The preprocessor handles each source independently. The marker identifies
	// each program in its combined output.
	marker := 'v_stack_overflow_fixture_boundary'
	mut sources := []string{cap: configs.len}
	for i, defines in configs {
		path := os.join_path(dir, 'config_${i}.c')
		definitions := defines.map('#define ' + it).join('\n')
		os.write_file(path, '${definitions}\n${marker}\n#line 1 "installer.c"\n' +
			mock_windows_stack_overflow_program + '\n${marker}\n')!
		sources << path
	}
	processed := os.exec([cc, '-Wall', '-Werror', '-E', '-I', dir, '-I', header_dir, ...sources])
	assert processed.exit_code == 0, processed.output
	programs := processed.output.split(marker)
	assert programs.len == 2 * configs.len + 1, processed.output
	// Each configuration is preprocessed, but identical programs need only one runtime check.
	mut synthetic_programs := map[string]bool{}
	for i in 0 .. configs.len {
		program := programs[2 * i + 1]
		run_preprocessed_stack_probe(cc, dir, program.trim_space() + '\n', 'config_${i}', mut
			synthetic_programs)!
	}
	if clang := os.find_abs_path_of_executable('clang') {
		// Preprocess with real sanitizer features, then run the resulting installer
		// without requiring a sanitizer runtime or a native Windows host.
		mut feature_programs := map[string]bool{}
		feature_source := os.join_path(dir, 'installer_feature.c')
		for sanitizer in ['address', 'thread', 'memory', 'hwaddress'] {
			preprocessed := os.join_path(dir, 'installer_feature.i')
			os.write_file(feature_source, '#if !__has_feature(${sanitizer}_sanitizer)\n#error Expected an active Clang sanitizer feature\n#endif\n' +
				mock_windows_stack_overflow_program)!
			processed_feature := os.exec([clang, '-target', 'aarch64-unknown-linux-gnu', '-E',
				'-fsanitize=${sanitizer}', '-U__SANITIZE_ADDRESS__', '-U__SANITIZE_THREAD__',
				'-U__SANITIZE_HWADDRESS__', '-DEXPECT_REGISTRATIONS=0', '-I', dir, '-I', header_dir,
				feature_source, '-o', preprocessed])
			assert processed_feature.exit_code == 0, processed_feature.output
			program := os.read_file(preprocessed)!
			run_preprocessed_stack_probe(cc, dir, program, sanitizer, mut feature_programs)!
		}
	}
}

fn test_windows_stack_overflow_header_compiles_without_bool() ! {
	cc_name := $if windows { 'gcc' } $else { 'cc' }
	cc := os.find_abs_path_of_executable(cc_name) or { return }
	dir := os.join_path(os.vtmp_dir(), 'windows_stack_overflow_objc_${os.getpid()}')
	os.mkdir_all(dir)!
	defer { os.rmdir_all(dir) or {} }
	// MinGW's <windows.h> leaves BOOL undefined in an Objective-C build: only WINBOOL exists.
	os.write_file(os.join_path(dir, 'windows.h'), mock_windows_stack_overflow_api.replace('BOOL',
		'WINBOOL'))!
	source := os.join_path(dir, 'no_bool.c')
	os.write_file(source, '#define EXPECT_REGISTRATIONS 1\n' + mock_windows_stack_overflow_program)!
	checked := os.exec([cc, '-Werror', '-Wall', '-fsyntax-only', '-I', dir, '-I',
		os.join_path(@VEXEROOT, 'vlib', 'builtin'), source])
	assert checked.exit_code == 0, checked.output
}

fn test_windows_stack_overflow_header_is_replicable() ! {
	header := os.read_file(os.join_path(@VEXEROOT, 'vlib', 'builtin',
		'segfault_handler_windows.h'))!
	assert modulecache.c_source_is_replicable(header)
	assert !modulecache.c_source_replicated_function_has_static_storage(header)
}

fn test_windows_stack_overflow_header_and_spawned_program_compile() ! {
	dir := os.join_path(os.vtmp_dir(), 'windows_stack_overflow_codegen_${os.getpid()}')
	os.mkdir_all(dir)!
	defer { os.rmdir_all(dir) or {} }
	source := os.join_path(dir, 'main.v')
	os.write_file(source, 'fn recurse(n int) int { if n == 0 { return 0 }; return 1 + recurse(n - 1) }
fn main() { worker := spawn recurse(10000000); println(worker.wait()) }
')!
	variants := [true, false]
	mut builds := []thread os.Result{}
	for enabled in variants {
		c_source := os.join_path(dir, 'main_${enabled}.c')
		mut flags := ['-nocache', '-os', 'windows', '-gc', 'none']
		if !enabled {
			flags << ['-d', 'no_segfault_handler']
		}
		flags << ['-o', c_source, source]
		builds << spawn run_windows_stack_probe(flags)
	}
	for i, generated_result in builds.wait() {
		enabled := variants[i]
		c_source := os.join_path(dir, 'main_${enabled}.c')
		assert generated_result.exit_code == 0, generated_result.output
		generated := os.read_file(c_source)!
		assert generated.contains('v_windows_set_stack_guarantee();') == enabled
		assert generated.contains('segfault_handler_windows.h') == enabled
		assert generated.contains('v_install_windows_stack_overflow_handler();') == enabled
		cc_name := $if windows { 'gcc' } $else { 'x86_64-w64-mingw32-gcc' }
		if cc := os.find_abs_path_of_executable(cc_name) {
			if enabled {
				// The complete runtime has existing MinGW warnings unrelated to exception
				// handling; check the header separately with warnings as errors.
				header := os.join_path(@VEXEROOT, 'vlib', 'builtin', 'segfault_handler_windows.h')
				checked_header := os.exec([cc, '-Werror', '-Wall', '-fsyntax-only', '-x', 'c',
					header])
				assert checked_header.exit_code == 0, checked_header.output
			}
			compiled := os.exec([cc, '-fsyntax-only', c_source])
			assert compiled.exit_code == 0, compiled.output
		}
	}
}
