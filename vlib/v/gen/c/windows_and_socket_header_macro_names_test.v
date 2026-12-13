module main

import os
import v.cmdexec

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
