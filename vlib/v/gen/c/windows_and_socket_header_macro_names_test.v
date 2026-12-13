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
