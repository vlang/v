module main

import os
import v.cmdexec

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
