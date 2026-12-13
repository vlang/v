import os
import v.cmdexec

fn test_naked_assembly_owns_integer_pointer_and_stack_argument_returns() ! {
	$if !amd64 || !(linux || macos) {
		return
	}
	clang := os.find_abs_path_of_executable('clang') or { return }
	root := os.join_path(os.vtmp_dir(), 'naked_asm_returns_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	fixture := os.join_path(@VEXEROOT, 'vlib/v/compiler_tests/testdata/naked_asm_returns/main.v')
	for prod in [false, true] {
		program := os.join_path(root, 'native_${prod}')
		mut command := [@VEXE, '-no-retry-compilation', '-nocache', '-gc', 'none', '-cc', clang]
		if prod { command << '-prod' }
		command << ['-o', program, fixture]
		built := os.exec(command)
		assert built.exit_code == 0, built.output
		ran := os.exec([program])
		assert ran.exit_code == 0 && ran.output.trim_space() == 'naked ABI returns passed', ran.output
	}
}

fn test_ordinary_functions_still_require_a_v_return_and_naked_returns_are_type_checked() ! {
	root := os.join_path(os.vtmp_dir(), 'naked_asm_diagnostics_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	for name, source in {
		'ordinary':   'fn work() int {}
fn main() { println(work()) }
'
		'wrong_type': '@[_naked]
fn work() int { return "wrong" }
fn main() { println(work()) }
'
	} {
		path := os.join_path(root, '${name}.v')
		os.write_file(path, source)!
		checked := os.exec([@VEXE, '-check', path])
		assert checked.exit_code != 0, checked.output
		if name == 'ordinary' {
			assert checked.output.contains('missing return at end of function `work`'), checked.output
		} else {
			assert checked.output.contains('return') && checked.output.contains('string'), checked.output
		}
	}
}

fn test_c_extern_called_from_imported_const_has_prototype() {
	root := os.join_path(os.vtmp_dir(), 'v3_c_extern_const_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(os.join_path(root, 'hidden')) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	os.write_file(os.join_path(root, 'hidden', 'hidden.c.v'), 'module hidden\n\n#flag -lhidden\nfn C.hidden_external() int\n\npub const hidden_value = helper() + C.hidden_external()\n\nfn helper() int {\n\treturn 7\n}\n') or {
		panic(err)
	}
	main_path := os.join_path(root, 'main.v')
	os.write_file(main_path, 'module main\n\nimport hidden\n\nfn main() {\n\tprintln(hidden.hidden_value)\n}\n') or {
		panic(err)
	}
	out_path := os.join_path(root, 'out.c')
	result := os.exec([@VEXE, '-gc', 'none', '-nocache', '-o', out_path, main_path])
	assert result.exit_code == 0, result.output
	c_code := os.read_file(out_path) or { panic(err) }
	assert c_code.contains('int hidden_external(void);'), 'missing C prototype for const initializer'
	assert c_code.contains('hidden__hidden_value = hidden__helper() + hidden_external();')
}

fn test_imported_modules_retain_marked_native_declarations() ! {
	root := os.join_path(os.vtmp_dir(), 'module_extern_markused_${os.getpid()}')
	os.mkdir_all(os.join_path(root, 'bindings'))!
	defer { os.rmdir_all(root) or {} }
	os.write_file(os.join_path(root, 'bindings', 'bindings.c.v'), 'module bindings
@[markused; c_extern]
fn C.kept_native_symbol() int
pub fn anchor() int { return 7 }
')!
	source := os.join_path(root, 'main.v')
	os.write_file(source, 'import bindings\nfn main() { assert bindings.anchor() == 7 }\n')!
	output := os.join_path(root, 'main.c')
	for nocache in [true, false, false] {
		mut args := [@VEXE, '-b', 'c', '-gc', 'none', '-o', output]
		if nocache {
			args << '-nocache'
		}
		args << source
		result := os.exec(args)
		assert result.exit_code == 0, result.output
		assert os.read_file(output)!.split_into_lines().any(it.ends_with(' kept_native_symbol(void);'))
	}
}

fn test_c23_boolean_keywords_compile_and_run() {
	$if !linux && !macos {
		return
	}
	test_dir := os.join_path(os.vtmp_dir(), 'compiler_c23_boolean_${os.getpid()}')
	os.mkdir_all(test_dir)!
	defer {
		os.rmdir_all(test_dir) or {}
	}
	probe := os.join_path(test_dir, 'keywords.c')
	// Some compilers accept a C23 draft flag without implementing its keywords.
	os.write_file(probe, 'int main(void) { bool value = true; return value == false; }\n')!
	source := os.join_path(test_dir, 'main.v')
	os.write_file(source, 'fn negate(value bool) bool {
	return !value
}

fn main() {
	values := [true, false, true]
	mut flipped := []bool{}
	for value in values {
		flipped << negate(value)
	}
	assert flipped == [false, true, false]
	println(negate(true))
	println(negate(false))
	println(flipped)
}
')!
	for name in ['gcc', 'clang'] {
		compiler := os.find_abs_path_of_executable(name) or { continue }
		mut dialect := ''
		for candidate in ['-std=gnu23', '-std=gnu2x'] {
			available := cmdexec.run(compiler, [candidate, '-fsyntax-only', probe])
			if available.exit_code == 0 {
				dialect = candidate
				break
			}
		}
		if dialect.len == 0 {
			continue
		}
		version := cmdexec.run(compiler, ['--version'])
		flags := if version.output.contains('clang') {
			'${dialect} -Werror=keyword-macro'
		} else {
			dialect
		}
		binary := os.join_path(test_dir, name)
		compiled := cmdexec.run(@VEXE, ['-nocache', '-gc', 'none', '-cstrict', '-cc', compiler,
			'-cflags', flags, '-o', binary, source])
		assert compiled.exit_code == 0, '${name} ${dialect}: ${compiled.output}'
		executed := cmdexec.run(binary, [])
		assert executed.exit_code == 0, executed.output
		assert executed.output == 'false\ntrue\n[false, true, false]\n', executed.output
	}
}

fn test_manual_crt_declarations_compile_after_c23_string_macros() {
	$if !linux && !macos {
		return
	}
	test_dir := os.join_path(os.vtmp_dir(), 'cgen_c23_string_macros_${os.getpid()}')
	os.mkdir_all(test_dir)!
	defer {
		os.rmdir_all(test_dir) or {}
	}
	header := os.join_path(test_dir, 'string_macros.h')
	// Reproduce the C23 function-like _Generic spelling even on older libc.
	// Parenthesized names inside each macro still refer to the libc functions.
	os.write_file(header, '#include <string.h>
#undef memchr
#undef strchr
#undef strrchr
#undef strstr
#define memchr(s, c, n) _Generic((s), default: (memchr))((s), (c), (n))
#define strchr(s, c) _Generic((s), default: (strchr))((s), (c))
#define strrchr(s, c) _Generic((s), default: (strrchr))((s), (c))
#define strstr(s, n) _Generic((s), default: (strstr))((s), (n))
static inline int v_c23_string_macros_work(void) {
    char text[] = "hello";
    return memchr(text, \'l\', 5) == text + 2 &&
        strchr(text, \'l\') == text + 2 &&
        strrchr(text, \'l\') == text + 3 &&
        strstr(text, "ell") == text + 1;
}
')!
	v_file := os.join_path(test_dir, 'main.c.v')
	// A preinclude places the macros before the manual CRT declarations, matching
	// the glibc 2.43 build failure in https://github.com/vlang/v/issues/28384.
	os.write_file(v_file, '#preinclude "${header.replace('\\', '/')}"
fn C.v_c23_string_macros_work() int
fn main() {
	assert C.v_c23_string_macros_work() == 1
}
')!
	for name in ['gcc', 'clang'] {
		compiler := os.find_abs_path_of_executable(name) or { continue }
		c_file := os.join_path(test_dir, '${name}.c')
		generated := cmdexec.run(@VEXE, ['-nocache', '-gc', 'none', '-cc', compiler, '-o', c_file,
			v_file])
		assert generated.exit_code == 0, generated.output
		compiled := cmdexec.run(compiler, ['-std=gnu11', '-fsyntax-only', c_file])
		assert compiled.exit_code == 0, '${name}: ${compiled.output}'
	}
}

fn test_public_naked_accepts_an_assembly_return() ! {
	root := os.join_path(os.vtmp_dir(), 'public_naked_return_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	fixture := os.join_path(@VEXEROOT, 'vlib/v/compiler_tests/testdata/naked_asm_returns/main.v')
	source := os.read_file(fixture)!.replace('@[_naked]', '@[naked]')
	path := os.join_path(root, 'main.v')
	os.write_file(path, source)!
	checked := os.exec([@VEXE, '-arch', 'amd64', '-check', path])
	assert checked.exit_code == 0, checked.output
}
