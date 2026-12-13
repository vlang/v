module c

import os
import v.cmdexec
import v.flat

fn test_musl_execinfo_preamble_keeps_header_ownership() {
	mut g := FlatGen.new()
	g.set_compile_values({
		'musl': '1'
	})
	g.system_execinfo_declarations()
	code := g.sb.str()
	assert code.contains('#include <execinfo.h>')
	assert code.contains('#if !defined(__V_HAVE_EXECINFO_H) && !defined(_WIN32)')
	assert code.contains('int backtrace(void** __array, int __size);')
	assert code.contains('char** backtrace_symbols(void* const* __array, int __size);')
	assert code.contains('void backtrace_symbols_fd(void* const* __array, int __size, int __fd);')
	for name in ['backtrace', 'backtrace_symbols', 'backtrace_symbols_fd'] {
		assert !g.should_emit_c_extern_decl(name), name
	}
}

fn test_headerless_execinfo_bindings_keep_pointer_const() {
	mut g := FlatGen.new()
	assert g.should_emit_c_extern_decl('backtrace_symbols')
	assert g.should_emit_c_extern_decl('backtrace_symbols_fd')
	assert g.c_extern_decl_line(flat.Node{}, 'backtrace_symbols') == 'char** backtrace_symbols(void* const* buffer, int size);'
	assert g.c_extern_decl_line(flat.Node{}, 'backtrace_symbols_fd') == 'void backtrace_symbols_fd(void* const* buffer, int size, int fd);'
}

// Compile the actual generator's declarations next to the host libc header (if
// available) and the weak musl implementations. Both headed and headerless
// output must agree with the C ABI, including when V was configured for musl
// but a portable snapshot is compiled by the host cc.
fn test_linux_execinfo_declarations_match_native_abi() ! {
	$if !linux || freestanding {
		return
	}
	mut g := FlatGen.new()
	g.set_compile_values({
		'musl': '1'
	})
	g.system_execinfo_declarations()
	mut h := FlatGen.new()
	headerless := [
		h.c_extern_decl_line(flat.Node{}, 'backtrace_symbols'),
		h.c_extern_decl_line(flat.Node{}, 'backtrace_symbols_fd'),
	].join('\n')
	dir := os.join_path(os.vtmp_dir(), 'v_execinfo_abi_${os.getpid()}')
	os.mkdir_all(dir)!
	defer {
		os.rmdir_all(dir) or {}
	}
	source := os.join_path(dir, 'execinfo.c')
	fallbacks := os.read_file(os.join_path(@VEXEROOT, 'vlib', 'builtin', 'musl_backtraces.c'))!
	mut compilers := ['cc']
	if musl_cc := os.find_abs_path_of_executable('musl-gcc') {
		compilers << musl_cc
	}
	for declarations in [g.sb.str(), headerless] {
		// The host header may also arrive via a module's own include.
		os.write_file(source, '#include <features.h>\n#if defined(__GLIBC__) || defined(__GNU_LIBRARY__)\n#include <execinfo.h>\n#endif\n' +
			declarations + '\n' + fallbacks)!
		for cc in compilers {
			compiled := cmdexec.run(cc, ['-std=gnu11', '-Werror', '-fsyntax-only', source])
			assert compiled.exit_code == 0, '${cc}: ${compiled.output}'
		}
	}
}
