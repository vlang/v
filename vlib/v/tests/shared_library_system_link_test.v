// vtest build: macos
import os
import v.tempname

const vexe = @VEXE

fn test_shared_library_only_exports_tagged_symbols() {
	// Regression test for vlang/v#27167: `v -shared` used to export every
	// V runtime/stdlib symbol, not just functions tagged with `@[export: '…']`.
	// shared_library_new_compiler_visibility_test.v checks exports on Linux.
	$if !macos {
		return
	}
	workdir := os.join_path(os.vtmp_dir(), 'v_shared_visibility_${tempname.unique_token()}')
	os.mkdir_all(workdir) or { panic(err) }
	defer {
		os.rmdir_all(workdir) or {}
	}
	lib_src := os.join_path(workdir, 'lib.v')
	lib_out := os.join_path(workdir, 'liblib')
	lib_so := '${lib_out}.dylib'
	os.write_file(lib_src, [
		'module main',
		'',
		"@[export: 'my_add']",
		'fn my_add(a int, b int) int {',
		'\treturn a + b',
		'}',
	].join('\n')) or { panic(err) }
	run_cmd('${os.quoted_path(vexe)} -cc clang -shared -o ${os.quoted_path(lib_out)} ${os.quoted_path(lib_src)}') or {
		panic(err)
	}
	assert os.exists(lib_so)
	res := run_cmd('nm -gU ${os.quoted_path(lib_so)}') or { panic(err) }
	assert res.output.contains(' _my_add'), 'expected exported `my_add` in:\n${res.output}'
	// None of the V runtime/stdlib helpers should leak into the exported ABI.
	leaky_prefixes := ['Array_string_', 'main__', 'builtin__', 'GC_', '_vinit', '_vcleanup', '_const_']
	for line in res.output.split('\n') {
		for prefix in leaky_prefixes {
			needles := [' _${prefix}', ' T _${prefix}', ' D _${prefix}']
			for needle in needles {
				assert !line.contains(needle), 'unexpected exported symbol on line: ${line}'
			}
		}
	}
}

fn run_cmd(cmd string) !os.Result {
	res := os.exec(os.split_args(cmd) or { panic(err) })
	if res.exit_code != 0 {
		return error('command failed:\n${cmd}\n${res.output}')
	}
	return res
}
