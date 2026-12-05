module main

import os
import v.cmdexec

const fastc_nil_context_compiler_env = {
	'VFLAGS':  ''
	'VOSARGS': ''
}

struct FastcNilRejection {
	name       string
	source     string
	diagnostic string
}

fn test_fastc_nil_still_rejects_erased_function_and_typed_pointer_storage() {
	$if !macos && !linux {
		return
	}

	cases := [
		FastcNilRejection{
			name:       'tuple_return'
			source:     'module main\nfn pair() (voidptr, bool) { return voidptr(0), nil }\nfn main() { _, _ = pair() }\n'
			diagnostic: 'cannot return `voidptr` as `bool`'
		},
		FastcNilRejection{
			name:       'integer_compare'
			source:     'module main\nfn main() { assert nil == 1 }\n'
			diagnostic: 'cannot compare with `nil`'
		},
		FastcNilRejection{
			name:       'pointer_arithmetic'
			source:     'module main\nfn main() { p := voidptr(1); assert 1 + nil == p }\n'
			diagnostic: 'cannot use `+` with `nil`'
		},
		FastcNilRejection{
			name:       'function_value'
			source:     'module main\nfn main() { mut callback := fn () {}; callback = nil }\n'
			diagnostic: 'cannot assign to `callback`'
		},
		FastcNilRejection{
			name:       'callback_field'
			source:     'module main\nstruct CallbackHolder { mut: callback fn () = unsafe { nil } }\nfn main() { mut h := CallbackHolder{}; h.callback = nil }\n'
			diagnostic: 'cannot assign to `h.callback`'
		},
		FastcNilRejection{
			name:       'function_alias'
			source:     'module main\ntype Callback = fn ()\nfn main() { mut callback := Callback(fn () {}); callback = nil }\n'
			diagnostic: 'cannot assign to `callback`'
		},
		FastcNilRejection{
			name:       'grouped_argument'
			source:     'module main\nfn take(p &int) {}\nfn main() { take((nil)) }\n'
			diagnostic: '`nil` is only allowed in `unsafe` code'
		},
		FastcNilRejection{
			name:       'struct_argument'
			source:     'module main\nstruct PointerHolder { p voidptr }\nfn pointer_value(p &int) voidptr { return voidptr(p) }\nfn main() { _ = PointerHolder{p: pointer_value(nil)} }\n'
			diagnostic: '`nil` is only allowed in `unsafe` code'
		},
	]
	root := os.join_path(os.vtmp_dir(), 'fastc_nil_negative_${os.getpid()}')
	c_root := os.join_path(root, 'c')
	os.mkdir_all(c_root)!
	defer { os.rmdir_all(root) or {} }

	mut calls := []string{cap: cases.len}
	for case in cases {
		// FastC stops at the first parser error. Compile each case on its own.
		fastc_root := os.join_path(root, case.name)
		os.mkdir_all(fastc_root)!
		os.write_file(os.join_path(fastc_root, 'main.v'), case.source)!
		result := cmdexec.run_in_merged_with_env(@VEXE, ['-b', 'fastc', '-nocache', '-gc', 'none',
			'-o', os.join_path(fastc_root, 'program'), fastc_root], '', fastc_nil_context_compiler_env)
		assert result.exit_code != 0, '${case.name} fastc unexpectedly accepted nil'

		os.write_file(os.join_path(c_root, '${case.name}.v'),
			case.source.replace_once('\nfn main() {', '\nfn reject_${case.name}() {'))!
		calls << '\treject_${case.name}()'
	}

	// The C checker reports all cases together. Match an error to each source.
	os.write_file(os.join_path(c_root, 'main.v'),
		'module main\n\nfn main() {\n${calls.join('\n')}\n}\n')!
	result := cmdexec.run_in_merged_with_env(@VEXE, ['-b', 'c', '-nocache', '-gc', 'none', '-o',
		os.join_path(c_root, 'program'), c_root], '', fastc_nil_context_compiler_env)
	assert result.exit_code != 0, 'c unexpectedly accepted nil'
	lines := result.output.split_into_lines()
	for case in cases {
		assert lines.any(it.contains('${case.name}.v:') && it.contains('error:') && it.contains(case.diagnostic)), result.output
	}
}
