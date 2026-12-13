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

fn test_c_checker_rejects_invalid_nil_contexts() {
	$if !macos && !linux {
		return
	}

	cases := [
		FastcNilRejection{
			name:       'tuple_return'
			source:     $embed_file('../../gen/fastc/testdata/nil_rejections/tuple_return.vv').to_string()
			diagnostic: 'cannot return `voidptr` as `bool`'
		},
		FastcNilRejection{
			name:       'integer_compare'
			source:     $embed_file('../../gen/fastc/testdata/nil_rejections/integer_compare.vv').to_string()
			diagnostic: 'cannot compare with `nil`'
		},
		FastcNilRejection{
			name:       'pointer_arithmetic'
			source:     $embed_file('../../gen/fastc/testdata/nil_rejections/pointer_arithmetic.vv').to_string()
			diagnostic: 'cannot use `+` with `nil`'
		},
		FastcNilRejection{
			name:       'function_value'
			source:     $embed_file('../../gen/fastc/testdata/nil_rejections/function_value.vv').to_string()
			diagnostic: 'cannot assign to `callback`'
		},
		FastcNilRejection{
			name:       'callback_field'
			source:     $embed_file('../../gen/fastc/testdata/nil_rejections/callback_field.vv').to_string()
			diagnostic: 'cannot assign to `h.callback`'
		},
		FastcNilRejection{
			name:       'function_alias'
			source:     $embed_file('../../gen/fastc/testdata/nil_rejections/function_alias.vv').to_string()
			diagnostic: 'cannot assign to `callback`'
		},
		FastcNilRejection{
			name:       'grouped_argument'
			source:     $embed_file('../../gen/fastc/testdata/nil_rejections/grouped_argument.vv').to_string()
			diagnostic: '`nil` is only allowed in `unsafe` code'
		},
		FastcNilRejection{
			name:       'struct_argument'
			source:     $embed_file('../../gen/fastc/testdata/nil_rejections/struct_argument.vv').to_string()
			diagnostic: '`nil` is only allowed in `unsafe` code'
		},
	]
	root := os.join_path(os.vtmp_dir(), 'fastc_nil_negative_${os.getpid()}')
	c_root := os.join_path(root, 'c')
	os.mkdir_all(c_root)!
	defer { os.rmdir_all(root) or {} }

	mut calls := []string{cap: cases.len}
	for case in cases {
		os.write_file(os.join_path(c_root, '${case.name}.v'),
			case.source.replace_once('\nfn main() {', '\nfn reject_${case.name}() {'))!
		calls << '\treject_${case.name}()'
	}

	// The C checker reports all cases together. Match an error to each source.
	os.write_file(os.join_path(c_root, 'main.v'),
		'module main\n\nfn main() {\n${calls.join('\n')}\n}\n')!
	mut args := ['-b', 'c', '-no-builtin', '-nocache', '-gc', 'none']
	$if linux {
		job := os.getenv('GITHUB_JOB')
		asan_glibc := $if glibc ? { job == 'sanitize-address-clang-without-gc' } $else { false }
		if job == 'sanitize-memory-clang' || asan_glibc {
			// The Ubuntu shard already selected glibc.
			args << '-glibc'
		}
	}
	args << ['-o', os.join_path(c_root, 'program'), c_root]
	result := cmdexec.run_in_merged_with_env(@VEXE, args, '', fastc_nil_context_compiler_env)
	assert result.exit_code != 0, 'c unexpectedly accepted nil'
	lines := result.output.split_into_lines()
	for case in cases {
		assert lines.any(it.contains('${case.name}.v:') && it.contains('error:') && it.contains(case.diagnostic)), result.output
	}
}
