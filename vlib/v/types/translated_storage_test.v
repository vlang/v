module main

import os

fn translated_storage_compiler_args() []string {
	mut compiler := [@VEXE]
	$if linux && glibc ? {
		job := os.getenv('GITHUB_JOB')
		if job == 'sanitize-memory-clang' {
			compiler << ['-d', 'glibc']
		} else if job == 'sanitize-address-clang-without-gc' {
			compiler << '-glibc'
		}
	}
	return compiler
}

fn test_regular_v_storage_rules_remain_checked() {
	root := os.join_path(os.vtmp_dir(), 'v3_translated_storage_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	translated := os.join_path(root, 'translated.v')
	regular := os.join_path(root, 'main.v')
	os.write_file(translated, '@[translated]\nmodule main\nfn translated() {}\n')!
	os.write_file(regular, 'module main\n__global ordinary = int(0)\nfn write_pointer(p &int) { *p = 3 }\nfn main() { translated(); check_pointer_call() }\n')!
	os.write_file(os.join_path(root, 'pointer_call.v'), 'module main
fn ptr(value &int) &int { return value }
fn check_pointer_call() { value := 0; unsafe { *ptr(&value) = 42 } }
')!
	compiler := translated_storage_compiler_args()
	for flags in [[]string{}, ['-no-parallel']] {
		result := os.exec([...compiler, ...flags, '-check', root])
		assert result.exit_code != 0, result.output
		diagnostics := result.output.split_into_lines().filter(it.contains(': error: '))
		for message in ['enable globals', 'modifying variables via dereferencing'] {
			assert diagnostics.any(it.contains('main.v:') && it.contains(message)), result.output
		}
		assert diagnostics.any(it.contains('pointer_call.v:')
			&& it.contains('cannot dereference a function call on the left side')), result.output
	}
}

fn test_translated_shared_mutations_still_require_write_locks() {
	root := os.join_path(os.vtmp_dir(), 'v3_translated_shared_storage_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	// Every mutation gets a function of its own: the rejected ones share one file, and the
	// write-locked ones another, so two checks cover them.
	mut rejected := []string{}
	mut locked := []string{}
	for mutation in ['= 1', '+= 1', '-= 1', '*= 1', '/= 1', '%= 1', '<<= 1', '>>= 1', '>>>= 1',
		'&= 1', '|= 1', '^= 1', '++', '--'] {
		for mode in ['', 'rlock', 'lock'] {
			body := if mode.len == 0 {
				'state.count ${mutation}'
			} else {
				'${mode} state { state.count ${mutation} }'
			}
			if mode == 'lock' {
				locked << body
			} else {
				rejected << body
			}
		}
	}
	header := '@[translated]\nmodule main\nstruct State { mut: count int }\n'
	compiler := translated_storage_compiler_args()
	for accepted in [false, true] {
		bodies := if accepted { locked } else { rejected }
		mut functions := []string{cap: bodies.len}
		for i, body in bodies {
			functions << 'fn case_${i}() { shared state := State{}; ${body} }'
		}
		path := os.join_path(root, 'main.v')
		os.write_file(path, header + functions.join('\n') + '\nfn main() {}\n')!
		result := os.exec([...compiler, '-message-limit', '1000', '-check', path])
		if accepted {
			assert result.exit_code == 0, result.output
			continue
		}
		assert result.exit_code != 0, result.output
		diagnostics := result.output.split_into_lines().filter(it.contains(': error: ') && it.contains('lock'))
		for i, body in bodies {
			assert diagnostics.any(it.contains('main.v:${header.count('\n') + i + 1}:')), '${body}: ${result.output}'
		}
	}
}
