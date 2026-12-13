module main

import os

fn test_translated_unused_expressions_preserve_must_use_warnings() {
	root := os.join_path(os.vtmp_dir(), 'translated_must_use_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	main_file := os.join_path(root, 'main.v')
	bodies := ['required()', 'item.required()', '(required())', '(item.required())']
	mut unused_calls := []string{}
	mut accepted_sources := map[string]string{}
	mut headers := map[string]string{}
	for mode in ['ordinary', 'translated'] {
		prefix := if mode == 'translated' { '@[translated]\n' } else { '' }
		record := if mode == 'translated' { 'TranslatedRecord' } else { 'OrdinaryRecord' }
		header := '${prefix}module main
struct ${record} {}
@[must_use]
fn required_${mode}() int { return 1 }
@[must_use]
fn (r ${record}) required_${mode}() int { return 2 }
fn ordinary_${mode}() int { return 3 }
'
		headers[mode] = header
		accepted_sources[mode] = header + 'fn use_${mode}() {
 item := ${record}{}
 _ = required_${mode}()
 _ = item.required_${mode}()
 println(required_${mode}() + item.required_${mode}())
 ordinary_${mode}()
}
'
		mut functions := []string{cap: bodies.len}
		for i, body in bodies {
			name := 'check_${mode}_${i}'
			call := body.replace('required()', 'required_${mode}()')
			functions << 'fn ${name}() { item := ${record}{}; ${call}; ordinary_${mode}() }'
			unused_calls << '${name}()'
		}
		os.write_file(os.join_path(root, '${mode}.v'), header + functions.join('\n') + '\n')!
	}
	os.write_file(main_file, 'fn main() { ${unused_calls.join('; ')} }\n')!
	mut compiler := [@VEXE]
	$if linux && glibc ? {
		job := os.getenv('GITHUB_JOB')
		if job == 'sanitize-memory-clang' {
			compiler << ['-d', 'glibc']
		} else if job == 'sanitize-address-clang-without-gc' {
			compiler << '-glibc'
		}
	}
	for args in [[@VEXE, '-o', os.join_path(root, 'output.c')], [...compiler, '-W', '-check']] {
		result := os.exec([...args, root])
		assert result.exit_code == if '-W' in args { 1 } else { 0 }, result.output
		assert result.output.count('return value must be used') == bodies.len * headers.len, result.output
		for mode, header in headers {
			for i in 0 .. bodies.len {
				location := '${mode}.v:${header.count('\n') + i + 1}:'
				assert result.output.split_into_lines().any(it.contains(location)
					&& it.contains('return value must be used')), result.output
			}
			assert result.output.count('function `required_${mode}` was tagged with `@[must_use]`') == 2, result.output
			assert result.output.count('method `required_${mode}` was tagged with `@[must_use]`') == 2, result.output
		}
		assert !result.output.contains('expression evaluated but not used'), result.output
	}
	for mode, source in accepted_sources {
		os.write_file(os.join_path(root, '${mode}.v'), source)!
	}
	os.write_file(main_file, 'fn main() { use_ordinary(); use_translated() }\n')!
	used := os.exec([...compiler, '-W', '-check', root])
	assert used.exit_code == 0, used.output

	pure := os.join_path(root, 'pure.v')
	for translated in [false, true] {
		prefix := if translated { '@[translated]\n' } else { '' }
		os.write_file(pure, '${prefix}module main\nfn main() { 1 + 2 }\n')!
		result := os.exec([...compiler, '-check', pure])
		assert (result.exit_code == 0) == translated, result.output
		assert result.output.contains('evaluated but not used') == !translated, result.output
	}
}
