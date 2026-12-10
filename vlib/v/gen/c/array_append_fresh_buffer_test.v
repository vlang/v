module main

import os

fn fresh_append_body(generated string, name string) string {
	headers := generated.split_into_lines().filter((it.contains(' ${name}(')
		|| it.contains(' main__${name}(')) && it.ends_with(' {'))
	assert headers.len == 1, name
	return generated.all_after(headers[0]).all_before('\n}')
}

fn test_autofree_fresh_array_append_releases_only_the_source_buffers() {
	root := os.join_path(os.vtmp_dir(), 'fresh_append_${os.getpid()}')
	os.mkdir_all(os.join_path(root, 'borrowed'))!
	defer { os.rmdir_all(root) or {} }
	fixtures := os.join_path(@VMODROOT, 'vlib/v/gen/c/testdata/array_append_fresh')
	os.write_file(os.join_path(root, 'v.mod'), 'Module { name: "fresh_append" }')!
	os.write_file(os.join_path(root, 'main.c.v'), os.read_file(os.join_path(fixtures,
		'main.c.vv'))!)!
	os.write_file(os.join_path(root, 'borrowed', 'borrowed.v'), os.read_file(os.join_path(fixtures,
		'borrowed.vv'))!)!
	for name in ['hooks.c', 'hooks.h'] {
		os.cp(os.join_path(fixtures, name), os.join_path(root, name))!
	}
	path := os.join_path(root, 'main.c.v')
	program := os.join_path(root, 'append')
	c_path := os.join_path(root, 'append.c')
	compiled := os.exec([@VEXE, '-autofree', '-gc', 'none', '-d', 'track_heap', '-cc', @CCOMPILER,
		'-nocache', '-o', c_path, path])
	assert compiled.exit_code == 0, compiled.output
	run := os.exec([@VEXE, '-autofree', '-gc', 'none', '-d', 'track_heap', '-cc', @CCOMPILER, '-nocache',
		'-o', program, 'run', path])
	assert run.exit_code == 0, run.output
	generated := os.read_file(c_path)!
	for name in ['append_cols', 'append_strings', 'append_ints', 'append_literal', 'append_optional'] {
		body := fresh_append_body(generated, name)
		assert body.contains('array__free(&__append_converted_'), '${name}: ${body}'
		assert body.index('array__push_many(')? < body.index('array__free(&__append_converted_')?, body
	}
	borrowed := fresh_append_body(generated, 'append_borrowed')
	assert !borrowed.contains('array__free(&__append_converted_'), borrowed
	shadowed := fresh_append_body(generated, 'append_shadowed')
	assert !shadowed.contains('array__free(&__append_converted_'), shadowed
	assert !fresh_append_body(generated, 'append_strings').contains('Array_string_free(')

	plain_c := os.join_path(root, 'plain.c')
	plain := os.exec([@VEXE, '-gc', 'none', '-cc', @CCOMPILER, '-nocache', '-o', plain_c, path])
	assert plain.exit_code == 0, plain.output
	plain_code := os.read_file(plain_c)!
	for name in ['append_cols', 'append_strings', 'append_ints', 'append_literal'] {
		body := fresh_append_body(plain_code, name)
		assert !body.contains('array__free(&__append_converted_'), '${name}: ${body}'
	}
}
