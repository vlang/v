// vtest build: linux && amd64

module main

import os
import v.util.vtest.native_fixture

fn test_amd64_rejects_unsynchronized_lock_blocks() {
	root := os.join_path(os.vtmp_dir(), 'amd64_lock_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	src := os.join_path(root, 'main.v')
	for body in ['lock c { c.n++ }', 'rlock c { println(c.n) }', 'n := rlock c { c.n }\nprintln(n)',
		"shared data := map[string]int{}\ndata['a'] = 1"] {
		os.write_file(src, 'struct Counter {
mut:
	n int
}
fn main() {
	shared c := Counter{}
	${body}
}
')!
		result := native_fixture.run('amd64', @VEXE, os.join_path(root, 'compiler'), [
			@VEXE,
			'-gc',
			'none',
			'-nocache',
			'-b',
			'amd64',
			'-o',
			os.join_path(root, 'app'),
			src,
		])
		assert result.exit_code != 0, result.output
		assert result.output.split_into_lines().any(it.contains('main.v:') && it.contains('amd64 backend does not support lock or rlock blocks')), result.output
	}
}
