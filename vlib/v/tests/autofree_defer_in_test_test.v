import os

// A failed assert in a test runs the deferred blocks. With -autofree, their copy at an assert used the
// cleanup of a later scope, and left the cleanup of its own temporaries for the next exit.
const or_block = r"fn close(name string) ! {
	if name == '' {
		return error('no name')
	}
}

fn test_close() {
	n := 1
	name := 'x${n}'
	defer { close(name) or {} }
	assert name == 'x1'
	if name.len > 0 {
		last := 'last ${n}'
		println(last)
	}
}
"

const loop = r"fn rm(name string) ! {
	if name == '' {
		return error('no name')
	}
}

fn test_two() {
	n := 1
	path := 'p${n}'
	old_path := 'o${n}'
	defer {
		for name in [path, old_path] {
			rm(name) or {}
		}
	}
	assert path == 'p1'
	for x in ['a', 'b'] {
		y := x + path
		assert y.len == 3
	}
}
"

const propagation = r"fn close(name string) ! {
	if name == '' {
		return error('no name')
	}
}

fn step(n int) !string {
	return 's'.repeat(n)
}

fn test_e() ! {
	n := 1
	name := 'x${n}'
	defer { close(name) or {} }
	s := step(n)!
	assert name == 'x1'
	assert step(2)! == 'ss'
	if name.len > 0 {
		last := 'last ${n}'
		if last.len > 90 {
			return
		}
		println(last + s)
	}
	for i in 0 .. 2 {
		t := step(i + 1)!
		assert t.len == i + 1
	}
}
"

fn run_autofree(name string, source string) string {
	dir := os.join_path(os.vtmp_dir(), '${name}_${os.getpid()}')
	os.mkdir_all(dir) or { panic(err) }
	defer { os.rmdir_all(dir) or {} }
	path := os.join_path(dir, '${name}_test.v')
	os.write_file(path, source) or { panic(err) }
	res := os.execute('${os.quoted_path(@VEXE)} -autofree -gc none test ${os.quoted_path(path)}')
	assert res.exit_code == 0, res.output
	return res.output.trim_space().replace('\r\n', '\n')
}

fn test_autofree_compiles_a_test_with_a_defer() {
	run_autofree('defer_or_block', or_block)
	run_autofree('defer_loop', loop)
	run_autofree('defer_propagation', propagation)
}
