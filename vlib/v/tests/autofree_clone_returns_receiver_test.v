import os

// With -autofree, a `clone` method of a type with its own `free`, which returns its
// receiver, must not call itself to copy the receiver.
const autofree_clone_returns_receiver_source = "module main

struct Shallow {
mut:
	s string
}

fn (v &Shallow) free() {
	unsafe { v.s.free() }
}

// A clone that returns its receiver must not call itself to copy the receiver.
fn (v Shallow) clone() Shallow {
	return v
}

fn (v Shallow) copy() Shallow {
	return v.clone()
}

fn main() {
	a := Shallow{'x'.repeat(3)}
	b := a.copy()
	assert b.s == 'xxx'
	println('ok')
}
"

fn test_autofree_clone_returns_receiver() {
	root := os.join_path(os.vtmp_dir(), 'autofree_clone_returns_receiver_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_clone_returns_receiver_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', 'run', source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
	}
}
