import os

// With -autofree, a function that returns a field of a field of a local (`o.mid.leaf`)
// must not free that field when it frees the rest of the local.
const autofree_nested_field_return_source = "module main

struct Extra {
	v int
}

// Leaf has a pointer, so a return of it cannot be a clone.
struct Leaf {
	name string
	p    &Extra = unsafe { nil }
}

struct Mid {
	label string
	leaf  Leaf
}

struct Outer {
	note string
	mid  Mid
}

fn make(n int) Outer {
	return Outer{'n'.repeat(n), Mid{'l'.repeat(n), Leaf{'a'.repeat(n), unsafe { nil }}}}
}

fn nested(n int) Leaf {
	o := make(n)
	return o.mid.leaf
}

fn main() {
	for i in 1 .. 20 {
		leaf := nested(i)
		// Reuse memory that a wrong free would have released.
		other := 'z'.repeat(i)
		assert leaf.name == 'a'.repeat(i), leaf.name
		assert other.len == i
	}
	println('ok')
}
"

fn test_autofree_nested_field_return() {
	root := os.join_path(os.vtmp_dir(), 'autofree_nested_field_return_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_nested_field_return_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', 'run', source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
	}
}
