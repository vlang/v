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

struct Deep {
	tag   string
	outer Outer
}

struct Box {
mut:
	mid Mid
}

fn make_deep(n int) Deep {
	return Deep{'d'.repeat(n), make(n)}
}

fn from_param(p Outer, n int) Leaf {
	o := Outer{'n'.repeat(n), p.mid}
	return o.mid.leaf
}

fn from_reference(r &Deep, n int) Leaf {
	o := Outer{'n'.repeat(n), r.outer.mid}
	return o.mid.leaf
}

fn from_deep(n int) Mid {
	d := make_deep(n)
	return d.outer.mid
}

fn two_slots(p Outer, n int) (Leaf, string) {
	o := Outer{'n'.repeat(n), p.mid}
	return o.mid.leaf, o.mid.label
}

fn (mut b Box) stored(p Outer, n int) Leaf {
	o := Outer{'n'.repeat(n), p.mid}
	b.mid = o.mid
	return o.mid.leaf
}

fn check(l Leaf, n int) {
	assert l.name == 'a'.repeat(n), l.name
}

fn main() {
	for i in 1 .. 20 {
		leaf := nested(i)
		// Reuse memory that a wrong free would have released.
		other := 'z'.repeat(i)
		assert leaf.name == 'a'.repeat(i), leaf.name
		assert other.len == i
		outer := make(i)
		param_leaf := from_param(outer, i)
		deep := make_deep(i)
		reference_leaf := from_reference(&deep, i)
		mid := from_deep(i)
		slot_leaf, slot_label := two_slots(outer, i)
		mut box := Box{}
		stored_leaf := box.stored(outer, i)
		reused := 'y'.repeat(i)
		check(param_leaf, i)
		check(outer.mid.leaf, i)
		check(reference_leaf, i)
		check(deep.outer.mid.leaf, i)
		check(mid.leaf, i)
		check(slot_leaf, i)
		check(stored_leaf, i)
		check(box.mid.leaf, i)
		assert mid.label == 'l'.repeat(i), mid.label
		assert slot_label == 'l'.repeat(i), slot_label
		assert reused.len == i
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
