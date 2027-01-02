import os

// A copy of an interface value has an object of its own, unless the type has a free() and no clone().
const autofree_interface_copy_source = "import os

interface Shape {
	label string
	name() string
}

struct Square {
	label string
}

fn (s Square) name() string {
	return s.label.clone()
}

struct Group {
	label string
	items []Shape
	next  ?Shape
}

fn (g Group) name() string {
	return g.items[0].label.clone()
}

// Resource can't be copied: it has a free() and no clone().
struct Resource {
	label string
	data  voidptr
}

fn (r &Resource) name() string {
	return r.label.clone()
}

fn (mut r Resource) free() {
	unsafe {
		r.label.free()
		free(r.data)
	}
}

struct Holder {
	shape Shape
}

fn square(i int) Shape {
	return Square{'square'.repeat(i + 1)}
}

fn group(i int) Shape {
	return Group{'group'.repeat(i + 1), [square(i)], square(i + 1)}
}

fn resource(i int) Shape {
	return Resource{'resource'.repeat(i + 1), unsafe { malloc(8) }}
}

fn show(shape Shape) {
	name := shape.name()
	assert name.len > 0
}

fn read_field(h Holder) {
	shape := h.shape
	show(shape)
}

fn read_element(list []Shape) {
	shape := list[0]
	show(shape)
}

fn build_struct(h Holder) {
	other := Holder{h.shape}
	show(other.shape)
}

fn copy_struct(h Holder) {
	other := h
	show(other.shape)
}

fn clone_list(list []Shape) {
	other := list.clone()
	show(other[0])
}

fn choose(i int) {
	a := group(i)
	b := group(i + 1)
	h := Holder{square(i)}
	c := if i == 1 { a } else { h.shape }
	show(c)
	show(a)
	show(b)
}

// The local refers to the object of the interface value, which still owns it.
fn narrow(i int) {
	h := Holder{square(i)}
	match h.shape {
		Square {
			s := h.shape
			eprintln(s.label)
		}
		else {}
	}
	a := group(i)
	if a is Group {
		g := a
		eprintln(g.label)
	}
}

fn main() {
	shapes := [square(1), group(1), resource(1)]
	for shape in shapes {
		label := shape.label.clone()
		h := Holder{shape}
		list := [shape]
		for i in 0 .. 3 {
			eprintln('BEGIN field')
			read_field(h)
			eprintln('END field')
			eprintln('BEGIN element')
			read_element(list)
			eprintln('END element')
			eprintln('BEGIN literal')
			build_struct(h)
			eprintln('END literal')
			eprintln('BEGIN struct')
			copy_struct(h)
			eprintln('END struct')
			eprintln('BEGIN list')
			clone_list(list)
			eprintln('END list')
			eprintln('BEGIN branch')
			choose(i)
			eprintln('END branch')
			eprintln('BEGIN narrow')
			narrow(i)
			eprintln('END narrow')
		}
		assert h.shape.label == label
		assert list[0].label == label
	}
	assert shapes[0].label == 'squaresquare'
	assert shapes[1].label == 'groupgroup'
	assert shapes[2].label == 'resourceresource'
	println('ok')
}
"

fn region(output string, name string) string {
	assert output.contains('BEGIN ${name}\n'), output
	assert output.contains('END ${name}\n'), output
	return output.all_after('BEGIN ${name}\n').all_before('END ${name}\n')
}

fn test_autofree_interface_copy() {
	root := os.join_path(os.vtmp_dir(), 'autofree_interface_copy_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_interface_copy_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', '-d', 'trace_vcalloc', 'run',
			source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
		for name in ['field', 'element', 'literal', 'struct', 'list', 'branch', 'narrow'] {
			r := region(out.output, name)
			allocs := r.split_into_lines().filter(it.starts_with('_v_malloc')
				|| it.starts_with('malloc_noscan') || it.starts_with('vcalloc ')).len
			assert allocs > 0, out.output
			assert r.count('free ptr:') == allocs, '${jobs} ${name}: ${out.output}'
		}
	}
}
