import os

// With -autofree, the caller copies the result of a generic function that returns its argument. The
// argument must not be copied too, because nothing frees that copy.
const autofree_generic_returned_argument_source = "import os

struct Name {
	text string
}

fn (n Name) clone() Name {
	return Name{n.text.clone()}
}

struct Item {
	name  Name
	label string
	size  int
}

type Node = Item | Name

struct Box {
	kept []Item
}

fn same[T](v T) T {
	return v
}

fn outer[T](v T) T {
	return same(v)
}

fn pick[T](a T, b T) T {
	if a.size > 1 {
		return a
	}
	return b
}

fn maybe[T](v T) ?T {
	if v.size > 9 {
		return none
	}
	return v
}

// The local array only shares `v`. The result is a copy.
fn own_value[T](v T) T {
	one := [v]
	copies := one.clone()
	defer {
		unsafe {
			C.array__free(&one)
			C.array__free(&copies)
		}
	}
	return copies[0]
}

// These callers do not copy the result, or the callee keeps the argument.
fn first(items []Item) Item {
	return same(items[0])
}

fn name_of[T](v T) Name {
	return v.name
}

fn list[T](v T) []T {
	one := [v]
	return one
}

fn put[T](mut l []T, v T) {
	l << v
}

fn main() {
	k := os.args.len + 5
	items := [Item{Name{'a'.repeat(k)}, 'x'.repeat(k), 1},
		Item{Name{'b'.repeat(k)}, 'y'.repeat(k), 2}]
	nodes := [Node(items[0]), Node(items[1].name)]
	mut t := 0
	eprintln('BEGIN')
	for _ in 0 .. 3 {
		for i in 0 .. items.len {
			a := same(items[i])
			b := outer(items[i])
			c := pick(items[i], items[0])
			d := maybe(items[i]) or { continue }
			e := own_value(items[i])
			g := same(nodes[i])
			h := first(items)
			l := list(items[i])
			box := Box{
				kept: [same(items[i]), own_value(items[i])]
			}
			mut m := []Item{}
			put(mut m, items[i])
			m << same(items[i])
			t += a.name.text.len + b.label.len + c.size + d.name.text.len + e.label.len + h.size
			t += l[0].name.text.len + box.kept[1].name.text.len + m[1].label.len
			if g is Name {
				t += g.text.len
			}
		}
	}
	eprintln('END')
	assert t == 285
	for item in items {
		n := name_of(item)
		assert n.text == item.name.text
	}
	more := ['q'.repeat(k), 'r'.repeat(k), 's'.repeat(k), 't'.repeat(k)]
	assert more.len == 4
	assert items[0].name.text == 'aaaaaa' && items[1].name.text == 'bbbbbb'
	assert items[0].label == 'xxxxxx' && items[1].label == 'yyyyyy'
	node := nodes[1]
	if node is Name {
		assert node.text == 'bbbbbb'
	}
	println('ok')
}
"

fn test_autofree_does_not_leak_an_argument_that_a_generic_function_returns() {
	root := os.join_path(os.vtmp_dir(), 'autofree_generic_returned_argument_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_generic_returned_argument_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', '-d', 'trace_vcalloc', 'run',
			source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
		lines := out.output.all_after('BEGIN').all_before('END').split_into_lines()
		allocations := lines.filter(it.starts_with('_v_malloc') || it.starts_with('malloc_noscan')
			|| it.starts_with('vcalloc ')).len
		frees := lines.filter(it.contains('free ptr:')).len
		assert allocations > 0, '${jobs}: ${out.output}'
		assert frees == allocations, '${jobs}: ${frees} of ${allocations} freed'
	}
}
