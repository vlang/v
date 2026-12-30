import os

// `x.clone()` in `if x is Col {` copies the `Col`, not the sum type.
const autofree_narrowed_default_clone_source = "struct Col implements IClone {
	name string
	tags []string
}

struct Like {
	table string
}

type Element = Col | Like

struct Holder {
	element Element
}

fn col(n int) Element {
	return Col{
		name: 'name \${n}'
		tags: ['tag \${n}']
	}
}

fn local(n int) {
	element := col(n)
	if element is Col {
		c := element.clone()
		assert c.name == 'name \${n}'
		assert c.tags[0] == 'tag \${n}'
	}
}

fn field(n int) {
	holder := Holder{
		element: col(n)
	}
	if holder.element is Col {
		c := holder.element.clone()
		assert c.name == 'name \${n}'
	}
}

fn branch(n int) {
	element := col(n)
	match element {
		Col {
			c := element.clone()
			assert c.tags[0] == 'tag \${n}'
		}
		Like {
			assert false
		}
	}
}

fn printed(n int) {
	element := col(n)
	if element is Col {
		assert element.clone().name == 'name \${n}'
		assert element.clone().str().contains('name \${n}')
		assert '\${element.clone()}'.contains('tag \${n}')
	}
}

fn main() {
	for n in 0 .. 3 {
		eprintln('BEGIN local')
		local(n)
		eprintln('END local')
		eprintln('BEGIN field')
		field(n)
		eprintln('END field')
		eprintln('BEGIN branch')
		branch(n)
		eprintln('END branch')
		printed(n)
	}
	println('ok')
}
"

fn region(output string, name string) string {
	assert output.contains('BEGIN ${name}\n'), output
	assert output.contains('END ${name}\n'), output
	return output.all_after('BEGIN ${name}\n').all_before('END ${name}\n')
}

fn test_autofree_narrowed_default_clone() {
	root := os.join_path(os.vtmp_dir(), 'autofree_narrowed_default_clone_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_narrowed_default_clone_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', '-d', 'trace_vcalloc', 'run',
			source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
		for name in ['local', 'field', 'branch'] {
			r := region(out.output, name)
			allocs := r.split_into_lines().filter(it.starts_with('_v_malloc')
				|| it.starts_with('malloc_noscan') || it.starts_with('vcalloc ')).len
			assert allocs > 0, out.output
			assert r.count('free ptr:') == allocs, '${jobs} ${name}: ${out.output}'
		}
	}
}
