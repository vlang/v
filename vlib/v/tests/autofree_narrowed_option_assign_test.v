import os

// In `if x.rec != none {`, `x.rec = none` replaces the whole option.
const autofree_narrowed_option_assign_source = "import os

struct Row {
	name string
	tags []string
}

struct Cache {
mut:
	row   ?Row
	text  ?string
	names ?[]string
	count ?int
}

fn row(n int) Row {
	return Row{
		name: 'r'.repeat(n)
		tags: ['t'.repeat(n)]
	}
}

fn no_text() ?string {
	return none
}

fn (mut c Cache) clear() {
	if c.row != none {
		c.row = none
	}
	if c.text != none {
		c.text = none
	}
	if c.names != none {
		c.names = none
	}
	if c.count != none {
		c.count = none
	}
}

fn (mut c Cache) fill(n int) {
	c.row = row(n)
	c.text = 's'.repeat(n)
	c.names = ['n'.repeat(n)]
	c.count = n
}

fn check(n int) {
	mut c := Cache{}
	c.fill(n)
	c.clear()
	assert c.row == none && c.text == none && c.names == none && c.count == none
	c.fill(n)
	if c.row != none {
		c.row = row(n + 1)
		assert c.row.name == 'r'.repeat(n + 1)
		assert c.row.tags == ['t'.repeat(n + 1)]
	}
	if c.names != none {
		c.names = ['m'.repeat(n), 'o'.repeat(n)]
		assert c.names.len == 2
	}
	if c.text != none {
		c.text = 'u'.repeat(n)
		assert c.text == 'u'.repeat(n)
		c.text = no_text()
	}
	assert c.text == none
	names := c.names or { [] }
	assert names == ['m'.repeat(n), 'o'.repeat(n)]
}

fn main() {
	n := os.args.len + 3
	for _ in 0 .. 3 {
		check(n)
	}
	println('ok')
}
"

fn test_autofree_narrowed_option_assign() {
	root := os.join_path(os.vtmp_dir(), 'autofree_narrowed_option_assign_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_narrowed_option_assign_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-nocache', '-autofree', '-gc', 'none',
			'run', source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
	}
}
