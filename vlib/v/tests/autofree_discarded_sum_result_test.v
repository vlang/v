import os

// With -autofree, an unused result of `f()!` or `f() or {...}` was never freed if its type was a sum
// type or an interface, or a struct or array that contains a sum type.
const autofree_discarded_sum_result_regions = ['sum_result', 'sum_option', 'sum_blank', 'sum_if',
	'sum_array', 'sum_field', 'interface_result', 'interface_kept', 'sum_kept']

const autofree_discarded_sum_result_source = "struct Lines {
	items []string
}

struct Label {
	name string
}

type Shape = Lines | Label

struct Group {
	shapes []Shape
	name   string
	first  ?Shape
}

interface Named {
	count() int
}

fn (l Lines) count() int {
	return l.items.len
}

fn text(i int) string {
	return 'v\${i}'
}

fn make_shape(i int) !Shape {
	if i > 90 {
		return error('big')
	}
	if i == 1 {
		return Label{text(i)}
	}
	return Lines{[text(i)]}
}

fn find_shape(i int) ?Shape {
	if i > 90 {
		return none
	}
	return Lines{[text(i)]}
}

fn make_shapes(i int) ![]Shape {
	return [make_shape(i)!]
}

fn make_group(i int) !Group {
	return Group{[make_shape(i)!], text(i), make_shape(i)!}
}

fn make_named(i int) !Named {
	if i > 90 {
		return error('big')
	}
	return Lines{[text(i)]}
}

fn pass(n Named) !Named {
	if n.count() > 90 {
		return error('big')
	}
	return n
}

fn store(l Lines) !Shape {
	if l.items.len > 90 {
		return error('big')
	}
	return l
}

fn use_sum_result(i int) !int {
	make_shape(i)!
	return 1
}

fn use_sum_option(i int) !int {
	find_shape(i) or { return 1 }
	return 2
}

fn use_sum_blank(i int) !int {
	_ := make_shape(i)!
	return 1
}

fn use_sum_if(i int) !int {
	if _ := find_shape(i) {
		return 1
	}
	return 0
}

fn use_sum_array(i int) !int {
	make_shapes(i)!
	return 1
}

fn use_sum_field(i int) !int {
	make_group(i)!
	return 1
}

fn use_interface_result(i int) !int {
	make_named(i)!
	return 1
}

fn use_interface_kept(i int) !int {
	n := make_named(i)!
	pass(n)!
	return n.count()
}

fn use_sum_kept(i int) !int {
	l := Lines{[text(i)]}
	store(l)!
	return l.items[0].len
}

fn main() {
	mut total := 0
	eprintln('BEGIN sum_result')
	for i in 0 .. 4 {
		total += use_sum_result(i)!
	}
	eprintln('END sum_result')
	eprintln('BEGIN sum_option')
	for i in 0 .. 4 {
		total += use_sum_option(i)!
	}
	eprintln('END sum_option')
	eprintln('BEGIN sum_blank')
	for i in 0 .. 4 {
		total += use_sum_blank(i)!
	}
	eprintln('END sum_blank')
	eprintln('BEGIN sum_if')
	for i in 0 .. 4 {
		total += use_sum_if(i)!
	}
	eprintln('END sum_if')
	eprintln('BEGIN sum_array')
	for i in 0 .. 4 {
		total += use_sum_array(i)!
	}
	eprintln('END sum_array')
	eprintln('BEGIN sum_field')
	for i in 0 .. 4 {
		total += use_sum_field(i)!
	}
	eprintln('END sum_field')
	eprintln('BEGIN interface_result')
	for i in 0 .. 4 {
		total += use_interface_result(i)!
	}
	eprintln('END interface_result')
	eprintln('BEGIN interface_kept')
	for i in 0 .. 4 {
		total += use_interface_kept(i)!
	}
	eprintln('END interface_kept')
	eprintln('BEGIN sum_kept')
	for i in 0 .. 4 {
		total += use_sum_kept(i)!
	}
	eprintln('END sum_kept')
	println('ok \${total}')
}
"

fn region(output string, name string) string {
	assert output.contains('BEGIN ${name}\n'), output
	assert output.contains('END ${name}\n'), output
	return output.all_after('BEGIN ${name}\n').all_before('END ${name}\n')
}

fn test_autofree_discarded_sum_result() {
	root := os.join_path(os.vtmp_dir(), 'autofree_discarded_sum_result_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_discarded_sum_result_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', '-d', 'trace_vcalloc', 'run',
			source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok 44'), out.output
		for name in autofree_discarded_sum_result_regions {
			r := region(out.output, name)
			allocs := r.split_into_lines().filter(it.starts_with('_v_malloc')
				|| it.starts_with('malloc_noscan') || it.starts_with('vcalloc ')).len
			assert allocs > 0, out.output
			assert r.count('free ptr:') == allocs, '${jobs} ${name}: ${out.output}'
		}
	}
}
