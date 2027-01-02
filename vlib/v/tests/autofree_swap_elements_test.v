import os

// A swap of elements or fields moves the values, so nothing is copied or lost.
const autofree_swap_elements_source = "struct Row {
mut:
	name string
	tags []string
	next int
}

struct Table {
mut:
	rows  []Row
	first string
	last  string
}

struct Names {
mut:
	a string
	b string
	c string
}

fn double(text string) string {
	return text.repeat(2)
}

fn reverse(mut list []string) {
	for i in 0 .. list.len / 2 {
		list[i], list[list.len - 1 - i] = list[list.len - 1 - i], list[i]
	}
}

fn (mut table Table) flip() {
	table.first, table.last = table.last, table.first
	table.rows[0], table.rows[1] = table.rows[1], table.rows[0]
	table.rows[0].tags[0], table.rows[1].tags[0] = table.rows[1].tags[0], table.rows[0].tags[0]
}

fn use_elements() {
	mut list := [double('a'), double('b'), double('c')]
	reverse(mut list)
	assert list[0] == 'cc' && list[1] == 'bb' && list[2] == 'aa'
	list[0], list[1], list[2] = list[1], list[2], list[0]
	assert list[0] == 'bb' && list[1] == 'aa' && list[2] == 'cc'
	i, j := 1, 1
	list[i], list[j] = list[j], list[i]
	assert list[1] == 'aa'
}

fn use_fields() {
	mut table := Table{
		rows:  [Row{double('p'), [double('x')], 0}, Row{double('q'), [double('y')], 0}]
		first: double('f')
		last:  double('l')
	}
	table.flip()
	mut names := Names{double('a'), double('b'), double('c')}
	names.a, names.b, names.c = names.b, names.c, names.a
	assert names.a == 'bb' && names.b == 'cc' && names.c == 'aa'
	assert table.first == 'll' && table.last == 'ff'
	assert table.rows[0].name == 'qq' && table.rows[1].name == 'pp'
	assert table.rows[0].tags[0] == 'xx' && table.rows[1].tags[0] == 'yy'
}

// The second target is another row after the first assignment.
fn use_changed_index() {
	mut rows := [Row{double('p'), [], 1}, Row{double('q'), [], 2}, Row{double('r'), [], 0}]
	rows[0], rows[rows[0].next] = rows[rows[0].next], rows[0]
	for row in rows {
		assert row.name.len == 2
	}
}

fn main() {
	eprintln('BEGIN elements')
	use_elements()
	eprintln('END elements')
	eprintln('BEGIN fields')
	use_fields()
	eprintln('END fields')
	use_changed_index()
	println('ok')
}
"

// These assignments must copy the values: two of the targets are the same place, or the first
// assignment changes the place that the second target names.
const autofree_no_swap_source = "struct Row {
mut:
	name string
	len  int
}

struct Node {
mut:
	name string
}

struct Links {
mut:
	x &Node
	y &Node
	z &Node
}

struct Body {
mut:
	name string
	prev &Link = unsafe { nil }
}

struct Link {
mut:
	body Body
	next &Link = unsafe { nil }
}

fn double(text string) string {
	return text + text
}

fn letters() []string {
	return [double('a'), double('b'), double('c')]
}

fn rotate(i int, j int, k int) {
	mut list := letters()
	list[i], list[j], list[k] = list[k], list[i], list[j]
	eprintln(list[0] + list[1] + list[2])
}

fn two_pairs(i int, j int, k int, m int) {
	mut list := letters()
	list[i], list[j], list[k], list[m] = list[j], list[i], list[m], list[k]
	eprintln(list[0] + list[1] + list[2])
}

fn same_number() {
	mut list := letters()
	list[0], list[0x0], list[1] = list[1], list[0], list[0x0]
	eprintln(list[0] + list[1] + list[2])
}

fn same_object() {
	mut n := &Node{double('n')}
	mut m := &Node{double('m')}
	mut links := Links{n, n, m}
	links.x.name, links.y.name, links.z.name = links.z.name, links.x.name, links.y.name
	eprintln(n.name + m.name)
	// Each new value frees the old one.
	n.name = double('x')
	m.name = double('y')
}

fn len_field() {
	mut rows := [Row{double('a'), 1}, Row{double('b'), 2}, Row{double('c'), 0}]
	row := unsafe { &rows[0] }
	rows[0], rows[row.len] = rows[row.len], rows[0]
	eprintln(rows[0].name + rows[1].name + rows[2].name)
}

fn lists() [][]string {
	return [[double('a')], [double('b'), double('c')], [double('d'), double('e'), double('f')]]
}

fn pointer_len() {
	mut rows := lists()
	row := unsafe { &rows[0] }
	rows[0], rows[row.len] = rows[row.len], rows[0]
	eprintln(rows[0][0] + rows[1][0] + rows[2][0])
}

fn swap_by_len(mut rows [][]string, mut row []string) {
	rows[0], rows[row.len] = rows[row.len], rows[0]
}

fn mut_param_len() {
	mut rows := lists()
	swap_by_len(mut rows, mut rows[0])
	eprintln(rows[0][0] + rows[1][0] + rows[2][0])
}

// The first assignment changes `n.body.prev`.
fn cyclic() {
	mut n := &Link{ body: Body{ name: double('n') } }
	mut a := &Link{ body: Body{ name: double('a') } }
	mut b := &Link{ body: Body{ name: double('b') } }
	n.next, n.body.prev, a.body.prev, b.body.prev = n, a, b, b
	n.next.next.body, n.body.prev.body = n.body.prev.body, n.next.next.body
	eprintln(n.body.name + a.body.name + b.body.name)
	// Each new value frees the old one.
	n.body.name = double('x')
	a.body.name = double('y')
	b.body.name = double('z')
}

fn main() {
	eprintln('BEGIN distinct')
	rotate(0, 1, 2)
	eprintln('END distinct')
	eprintln('BEGIN rotate')
	rotate(0, 0, 1)
	eprintln('END rotate')
	eprintln('BEGIN two_pairs')
	two_pairs(0, 1, 0, 2)
	eprintln('END two_pairs')
	eprintln('BEGIN same_number')
	same_number()
	eprintln('END same_number')
	eprintln('BEGIN same_object')
	same_object()
	eprintln('END same_object')
	eprintln('BEGIN len_field')
	len_field()
	eprintln('END len_field')
	eprintln('BEGIN pointer_len')
	pointer_len()
	eprintln('END pointer_len')
	eprintln('BEGIN mut_param_len')
	mut_param_len()
	eprintln('END mut_param_len')
	eprintln('BEGIN cyclic')
	cyclic()
	eprintln('END cyclic')
}
"

const autofree_no_swap_results = {
	'distinct':      'ccaabb'
	'rotate':        'aaaacc'
	'two_pairs':     'ccaaaa'
	'same_number':   'aaaacc'
	'same_object':   'nnnn'
	'len_field':     'bbbbaa'
	'pointer_len':   'bbbbaa'
	'mut_param_len': 'bbbbaa'
	'cyclic':        'aaaann'
}

fn region(output string, name string) string {
	assert output.contains('BEGIN ${name}\n'), output
	assert output.contains('END ${name}\n'), output
	return output.all_after('BEGIN ${name}\n').all_before('END ${name}\n')
}

fn test_autofree_swap_elements() {
	root := os.join_path(os.vtmp_dir(), 'autofree_swap_elements_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_swap_elements_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', '-d', 'trace_vcalloc', 'run',
			source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
		for name in ['elements', 'fields'] {
			r := region(out.output, name)
			allocs := r.split_into_lines().filter(it.starts_with('_v_malloc')
				|| it.starts_with('malloc_noscan') || it.starts_with('vcalloc ')).len
			assert allocs > 0, out.output
			assert r.count('free ptr:') == allocs, '${jobs} ${name}: ${out.output}'
		}
	}
}

fn test_autofree_same_or_changed_places_are_not_swapped() {
	root := os.join_path(os.vtmp_dir(), 'autofree_no_swap_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_no_swap_source) or { panic(err) }
	// Without real frees, no address is used again, so an address in two lines is a double free.
	out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
		'-gc', 'none', '-d', 'trace_free', '-d', 'builtin_free_nop', 'run', source])
	assert out.exit_code == 0, out.output
	mut wrong := []string{}
	for name, expected in autofree_no_swap_results {
		lines := region(out.output, name).split_into_lines()
		mut freed := map[string]bool{}
		for line in lines {
			if !line.starts_with('free ptr: ') || line in ['free ptr: (nil)', 'free ptr: 0x0'] {
				continue
			}
			if freed[line] { wrong << '${name}: double ${line}' }
			freed[line] = true
		}
		if expected !in lines { wrong << '${name}: expected ${expected}' }
		if freed.len == 0 { wrong << '${name}: no frees' }
	}
	assert wrong.len == 0, wrong.join('\n') + '\n' + out.output
}
