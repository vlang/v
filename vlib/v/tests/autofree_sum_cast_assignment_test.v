import os

// An assignment of a parameter that is cast to a sum type, such as `m[k] = Sum(p)`, copies it.
const autofree_sum_cast_assignment_source = "struct Item {
	parts []string
}

struct Group {
	names map[string]string
}

type Entry = Group | Item

type Outer = Entry | int

type Value = int | string

struct Holder {
mut:
	entry Entry
}

fn length(entry Entry) int {
	return if entry is Item { entry.parts[0].len } else { 0 }
}

fn store_parameter(item Item, text string) {
	mut by_name := map[string]Entry{}
	by_name['x'] = Entry(item)
	assert length(by_name['x'] or { Entry(Group{}) }) == 3
	mut holder := Holder{
		entry: Item{['q'.repeat(2)]}
	}
	for _ in 0 .. 2 {
		holder.entry = Entry(item)
	}
	assert length(holder.entry) == 3
	mut list := [Entry(Item{['q'.repeat(2)]})]
	list[0] = Entry(item)
	assert length(list[0]) == 3
	mut values := map[string]Value{}
	values['x'] = Value(text)
	assert values.len == 1
}

fn store_nested(item Item, items []Item) {
	mut outer := map[string]Outer{}
	outer['x'] = Outer(Entry(item))
	outer['y'] = Outer(Entry(items[0]))
	assert outer.len == 2
}

fn store_element(items []Item) {
	mut by_name := map[string]Entry{}
	by_name['x'] = Entry(items[0])
	assert length(by_name['x'] or { Entry(Group{}) }) == 3
	mut list := []Entry{}
	list << Entry(items[0])
	assert length(list[0]) == 3
	literal := [Entry(items[0])]
	assert length(literal[0]) == 3
	holder := Holder{
		entry: Entry(items[0])
	}
	assert length(holder.entry) == 3
}

fn store_loop_variable(items []Item) {
	mut by_name := map[string]Entry{}
	for i, item in items {
		by_name[i.str()] = Entry(item)
	}
	assert length(by_name['0'] or { Entry(Group{}) }) == 3
}

fn main() {
	items := [Item{['p'.repeat(3)]}]
	text := 't'.repeat(3)
	eprintln('BEGIN parameter')
	store_parameter(items[0], text)
	eprintln('END parameter')
	eprintln('BEGIN nested')
	store_nested(items[0], items)
	eprintln('END nested')
	eprintln('BEGIN element')
	store_element(items)
	eprintln('END element')
	eprintln('BEGIN loop')
	store_loop_variable(items)
	eprintln('END loop')
	assert items[0].parts[0] == 'ppp' && text == 'ttt'
	println('ok')
}
"

fn region(output string, name string) string {
	assert output.contains('BEGIN ${name}\n'), output
	assert output.contains('END ${name}\n'), output
	return output.all_after('BEGIN ${name}\n').all_before('END ${name}\n')
}

fn test_autofree_sum_cast_assignment() {
	root := os.join_path(os.vtmp_dir(), 'autofree_sum_cast_assignment_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_sum_cast_assignment_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', '-d', 'trace_vcalloc', 'run',
			source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
		for name in ['parameter', 'nested', 'element', 'loop'] {
			r := region(out.output, name)
			allocs := r.split_into_lines().filter(it.starts_with('_v_malloc')
				|| it.starts_with('malloc_noscan') || it.starts_with('vcalloc ')).len
			assert allocs > 0, out.output
			assert r.count('free ptr:') == allocs, '${jobs} ${name}: ${out.output}'
		}
	}
}
