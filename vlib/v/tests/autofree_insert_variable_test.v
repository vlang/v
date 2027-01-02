import os

// `insert` and `prepend` copy a variable that they put in an array, also if it is not a string.
const autofree_insert_variable_source = "struct Item {
	name  string
	parts []string
}

struct Group {
	names map[string]string
}

type Entry = Group | Item

fn new_item(n int) Item {
	return Item{
		name:  'n'.repeat(n)
		parts: ['p'.repeat(n)]
	}
}

fn insert_param(item Item) {
	mut items := []Item{}
	items.insert(0, item)
	items.prepend(item)
	assert items.len == 2 && items[0].name == 'nnn' && items[1].parts[0] == 'ppp'
}

fn insert_local(item Item) {
	mut items := []Item{}
	mut local := new_item(4)
	items.insert(0, local)
	local = new_item(5)
	items.prepend(local)
	assert items[0].name == 'nnnnn' && items[1].parts[0] == 'pppp'
	assert local.name == 'nnnnn' && local.parts[0] == 'ppppp'
}

fn insert_fallback(item Item, candidate ?Item) {
	mut items := []Item{}
	items.insert(0, candidate or { item })
	items.prepend(candidate or { item })
	assert items[0].name == 'nnn' && items[1].parts[0] == 'ppp'
}

fn insert_branch(item Item, first bool) {
	mut items := []Item{}
	other := new_item(4)
	items.insert(0, if first { item } else { other })
	assert items[0].parts[0].len == if first { 3 } else { 4 }
	assert other.parts[0] == 'pppp'
}

fn insert_containers(parts []string, names map[string]string) {
	mut lists := [][]string{}
	lists.insert(0, parts)
	lists.prepend(parts)
	assert lists[1][0] == 'ppp'
	mut maps := []map[string]string{}
	maps.insert(0, names)
	maps.prepend(names)
	assert maps[1]['k'] == 'vvv'
}

fn insert_sum(item Item, entry Entry) {
	mut entries := []Entry{}
	entries.insert(0, item)
	entries.prepend(Entry(item))
	entries.insert(1, entry)
	assert entries.len == 3
	first := entries[0]
	if first is Item {
		assert first.parts[0] == 'ppp'
	} else {
		assert false
	}
}

fn insert_option(item ?Item) {
	mut items := []Item{}
	if value := item {
		items.insert(0, value)
	}
	assert items.len == 1 && items[0].parts[0] == 'ppp'
}

fn insert_mut_loop() {
	mut source := [new_item(3)]
	mut items := []Item{}
	for mut item in source {
		items.insert(0, item)
		items.prepend(item)
		item = new_item(4)
	}
	assert items[0].name == 'nnn' && items[1].parts[0] == 'ppp'
	assert source[0].name == 'nnnn'
}

fn try_push_item(item Item) {
	mut items := []Item{cap: 1}
	assert items.try_push(item)
	for _ in 0 .. 3 {
		assert !items.try_push(item)
	}
	other := new_item(4)
	assert !items.try_push(if items.len == 1 { item } else { other })
	assert items.len == 1 && items[0].parts[0] == 'ppp'
}

fn try_insert_item(item Item) {
	mut items := []Item{cap: 1}
	assert !items.try_insert(2, item)
	assert items.try_insert(0, item)
	assert !items.try_insert(0, item)
	assert items.len == 1 && items[0].name == 'nnn'
}

fn main() {
	item := new_item(3)
	names := {
		'k': 'v'.repeat(3)
	}
	entry := Entry(new_item(6))
	optional := ?Item(new_item(3))
	eprintln('BEGIN try_push')
	try_push_item(item)
	eprintln('END try_push')
	eprintln('BEGIN try_insert')
	try_insert_item(item)
	eprintln('END try_insert')
	eprintln('BEGIN loop')
	insert_mut_loop()
	eprintln('END loop')
	eprintln('BEGIN param')
	insert_param(item)
	eprintln('END param')
	eprintln('BEGIN local')
	insert_local(item)
	eprintln('END local')
	eprintln('BEGIN branch')
	insert_branch(item, true)
	insert_branch(item, false)
	insert_fallback(item, none)
	eprintln('END branch')
	eprintln('BEGIN containers')
	insert_containers(item.parts, names)
	eprintln('END containers')
	eprintln('BEGIN sum')
	insert_sum(item, entry)
	eprintln('END sum')
	eprintln('BEGIN option')
	insert_option(optional)
	eprintln('END option')
	assert item.name == 'nnn' && item.parts[0] == 'ppp' && names['k'] == 'vvv'
	println('ok')
}
"

fn region(output string, name string) string {
	assert output.contains('BEGIN ${name}\n'), output
	assert output.contains('END ${name}\n'), output
	return output.all_after('BEGIN ${name}\n').all_before('END ${name}\n')
}

fn test_autofree_insert_variable() {
	root := os.join_path(os.vtmp_dir(), 'autofree_insert_variable_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_insert_variable_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', '-d', 'trace_vcalloc', 'run',
			source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
		for name in ['param', 'local', 'branch', 'containers', 'sum', 'option', 'try_push', 'try_insert',
			'loop'] {
			r := region(out.output, name)
			allocs := r.split_into_lines().filter(it.starts_with('_v_malloc')
				|| it.starts_with('malloc_noscan') || it.starts_with('vcalloc ')).len
			assert allocs > 0, out.output
			assert r.count('free ptr:') == allocs, '${jobs} ${name}: ${out.output}'
		}
	}
}
