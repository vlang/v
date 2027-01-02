import os

// A struct that is read in an `unsafe` block still belongs to its source.
const autofree_unsafe_struct_read_source = "struct Item {
mut:
	name  string
	parts []string
}

struct Store {
mut:
	items map[string]Item
	list  []Item
	item  Item
	texts []string
	text  string
}

fn double(text string) string {
	return text.repeat(2)
}

fn new_item(text string) Item {
	return Item{double(text), [double(text)]}
}

fn use_read(store &Store) {
	first := unsafe { store.items['a'] }
	assert first.name == 'aa'
	second := unsafe { store.list[0] }
	assert second.parts == ['bb']
	third := unsafe { store.item }
	assert third.name == 'cc'
	kept := first
	assert kept.name == 'aa'
	missing := unsafe { store.items['none'] }
	assert missing.name == ''
}

fn use_or(store &Store, has bool) {
	first := unsafe { store.items['a'] or { new_item('n') } }
	assert first.name == 'aa'
	second := unsafe { store.items['none'] or { new_item('n') } }
	assert second.name == 'nn'
	third := unsafe {
		if has { store.item } else { new_item('n') }
	}
	assert third.name == if has { 'cc' } else { 'nn' }
}

fn use_assignment(store &Store) {
	mut item := new_item('n')
	if store.list.len > 0 {
		item = unsafe { store.item }
	}
	assert item.name == 'cc'
	mut other := unsafe { store.item }
	other = new_item('o')
	assert other.name == 'oo'
}

fn use_store(store &Store) {
	mut copy := Store{
		texts: unsafe { store.texts }
		text:  unsafe { store.text }
	}
	copy.items['x'] = unsafe { store.items['a'] }
	copy.item = unsafe { store.item }
	copy.list << unsafe { store.list[0] }
	assert copy.items['x'].name == 'aa' && copy.item.name == 'cc'
	assert copy.list[0].name == 'bb'
	assert copy.texts == ['tt'] && copy.text == 'ss'
	items := [unsafe { store.item }]
	assert items[0].name == 'cc'
}

fn use_field(store &Store) {
	mut item := unsafe { store.item }
	item.name = 'literal'
	assert item.name == 'literal'
	assert store.item.name == 'cc'
}

fn shares_array(mut store Store) {
	mut texts := unsafe { store.texts }
	texts[0] = store.texts[0]
	assert store.texts == ['tt']
}

fn main() {
	mut store := Store{
		items: {
			'a': new_item('a')
		}
		list:  [new_item('b')]
		item:  new_item('c')
		texts: [double('t')]
		text:  double('s')
	}
	eprintln('BEGIN read')
	use_read(store)
	use_read(store)
	eprintln('END read')
	eprintln('BEGIN or')
	use_or(store, true)
	use_or(store, false)
	eprintln('END or')
	eprintln('BEGIN assignment')
	use_assignment(store)
	use_assignment(store)
	eprintln('END assignment')
	eprintln('BEGIN store')
	use_store(store)
	use_store(store)
	eprintln('END store')
	use_field(store)
	use_field(store)
	shares_array(mut store)
	assert store.items['a'].name == 'aa' && store.items['a'].parts == ['aa']
	assert store.list[0].name == 'bb' && store.item.name == 'cc'
	assert store.texts == ['tt'] && store.text == 'ss'
	println('ok')
}
"

fn region(output string, name string) string {
	assert output.contains('BEGIN ${name}\n'), output
	assert output.contains('END ${name}\n'), output
	return output.all_after('BEGIN ${name}\n').all_before('END ${name}\n')
}

fn test_autofree_unsafe_struct_read() {
	root := os.join_path(os.vtmp_dir(), 'autofree_unsafe_struct_read_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_unsafe_struct_read_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', '-d', 'trace_vcalloc', 'run',
			source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
		for name in ['read', 'or', 'assignment', 'store'] {
			r := region(out.output, name)
			allocs := r.split_into_lines().filter(it.starts_with('_v_malloc')
				|| it.starts_with('malloc_noscan') || it.starts_with('vcalloc ')).len
			assert allocs > 0, out.output
			assert r.count('free ptr:') == allocs, '${jobs} ${name}: ${out.output}'
		}
	}
}
