import os

// A struct update copies the fields that it takes from a dereferenced base, such as `Item{...*item}`.
const autofree_dereferenced_update_base_source = "struct Item {
	name  string
	parts []string
}

struct Holder {
	item &Item
}

struct Store {
mut:
	items []Item
}

fn renamed(item &Item, name string) Item {
	return Item{
		...*item
		name: name + '!'
	}
}

fn checked(item &Item, name string) !Item {
	return Item{
		...*item
		name: name + '!'
	}
}

fn optional(holder Holder, name string) ?Item {
	return Item{
		...*holder.item
		name: name + '!'
	}
}

fn replace(target &Item, source &Item, name string) {
	unsafe {
		*target = Item{
			...*source
			name: name + '!'
		}
	}
}

fn replace_from_value(target &Item, source Item, name string) {
	unsafe {
		*target = Item{
			...source
			name: name + '!'
		}
	}
}

fn rename(target &Item, name string) {
	unsafe {
		*target = Item{
			...*target
			name: name + '!'
		}
	}
}

fn new_item(n int) Item {
	return Item{
		name:  'n'.repeat(n)
		parts: ['p'.repeat(n)]
	}
}

fn use_returned(item &Item) {
	first := renamed(item, 'a')
	assert first.name == 'a!' && first.parts[0] == 'ppp'
	second := checked(item, 'b') or { return }
	assert second.name == 'b!' && second.parts[0] == 'ppp'
	third := optional(Holder{ item: unsafe { item } }, 'c') or { return }
	assert third.name == 'c!' && third.parts[0] == 'ppp'
	assert item.name == 'nnn' && item.parts[0] == 'ppp'
}

fn use_replaced(item &Item) {
	mut target := new_item(5)
	for _ in 0 .. 3 {
		replace(&target, item, 'a')
		assert target.name == 'a!' && target.parts[0] == 'ppp'
		replace_from_value(&target, *item, 'b')
		assert target.name == 'b!' && target.parts[0] == 'ppp'
		rename(&target, 'c')
		assert target.name == 'c!' && target.parts[0] == 'ppp'
	}
	assert item.name == 'nnn' && item.parts[0] == 'ppp'
}

fn use_appended(item &Item) {
	mut store := Store{}
	for _ in 0 .. 3 {
		store.items << Item{
			...*item
			name: 'a'.repeat(4)
		}
	}
	assert store.items.len == 3 && store.items[2].parts[0] == 'ppp'
	assert item.name == 'nnn' && item.parts[0] == 'ppp'
}

fn same(item Item) Item {
	return item
}

fn renamed_result(item Item, name string) Item {
	return Item{
		...same(item)
		name: name + '!'
	}
}

fn use_call_result(item Item) {
	for _ in 0 .. 2 {
		result := renamed_result(item, 'd')
		assert result.name == 'd!' && result.parts[0] == 'ppp'
	}
	assert item.name == 'nnn' && item.parts[0] == 'ppp'
}

fn main() {
	item := new_item(3)
	eprintln('BEGIN returned')
	use_returned(&item)
	eprintln('END returned')
	eprintln('BEGIN replaced')
	use_replaced(&item)
	eprintln('END replaced')
	eprintln('BEGIN appended')
	use_appended(&item)
	eprintln('END appended')
	eprintln('BEGIN result')
	use_call_result(item)
	eprintln('END result')
	assert item.name == 'nnn' && item.parts[0] == 'ppp'
	println('ok')
}
"

fn region(output string, name string) string {
	assert output.contains('BEGIN ${name}\n'), output
	assert output.contains('END ${name}\n'), output
	return output.all_after('BEGIN ${name}\n').all_before('END ${name}\n')
}

fn test_autofree_dereferenced_update_base() {
	root := os.join_path(os.vtmp_dir(), 'autofree_dereferenced_update_base_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_dereferenced_update_base_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', '-d', 'trace_vcalloc', 'run',
			source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
		for name in ['returned', 'replaced', 'appended', 'result'] {
			r := region(out.output, name)
			allocs := r.split_into_lines().filter(it.starts_with('_v_malloc')
				|| it.starts_with('malloc_noscan') || it.starts_with('vcalloc ')).len
			assert allocs > 0, out.output
			assert r.count('free ptr:') == allocs, '${jobs} ${name}: ${out.output}'
		}
	}
}
