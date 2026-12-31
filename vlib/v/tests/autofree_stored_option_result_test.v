import os

// A variable that keeps an option result owns a copy if the function returned its argument.
const autofree_stored_option_result_source = "struct Item {
	name string
}

struct Holder {
	item ?Item
}

fn triple(text string) string {
	return text.repeat(3)
}

fn same(item ?Item) ?Item {
	return item
}

fn same_list(list ?[]string) ?[]string {
	return list
}

fn wrap(item Item) ?Item {
	return item
}

fn checked(item Item) !Item {
	return item
}

fn new_item() ?Item {
	return Item{triple('n')}
}

fn returned(item ?Item) ?Item {
	result := same(item)
	return result
}

fn name_of(item ?Item) string {
	if value := item {
		return value.name.clone()
	}
	return 'none'
}

fn use_option(item ?Item, plain Item, list ?[]string, holder Holder) {
	first := same(item)
	if value := first {
		assert value.name == 'ooo'
	}
	second := wrap(plain)
	if value := second {
		assert value.name == 'ppp'
	}
	third := same(holder.item)
	if value := third {
		assert value.name == 'hhh'
	}
	mut fourth := same(item)
	fourth = same(item)
	if value := fourth {
		assert value.name == 'ooo'
	}
	texts := same_list(list)
	if value := texts {
		assert value == ['lll']
	}
}

fn use_holder(item ?Item) {
	holder := Holder{
		item: same(item)
	}
	if value := holder.item {
		assert value.name == 'ooo'
	}
	stored := returned(item)
	if value := stored {
		assert value.name == 'ooo'
	}
}

fn use_new() {
	item := new_item()
	if value := item {
		assert value.name == 'nnn'
	}
	none_item := same(none)
	assert none_item == none
}

fn main() {
	item := ?Item(Item{triple('o')})
	plain := Item{triple('p')}
	list := ?[]string([triple('l')])
	holder := Holder{Item{triple('h')}}
	eprintln('BEGIN option')
	use_option(item, plain, list, holder)
	use_option(item, plain, list, holder)
	eprintln('END option')
	eprintln('BEGIN holder')
	use_holder(item)
	use_holder(item)
	eprintln('END holder')
	eprintln('BEGIN new')
	use_new()
	use_new()
	eprintln('END new')
	assert name_of(item) == 'ooo'
	assert plain.name == 'ppp'
	assert name_of(holder.item) == 'hhh'
	println('ok')
}
"

fn region(output string, name string) string {
	assert output.contains('BEGIN ${name}\n'), output
	assert output.contains('END ${name}\n'), output
	return output.all_after('BEGIN ${name}\n').all_before('END ${name}\n')
}

fn test_autofree_stored_option_result() {
	root := os.join_path(os.vtmp_dir(), 'autofree_stored_option_result_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_stored_option_result_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', '-d', 'trace_vcalloc', 'run',
			source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
		for name in ['option', 'holder', 'new'] {
			r := region(out.output, name)
			allocs := r.split_into_lines().filter(it.starts_with('_v_malloc')
				|| it.starts_with('malloc_noscan') || it.starts_with('vcalloc ')).len
			assert allocs > 0, out.output
			assert r.count('free ptr:') == allocs, '${jobs} ${name}: ${out.output}'
		}
	}
}
