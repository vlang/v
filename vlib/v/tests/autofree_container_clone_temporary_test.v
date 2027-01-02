import os

// The clone of an array or map that no variable holds is freed after its use.
const autofree_container_clone_temporary_source = "struct Item {
	list []string
	tags map[string]string
	name string
}

fn new_item(n int) Item {
	return Item{
		list: ['x'.repeat(n), 'y'.repeat(n)]
		tags: {
			'k': 'v'.repeat(n)
		}
		name: 'n'.repeat(n)
	}
}

fn first_long(item Item, n int) string {
	for x in item.list.clone() {
		if x.len == n {
			return x
		}
	}
	return ''
}

fn use_field_list(n int) {
	list := new_item(n).list.clone()
	assert list[1] == 'yyy'
}

fn use_field_map(n int) {
	tags := new_item(n).tags.clone()
	size := tags['k'].len
	assert size == 3
}

fn use_field_loop(n int) {
	mut size := 0
	for x in new_item(n).list.clone() {
		size += x.len
	}
	assert size == 6
}

fn use_loop(n int) {
	item := new_item(n)
	mut size := 0
	for i, x in item.list.clone() {
		size += x.len + i
	}
	assert size == 7 && item.list[0] == 'xxx'
}

fn use_loop_map(n int) {
	item := new_item(n)
	mut size := 0
	for _, v in item.tags.clone() {
		size += v.len
	}
	assert size == 3
}

fn use_loop_break(n int) {
	item := new_item(n)
	for x in item.list.clone() {
		assert x == 'xxx'
		break
	}
}

fn use_loop_return(n int) {
	item := new_item(n)
	x := first_long(item, n)
	assert x == 'xxx'
}

fn use_stored(n int) {
	item := new_item(n)
	mut all := []string{}
	for x in item.list.clone() {
		all << x
	}
	assert all[0] == 'xxx' && all[1] == 'yyy'
}

fn use_read(n int) {
	item := new_item(n)
	size := item.list.clone().len + item.list.clone()[0].len
	assert size == 5
}

fn use_joined(n int) {
	item := new_item(n)
	text := item.list.clone().join(',')
	assert text == 'xxx,yyy'
}

fn main() {
	eprintln('BEGIN field_list')
	use_field_list(3)
	eprintln('END field_list')
	eprintln('BEGIN field_map')
	use_field_map(3)
	eprintln('END field_map')
	eprintln('BEGIN field_loop')
	use_field_loop(3)
	eprintln('END field_loop')
	eprintln('BEGIN loop')
	use_loop(3)
	eprintln('END loop')
	eprintln('BEGIN loop_map')
	use_loop_map(3)
	eprintln('END loop_map')
	eprintln('BEGIN loop_break')
	use_loop_break(3)
	eprintln('END loop_break')
	eprintln('BEGIN loop_return')
	use_loop_return(3)
	eprintln('END loop_return')
	eprintln('BEGIN stored')
	use_stored(3)
	eprintln('END stored')
	eprintln('BEGIN read')
	use_read(3)
	eprintln('END read')
	eprintln('BEGIN joined')
	use_joined(3)
	eprintln('END joined')
	println('ok')
}
"

fn region(output string, name string) string {
	assert output.contains('BEGIN ${name}\n'), output
	assert output.contains('END ${name}\n'), output
	return output.all_after('BEGIN ${name}\n').all_before('END ${name}\n')
}

fn test_autofree_container_clone_temporary() {
	root := os.join_path(os.vtmp_dir(), 'autofree_container_clone_temporary_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_container_clone_temporary_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', '-d', 'trace_vcalloc', 'run',
			source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
		for name in ['field_list', 'field_map', 'field_loop', 'loop', 'loop_map', 'loop_break',
			'loop_return', 'stored', 'read', 'joined'] {
			r := region(out.output, name)
			allocs := r.split_into_lines().filter(it.starts_with('_v_malloc')
				|| it.starts_with('malloc_noscan') || it.starts_with('vcalloc ')).len
			assert allocs > 0, out.output
			assert r.count('free ptr:') == allocs, '${jobs} ${name}: ${out.output}'
		}
	}
}
