import os

// A value parameter stays on the stack if it is passed to a function that only copies its fields to a new struct.
const autofree_new_struct_borrows_param_source = "struct Item {
	name string
	size int
}

struct Holder {
	item &Item
}

// The new struct holds only copies, so `item` does not outlive the call.
fn boxed(item &Item) voidptr {
	return voidptr(&Item{
		name: item.name.clone()
		size: item.size
	})
}

fn copied(item &Item) &Item {
	return &Item{
		name: item.name.clone()
		size: item.size + 1
	}
}

// The new struct holds `item`, so the caller must move its parameter to the heap.
fn held(item &Item) &Holder {
	return &Holder{
		item: unsafe { item }
	}
}

fn make_boxed(item Item) voidptr {
	return boxed(item)
}

fn make_copied(item Item) &Item {
	return copied(item)
}

fn make_held(item Item) &Holder {
	return held(item)
}

fn overwrite_stack(n int) int {
	mut values := [64]int{}
	for i in 0 .. 64 {
		values[i] = n + i
	}
	return if n == 0 { values[3] } else { overwrite_stack(n - 1) + values[5] }
}

fn drop(item &Item) {
	unsafe {
		item.name.free()
		free(item)
	}
}

fn use_boxed(item Item) {
	made := unsafe { &Item(make_boxed(item)) }
	assert made.name == 'nnn' && made.size == 7
	drop(made)
}

fn use_copied(item Item) {
	made := make_copied(item)
	assert made.name == 'nnn' && made.size == 8
	drop(made)
}

fn use_held(item Item) {
	holder := make_held(item)
	assert overwrite_stack(20) > 0
	assert holder.item.name == 'nnn' && holder.item.size == 7
}

fn main() {
	item := Item{
		name: 'n'.repeat(3)
		size: 7
	}
	eprintln('BEGIN boxed')
	use_boxed(item)
	eprintln('END boxed')
	eprintln('BEGIN copied')
	use_copied(item)
	eprintln('END copied')
	use_held(item)
	println('ok')
}
"

fn region(output string, name string) string {
	assert output.contains('BEGIN ${name}\n'), output
	assert output.contains('END ${name}\n'), output
	return output.all_after('BEGIN ${name}\n').all_before('END ${name}\n')
}

fn test_autofree_new_struct_borrows_param() {
	root := os.join_path(os.vtmp_dir(), 'autofree_new_struct_borrows_param_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_new_struct_borrows_param_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', '-d', 'trace_vcalloc', 'run',
			source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
		for name in ['boxed', 'copied'] {
			r := region(out.output, name)
			allocs := r.split_into_lines().filter(it.starts_with('_v_malloc')
				|| it.starts_with('malloc_noscan') || it.starts_with('vcalloc ')).len
			assert allocs > 0, out.output
			assert r.count('free ptr:') == allocs, '${jobs} ${name}: ${out.output}'
		}
	}
}
