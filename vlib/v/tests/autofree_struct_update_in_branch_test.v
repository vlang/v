import os

// A struct update in a branch copies its base, so the end of the function can free the base if
// another branch ran.
const autofree_struct_update_in_branch_source = "struct Item {
	name string
	tags []string
	flag bool
}

fn new_item(n int) Item {
	return Item{
		name: 'a'.repeat(n)
		tags: ['b'.repeat(n)]
	}
}

fn in_if(n int, on bool) int {
	item := new_item(n)
	mut size := 0
	if on {
		copy := Item{
			...item
			flag: true
		}
		size += copy.name.len
	}
	return size
}

fn in_else(n int, on bool) int {
	item := new_item(n)
	mut size := 1
	if on {
		size = 0
	} else {
		copy := Item{
			...item
			name: 'c'.repeat(n)
		}
		size += copy.name.len + copy.tags[0].len
	}
	return size + item.name.len
}

fn in_match(n int, on bool) int {
	item := new_item(n)
	mut items := []Item{}
	match on {
		true {
			items << Item{
				...item
				flag: true
			}
		}
		else {}
	}
	return items.len
}

fn as_value(n int, on bool) int {
	item := new_item(n)
	copy := if on {
		Item{
			...item
			name: 'c'.repeat(n + 1)
		}
	} else {
		Item{
			...item
			flag: true
		}
	}
	return copy.name.len + copy.tags[0].len
}

fn one_branch(n int, on bool) int {
	item := new_item(n)
	copy := if on {
		Item{
			...item
			flag: true
		}
	} else {
		new_item(n + 1)
	}
	return copy.name.len
}

fn straight(n int, on bool) int {
	item := new_item(n)
	copy := Item{
		...item
		flag: on
	}
	return copy.name.len
}

fn run(n int) {
	eprintln('BEGIN in_if')
	assert in_if(n, true) == n
	assert in_if(n, false) == 0
	eprintln('END in_if')
	eprintln('BEGIN in_else')
	assert in_else(n, true) == n
	assert in_else(n, false) == 3 * n + 1
	eprintln('END in_else')
	eprintln('BEGIN in_match')
	assert in_match(n, true) == 1
	assert in_match(n, false) == 0
	eprintln('END in_match')
	eprintln('BEGIN as_value')
	assert as_value(n, true) == 2 * n + 1
	assert as_value(n, false) == 2 * n
	eprintln('END as_value')
	eprintln('BEGIN one_branch')
	assert one_branch(n, true) == n
	assert one_branch(n, false) == n + 1
	eprintln('END one_branch')
	eprintln('BEGIN straight')
	assert straight(n, true) == n
	assert straight(n, false) == n
	eprintln('END straight')
}

fn main() {
	run(3)
	println('ok')
}
"

fn region(output string, name string) string {
	assert output.contains('BEGIN ${name}\n'), output
	assert output.contains('END ${name}\n'), output
	return output.all_after('BEGIN ${name}\n').all_before('END ${name}\n')
}

fn test_autofree_struct_update_in_branch() {
	root := os.join_path(os.vtmp_dir(), 'autofree_struct_update_in_branch_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_struct_update_in_branch_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', '-d', 'trace_vcalloc', 'run',
			source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
		for name in ['in_if', 'in_else', 'in_match', 'as_value', 'one_branch', 'straight'] {
			r := region(out.output, name)
			allocs := r.split_into_lines().filter(it.starts_with('_v_malloc')
				|| it.starts_with('malloc_noscan') || it.starts_with('vcalloc ')).len
			assert allocs > 0, out.output
			assert r.count('free ptr:') == allocs, '${jobs} ${name}: ${out.output}'
		}
	}
}
