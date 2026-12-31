import os

// The value of an `if` or `match` branch can read a local of the branch, which is freed at the end of the branch.
const autofree_branch_local_value_source = "struct Item {
	name  string
	parts []string
}

fn new_item(n int) Item {
	return Item{
		name:  'n'.repeat(n)
		parts: ['p'.repeat(n)]
	}
}

fn sum(s string) int {
	mut total := 0
	for c in s {
		total += int(c)
	}
	return total
}

fn use_if(k int) {
	assert sum(if k == 0 {
		item := new_item(2)
		item.name
	} else {
		'e'
	}) == if k == 0 { 220 } else { 101 }
	assert sum(if k == 0 {
		text := 'a'.repeat(2)
		text
	} else {
		'e'
	}) == if k == 0 { 194 } else { 101 }
	assert sum(if k == 0 {
		item := new_item(2)
		item.parts[0]
	} else {
		'e'
	}) == if k == 0 { 224 } else { 101 }
}

fn use_mixed(k int, fallback string) {
	assert sum(if k == 0 {
		item := new_item(2)
		item.name
	} else {
		fallback
	}) == if k == 0 { 220 } else { 204 }
	assert sum(match k {
		0 {
			fallback
		}
		else {
			item := new_item(2)
			item.name
		}
	}) == if k == 0 { 204 } else { 220 }
	assert fallback == 'ff'
}

fn check_mixed() {
	fallback := 'f'.repeat(2)
	use_mixed(0, fallback)
	use_mixed(1, fallback)
	assert fallback == 'ff'
}

fn use_match(k int) {
	assert sum(match k {
		0 {
			item := new_item(2)
			item.name
		}
		1 {
			'e'
		}
		else {
			text := 'a'.repeat(2)
			text
		}
	}) == at([220, 101, 194]!, k)
}

fn at(values [3]int, k int) int {
	return values[k]
}

fn use_nested(k int) {
	assert sum(if k == 0 {
		item := new_item(2)
		if item.parts.len == 1 { item.name } else { item.parts[0] }
	} else {
		'e'
	}) == if k == 0 { 220 } else { 101 }
}

fn use_compared(k int) {
	same := (if k == 0 {
		item := new_item(2)
		item.name
	} else {
		'e'
	}) == 'nn'
	assert same == (k == 0)
}

fn use_stored(k int) {
	mut names := []string{}
	names << if k == 0 {
		item := new_item(2)
		item.name
	} else {
		'e'
	}
	name := match k {
		0 {
			item := new_item(2)
			item.name
		}
		else {
			'e'
		}
	}
	assert names[0] == name && name == if k == 0 { 'nn' } else { 'e' }
}

fn returned(k int) string {
	return if k == 0 {
		item := new_item(2)
		item.name
	} else {
		'e'
	}
}

fn use_returned(k int) {
	name := returned(k)
	assert name == if k == 0 { 'nn' } else { 'e' }
}

fn use_literal(k int) {
	item := if k == 0 {
		name := 'a'.repeat(2)
		old := new_item(2)
		Item{
			...old
			name: name
		}
	} else {
		new_item(1)
	}
	assert item.name.len == 2 - k && item.parts[0].len == 2 - k
	list := if k == 0 {
		name := 'a'.repeat(2)
		[name, if name.len == 2 { name } else { 'b' }]
	} else {
		['e']
	}
	assert list[0] == if k == 0 { 'aa' } else { 'e' }
}

fn find(k int) ?(Item, string) {
	if k == 0 {
		return new_item(2), 'f'.repeat(2)
	}
	return none
}

fn use_guard(k int) {
	item := if old, name := find(k) {
		Item{
			...old
			name: name
		}
	} else {
		new_item(1)
	}
	assert item.name.len == 2 - k && item.parts[0].len == 2 - k
}

fn returned_literal(k int) Item {
	return if old, name := find(k) {
		Item{
			name:  name
			parts: old.parts
		}
	} else {
		new_item(1)
	}
}

fn use_returned_literal(k int) {
	item := returned_literal(k)
	assert item.name.len == 2 - k && item.parts[0].len == 2 - k
}

fn main() {
	eprintln('BEGIN if')
	use_if(0)
	use_if(1)
	eprintln('END if')
	eprintln('BEGIN mixed')
	check_mixed()
	eprintln('END mixed')
	eprintln('BEGIN match')
	use_match(0)
	use_match(1)
	use_match(2)
	eprintln('END match')
	eprintln('BEGIN nested')
	use_nested(0)
	use_nested(1)
	eprintln('END nested')
	eprintln('BEGIN compared')
	use_compared(0)
	use_compared(1)
	eprintln('END compared')
	eprintln('BEGIN stored')
	use_stored(0)
	use_stored(1)
	eprintln('END stored')
	eprintln('BEGIN returned')
	use_returned(0)
	use_returned(1)
	eprintln('END returned')
	eprintln('BEGIN literal')
	use_literal(0)
	use_literal(1)
	eprintln('END literal')
	eprintln('BEGIN guard')
	use_guard(0)
	use_guard(1)
	eprintln('END guard')
	eprintln('BEGIN returned_literal')
	use_returned_literal(0)
	use_returned_literal(1)
	eprintln('END returned_literal')
	println('ok')
}
"

fn region(output string, name string) string {
	assert output.contains('BEGIN ${name}\n'), output
	assert output.contains('END ${name}\n'), output
	return output.all_after('BEGIN ${name}\n').all_before('END ${name}\n')
}

fn test_autofree_branch_local_value() {
	root := os.join_path(os.vtmp_dir(), 'autofree_branch_local_value_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_branch_local_value_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', '-d', 'trace_vcalloc', 'run',
			source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
		for name in ['if', 'match', 'nested', 'compared', 'stored', 'returned', 'literal', 'guard',
			'returned_literal', 'mixed'] {
			r := region(out.output, name)
			allocs := r.split_into_lines().filter(it.starts_with('_v_malloc')
				|| it.starts_with('malloc_noscan') || it.starts_with('vcalloc ')).len
			assert allocs > 0, out.output
			assert r.count('free ptr:') == allocs, '${jobs} ${name}: ${out.output}'
		}
	}
}
