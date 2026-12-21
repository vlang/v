import os

// `.first()` and `.last()` of an array of owned values, an `as` cast of an interface
// value and an array decompose (`...a`) check their operand with a generated `if` that
// panics. The checker did not see that `if`, so it must not take the drops of a source
// scope, such as the `if` after it.
const autofree_generated_panic_if_drops_source = "module main

struct Item {
	name string
}

interface Named {
	name string
}

fn last_item(items []Item, show bool) int {
	last := items.last()
	if show {
		println('last')
	}
	mut n := 0
	if last.name.len > 0 {
		label := last.name.repeat(2)
		n = label.len
	}
	return n
}

fn cast_item(named Named, show bool) int {
	item := named as Item
	if show {
		println('cast')
	}
	mut n := 0
	if item.name.len > 0 {
		label := item.name.repeat(2)
		n = label.len
	}
	return n
}

fn count(words ...string) int {
	return words.len
}

fn decompose(words []string, show bool) int {
	mut n := count(...words)
	if show {
		println('decompose')
	}
	if n > 0 {
		label := words[0].repeat(2)
		n += label.len
	}
	return n
}

fn main() {
	items := [Item{'a'.repeat(2)}]
	named := Named(Item{'b'.repeat(2)})
	words := ['c'.repeat(2)]
	eprintln('BEGIN last')
	for _ in 0 .. 3 {
		assert last_item(items, false) == 4
	}
	eprintln('END last')
	eprintln('BEGIN cast')
	for _ in 0 .. 3 {
		assert cast_item(named, false) == 4
	}
	eprintln('END cast')
	eprintln('BEGIN decompose')
	for _ in 0 .. 3 {
		assert decompose(words, false) == 5
	}
	eprintln('END decompose')
	println('ok')
}
"

fn region(output string, name string) string {
	assert output.contains('BEGIN ${name}\n'), output
	assert output.contains('END ${name}\n'), output
	return output.all_after('BEGIN ${name}\n').all_before('END ${name}\n')
}

fn test_autofree_generated_panic_if_takes_no_drop_record() {
	root := os.join_path(os.vtmp_dir(), 'autofree_generated_panic_if_drops_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_generated_panic_if_drops_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', 'run', source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
		for name in ['last', 'cast', 'decompose'] {
			r := region(out.output, name)
			allocs := r.split_into_lines().filter(it.starts_with('_v_malloc')
				|| it.starts_with('malloc_noscan')).len
			assert allocs > 0, out.output
			assert r.count('free ptr:') == allocs, '${jobs} ${name}: ${out.output}'
		}
	}
}
