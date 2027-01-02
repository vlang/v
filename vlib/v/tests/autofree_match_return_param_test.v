import os

// A function that returns its parameter from a `match` gives a copy, which the caller frees.
const autofree_match_return_param_source = "struct Item {
	name string
}

type Row = Item | []Item

type Text = int | string

fn elements(row Row) []Item {
	return match row {
		Item { [row] }
		[]Item { row }
	}
}

fn items(row Row) []Item {
	match row {
		[]Item { return row }
		else { return []Item{} }
	}
}

fn text(t Text) string {
	return match t {
		int { t.str() }
		string { t }
	}
}

fn first(row Row, t Text) string {
	match row {
		Item {
			match t {
				int { return row.name }
				string { return t }
			}
		}
		[]Item {
			return row[0].name
		}
	}
}

// The body of a generic function returns the parameter itself.
fn generic_match[T](row Row, value T) []Item {
	return match row {
		Item { [row] }
		[]Item { row }
	}
}

fn generic_is[T](row Row, value T) []Item {
	if row is []Item {
		return row
	}
	return []Item{}
}

fn use_elements(row Row) {
	n := elements(row).len
	assert n == 2
}

fn use_items(row Row) {
	list := items(row)
	assert list[1].name == 'yy'
}

fn use_text(t Text) {
	s := text(t)
	assert s == 'tt'
}

fn use_first(row Row, t Text) {
	s := first(row, t)
	assert s == 'tt'
}

fn use_generic(n int) string {
	row := Row([Item{'x'.repeat(n)}, Item{'y'.repeat(n)}])
	a := generic_match(row, 1)
	b := generic_is(row, 'b')
	return a[0].name + b[1].name + elements(row)[0].name
}

fn main() {
	n := 2
	row := Row([Item{'x'.repeat(n)}, Item{'y'.repeat(n)}])
	one := Row(Item{'z'.repeat(n)})
	t := Text('t'.repeat(n))
	eprintln('BEGIN elements')
	use_elements(row)
	eprintln('END elements')
	eprintln('BEGIN items')
	use_items(row)
	eprintln('END items')
	eprintln('BEGIN text')
	use_text(t)
	eprintln('END text')
	eprintln('BEGIN first')
	use_first(one, t)
	eprintln('END first')
	assert use_generic(3) == 'xxxyyyxxx'
	assert elements(one)[0].name + elements(row)[1].name == 'zzyy'
	assert text(Text(5)) == '5'
	println('ok')
}
"

fn region(output string, name string) string {
	assert output.contains('BEGIN ${name}\n'), output
	assert output.contains('END ${name}\n'), output
	return output.all_after('BEGIN ${name}\n').all_before('END ${name}\n')
}

fn test_autofree_match_return_param() {
	root := os.join_path(os.vtmp_dir(), 'autofree_match_return_param_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_match_return_param_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', '-d', 'trace_vcalloc', 'run',
			source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
		for name in ['elements', 'items', 'text', 'first'] {
			r := region(out.output, name)
			allocs := r.split_into_lines().filter(it.starts_with('_v_malloc')
				|| it.starts_with('malloc_noscan') || it.starts_with('vcalloc ')).len
			assert allocs > 0, out.output
			assert r.count('free ptr:') == allocs, '${jobs} ${name}: ${out.output}'
		}
	}
}
