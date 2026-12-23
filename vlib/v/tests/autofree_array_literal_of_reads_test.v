import os

// With -autofree, an array literal argument such as `[features[name]]` is freed after the call.
// Its elements are read from a map or an array, which still owns them, so only the array
// itself is freed.
const autofree_array_literal_of_reads_source = "module main

const features = {
	't1': 'f1'
	't2': 'f2'
}

struct Item {
	name string
}

struct Table {
	features []string
	items    []Item
}

struct Conn {
mut:
	tables map[string]Table
}

fn (mut c Conn) add(name string, f []string) ! {
	if name.len > 10 {
		return error('long')
	}
	c.tables[name] = Table{
		features: f
	}
}

fn (mut c Conn) add_items(name string, items []Item) {
	c.tables[name] = Table{
		items: items
	}
}

fn count(f []string) int {
	return f.len
}

fn run(l string) ! {
	mut c := Conn{}
	names := {
		't1': 'n1'.repeat(1)
		't2': 'n2'.repeat(1)
	}
	list := [l.repeat(2), l.repeat(3)]
	items := {
		't1': Item{l.repeat(2)}
		't2': Item{l.repeat(3)}
	}
	for name in ['t1', 't2'] {
		c.add(name, [features[name]])!
		c.add(name, [names[name], list[0]])!
		c.add_items(name, [items[name]])
		assert count([names[name], list[1]]) == 2
	}
	churn := ['q'.repeat(2), 'r'.repeat(2), 's'.repeat(3), 't'.repeat(3)]
	assert names['t1'] == 'n1' && list[1] == 'abcabcabc' && items['t2'].name == 'abcabcabc'
	assert c.tables['t2'].items[0].name == 'abcabcabc' && churn.len == 4
	c.add('t1', [names['t2'], list[1]])!
	assert c.tables['t1'].features == ['n2', 'abcabcabc']
}

fn main() {
	// Each value that run() makes, including the copies in c, must be freed when it returns.
	eprintln('BEGIN reads')
	run('abc') or { panic(err) }
	eprintln('END reads')
	println('ok')
}
"

fn region(output string, name string) string {
	assert output.contains('BEGIN ${name}\n'), output
	assert output.contains('END ${name}\n'), output
	return output.all_after('BEGIN ${name}\n').all_before('END ${name}\n')
}

fn test_autofree_array_literal_of_reads() {
	root := os.join_path(os.vtmp_dir(), 'autofree_array_literal_of_reads_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_array_literal_of_reads_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', '-d', 'trace_vcalloc', 'run',
			source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
		for name in ['reads'] {
			r := region(out.output, name)
			allocs := r.split_into_lines().filter(it.starts_with('_v_malloc')
				|| it.starts_with('malloc_noscan') || it.starts_with('vcalloc ')).len
			assert allocs > 0, out.output
			assert r.count('free ptr:') == allocs, '${jobs} ${name}: ${out.output}'
		}
	}
}
