import os

// An assignment to a nested map uses the key before the block frees it.
const autofree_nested_map_assign_in_block_source = "import os

struct State {
mut:
	names map[string]map[string]string
	ids   map[string]map[int]string
	deep  map[string]map[string]map[string]string
}

fn group(n int) string {
	return 'group' + (n % 2).str()
}

// This reuses storage that was freed by mistake.
fn reuse(n int) {
	other := ['x'.repeat(n), 'y'.repeat(n), 'z'.repeat(n)]
	assert other.len == 3
}

fn check(n int) {
	mut st := State{}
	for i in 0 .. 4 {
		if n > 0 {
			key := 'a'.repeat(n) + i.str()
			st.names[group(i)][key] = 'x'
		}
		if n > 0 {
			key := 'a'.repeat(n) + i.str()
			value := 'b'.repeat(n) + i.str()
			st.names[group(i)][key] = value
		} else {
			key := 'c'.repeat(n)
			st.names[key][key] = 'x'
		}
		if n > 0 {
			value := 'b'.repeat(n) + i.str()
			st.ids[group(i)][i] = value
		}
		if n > 0 {
			key := 'a'.repeat(n) + i.str()
			st.deep[group(i)][key][key] = 'x'
		}
		if n > 0 {
			key := 'a'.repeat(n) + i.str()
			st.names[group(i)][key] += 'y'
		}
	}
	reuse(n)
	a := 'a'.repeat(n)
	b := 'b'.repeat(n)
	assert st.names['group0'].keys() == [a + '0', a + '2']
	assert st.names['group1'][a + '3'] == b + '3y'
	assert st.ids['group1'][3] == b + '3'
	assert st.deep['group0'].keys() == [a + '0', a + '2']
	assert st.deep['group0'][a + '2'][a + '2'] == 'x'
}

fn main() {
	n := os.args.len + 3
	for _ in 0 .. 3 {
		check(n)
	}
	println('ok')
}
"

fn test_autofree_nested_map_assign_in_block() {
	root := os.join_path(os.vtmp_dir(), 'autofree_nested_map_assign_in_block_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_nested_map_assign_in_block_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-nocache', '-autofree', '-gc', 'none',
			'run', source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
	}
}
