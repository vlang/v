import os

// `x := f()` frees the result of `f`, so a caller that uses `f()` directly frees it too.
const autofree_direct_call_source = "struct Index {
	name  string
	table string
}

struct Catalog {
mut:
	indexes []Index
	last    []string
}

struct Node {
	op    int
	nodes []Node
}

fn (d Catalog) of(table string) []Index {
	return d.indexes.filter(it.table == table)
}

// The result is a field, so the caller gets a copy.
fn (d &Catalog) names() []string {
	return d.last
}

// The struct keeps the array, so the caller gets a copy.
fn (mut d Catalog) kept(n int) []string {
	list := ['k'.repeat(n)]
	d.last = list
	return list
}

fn same(list []string) []string {
	return list
}

fn (n Node) ends(s string, starts []int) []int {
	mut ends := []int{}
	match n.op {
		0 {
			for i in starts {
				if i < s.len {
					ends << i + 1
				}
			}
		}
		else {
			ends = starts.clone()
			for node in n.nodes {
				ends = node.ends(s, ends)
			}
		}
	}
	return ends
}

fn parts(list []string) []string {
	mut result := []string{}
	for s in list {
		if s[1..s.len - 1] !in result {
			result << s[1..s.len - 1]
		}
	}
	result.sort()
	return result
}

fn run(list []string, catalog Catalog, node Node) int {
	mut n := 0
	for index in catalog.of(list[1]) {
		n += index.name.len
	}
	for end in node.ends(list[0], [0, 1]) {
		n += end
	}
	for s in parts(list) {
		n += s.len
	}
	return n + parts(list).len
}

fn main() {
	list := ['ab'.repeat(3), 'b c'.repeat(3)]
	mut catalog := Catalog{
		indexes: [Index{list[0].clone(), list[1].clone()}, Index{'i'.repeat(3), 't'.repeat(3)}]
	}
	node := Node{1, [Node{}, Node{}]}
	eprintln('BEGIN')
	mut total := 0
	for _ in 0 .. 3 {
		total += run(list, catalog, node)
	}
	eprintln('END')
	assert catalog.kept(4).len + catalog.names().len + same(list).len == 4
	// A buffer that was freed too early is used again here.
	more := ['x'.repeat(4), 'y'.repeat(4), 'z'.repeat(6), 'w'.repeat(9)]
	assert more.len == 4
	assert catalog.last == ['kkkk'] && catalog.indexes[0].name == 'ababab'
	assert catalog.indexes[1].table == 'ttt' && list == ['ababab', 'b cb cb c']
	assert total == 72
	println('ok')
}
"

fn test_autofree_frees_a_call_result_as_a_local() {
	root := os.join_path(os.vtmp_dir(), 'autofree_direct_call_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_direct_call_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', '-d', 'trace_vcalloc', 'run',
			source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
		lines := out.output.all_after('BEGIN').all_before('END').split_into_lines()
		allocations := lines.filter(it.starts_with('_v_malloc') || it.starts_with('malloc_noscan')
			|| it.starts_with('vcalloc ')).len
		frees := lines.filter(it.contains('free ptr:')).len
		assert allocations > 0, '${jobs}: ${out.output}'
		assert frees == allocations, '${jobs}: ${frees} of ${allocations} freed'
	}
}
