import os

const field_propagation_source = "struct Member {
	key  string
	size int
}

fn value(n int) !int {
	if n > 2 {
		return error('too big')
	}
	return n
}

fn members(n int) !int {
	mut list := []Member{cap: n}
	for i in 1 .. n {
		key := 'k'.repeat(i)
		list << Member{key, value(i)!}
	}
	return list.last().key.len
}

fn missing() ?int {
	return none
}

struct Pair {
	first string
	second string
	size int
}

fn pair_size(n int) ?int {
	first := 'a'.repeat(n)
	second := 'b'.repeat(n + 1)
	mut list := []Pair{cap: 1}
	list << Pair{first, second, missing()?}
	return list.len + first.len + second.len
}

fn lookup(sizes map[int]int, n int) !int {
	key := 'k'.repeat(n)
	mut list := []Member{cap: 1}
	list << Member{key, sizes[n]!}
	return list.len + key.len
}

fn main() {
	eprintln('BEGIN')
	n := members(4) or { -1 }
	eprintln('END')
	assert n == -1
	assert members(3)! == 2
	eprintln('OPTION')
	size := pair_size(3) or { -1 }
	eprintln('DONE')
	assert size == -1
	sizes := map[int]int{}
	eprintln('LOOKUP')
	found := lookup(sizes, 3) or { -1 }
	eprintln('FINISH')
	assert found == -1
}
"

fn test_autofree_drops_copied_field_on_propagation() {
	dir := os.join_path(os.vtmp_dir(), 'field_propagation_${os.getpid()}')
	os.mkdir_all(dir)!
	defer { os.rmdir_all(dir) or {} }
	source := os.join_path(dir, 'main.v')
	os.write_file(source, field_propagation_source)!
	out := os.exec([@VEXE, '-autofree', '-gc', 'none', '-d', 'trace_free', 'run', source])
	assert out.exit_code == 0, out.output
	assert out.output.contains('BEGIN\n') && out.output.contains('END\n'), out.output
	trace := out.output.all_after('BEGIN\n').all_before('END\n')
	// Three keys and their copies, the list buffer and the error.
	assert trace.count('free ptr:') == 8, out.output
	option_trace := out.output.all_after('OPTION\n').all_before('DONE\n')
	// Both locals and their copies, plus the empty list buffer.
	assert option_trace.count('free ptr:') == 5, out.output
	lookup_trace := out.output.all_after('LOOKUP\n').all_before('FINISH\n')
	// The local, the copy, the empty list buffer and the error.
	assert lookup_trace.count('free ptr:') == 4, out.output
}
