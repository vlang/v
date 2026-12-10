import os

const autofree_array_append_branch_source = 'fn make(n int) []string {
	return ["a".repeat(n), "b".repeat(n)]
}

fn check_if() {
	mut values := []string{cap: 6}
	eprintln("BEGIN if")
	for i in 0 .. 3 {
		values << if i % 2 == 0 { make(i + 1) } else { make(i + 2) }
	}
	eprintln("END if")
	assert values == ["a", "b", "aaa", "bbb", "aaa", "bbb"]
}

fn check_else_if() {
	mut values := []string{cap: 6}
	eprintln("BEGIN else_if")
	for i in 0 .. 3 {
		values << if i == 0 { make(1) } else if i == 1 { make(2) } else { make(3) }
	}
	eprintln("END else_if")
	assert values == ["a", "b", "aa", "bb", "aaa", "bbb"]
}

fn check_match() {
	mut values := []string{cap: 6}
	eprintln("BEGIN match")
	for i in 0 .. 3 {
		values << match i {
			0 { make(1) }
			1 { make(2) }
			else { make(3) }
		}
	}
	eprintln("END match")
	assert values == ["a", "b", "aa", "bb", "aaa", "bbb"]
}

fn check_nested() {
	mut values := []string{cap: 8}
	eprintln("BEGIN nested")
	for i in 0 .. 4 {
		values << (if i < 2 {
			if i == 0 { make(1) } else { make(2) }
		} else {
			match i {
				2 {
					n := i + 1
					make(n)
				}
				else { make(4) }
			}
		})
	}
	eprintln("END nested")
	assert values == ["a", "b", "aa", "bb", "aaa", "bbb", "aaaa", "bbbb"]
}

struct OptionalStrings {
mut:
	values ?[]string
}

fn check_optional() ! {
	mut holder := OptionalStrings{
		values: []string{cap: 12}
	}
	eprintln("BEGIN optional")
	for i in 0 .. 3 {
		holder.values or { return error("none") } << if i % 2 == 0 { make(i + 1) } else { make(i + 2) }
	}
	for i in 0 .. 3 {
		holder.values or { return error("none") } << (match i {
			0 { make(1) }
			1 { make(2) }
			else { make(3) }
		})
	}
	eprintln("END optional")
	values := holder.values or { return error("none") }
	assert values == ["a", "b", "aaa", "bbb", "aaa", "bbb", "a", "b", "aa", "bb", "aaa", "bbb"]
}

fn borrow(values []int) []int {
	return values
}

fn mixed_return(values []int, fresh bool) []int {
	if fresh {
		return [5, 6]
	}
	return values
}

fn nested_return(values []int, first bool, second bool) []int {
	return if first {
		if second {
			return values
		}
		[5, 6]
	} else {
		[7, 8]
	}
}

fn make_ints(n int) []int {
	return [n, n + 1]
}

fn check_borrowed(flag bool) {
	first := [1, 2]
	second := [3, 4]
	mut values := []int{cap: 16}
	values << if flag { first } else { second }
	values << match flag {
		true { first }
		else { second }
	}
	values << if flag { borrow(first) } else { borrow(second) }
	values << match flag {
		true { borrow(first) }
		else { borrow(second) }
	}
	values << if flag { mixed_return(first, false) } else { mixed_return(second, false) }
	values << match flag {
		true { mixed_return(first, false) }
		else { mixed_return(second, false) }
	}
	values << if flag { nested_return(first, true, true) } else { nested_return(second, true, true) }
	values << match flag {
		true { nested_return(first, true, true) }
		else { nested_return(second, true, true) }
	}
	assert first == [1, 2]
	assert second == [3, 4]
	assert values.len == 16
	for i in 0 .. 8 {
		assert values[i * 2] == if flag { 1 } else { 3 }
		assert values[i * 2 + 1] == if flag { 2 } else { 4 }
	}
}

fn check_mixed_borrowed(flag bool) {
	first := [1, 2]
	second := [3, 4]
	mut values := []int{cap: 4}
	values << if flag { first } else { make_ints(5) }
	values << match flag {
		true { second }
		else { make_ints(7) }
	}
	assert first == [1, 2]
	assert second == [3, 4]
	assert values == [1, 2, 3, 4]
}

fn main() {
	check_if()
	check_else_if()
	check_match()
	check_nested()
	check_optional() or { panic(err) }
	check_borrowed(true)
	check_borrowed(false)
	check_mixed_borrowed(true)
}
'

fn test_autofree_releases_array_buffers_from_append_branches() {
	root := os.join_path(os.vtmp_dir(), 'autofree_array_append_branch_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_array_append_branch_source)!
	for mode in [['-no-parallel'], []string{}] {
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', ...mode, 'run', source])
		assert out.exit_code == 0, '${mode}: ${out.output}'
		// Capacity is reserved before each region, so each append frees exactly the
		// returned array buffer. Its string elements stay alive in the destination.
		for region, expected in {
			'if':       3
			'else_if':  3
			'match':    3
			'nested':   4
			'optional': 6
		} {
			trace := out.output.all_after('BEGIN ${region}\n').all_before('END ${region}\n')
			assert trace.count('free ptr:') == expected, '${mode} ${region}: ${out.output}'
		}
	}
}
