import os

// With -autofree, `return if c { v.cols } else { x }` gives the caller a copy of the field of the
// local `v`, because the function frees all of `v`. The caller must not read freed memory.
const autofree_returned_branch_local_field_source = "module main

import os

struct View {
	name  string
	cols  []string
	attrs map[string]string
}

fn new_view(n int, c string) View {
	return View{
		name:  c.repeat(n)
		cols:  [c.repeat(n), c.repeat(n + 1)]
		attrs: {
			'k': c.repeat(n)
		}
	}
}

fn from_if(n int, first bool) []string {
	v := new_view(n, 'a')
	return if first { v.cols } else { ['b'.repeat(n)] }
}

fn from_match(n int, first bool) []string {
	v := new_view(n, 'a')
	return match first {
		true { v.cols }
		else { ['b'.repeat(n)] }
	}
}

fn from_two(n int, first bool) []string {
	v := new_view(n, 'a')
	w := new_view(n, 'b')
	return if first { v.cols } else { w.cols }
}

fn from_nested(n int, first bool) []string {
	v := new_view(n, 'a')
	w := new_view(n, 'b')
	return if first {
		if n > 1 { v.cols } else { w.cols }
	} else {
		w.cols
	}
}

fn from_map(n int, first bool) map[string]string {
	v := new_view(n, 'a')
	w := new_view(n, 'b')
	return if first { v.attrs } else { w.attrs }
}

fn check(result []string, want string) {
	// Reuses the memory of a result that is already free.
	other := [new_view(want.len, 'x'), new_view(want.len, 'y'), new_view(want.len, 'z')]
	assert result[0] == want, result[0]
	assert other.len == 3
}

fn main() {
	n := os.args.len + 5
	for _ in 0 .. 3 {
		for first in [true, false] {
			want := (if first { 'a' } else { 'b' }).repeat(n)
			r1 := from_if(n, first)
			check(r1, want)
			r2 := from_match(n, first)
			check(r2, want)
			r3 := from_two(n, first)
			check(r3, want)
			r4 := from_nested(n, first)
			check(r4, want)
			r5 := from_map(n, first)
			check(['c'], 'c')
			assert r5['k'] == want
		}
	}
	println('ok')
}
"

fn test_autofree_returned_branch_local_field() {
	root := os.join_path(os.vtmp_dir(), 'autofree_returned_branch_local_field_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_returned_branch_local_field_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', 'run', source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
	}
}
