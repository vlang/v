import os

// With -autofree, `delete()` and the other methods that remove elements change the array
// itself when it is a `mut` loop variable, not a copy of it.
const autofree_mut_loop_array_delete_source = "module main

@[heap]
struct Plan {
mut:
	opts  map[int][]string
	lists [][]string
	one   []string
}

fn drop(mut p Plan) {
	for k, mut codes in p.opts {
		if k == 0 {
			i := codes.index('b')
			if i >= 0 {
				codes.delete(i)
			}
		}
	}
}

fn more(mut p Plan) {
	for k, mut codes in p.opts {
		if k == 1 {
			codes.delete_many(0, 2)
			codes.trim(1)
			codes.delete_last()
		}
	}
}

fn lists(mut p Plan) {
	for mut l in p.lists {
		l.delete(0)
	}
	mut one := &p.one
	one.delete(0)
}

fn main() {
	mut p := &Plan{}
	p.opts[0] = ['a'.repeat(2), 'b'.repeat(1)]
	p.opts[1] = ['c'.repeat(2), 'd'.repeat(1), 'e'.repeat(3), 'f'.repeat(2)]
	p.lists = [['g'.repeat(2), 'h'.repeat(2)], ['i'.repeat(2)]]
	p.one = ['j'.repeat(2), 'k'.repeat(2)]
	drop(mut p)
	more(mut p)
	lists(mut p)
	// New strings can reuse the memory of the freed ones.
	churn := ['q'.repeat(2), 'r'.repeat(1), 's'.repeat(3)]
	assert churn.len == 3
	assert p.opts[0] == ['aa']
	assert p.opts[1] == []string{}
	assert p.lists == [['hh'], []string{}]
	assert p.one == ['kk']
	println('ok')
}
"

fn test_autofree_mut_loop_array_delete() {
	root := os.join_path(os.vtmp_dir(), 'autofree_mut_loop_array_delete_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_mut_loop_array_delete_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', 'run', source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.trim_space() == 'ok', '${jobs}: ${out.output}'
	}
}
