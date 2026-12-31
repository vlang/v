import os

// The string of `s := it.next() or { break }` and `if s := it.next() {` is freed.
const autofree_option_string_loop_source = "struct Words {
mut:
	n int
}

struct Kept {
mut:
	last string
	all  []string
}

fn (mut w Words) next() ?string {
	if w.n <= 0 {
		return none
	}
	w.n--
	return 'word \${w.n}'
}

fn use_loop_break(n int) {
	mut total := 0
	mut w := Words{n}
	for {
		word := w.next() or { break }
		total += word.len
	}
	assert total == 18
}

fn use_loop_continue(n int) {
	mut total := 0
	mut w := Words{n}
	for _ in 0 .. n + 1 {
		word := w.next() or { continue }
		total += word.len
	}
	assert total == 18
}

fn use_nested_exit(n int) {
	mut total := 0
	mut w := Words{n}
	for {
		word := w.next() or {
			if total > 0 {
				break
			} else {
				return
			}
		}
		total += word.len
	}
	assert total == 18
}

fn use_fallback(n int) {
	mut total := 0
	mut w := Words{n}
	for i in 0 .. n + 1 {
		word := w.next() or {
			if i > 9 {
				break
			}
			'none'
		}
		total += word.len
	}
	assert total == 22
}

fn use_guard(n int) {
	mut total := 0
	mut w := Words{n}
	for {
		if word := w.next() {
			total += word.len
		} else {
			break
		}
	}
	assert total == 18
}

fn use_guard_mut(n int) {
	mut total := 0
	mut w := Words{n}
	if mut word := w.next() {
		word += '!'
		total = word.len
	}
	assert total == 7
}

fn use_stored(n int) {
	mut total := 0
	mut w := Words{n}
	mut kept := Kept{}
	for {
		word := w.next() or { break }
		kept.last = word
		kept.all << word
	}
	total = kept.all.len
	assert total == 3 && kept.last == 'word 0' && kept.all[0] == 'word 2'
}

fn use_guard_stored(n int) {
	mut total := 0
	mut w := Words{n}
	mut kept := Kept{}
	for {
		if word := w.next() {
			kept.last = word
			kept.all << word
		} else {
			break
		}
	}
	total = kept.all.len
	assert total == 3 && kept.last == 'word 0' && kept.all[0] == 'word 2'
}

fn use_assigned(n int) {
	mut total := 0
	mut w := Words{n}
	mut last := ''
	for {
		word := w.next() or { break }
		last = word
	}
	total = last.len
	assert total == 6 && last == 'word 0'
}

fn main() {
	eprintln('BEGIN loop_break')
	use_loop_break(3)
	eprintln('END loop_break')
	eprintln('BEGIN loop_continue')
	use_loop_continue(3)
	eprintln('END loop_continue')
	eprintln('BEGIN nested_exit')
	use_nested_exit(3)
	eprintln('END nested_exit')
	eprintln('BEGIN fallback')
	use_fallback(3)
	eprintln('END fallback')
	eprintln('BEGIN guard')
	use_guard(3)
	eprintln('END guard')
	eprintln('BEGIN guard_mut')
	use_guard_mut(3)
	eprintln('END guard_mut')
	eprintln('BEGIN stored')
	use_stored(3)
	eprintln('END stored')
	eprintln('BEGIN guard_stored')
	use_guard_stored(3)
	eprintln('END guard_stored')
	eprintln('BEGIN assigned')
	use_assigned(3)
	eprintln('END assigned')
	println('ok')
}
"

fn region(output string, name string) string {
	assert output.contains('BEGIN ${name}\n'), output
	assert output.contains('END ${name}\n'), output
	return output.all_after('BEGIN ${name}\n').all_before('END ${name}\n')
}

fn test_autofree_option_string_loop() {
	root := os.join_path(os.vtmp_dir(), 'autofree_option_string_loop_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_option_string_loop_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', '-d', 'trace_vcalloc', 'run',
			source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
		for name in ['loop_break', 'loop_continue', 'nested_exit', 'fallback', 'guard', 'guard_mut',
			'stored', 'guard_stored', 'assigned'] {
			r := region(out.output, name)
			allocs := r.split_into_lines().filter(it.starts_with('_v_malloc')
				|| it.starts_with('malloc_noscan') || it.starts_with('vcalloc ')).len
			assert allocs > 0, out.output
			assert r.count('free ptr:') == allocs, '${jobs} ${name}: ${out.output}'
		}
	}
}
