import os

// A block that only the compiler makes, or writes twice, does not move the cleanup of other scopes.
const autofree_generated_block_scope_source = "struct Entry {
	values []int
}

fn text(n int) string {
	return 't'.repeat(n)
}

// The deferred block runs at each exit of the loop, and it has a local of its own.
fn deferred_local(n int, mut log []int) {
	for i := 0; i < 3; i++ {
		word := text(n + i)
		defer {
			twice := word + word
			log << twice.len
		}
		if i == 0 {
			continue
		}
		if i == 1 {
			break
		}
	}
	last := text(n)
	log << last.len
}

fn labelled(n int, mut log []int) {
	outer: for i in 0 .. 3 {
		defer {
			for k in 0 .. 5 {
				if k == 1 {
					continue
				}
				if k == 3 {
					break
				}
				part := text(k)
				log << part.len
			}
		}
		mut j := 0
		for {
			j++
			word := text(j)
			if i == 0 {
				continue outer
			}
			if word.len == 2 {
				break outer
			}
		}
	}
	last := [text(n)]
	log << last[0].len
}

// The conditions of the branches need statements before them.
fn matched(n int) int {
	match text(n) {
		text(1), text(2) {
			word := text(3)
			return word.len
		}
		text(3) {
			words := [text(4)]
			return words[0].len
		}
		else {
			return 0
		}
	}
}

fn returned_match(entries map[string]Entry, name string) int {
	words := [text(2)]
	found := match true {
		entries['a'].values.len > 0 { 1 }
		entries[name].values.len > 0 { words.len + 1 }
		else { 0 }
	}
	word := text(5)
	return found + word.len
}

fn lambda(list []int) int {
	word := text(2)
	result := list.map(|x| if x > 1 { x } else { 0 })
	if word.len == 2 {
		words := [text(3)]
		return words[0].len + result[1]
	}
	return 0
}

fn slice(s string, n int) !string {
	words := [text(n)]
	part := s[..n]!
	if part.len == n {
		word := text(n)
		return word + part + words[0]
	}
	return part
}

fn option_map(m map[string]?string) int {
	value := m['a'] or {
		word := text(8)
		word + 'x'
	}
	other := text(2)
	return value.len + other.len
}

fn guard(ch chan int) int {
	value := if x := <-ch {
		word := text(x)
		word.len
	} else if ch.len > 0 {
		0
	} else {
		words := [text(7)]
		words[0].len
	}
	other := text(1)
	return value + other.len
}

fn use_deferred_local() {
	mut log := []int{cap: 8}
	deferred_local(1, mut log)
	assert log.len == 3 && log[0] == 2 && log[1] == 4 && log[2] == 1
}

fn use_labelled() {
	mut log := []int{cap: 8}
	labelled(4, mut log)
	assert log.len == 5 && log[1] == 2 && log[3] == 2 && log[4] == 4
}

fn use_matched() {
	assert matched(2) == 3
	assert matched(3) == 4
	assert matched(5) == 0
}

fn use_slice() {
	assert slice('abcd', 2) or { '' } == 'ttabtt'
	assert slice('a', 2) or { 'none' } == 'none'
}

fn main() {
	eprintln('BEGIN deferred')
	use_deferred_local()
	eprintln('END deferred')
	eprintln('BEGIN labelled')
	use_labelled()
	eprintln('END labelled')
	eprintln('BEGIN matched')
	use_matched()
	eprintln('END matched')
	use_slice()
	entries := {
		'a': Entry{}
		'b': Entry{[1]}
	}
	assert returned_match(entries, 'b') == 7
	assert lambda([1, 2]) == 5
	assert option_map({
		'b': ?string('q')
	}) == 11
	assert option_map({
		'a': ?string('q')
	}) == 3
	ch := chan int{cap: 1}
	ch <- 3
	assert guard(ch) == 4
	ch.close()
	assert guard(ch) == 8
	println('ok')
}
"

fn region(output string, name string) string {
	assert output.contains('BEGIN ${name}\n'), output
	assert output.contains('END ${name}\n'), output
	return output.all_after('BEGIN ${name}\n').all_before('END ${name}\n')
}

fn test_autofree_generated_block_scope() {
	root := os.join_path(os.vtmp_dir(), 'autofree_generated_block_scope_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_generated_block_scope_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', '-d', 'trace_vcalloc', 'run',
			source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
		for name in ['deferred', 'labelled', 'matched'] {
			r := region(out.output, name)
			allocs := r.split_into_lines().filter(it.starts_with('_v_malloc')
				|| it.starts_with('malloc_noscan') || it.starts_with('vcalloc ')).len
			assert allocs > 0, out.output
			assert r.count('free ptr:') == allocs, '${jobs} ${name}: ${out.output}'
		}
	}
}
