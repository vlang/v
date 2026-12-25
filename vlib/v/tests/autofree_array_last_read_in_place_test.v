import os

// With -autofree, `names.last() == 'x'` reads the string in the array. It must not make a copy
// that nothing frees.
const autofree_array_last_read_in_place_source = "import os

struct Typ {
	name string
}

fn compare(names []string) int {
	mut n := 0
	if names.last() == 'xx' {
		n++
	}
	if 'w' == names.first() {
		n++
	}
	if names.first() != names.last() {
		n++
	}
	if names.last() in ['xx', 'y'] {
		n++
	}
	return n
}

fn lengths(names []string) int {
	return names.first().len + names.last().len + int(names.last()[0]) - int(`x`)
}

fn fields(types []Typ) int {
	return types.first().name.len + types.last().name.len
}

fn count(names []string) int {
	return names.last().count('x')
}

fn replace_last(mut names []string) bool {
	names[names.len - 1] = 'zz'.repeat(names.len)
	return true
}

fn main() {
	// Not a constant, because V folds a constant repeat() into a literal.
	n := os.args.len
	mut total := 0
	eprintln('BEGIN reads')
	for _ in 0 .. 3 {
		names := ['w'.repeat(n), 'x'.repeat(n + 1)]
		total += compare(names)
		total += lengths(names)
		total += count(names)
		types := [Typ{'a'.repeat(n)}, Typ{'b'.repeat(n + 1)}]
		total += fields(types)
	}
	eprintln('END reads')
	assert total == 36
	// The array changes between the two reads, so the first one must be a copy.
	mut names := ['w'.repeat(n), 'x'.repeat(n + 1)]
	text := names.last() + replace_last(mut names).str() + names.last()
	assert text == 'xxtruezzzz'
	kept := names.last()
	names.clear()
	assert kept == 'zzzz'
	println('ok')
}
"

fn region(output string, name string) string {
	assert output.contains('BEGIN ${name}\n'), output
	assert output.contains('END ${name}\n'), output
	return output.all_after('BEGIN ${name}\n').all_before('END ${name}\n')
}

fn test_autofree_array_last_read_in_place() {
	root := os.join_path(os.vtmp_dir(), 'autofree_array_last_read_in_place_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_array_last_read_in_place_source) or { panic(err) }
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

// The in-place read must keep the panic of `first()` and `last()` for an empty array, also where
// the index itself has no bounds check.
const autofree_empty_array_first_last_source = "import os

struct Typ {
	name string
}

struct Holder {
mut:
	names []string
	types []Typ
	reads int
}

fn (mut h Holder) next_names() []string {
	h.reads++
	return h.names
}

@[direct_array_access]
fn first_string(names []string) bool {
	return names.first() == 'x'
}

@[direct_array_access]
fn last_string(names []string) bool {
	return names.last() == 'x'
}

@[direct_array_access]
fn first_field(types []Typ) bool {
	return types.first().name == 'x'
}

@[direct_array_access]
fn last_field(types &[]Typ) bool {
	return types.last().name == 'x'
}

fn checked_last(names []string) bool {
	return names.last() == 'x'
}

// The check must run only when the read does.
@[direct_array_access]
fn guarded(h &Holder) int {
	mut n := 0
	if h.names.len > 0 && h.names.last() == 'x' {
		n++
	}
	if h.names.len == 0 || h.names.first() == 'x' {
		n += 2
	}
	if h.types.len > 0 && h.types.last().name == 'x' {
		n += 4
	}
	n += if h.types.len > 0 { h.types.first().name.len } else { 8 }
	return n
}

@[direct_array_access]
fn pop_all(mut names []string) int {
	mut n := 0
	for names.len > 0 && names.last() == 'x' {
		names.delete_last()
		n++
	}
	return n
}

fn main() {
	mut h := Holder{}
	match os.args[1] {
		'first_string' { println(first_string(h.names)) }
		'last_string' { println(last_string(h.names)) }
		'first_field' { println(first_field(h.types)) }
		'last_field' { println(last_field(&h.types)) }
		'checked_last' { println(checked_last(h.names)) }
		else {
			assert guarded(&h) == 10
			h.names << 'x'.repeat(os.args.len - 1)
			h.types << Typ{'x'.repeat(os.args.len - 1)}
			assert guarded(&h) == 8
			assert first_string(h.names) && last_string(h.names)
			assert first_field(h.types) && last_field(&h.types)
			assert h.next_names().first() == 'x'
			assert h.next_names().last() == 'x'
			assert h.reads == 2
			mut names := ['a', 'x', 'x']
			assert pop_all(mut names) == 2
			names.delete_last()
			assert pop_all(mut names) == 0
			println('ok')
		}
	}
}
"

fn test_autofree_empty_array_first_last_panics() {
	root := os.join_path(os.vtmp_dir(), 'autofree_empty_array_first_last_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	exe := os.join_path(root, 'main.exe')
	os.write_file(source, autofree_empty_array_first_last_source) or { panic(err) }
	for flags in [[]string{}, ['-d', 'no_bounds_checking']] {
		mut args := [@VEXE, '-no-retry-compilation', '-autofree', '-gc', 'none']
		args << flags
		args << ['-o', exe, source]
		build := os.exec(args)
		assert build.exit_code == 0, '${flags}: ${build.output}'
		good := os.exec([exe, 'ok'])
		assert good.exit_code == 0, '${flags}: ${good.output}'
		assert good.output.trim_space() == 'ok', '${flags}: ${good.output}'
		for name in ['first_string', 'last_string', 'first_field', 'last_field', 'checked_last'] {
			method := if name.starts_with('first') { 'first' } else { 'last' }
			res := os.exec([exe, name])
			assert res.exit_code != 0, '${flags} ${name}: ${res.output}'
			assert res.output.contains('array.${method}: array is empty'), '${flags} ${name}: ${res.output}'
		}
	}
}
