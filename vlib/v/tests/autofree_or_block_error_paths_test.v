import os

// With -autofree, an `or` block frees an error that it only reads, also if another path of the block
// returns or keeps the error, or if the message of the error comes from a local variable.
const autofree_or_block_error_paths_source = "import os

struct AtEnd {
	Error
}

struct Keep {
mut:
	err IError = none
	msg string
}

fn read(n int) !int {
	if n == 0 {
		return AtEnd{}
	}
	if n < 0 {
		return error('negative \${n}')
	}
	return n
}

fn read_all(n int) !int {
	for {
		x := read(n) or {
			if err is AtEnd {
				break
			}
			return err
		}
		return x
	}
	return 5
}

fn read_or_keep(n int, mut k Keep) int {
	x := read(n) or {
		if err is AtEnd {
			return 7
		}
		k.err = err
		return 8
	}
	return x
}

fn read_or_nine(n int) !int {
	x := read(n) or {
		if err !is AtEnd {
			return err
		}
		9
	}
	return x
}

fn read_with_defer(n int) !int {
	x := read(n) or {
		defer {
			eprintln(err.msg())
		}
		if n < -1 {
			return err
		}
		9
	}
	return x
}

fn last_error(n int) IError {
	mut last := IError(none)
	for i in 0 .. 2 {
		read(n) or {
			last = err
			if i > 0 {
				break
			}
			continue
		}
	}
	return last
}

fn fail(n int) ! {
	message := 'long \${n}: ' + 'b'.repeat(4)
	if n > 1 {
		println(message)
	}
	return error(message)
}

fn fail_with(n int, names []string) ! {
	message := if n == 0 { 'none' } else { names[0] }
	return error_with_code(message, n)
}

fn keep_message(n int, mut k Keep) ! {
	message := 'long \${n}'
	k.msg = message
	return error(message)
}

fn main() {
	n := os.args.len - 1
	names := ['s'.repeat(9 + n)]
	path := os.join_path(os.vtmp_dir(), 'autofree_error_paths_\${os.getpid()}')
	os.write_file(path, '')!
	mut k := Keep{}
	mut t := 0
	eprintln('BEGIN loop')
	for _ in 0 .. 3 {
		t += read_all(n)!
	}
	eprintln('END loop')
	eprintln('BEGIN return')
	for _ in 0 .. 3 {
		t += read_or_keep(n, mut k)
	}
	eprintln('END return')
	eprintln('BEGIN rest')
	for _ in 0 .. 3 {
		t += read_or_nine(n)!
	}
	eprintln('END rest')
	eprintln('BEGIN local')
	for _ in 0 .. 3 {
		fail(n) or { t++ }
	}
	eprintln('END local')
	eprintln('BEGIN branches')
	for _ in 0 .. 3 {
		fail_with(n + 1, names) or { t++ }
	}
	eprintln('END branches')
	eprintln('BEGIN empty_file')
	for _ in 0 .. 3 {
		text := os.read_file(path)!
		t += text.len
	}
	eprintln('END empty_file')
	os.rm(path)!
	eprintln('BEGIN deferred')
	assert read_with_defer(n - 1)! == 9
	eprintln('END deferred')
	t += read_or_keep(n - 1, mut k)
	last := last_error(n - 1)
	keep_message(n, mut k) or { t++ }
	mut message := ''
	read_all(n - 1) or { message = err.msg() }
	mut other := []string{}
	for x in 0 .. 60 {
		other << 'q'.repeat(4 + x % 8)
	}
	assert k.err.msg() == 'negative -1' && last.msg() == 'negative -1'
	assert k.msg == 'long 0' && message == 'negative -1' && names[0] == 's'.repeat(9)
	assert t == 78, t.str()
	println('ok')
}
"

fn region(output string, name string) string {
	assert output.contains('BEGIN ${name}\n'), output
	assert output.contains('END ${name}\n'), output
	return output.all_after('BEGIN ${name}\n').all_before('END ${name}\n')
}

fn test_autofree_or_block_error_paths() {
	root := os.join_path(os.vtmp_dir(), 'autofree_or_block_error_paths_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_or_block_error_paths_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', '-d', 'trace_vcalloc', 'run',
			source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
		assert region(out.output, 'deferred').contains('negative -1'), out.output
		for name in ['loop', 'return', 'rest', 'local', 'branches', 'empty_file'] {
			r := region(out.output, name)
			allocs := r.split_into_lines().filter(it.starts_with('_v_malloc')
				|| it.starts_with('malloc_noscan') || it.starts_with('vcalloc ')).len
			assert allocs > 0, out.output
			assert r.count('free ptr:') == allocs, '${jobs} ${name}: ${out.output}'
		}
	}
}
