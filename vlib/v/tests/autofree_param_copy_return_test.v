import os

// With -autofree, a function that returns a local copy of a string parameter
// (`mut p := path` ... `return p`) returns new storage, even to a caller that is checked
// before it, so the caller frees the result.
const autofree_param_copy_return_source = "module main

// The callers come before the functions they call, so they are checked first.
fn copy_len(path string) int {
	p := copy_of(path)
	return p.len
}

fn fixed_len(path string) int {
	p := fixed(path)
	return p.len
}

// A `@[manualfree]` body makes no copy, so these results are the caller's own string.
fn alias_len(path string) int {
	p := alias_of(path)
	return p.len
}

fn assigned_alias_len(path string) int {
	p := assigned_alias(path)
	return p.len
}

fn literal_alias_len(path string) int {
	get := alias_getter()
	p := get(path)
	return p.len
}

@[manualfree]
fn alias_of(path string) string {
	p := path
	return p
}

@[manualfree]
fn assigned_alias(path string) string {
	mut p := path
	if p.len > 100 {
		p = 'long'
	}
	return p
}

@[manualfree]
fn alias_getter() fn (string) string {
	return fn (path string) string {
		p := path
		return p
	}
}

fn copy_of(path string) string {
	p := path
	return p
}

fn fixed(path string) string {
	mut p := path
	\$if windows {
		p = path.replace('/', '\\\\')
	}
	if p.len > 100 {
		p = 'long'
	}
	return p
}

fn main() {
	s := 'a/b'.repeat(2)
	mut n := 0
	eprintln('BEGIN copy')
	for _ in 0 .. 3 {
		n += copy_len(s)
	}
	eprintln('END copy')
	eprintln('BEGIN assign')
	for _ in 0 .. 3 {
		n += fixed_len(s)
	}
	eprintln('END assign')
	// The compiler folds the repeat above to a literal, whose free does nothing.
	owned := 'a/b'.repeat(n / 18)
	eprintln('BEGIN manualfree')
	for _ in 0 .. 3 {
		n += alias_len(owned)
		n += assigned_alias_len(owned)
		n += literal_alias_len(owned)
	}
	eprintln('END manualfree')
	assert owned == 'a/ba/b'
	assert s == 'a/ba/b'
	assert n == 90
	println(n)
	println('ok')
}
"

fn region(output string, name string) string {
	assert output.contains('BEGIN ${name}\n'), output
	assert output.contains('END ${name}\n'), output
	return output.all_after('BEGIN ${name}\n').all_before('END ${name}\n')
}

fn test_autofree_param_copy_return() {
	root := os.join_path(os.vtmp_dir(), 'autofree_param_copy_return_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_param_copy_return_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', '-d', 'trace_vcalloc', 'run',
			source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
		for name in ['copy', 'assign'] {
			r := region(out.output, name)
			allocs := r.split_into_lines().filter(it.starts_with('_v_malloc')
				|| it.starts_with('malloc_noscan') || it.starts_with('vcalloc ')).len
			assert allocs > 0, out.output
			assert r.count('free ptr:') == allocs, '${jobs} ${name}: ${out.output}'
		}
		// The caller still owns the string that a `@[manualfree]` function returns.
		manualfree := region(out.output, 'manualfree')
		assert manualfree.count('free ptr:') == 0, '${jobs}: ${out.output}'
	}
}
