import os

// With -autofree, a function that returns its by-value struct parameter on one path and
// another value on another path returns a copy of the parameter, so the caller owns
// every result and does not clone it again.
const autofree_mixed_param_return_source = "module main

struct Id {
	a string
	b string
}

struct Opts {
	no bool
}

// Both branches give a copy, but the caller cloned the result again.
fn (o Opts) name_if(name Id) Id {
	return if o.no {
		Id{
			...name
			b: ''
		}
	} else {
		name
	}
}

// The new value leaked, because the caller cloned the result.
fn (o Opts) name_branch(name Id) Id {
	if o.no {
		return Id{
			...name
			b: ''
		}
	}
	return name
}

fn if_len(o Opts, name Id) int {
	x := o.name_if(name)
	return x.a.len
}

fn branch_len(o Opts, name Id) int {
	y := o.name_branch(name)
	return y.a.len
}

fn main() {
	id := Id{'a'.repeat(2), 'b'.repeat(2)}
	mut n := 0
	eprintln('BEGIN if')
	for i in 0 .. 4 {
		n += if_len(Opts{i % 2 == 0}, id)
	}
	eprintln('END if')
	eprintln('BEGIN branch')
	for i in 0 .. 4 {
		n += branch_len(Opts{i % 2 == 0}, id)
	}
	eprintln('END branch')
	assert id.a == 'aa' && id.b == 'bb'
	assert n == 16
	println(n)
	println('ok')
}
"

fn region(output string, name string) string {
	assert output.contains('BEGIN ${name}\n'), output
	assert output.contains('END ${name}\n'), output
	return output.all_after('BEGIN ${name}\n').all_before('END ${name}\n')
}

fn test_autofree_mixed_param_return() {
	root := os.join_path(os.vtmp_dir(), 'autofree_mixed_param_return_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_mixed_param_return_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', '-d', 'trace_vcalloc', 'run',
			source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
		for name in ['if', 'branch'] {
			r := region(out.output, name)
			allocs := r.split_into_lines().filter(it.starts_with('_v_malloc')
				|| it.starts_with('malloc_noscan') || it.starts_with('vcalloc ')).len
			assert allocs > 0, out.output
			assert r.count('free ptr:') == allocs, '${jobs} ${name}: ${out.output}'
		}
	}
}
