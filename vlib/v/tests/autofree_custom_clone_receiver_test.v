import os

// With -autofree, a temporary that is only the receiver of a method is freed after
// the call when the method only copies it with the type's own `clone()`. A `clone()`
// that returns its receiver shares the storage, so that temporary is not freed. A
// union field is read in an `unsafe` block, which is the same read as without it.
const autofree_custom_clone_receiver_source = "module main

union Internal {
mut:
	n int
	s string
}

struct Val {
mut:
	s string
	n int
}

fn (v &Val) free() {
	unsafe { v.s.free() }
}

fn (v Val) clone() Val {
	return Val{v.s.clone(), v.n}
}

fn new_val(s string) Val {
	return Val{s.clone(), 0}
}

fn (v Val) with_n(n int) Val {
	mut r := v.clone()
	r.n = n
	return r
}

fn make(s string) Val {
	return new_val(s).with_n(1)
}

struct Shallow {
mut:
	s string
}

fn (v &Shallow) free() {
	unsafe { v.s.free() }
}

fn (v Shallow) clone() Shallow {
	return v
}

fn (v Shallow) copy() Shallow {
	return v.clone()
}

struct Tagged {
mut:
	text bool
	v    Internal
}

fn (v &Tagged) free() {
	if v.text {
		unsafe { v.v.s.free() }
	}
}

fn (v Tagged) clone() Tagged {
	mut iv := Internal{}
	if v.text {
		iv.s = unsafe { v.v.s }.clone()
	} else {
		iv = v.v
	}
	return Tagged{v.text, iv}
}

fn new_tagged(s string) Tagged {
	return Tagged{true, Internal{
		s: s.clone()
	}}
}

fn (v Tagged) copy() Tagged {
	return v.clone()
}

fn main() {
	mut total := 0
	eprintln('BEGIN clone')
	for i in 0 .. 3 {
		mut v := make('ab'.repeat(i + 1))
		total += v.s.len + v.n
		unsafe { v.free() }
	}
	eprintln('END clone')
	eprintln('BEGIN shallow')
	for i in 0 .. 3 {
		mut v := Shallow{'ab'.repeat(i + 1)}.copy()
		total += v.s.len
		unsafe { v.free() }
	}
	eprintln('END shallow')
	eprintln('BEGIN union')
	for i in 0 .. 3 {
		mut v := new_tagged('ab'.repeat(i + 1)).copy()
		total += unsafe { v.v.s.len }
		unsafe { v.free() }
	}
	eprintln('END union')
	assert total == 39
	println('ok')
}
"

fn region(output string, name string) string {
	assert output.contains('BEGIN ${name}\n'), output
	assert output.contains('END ${name}\n'), output
	return output.all_after('BEGIN ${name}\n').all_before('END ${name}\n')
}

fn test_autofree_custom_clone_receiver() {
	root := os.join_path(os.vtmp_dir(), 'autofree_custom_clone_receiver_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_custom_clone_receiver_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', '-d', 'trace_vcalloc', 'run',
			source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
		for name in ['clone', 'shallow', 'union'] {
			r := region(out.output, name)
			allocs := r.split_into_lines().filter(it.starts_with('_v_malloc')
				|| it.starts_with('malloc_noscan') || it.starts_with('vcalloc ')).len
			assert allocs > 0, out.output
			assert r.count('free ptr:') == allocs, '${jobs} ${name}: ${out.output}'
		}
	}
}
