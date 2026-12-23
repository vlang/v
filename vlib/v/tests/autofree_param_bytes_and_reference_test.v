import os

// With -autofree, a new argument is freed when the callee copies its bytes with `bytestr()`,
// reads it through a local reference, or only hashes it.
const autofree_param_bytes_and_reference_source = "module main

import hash

struct Obj {
	key []u8
	n   int
}

struct Tree {
mut:
	n     int
	names []string
	key   []u8
}

fn (mut t Tree) add(o Obj) !int {
	name := o.key.bytestr()
	t.names << name
	return name.len
}

fn (mut t Tree) read(o Obj) !int {
	obj := &o
	if obj.key.len > 100 {
		return error('long')
	}
	t.n += obj.key.len + obj.n
	return t.n
}

// The tree keeps the key after the call.
fn (mut t Tree) keep(o Obj) {
	obj := &o
	t.key = obj.key
}

fn new_obj(key string) Obj {
	return Obj{key.bytes(), 1}
}

fn text(n int) string {
	return n.str()
}

fn run(n int) ! {
	eprintln('BEGIN bytestr')
	for _ in 0 .. 2 {
		mut t := Tree{}
		size := t.add(new_obj('abc'))!
		assert size == 3 && t.names[0] == 'abc'
	}
	eprintln('END bytestr')
	eprintln('BEGIN reference')
	for _ in 0 .. 2 {
		mut t := Tree{}
		size := t.read(new_obj('abc'))!
		assert size == 4
	}
	eprintln('END reference')
	eprintln('BEGIN hash')
	for _ in 0 .. 2 {
		sum := hash.sum64_string(text(n), 0)
		assert sum != 1
	}
	eprintln('END hash')
	mut kept := Tree{}
	kept.keep(new_obj('abc'))
	churn := ['q'.repeat(3), 'r'.repeat(3)]
	assert kept.key.bytestr() == 'abc' && churn.len == 2
}

fn main() {
	run(3)!
	println('ok')
}
"

fn region(output string, name string) string {
	assert output.contains('BEGIN ${name}\n'), output
	assert output.contains('END ${name}\n'), output
	return output.all_after('BEGIN ${name}\n').all_before('END ${name}\n')
}

fn test_autofree_param_bytes_and_reference() {
	root := os.join_path(os.vtmp_dir(), 'autofree_param_bytes_and_reference_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_param_bytes_and_reference_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', '-d', 'trace_vcalloc', 'run',
			source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
		for name in ['bytestr', 'reference', 'hash'] {
			r := region(out.output, name)
			allocs := r.split_into_lines().filter(it.starts_with('_v_malloc')
				|| it.starts_with('malloc_noscan') || it.starts_with('vcalloc ')).len
			assert allocs > 0, out.output
			assert r.count('free ptr:') == allocs, '${jobs} ${name}: ${out.output}'
		}
	}
}
