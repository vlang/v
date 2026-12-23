import os

// With -autofree, a temporary that is only the receiver of a method is freed after
// the call when the method only copies it with the type's own `clone()`. A `clone()`
// that returns its receiver, directly or through a local, gets a copy of the fields that
// the type's `free()` releases, made without calling that same `clone()` again. A copy
// can't be made of a raw pointer: that receiver shares its storage with the result, so
// the temporary is not freed. A union field is read in an `unsafe` block, which is the same read as without it.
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

struct Local {
mut:
	s string
	n int
}

fn (v &Local) free() {
	unsafe { v.s.free() }
}

fn (v Local) clone() Local {
	mut r := v
	r.n++
	return r
}

fn (v Local) copy() Local {
	return v.clone()
}

struct Deref {
mut:
	s string
}

fn (v &Deref) free() {
	unsafe { v.s.free() }
}

fn (v &Deref) clone() Deref {
	return *v
}

struct Holder {
	v Nested
}

struct Nested {
mut:
	s string
}

fn (v &Nested) free() {
	unsafe { v.s.free() }
}

fn (v Nested) clone() Nested {
	h := Holder{v}
	return Nested{h.v.s.clone()}
}

struct Raw {
mut:
	p &u8
}

fn new_raw_buffer(b u8) &u8 {
	return unsafe { &u8(memdup(&b, 1)) }
}

fn (v &Raw) free() {
	unsafe { free(v.p) }
}

fn (v Raw) clone() Raw {
	r := v
	return r
}

fn (v Raw) copy() Raw {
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
	eprintln('BEGIN local')
	for i in 0 .. 3 {
		mut v := Local{'ab'.repeat(i + 1), i}.copy()
		assert v.n == i + 1
		total += v.s.len
		unsafe { v.free() }
	}
	eprintln('END local')
	eprintln('BEGIN deref')
	for i in 0 .. 3 {
		v := Deref{'ab'.repeat(i + 1)}
		c := v.clone()
		assert v.s == c.s
		total += c.s.len
	}
	eprintln('END deref')
	eprintln('BEGIN nested')
	for i in 0 .. 3 {
		v := Nested{'ab'.repeat(i + 1)}
		c := v.clone()
		assert v.s == c.s
		total += c.s.len
	}
	eprintln('END nested')
	eprintln('BEGIN raw')
	for i in 0 .. 3 {
		c := Raw{new_raw_buffer(u8(i))}.copy()
		total += int(unsafe { c.p[0] })
	}
	eprintln('END raw')
	eprintln('BEGIN union')
	for i in 0 .. 3 {
		mut v := new_tagged('ab'.repeat(i + 1)).copy()
		total += unsafe { v.v.s.len }
		unsafe { v.free() }
	}
	eprintln('END union')
	assert total == 78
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
		for name in ['clone', 'shallow', 'local', 'deref', 'nested', 'raw', 'union'] {
			r := region(out.output, name)
			allocs := r.split_into_lines().filter(it.starts_with('_v_malloc')
				|| it.starts_with('malloc_noscan') || it.starts_with('vcalloc ')).len
			assert allocs > 0, out.output
			assert r.count('free ptr:') == allocs, '${jobs} ${name}: ${out.output}'
		}
	}
}
