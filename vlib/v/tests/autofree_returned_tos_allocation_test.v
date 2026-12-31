import os

// With -autofree, a string that `tos` makes over a new allocation, such as
// `tos(memdup(p, n), n)`, belongs to the function that returns it. The caller must
// free it, as it must free the result of `hex()`. A string over the memory of
// another string stays borrowed.
const autofree_returned_tos_allocation_source = "fn wrapped(n int) string {
	return unsafe { tos(malloc_noscan(n), n) }
}

fn text(n int) string {
	if n == 0 {
		return '0'
	}
	return wrapped(n)
}

fn copied(p &u8, n int) string {
	return unsafe { tos(&u8(memdup(p, n + 1)), n) }
}

fn view(s string) string {
	return unsafe { tos(s.str, 2) }
}

fn main() {
	mut n := 0
	eprintln('BEGIN hex')
	for i in 0 .. 3 {
		a := u32(171 + i).hex()
		b := u8(i).hex()
		c := (i + 20).hex()
		d := u64(i + 300).hex()
		e := u32(i).hex_full()
		n += a.len + b.len + c.len + d.len + e.len
	}
	eprintln('END hex')
	eprintln('BEGIN wrapped')
	for i in 0 .. 3 {
		t := text(i)
		n += t.len
	}
	eprintln('END wrapped')
	eprintln('BEGIN copied')
	for i in 0 .. 3 {
		c := copied(c'abcd', i + 1)
		assert c.len == i + 1 && c.starts_with('a')
		n += c.len
	}
	eprintln('END copied')
	eprintln('BEGIN view')
	for i in 0 .. 3 {
		s := 'xy'.repeat(i + 1)
		v := view(s)
		assert v == 'xy'
		n += v.len + s.len
	}
	eprintln('END view')
	assert n == 79
	println('ok')
}
"

// A module can declare functions with the names of the builtin allocators. A string
// over the memory that they return stays borrowed.
const shadowed_allocator_module_source = "module al

const buf = 'cached buffer'.bytes()

fn malloc(n int) &u8 {
	return unsafe { &u8(buf.data) }
}

pub fn memdup(p voidptr, n int) voidptr {
	return p
}

pub fn cached(n int) string {
	return unsafe { tos(malloc(n), n) }
}

pub fn direct(s string) string {
	return unsafe { tos(&u8(memdup(s.str, 1)), s.len) }
}

pub fn through_local(s string) string {
	p := unsafe { &u8(memdup(s.str, 1)) }
	return unsafe { tos(p, s.len) }
}
"

const shadowed_allocator_main_source = "import al

fn main() {
	mut n := 0
	eprintln('BEGIN shadowed')
	for i in 1 .. 4 {
		c := al.cached(6)
		assert c == 'cached'
		s := 'ab'.repeat(i)
		d := al.direct(s)
		l := al.through_local(s)
		assert d == s && l == s
		n += c.len + d.len + l.len
	}
	eprintln('END shadowed')
	assert n == 42
	println('ok')
}
"

// A selective import hides the builtin allocator in its file.
const imported_allocator_main_source = "import al { memdup }

fn imported(s string) string {
	return unsafe { tos(&u8(memdup(s.str, 1)), s.len) }
}

fn main() {
	mut n := 0
	eprintln('BEGIN shadowed')
	for i in 1 .. 4 {
		s := 'ab'.repeat(i)
		t := imported(s)
		assert t == s
		n += t.len
	}
	eprintln('END shadowed')
	assert n == 12
	println('ok')
}
"

// A parameter or a local function value hides the builtin allocator in its function.
const local_allocator_main_source = "type Dup = fn (voidptr, int) voidptr

fn same(p voidptr, n int) voidptr {
	return p
}

fn by_param(memdup Dup, s string) string {
	return unsafe { tos(&u8(memdup(s.str, 1)), s.len) }
}

fn by_local(s string) string {
	memdup := same
	return unsafe { tos(&u8(memdup(s.str, 1)), s.len) }
}

fn main() {
	mut n := 0
	eprintln('BEGIN shadowed')
	for i in 1 .. 4 {
		s := 'ab'.repeat(i)
		p := by_param(same, s)
		l := by_local(s)
		assert p == s && l == s
		n += p.len + l.len
	}
	eprintln('END shadowed')
	assert n == 24
	println('ok')
}
"

fn region(output string, name string) string {
	assert output.contains('BEGIN ${name}\n'), output
	assert output.contains('END ${name}\n'), output
	return output.all_after('BEGIN ${name}\n').all_before('END ${name}\n')
}

// check_region_frees asserts that every allocation of a region is freed, and nothing else.
fn check_region_frees(output string, name string, jobs string) {
	r := region(output, name)
	allocs := r.split_into_lines().filter(it.starts_with('_v_malloc')
		|| it.starts_with('malloc_noscan') || it.starts_with('vcalloc ')).len
	assert allocs > 0, output
	assert r.count('free ptr:') == allocs, '${jobs} ${name}: ${output}'
}

fn run_with_traces(source string) os.Result {
	return os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
		'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', '-d', 'trace_vcalloc', 'run',
		source])
}

fn test_autofree_returned_tos_allocation() {
	root := os.join_path(os.vtmp_dir(), 'autofree_returned_tos_allocation_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_returned_tos_allocation_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := run_with_traces(source)
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
		for name in ['hex', 'wrapped', 'copied', 'view'] {
			check_region_frees(out.output, name, jobs)
		}
	}
}

fn test_autofree_shadowed_allocators_stay_borrowed() {
	root := os.join_path(os.vtmp_dir(), 'autofree_shadowed_allocators_${os.getpid()}')
	os.mkdir_all(os.join_path(root, 'al')) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	os.write_file(os.join_path(root, 'al', 'al.v'), shadowed_allocator_module_source) or {
		panic(err)
	}
	source := os.join_path(root, 'main.v')
	for main_source in [shadowed_allocator_main_source, imported_allocator_main_source,
		local_allocator_main_source] {
		os.write_file(source, main_source) or { panic(err) }
		for jobs in ['1', '4'] {
			os.setenv('VJOBS', jobs, true)
			out := run_with_traces(source)
			assert out.exit_code == 0, '${jobs}: ${out.output}'
			assert out.output.contains('ok'), out.output
			check_region_frees(out.output, 'shadowed', jobs)
		}
	}
}
