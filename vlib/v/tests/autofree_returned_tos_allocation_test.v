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

fn region(output string, name string) string {
	assert output.contains('BEGIN ${name}\n'), output
	assert output.contains('END ${name}\n'), output
	return output.all_after('BEGIN ${name}\n').all_before('END ${name}\n')
}

fn test_autofree_returned_tos_allocation() {
	root := os.join_path(os.vtmp_dir(), 'autofree_returned_tos_allocation_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_returned_tos_allocation_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', '-d', 'trace_vcalloc', 'run',
			source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
		for name in ['hex', 'wrapped', 'copied', 'view'] {
			r := region(out.output, name)
			allocs := r.split_into_lines().filter(it.starts_with('_v_malloc')
				|| it.starts_with('malloc_noscan') || it.starts_with('vcalloc ')).len
			assert allocs > 0, out.output
			assert r.count('free ptr:') == allocs, '${jobs} ${name}: ${out.output}'
		}
	}
}
