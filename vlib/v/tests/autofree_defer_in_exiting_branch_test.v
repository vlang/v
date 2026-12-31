import os

// With -autofree, a defer in an `if` branch that ends in a return runs at the return, not
// at the end of the branch. The cleanup of the defers of the function at a later return
// must not use the locals of that branch.
const autofree_branch_defer_source = "module main

fn guarded(o ?int, n int) string {
	expr := 'e'.repeat(n)
	defer {
		\$if autofree {
			unsafe { expr.free() }
		}
	}
	if v := o {
		value := v.str()
		defer {
			\$if autofree {
				unsafe { value.free() }
			}
		}
		return '\${expr}\${value}!'
	}
	return '\${expr}'
}

fn branches(flag bool, n int) string {
	expr := 'e'.repeat(n)
	defer {
		\$if autofree {
			unsafe { expr.free() }
		}
	}
	if flag {
		value := 'a'.repeat(n)
		defer {
			\$if autofree {
				unsafe { value.free() }
			}
		}
		return '\${expr}\${value}'
	} else {
		value := 'b'.repeat(n)
		defer {
			\$if autofree {
				unsafe { value.free() }
			}
		}
		return '\${value}\${expr}'
	}
}

fn main() {
	n := 2
	eprintln('BEGIN guarded')
	for i in 0 .. 3 {
		a := guarded(i, n)
		b := guarded(none, n)
		assert a.len == 4 && a.ends_with('!')
		assert b == 'ee'
		unsafe {
			a.free()
			b.free()
		}
	}
	eprintln('END guarded')
	eprintln('BEGIN branches')
	for _ in 0 .. 3 {
		a := branches(true, n)
		b := branches(false, n)
		assert a == 'eeaa'
		assert b == 'bbee'
		unsafe {
			a.free()
			b.free()
		}
	}
	eprintln('END branches')
	println('ok')
}
"

fn region(output string, name string) string {
	assert output.contains('BEGIN ${name}\n'), output
	assert output.contains('END ${name}\n'), output
	return output.all_after('BEGIN ${name}\n').all_before('END ${name}\n')
}

fn test_autofree_defer_in_exiting_branch() {
	root := os.join_path(os.vtmp_dir(), 'autofree_branch_defer_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_branch_defer_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', 'run', source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
		for name in ['guarded', 'branches'] {
			r := region(out.output, name)
			allocs := r.split_into_lines().filter(it.starts_with('_v_malloc')
				|| it.starts_with('malloc_noscan')).len
			assert allocs > 0, out.output
			assert r.count('free ptr:') == allocs, '${jobs} ${name}: ${out.output}'
		}
	}
}
