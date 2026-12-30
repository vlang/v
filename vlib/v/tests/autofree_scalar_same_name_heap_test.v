import os

// A number is not moved to the heap because another variable with the same name is.
const autofree_scalar_same_name_heap_source = "struct Num {
	name string
	size int
}

fn (n &Num) divide(by &Num) !Num {
	if by.size == 0 {
		return error('division by zero')
	}
	return Num{
		name: n.name
		size: n.size / by.size
	}
}

fn average(floats bool, n int) !f64 {
	if floats {
		mut sum := 0.0
		for i in 0 .. n {
			sum += i
		}
		if sum > 100 {
			sum = 100
		}
		return sum / 2
	}
	mut sum := Num{'n'.repeat(n), n}
	sum = sum.divide(Num{'d', 2})!
	return f64(sum.size)
}

// The address of each number is used after its scope or function ends.
fn addresses(kind int) &int {
	mut kept := unsafe { &int(nil) }
	if kind == 0 {
		mut value := 10
		kept = unsafe { &value }
		value += 5
		return kept
	}
	if kind == 1 {
		mut value := 20
		inner := unsafe { &value }
		for _ in 0 .. 3 {
			value++
		}
		return inner
	}
	mut value := 'text'.len
	value *= 2
	return unsafe { &value }
}

fn closures(kind int) fn () int {
	if kind == 0 {
		mut value := 1
		return fn [mut value] () int {
			value++
			return value
		}
	}
	value := kind * 7
	return fn [value] () int {
		return value
	}
}

fn check_addresses() {
	first := addresses(0)
	second := addresses(1)
	third := addresses(2)
	junk := [1, 2, 3, 4].map(it * 1000)
	assert *first == 15 && *second == 23 && *third == 8 && junk.len == 4
	counter := closures(0)
	assert counter() == 2 && counter() == 3
	assert closures(2)() == 14
}

fn use_average(n int) {
	mean := average(true, n) or { 0.0 }
	assert mean == 3.0
}

fn use_text(n int) {
	text := 'x'.repeat(n)
	use_average(n + 1)
	use_average(n + 1)
	assert text.len == n
}

fn main() {
	eprintln('BEGIN average')
	use_text(3)
	eprintln('END average')
	mean := average(false, 8) or { 0.0 }
	assert mean == 4.0
	check_addresses()
	println('ok')
}
"

fn region(output string, name string) string {
	assert output.contains('BEGIN ${name}\n'), output
	assert output.contains('END ${name}\n'), output
	return output.all_after('BEGIN ${name}\n').all_before('END ${name}\n')
}

fn test_autofree_scalar_same_name_heap() {
	root := os.join_path(os.vtmp_dir(), 'autofree_scalar_same_name_heap_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_scalar_same_name_heap_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', '-d', 'trace_vcalloc', 'run',
			source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
		for name in ['average'] {
			r := region(out.output, name)
			allocs := r.split_into_lines().filter(it.starts_with('_v_malloc')
				|| it.starts_with('malloc_noscan') || it.starts_with('vcalloc ')).len
			assert allocs > 0, out.output
			assert r.count('free ptr:') == allocs, '${jobs} ${name}: ${out.output}'
		}
	}
}
