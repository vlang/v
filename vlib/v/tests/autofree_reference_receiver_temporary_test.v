import os

// With -autofree, a new value that is the receiver of a `&T` method (`make(x).compare(y)`,
// `try_make(x)!.size()`) is freed after the call, like a new argument for a `&T` parameter.
const autofree_reference_receiver_temporary_source = "module main

struct Num {
	digits []u32
	name   string
}

type Any = &Num | int

struct Holder {
mut:
	any Any = 0
}

fn make(n int) Num {
	return Num{
		digits: [u32(n), 1]
		name:   'n'.repeat(n + 1)
	}
}

fn try_make(n int) !Num {
	if n < 0 {
		return error('negative')
	}
	return make(n)
}

fn (a &Num) compare(b &Num) int {
	return int(a.digits[0]) - int(b.digits[0])
}

fn (a &Num) size() int {
	return a.name.len
}

// These methods keep the reference in a sum type with a `&Num` variant.
fn (a &Num) keep(mut h Holder) {
	h.any = a
}

fn (a &Num) append(mut anys []Any) {
	anys << a
}

fn (a &Num) same() &Num {
	return a
}

fn name_of(a Any) string {
	return match a {
		&Num { a.name }
		int { 'int' }
	}
}

fn kept_receivers(n int) {
	mut h := Holder{}
	make(n).keep(mut h)
	mut anys := []Any{}
	make(n).append(mut anys)
	same := make(n).same()
	churn := ['x'.repeat(n + 1), 'y'.repeat(n + 1), 'z'.repeat(n + 1)]
	assert name_of(h.any) == 'nnnnnn' && name_of(anys[0]) == 'nnnnnn'
	assert same.name == 'nnnnnn' && same.digits == [u32(n), 1] && churn.len == 3
}

fn compare_calls(x int, y int) int {
	return make(x).compare(make(y))
}

fn compare_results(x int, y int) !int {
	return try_make(x)!.compare(try_make(y)!)
}

fn main() {
	mut total := 0
	eprintln('BEGIN call')
	for i in 0 .. 3 {
		total += compare_calls(i, 1)
		total += make(i).size()
	}
	eprintln('END call')
	eprintln('BEGIN result')
	for i in 0 .. 3 {
		total += compare_results(i, 1) or { 0 }
	}
	eprintln('END result')
	assert total == 6
	kept_receivers(5)
	println(total)
	println('ok')
}
"

fn region(output string, name string) string {
	assert output.contains('BEGIN ${name}\n'), output
	assert output.contains('END ${name}\n'), output
	return output.all_after('BEGIN ${name}\n').all_before('END ${name}\n')
}

fn test_autofree_reference_receiver_temporary() {
	root := os.join_path(os.vtmp_dir(), 'autofree_reference_receiver_temporary_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_reference_receiver_temporary_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', '-d', 'trace_vcalloc', 'run',
			source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
		for name in ['call', 'result'] {
			r := region(out.output, name)
			allocs := r.split_into_lines().filter(it.starts_with('_v_malloc')
				|| it.starts_with('malloc_noscan') || it.starts_with('vcalloc ')).len
			assert allocs > 0, out.output
			assert r.count('free ptr:') == allocs, '${jobs} ${name}: ${out.output}'
		}
	}
}
