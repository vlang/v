import os

// With -autofree, `x := f()! return Pair{x}` moves `x` into the result, so a caller that only reads
// a field of the result must free it. It must not if something else has the storage too.
const autofree_returned_part_local_source = "struct Pair {
	a string
	b string
}

struct Many {
	name  string
	parts []string
	inner Pair
}

struct Keep {
mut:
	last string
	all  []string
	pair Pair
}

fn name(n int) !string {
	if n < 0 {
		return error('negative')
	}
	return 'name \${n}'
}

fn read(s string) int {
	return s.len
}

fn moved(n int) !Pair {
	x := name(n)!
	return Pair{
		a: x
	}
}

fn two(n int) !Pair {
	x := name(n)!
	y := name(n + 1)!
	return Pair{x, y}
}

fn checked(n int) !Pair {
	x := name(n)!
	if x.len == 0 {
		return error('empty')
	}
	k := x.len
	return Pair{
		a: x
		b: 'length \${k}'
	}
}

fn branch(n int) !Pair {
	x := name(n)!
	if n > 1 {
		return Pair{
			a: x
		}
	}
	return Pair{
		b: x
	}
}

fn nested(n int) !Many {
	x := name(n)!
	p := two(n)!
	return Many{
		name:  x
		inner: p
	}
}

fn listed(n int) !Many {
	x := name(n)!
	return Many{
		parts: [x]
	}
}

fn stored(mut keep Keep, n int) !Pair {
	x := name(n)!
	keep.last = x
	return Pair{
		a: x
	}
}

fn appended(mut keep Keep, n int) !Pair {
	x := name(n)!
	keep.all << x
	return Pair{
		a: x
	}
}

fn twice(n int) !Pair {
	x := name(n)!
	return Pair{x, x}
}

fn viewed(keep &Keep) Pair {
	x := unsafe { keep.pair.a }
	return Pair{
		a: x
	}
}

fn parameter(s string) Pair {
	x := s
	return Pair{
		a: x
	}
}

fn looped(mut keep Keep, n int) !Pair {
	x := name(n)!
	for i in 0 .. 3 {
		if i == 2 {
			return Pair{
				a: x
			}
		}
		keep.last = x
	}
	return error('no result')
}

// Each branch of the if gives a new string or a copy.
fn chosen(s string, n int) !Pair {
	x := if n > 1 { name(n)! } else { s }
	return Pair{
		a: x
	}
}

fn is_long(s string) bool {
	return s.len > 100
}

fn (mut keep Keep) note(s string) bool {
	keep.last = s
	return true
}

// The calls only read x, or store a copy of it.
fn passed(mut keep Keep, text string, n int) !string {
	x := text[..n + 5]
	if is_long(x) || x[0] == `x` {
		return error('bad name \${x}')
	}
	if n > 100 && keep.note(x) {
		return error('bad number')
	}
	return x
}

fn passed_pair(mut keep Keep, text string, n int) !Pair {
	return Pair{
		a: passed(mut keep, text, n)!
	}
}

fn noted(mut keep Keep, n int) !Pair {
	x := name(n)!
	keep.note(x)
	return Pair{
		a: x
	}
}

fn run(mut keep Keep, s string) ! {
	eprintln('BEGIN freed')
	for i in 1 .. 4 {
		assert read(moved(i)!.a) == 6
		assert read(two(i)!.b) == 6
		assert read(checked(i)!.b) == 8
		assert read(branch(i)!.a) in [0, 6]
		assert read(nested(i)!.inner.b) == 6
		assert listed(i)!.parts.len == 1
		assert read(chosen(s, i)!.a) in [6, 7]
		assert read(passed_pair(mut keep, 'name number', i)!.a) == i + 5
	}
	eprintln('END freed')
	for i in 1 .. 4 {
		assert read(noted(mut keep, i)!.a) == 6
		assert keep.last == 'name \${i}'
		assert read(stored(mut keep, i)!.a) == 6
		assert read(appended(mut keep, i)!.a) == 6
		assert read(twice(i)!.a) == 6
		assert read(viewed(keep).a) == 6
		assert read(parameter(s).a) == 7
		assert read(looped(mut keep, i)!.a) == 6
	}
}

fn main() {
	n := arguments().len
	mut keep := &Keep{
		pair: Pair{
			a: 'pair \${n}'
		}
	}
	s := 'param \${n}'
	run(mut keep, s)!
	more := ['xxxxxx'.repeat(n), 'yyyyyy'.repeat(n), 'zzzzzzz'.repeat(n)]
	assert more.len == 3
	assert keep.last == 'name 3'
	assert keep.all == ['name 1', 'name 2', 'name 3']
	assert keep.pair.a == 'pair 1'
	assert s == 'param 1'
	println('ok')
}
"

fn test_autofree_frees_a_result_that_has_a_local_of_the_callee() {
	root := os.join_path(os.vtmp_dir(), 'autofree_returned_part_local_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_returned_part_local_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', '-d', 'trace_vcalloc', 'run',
			source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
		lines := out.output.all_after('BEGIN freed').all_before('END freed').split_into_lines()
		allocations := lines.filter(it.starts_with('_v_malloc') || it.starts_with('malloc_noscan')
			|| it.starts_with('vcalloc ')).len
		frees := lines.filter(it.contains('free ptr:')).len
		assert allocations > 0
		assert allocations == frees, '${jobs}: ${out.output}'
	}
}
