import os

const autofree_assoc_source = r"struct Inner {
	c string
}

type PSum = &Inner | int

struct S {
	a string
	b string
	p PSum = 0
}

type Choice = S | int

struct Wrapper {
	s S
}

fn make(n int) S {
	return S{
		a: 'm'.repeat(n)
		b: 'n'.repeat(n)
	}
}

fn local_update(n int) {
	x := make(n)
	y := S{
		...x
		a: 'w'.repeat(n)
	}
	assert y.a == 'www'
	assert y.b == 'nnn'
}

fn rename(n int) S {
	x := make(n)
	return S{
		...x
		a: 'w'.repeat(n)
	}
}

fn returned_update(n int) {
	y := rename(n)
	assert y.a == 'www'
	assert y.b == 'nnn'
}

fn rename_smartcast(n int) Wrapper {
	x := Choice(make(n))
	if x is S {
		return Wrapper{
			s: S{
				...x
				a: 'w'.repeat(n)
			}
		}
	}
	panic('expected S')
}

fn smartcast_update(n int) {
	y := rename_smartcast(n)
	assert y.s.a == 'www'
	assert y.s.b == 'nnn'
}

fn identity_struct(s S) S {
	return s
}

fn call_update(n int) {
	x := make(n)
	y := identity_struct(S{
		...x
		a: 'w'.repeat(n)
	})
	assert y.a == 'www'
	assert y.b == 'nnn'
}

fn same_field(n int) {
	x := make(n)
	y := S{
		...x
		a: x.a
	}
	assert y.a == 'mmm'
	assert y.b == 'nnn'
}

fn swapped_fields(n int) {
	x := make(n)
	y := S{
		...x
		a: x.b
		b: x.a
	}
	assert y.a == 'nnn'
	assert y.b == 'mmm'
}

fn identity_string(s string) string {
	return s
}

fn aliased_field(n int) {
	x := make(n)
	y := S{
		...x
		a: identity_string(x.a)
	}
	assert y.a == 'mmm'
	assert y.b == 'nnn'
}

struct Log {
mut:
	last string
}

@[manualfree]
fn (mut l Log) keep(s string) string {
	l.last = s
	return 'kept'.clone()
}

// The call stores the replaced field, so the update can't release it.
fn kept_field(n int) {
	mut log := &Log{}
	x := make(n)
	y := S{
		...x
		a: log.keep(x.a)
	}
	assert log.last == 'mmm'
	assert y.a == 'kept'
	assert y.b == 'nnn'
	// V does not free a reference, so this function frees the log and the string it keeps.
	unsafe {
		log.last.free()
		free(log)
	}
}

fn cloned_field(n int) {
	x := make(n)
	y := S{
		...x
		a: x.a.clone()
	}
	assert y.a == 'mmm'
	assert y.b == 'nnn'
}

fn ordered_fields(n int) {
	x := make(n)
	y := S{
		...x
		a: 'w'.repeat(n)
		b: x.a.clone()
	}
	assert y.a == 'www'
	assert y.b == 'mmm'
}

fn conditional_field(n int) {
	x := make(n)
	y := S{
		...x
		a: if n > 0 { x.a } else { x.a }
	}
	assert y.a == 'mmm'
	assert y.b == 'nnn'
}

fn borrowed_update(x &S, n int) {
	y := S{
		...x
		a: 'w'.repeat(n)
	}
	assert y.a == 'www'
	assert x.a == 'mmm'
}

fn borrowed_base(n int) {
	x := S{
		a: 'm'.repeat(n)
	}
	borrowed_update(&x, n)
	assert x.a == 'mmm'
}

@[manualfree]
fn manual_update(n int) {
	x := make(n)
	y := S{
		...x
		a: 'w'.repeat(n)
	}
	assert x.a == 'mmm'
	assert y.a == 'www'
	assert y.b == 'nnn'
	// This function owns the old field and the two fields in the updated value.
	unsafe {
		x.a.free()
		y.a.free()
		y.b.free()
	}
}

struct ArrayS {
	a []string
	b string
	p PSum = 0
}

fn make_array(n int) ArrayS {
	return ArrayS{
		a: ['m'.repeat(n)]
		b: 'n'.repeat(n)
	}
}

fn array_field(n int) {
	x := make_array(n)
	y := ArrayS{
		...x
		a: ['w'.repeat(n)]
	}
	assert y.a == ['www']
	assert y.b == 'nnn'
}

fn main() {
	eprintln('BEGIN local')
	local_update(3)
	eprintln('END local')
	eprintln('BEGIN returned')
	returned_update(3)
	eprintln('END returned')
	eprintln('BEGIN smartcast')
	smartcast_update(3)
	eprintln('END smartcast')
	eprintln('BEGIN call')
	call_update(3)
	eprintln('END call')
	eprintln('BEGIN same')
	same_field(3)
	eprintln('END same')
	eprintln('BEGIN swapped')
	swapped_fields(3)
	eprintln('END swapped')
	eprintln('BEGIN aliased')
	aliased_field(3)
	eprintln('END aliased')
	eprintln('BEGIN kept')
	kept_field(3)
	eprintln('END kept')
	eprintln('BEGIN cloned')
	cloned_field(3)
	eprintln('END cloned')
	eprintln('BEGIN ordered')
	ordered_fields(3)
	eprintln('END ordered')
	eprintln('BEGIN conditional')
	conditional_field(3)
	eprintln('END conditional')
	eprintln('BEGIN borrowed')
	borrowed_base(3)
	eprintln('END borrowed')
	eprintln('BEGIN manual')
	manual_update(3)
	eprintln('END manual')
	eprintln('BEGIN array')
	array_field(3)
	eprintln('END array')
}
"

fn test_autofree_releases_replaced_fields_of_moved_struct_update_bases() {
	root := os.join_path(os.vtmp_dir(), 'autofree_assoc_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_assoc_source)!
	mut extra_args := []string{}
	if os.getenv('VTEST_AUTOFREE_ASAN') == '1' {
		extra_args << ['-cflags', '-fsanitize=address -g']
	}
	modes := [['-no-parallel'], []string{}]
	mut jobs := []thread os.Result{}
	for i, mode in modes {
		output := os.join_path(root, 'program_${i}')
		jobs << spawn os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache',
			'-autofree', '-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', ...mode,
			...extra_args, '-o', output, 'run', source])
	}
	results := jobs.wait()
	for i, out in results {
		mode := modes[i]
		assert out.exit_code == 0, '${mode}: ${out.output}'
		for region, expected in {
			'local':       3
			'returned':    3
			'smartcast':   3
			'call':        3
			'same':        3
			'swapped':     4
			'aliased':     3
			'kept':        4
			'cloned':      3
			'ordered':     4
			'conditional': 3
			'borrowed':    3
			'manual':      3
			'array':       5
		} {
			assert out.output.contains('BEGIN ${region}\n'), out.output
			assert out.output.contains('END ${region}\n'), out.output
			trace := out.output.all_after('BEGIN ${region}\n').all_before('END ${region}\n')
			if region in ['same', 'swapped', 'conditional'] {
				// The replacements clone the borrowed strings. The originals and
				// every clone must each be released once.
				allocs := trace.count('malloc_noscan ') + trace.count('_v_malloc ')
				assert allocs == expected, '${mode} ${region}: ${out.output}'
			}
			assert trace.count('free ptr:') == expected, '${mode} ${region}: ${out.output}'
		}
	}
}
