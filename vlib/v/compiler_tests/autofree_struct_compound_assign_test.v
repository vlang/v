import arrays.parallel
import os
import x

const compound_modes = [['-no-parallel'], []string{}]

fn run_compound_modes(source string, flags []string) []os.Result {
	return parallel.amap(compound_modes, fn [source, flags] (mode []string) os.Result {
		name := if mode.len == 0 { 'parallel' } else { 'serial' }
		output := os.join_path(os.dir(source), name)
		return os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', ...flags, ...mode, '-o', output, 'run', source])
	}, workers: 2)
}

const autofree_struct_compound_assign_source = r"fn C.big_heap_start()
fn C.big_heap_stop()
fn C.big_heap_live_count() int
fn C.big_heap_live_bytes() u64

struct Num {
	digits []u64
}

fn (a Num) * (b Num) Num {
	mut d := []u64{len: a.digits.len}
	for i, digit in a.digits {
		d[i] = digit * b.digits[0]
	}
	return Num{digits: d}
}

struct AddNum {
	digits []u64
	signum int
}

fn (a AddNum) + (b AddNum) AddNum {
	mut d := []u64{len: a.digits.len}
	for i, digit in a.digits {
		d[i] = digit + b.digits[0]
	}
	return AddNum{digits: d, signum: a.signum}
}

fn multiply() {
	mut a := Num{digits: [u64(2), 3]}
	b := Num{digits: [u64(5)]}
	a *= b
	assert a.digits[0] == 10
	assert a.digits[1] == 15
	assert b.digits[0] == 5
}

fn multiply_repeatedly() {
	mut a := Num{digits: [u64(2), 3]}
	b := Num{digits: [u64(5)]}
	a *= b
	a *= b
	assert a.digits[0] == 50
	assert a.digits[1] == 75
}

fn multiply_self() {
	mut a := Num{digits: [u64(2), 3]}
	a *= a
	assert a.digits[0] == 4
	assert a.digits[1] == 6
}

fn multiply_in_branch(flag bool) {
	mut a := Num{digits: [u64(2), 3]}
	b := Num{digits: [u64(5)]}
	if flag {
		a *= b
	}
	assert a.digits[1] == if flag { u64(15) } else { u64(3) }
}

fn add_repeatedly() {
	mut a := AddNum{digits: [u64(2), 3], signum: 1}
	b := AddNum{digits: [u64(5)], signum: 2}
	a += b
	a += b
	assert a.digits[0] == 12
	assert a.digits[1] == 13
	assert a.signum == 1
	assert b.signum == 2
}

@[manualfree]
fn multiply_with_manual_cleanup() {
	mut a := Num{digits: [u64(2), 3]}
	b := Num{digits: [u64(5)]}
	old := a.digits
	a *= b
	assert a.digits[1] == 15
	unsafe {
		old.free()
		a.digits.free()
		b.digits.free()
	}
}

struct BorrowedNum {
	digits []u64
}

fn (a BorrowedNum) * (b BorrowedNum) BorrowedNum {
	assert b.digits[0] == 5
	return a
}

fn multiply_returned_alias() {
	mut a := BorrowedNum{digits: [u64(2), 3]}
	b := BorrowedNum{digits: [u64(5)]}
	a *= b
	assert a.digits[1] == 3
}

fn assert_no_allocations(region string) {
	remaining := C.big_heap_live_count()
	bytes := C.big_heap_live_bytes()
	C.big_heap_stop()
	assert remaining == 0, '${region} retained ${remaining} allocations (${bytes} bytes)'
}

fn main() {
	eprintln('BEGIN multiply')
	C.big_heap_start()
	multiply()
	assert_no_allocations('multiply')
	eprintln('END multiply')
	eprintln('BEGIN repeated')
	C.big_heap_start()
	multiply_repeatedly()
	assert_no_allocations('repeated')
	eprintln('END repeated')
	eprintln('BEGIN self')
	C.big_heap_start()
	multiply_self()
	assert_no_allocations('self')
	eprintln('END self')
	eprintln('BEGIN branch')
	C.big_heap_start()
	multiply_in_branch(true)
	multiply_in_branch(false)
	assert_no_allocations('branch')
	eprintln('END branch')
	eprintln('BEGIN operators')
	C.big_heap_start()
	add_repeatedly()
	assert_no_allocations('operators')
	eprintln('END operators')
	eprintln('BEGIN manual')
	C.big_heap_start()
	multiply_with_manual_cleanup()
	assert_no_allocations('manual')
	eprintln('END manual')
	eprintln('BEGIN alias')
	C.big_heap_start()
	multiply_returned_alias()
	assert_no_allocations('alias')
	eprintln('END alias')
}
"

fn test_autofree_releases_replaced_struct_compound_assignment_storage() {
	root := os.join_path(os.vtmp_dir(), 'autofree_struct_compound_assign_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.c.v')
	header := '#include "@VEXEROOT/vlib/math/big/testdata/arithmetic_heap_tracking.h"\n\n'
	os.write_file(source, header + autofree_struct_compound_assign_source)!
	compiler := os.getenv('VTEST_CC')
	compiler_flags := if compiler == '' { []string{} } else { ['-cc', compiler] }
	cflags := os.getenv('VTEST_CFLAGS')
	cflags_args := if cflags == '' { []string{} } else { ['-cflags', cflags] }
	for i, out in run_compound_modes(source, ['-d', 'track_heap', ...compiler_flags, ...cflags_args]) {
		mode := compound_modes[i]
		assert out.exit_code == 0, '${mode}: ${out.output}'
	}
}

const autofree_string_compound_assign_source = 'import strings

fn append_temporary(a string) {
	mut x := a.clone()
	x += strings.repeat(` `, 2)
	assert x == "abc  "
}

fn append_in_branch(a string, flag bool) {
	mut x := a.clone()
	if flag {
		x += "z"
	}
	assert x == if flag { "abcz" } else { "abc" }
}

fn append_self(a string) {
	mut x := a.clone()
	x += x
	x += x
	assert x == "abcabcabcabc"
}

fn append_evaluated_temporaries(a string) {
	mut x := a.clone()
	x += "\${x.len}"
	x += `z`
	x += x[1..2]
	assert x == "abc3zb"
}

fn append_borrowed(a string) {
	mut x := a
	x += "z"
	assert x == "abcz"
	assert a == "abc"
}

fn append_borrowed_in_branch(a string, flag bool) {
	mut x := a
	if flag {
		x += "z"
	}
	assert x == if flag { "abcz" } else { "abc" }
	assert a == "abc"
}

fn append_reassigned_borrow_in_branch(a string, flag bool) {
	mut x := ""
	x = a
	if flag {
		x += "z"
	}
	assert x == if flag { "abcz" } else { "abc" }
	assert a == "abc"
}

fn main() {
	eprintln("BEGIN temporary")
	append_temporary("abc")
	eprintln("END temporary")
	eprintln("BEGIN branch")
	append_in_branch("abc", true)
	append_in_branch("abc", false)
	eprintln("END branch")
	eprintln("BEGIN self")
	append_self("abc")
	eprintln("END self")
	eprintln("BEGIN evaluated")
	append_evaluated_temporaries("abc")
	eprintln("END evaluated")
	owner := "abc".clone()
	eprintln("BEGIN borrowed")
	append_borrowed(owner)
	assert owner == "abc"
	eprintln("END borrowed")
	eprintln("BEGIN borrowed_branch")
	append_borrowed_in_branch(owner, false)
	assert owner == "abc"
	append_borrowed_in_branch(owner, true)
	assert owner == "abc"
	eprintln("END borrowed_branch")
	eprintln("BEGIN reassigned_branch")
	append_reassigned_borrow_in_branch(owner, false)
	assert owner == "abc"
	append_reassigned_borrow_in_branch(owner, true)
	assert owner == "abc"
	eprintln("END reassigned_branch")
}
'

fn test_autofree_replaces_string_compound_assignment_owners() {
	root := os.join_path(os.vtmp_dir(), 'autofree_string_compound_assign_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_string_compound_assign_source)!
	for i, out in run_compound_modes(source, ['-d', 'trace_free']) {
		mode := compound_modes[i]
		assert out.exit_code == 0, '${mode}: ${out.output}'
		for region, expected in {
			'temporary':         3
			'branch':            3
			'self':              3
			'evaluated':         7
			'borrowed':          2
			'borrowed_branch':   3
			'reassigned_branch': 3
		} {
			trace := out.output.all_after('BEGIN ${region}\n').all_before('END ${region}\n')
			assert trace.count('free ptr:') == expected, '${mode} ${region}: ${out.output}'
		}
	}
}
