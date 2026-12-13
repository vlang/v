import os
import x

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
	for mode in [['-no-parallel'], []string{}] {
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'track_heap', ...compiler_flags, ...cflags_args, ...mode, 'run',
			source])
		assert out.exit_code == 0, '${mode}: ${out.output}'
	}
}
