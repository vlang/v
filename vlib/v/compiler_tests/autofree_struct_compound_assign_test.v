import os
import x

const autofree_struct_compound_assign_source = r"struct Num {
	digits []u64
}

fn (a Num) * (b Num) Num {
	mut d := []u64{len: a.digits.len}
	for i, digit in a.digits {
		d[i] = digit * b.digits[0]
	}
	return Num{digits: d}
}

fn (a Num) + (b Num) Num {
	mut d := []u64{len: a.digits.len}
	for i, digit in a.digits {
		d[i] = digit + b.digits[0]
	}
	return Num{digits: d}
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

fn multiply_and_add() {
	mut a := Num{digits: [u64(2), 3]}
	b := Num{digits: [u64(5)]}
	a *= b
	a += b
	assert a.digits[0] == 15
	assert a.digits[1] == 20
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

fn main() {
	eprintln('BEGIN multiply')
	multiply()
	eprintln('END multiply')
	eprintln('BEGIN repeated')
	multiply_repeatedly()
	eprintln('END repeated')
	eprintln('BEGIN self')
	multiply_self()
	eprintln('END self')
	eprintln('BEGIN branch')
	multiply_in_branch(true)
	multiply_in_branch(false)
	eprintln('END branch')
	eprintln('BEGIN operators')
	multiply_and_add()
	eprintln('END operators')
	eprintln('BEGIN manual')
	multiply_with_manual_cleanup()
	eprintln('END manual')
	eprintln('BEGIN alias')
	multiply_returned_alias()
	eprintln('END alias')
}
"

fn test_autofree_releases_replaced_struct_compound_assignment_storage() {
	root := os.join_path(os.vtmp_dir(), 'autofree_struct_compound_assign_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_struct_compound_assign_source)!
	for mode in [['-no-parallel'], []string{}] {
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', ...mode, 'run', source])
		assert out.exit_code == 0, '${mode}: ${out.output}'
		for region, expected in {
			'multiply':  3
			'repeated':  4
			'self':      2
			'branch':    5
			'operators': 4
			'manual':    3
			'alias':     2
		} {
			trace := out.output.all_after('BEGIN ${region}\n').all_before('END ${region}\n')
			assert trace.count('free ptr:') == expected, '${mode} ${region}: ${out.output}'
		}
	}
}
