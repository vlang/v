import os

const autofree_multi_assign_source = 'struct Num { digits []u64 }
fn (value Num) halve() (Num, Num) {
 return Num{digits: [value.digits[0] / 2]}, Num{digits: [value.digits[0] % 2]}
}
fn halve(value Num) (Num, Num) {
 return Num{digits: [value.digits[0] / 2]}, Num{digits: [value.digits[0] % 2]}
}
fn fresh_method() {
 mut current := Num{digits: [u64(9)]}
 mut bit := Num{digits: [u64(0)]}
 for current.digits[0] > 0 { current, bit = current.halve() }
 assert current.digits[0] == 0
 assert bit.digits[0] == 1
}
fn fresh_function() {
 mut current := Num{digits: [u64(9)]}
 mut bit := Num{digits: [u64(0)]}
 for current.digits[0] > 0 { current, bit = halve(current) }
 assert current.digits[0] == 0
 assert bit.digits[0] == 1
}
fn same(left Num, right Num) (Num, Num) { return left, right }
fn swap(left Num, right Num) (Num, Num) { return right, left }
fn duplicate(value Num) (Num, Num) { return value, value }
fn mixed(value Num) (Num, Num) {
 return Num{digits: [value.digits[0] + 1]}, value
}
fn alias_same() {
 mut left := Num{digits: [u64(9)]}
 mut right := Num{digits: [u64(1)]}
 left, right = same(left, right)
 assert left.digits[0] == 9
 assert right.digits[0] == 1
}
fn alias_swap() {
 mut left := Num{digits: [u64(9)]}
 mut right := Num{digits: [u64(1)]}
 left, right = swap(left, right)
 assert left.digits[0] == 1
 assert right.digits[0] == 9
}
fn alias_duplicate() {
 mut left := Num{digits: [u64(9)]}
 mut right := Num{digits: [u64(1)]}
 left, right = duplicate(left)
 assert left.digits[0] == 9
 assert right.digits[0] == 9
}
fn mixed_fresh_and_alias() {
 mut left := Num{digits: [u64(9)]}
 mut right := Num{digits: [u64(1)]}
 left, right = mixed(left)
 assert left.digits[0] == 10
 assert right.digits[0] == 9
}
fn identity(value Num) Num { return value }
fn alias_single() {
 mut value := Num{digits: [u64(9)]}
 value = identity(value)
 assert value.digits[0] == 9
}
// An unknown function value must not inherit the summary of a global with
// the same spelling. Its result may still alias the old assignment target.
fn same_name(value Num) Num { return Num{digits: [value.digits[0] + 1]} }
fn indirect(same_name fn (Num) Num) {
 mut value := Num{digits: [u64(9)]}
 value = same_name(value)
 assert value.digits[0] == 9
}
fn main() {
 eprintln("BEGIN indirect")
 indirect(identity)
 eprintln("END indirect")
 eprintln("BEGIN method")
 fresh_method()
 eprintln("END method")
 eprintln("BEGIN function")
 fresh_function()
 eprintln("END function")
 eprintln("BEGIN same")
 alias_same()
 eprintln("END same")
 eprintln("BEGIN swap")
 alias_swap()
 eprintln("END swap")
 eprintln("BEGIN duplicate")
 alias_duplicate()
 eprintln("END duplicate")
 eprintln("BEGIN mixed")
 mixed_fresh_and_alias()
 eprintln("END mixed")
 eprintln("BEGIN single")
 alias_single()
 eprintln("END single")
}
'

fn test_autofree_multi_assignment_releases_replaced_borrowed_call_inputs() {
	root := os.join_path(os.vtmp_dir(), 'autofree_multi_assign_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_multi_assign_source)!
	for mode in [[]string{}, ['-no-parallel']] {
		out := os.exec([@VEXE, '-b', 'c', '-nocache', '-autofree', '-gc', 'none', '-d', 'trace_free',
			...mode, 'run', source])
		assert out.exit_code == 0, '${mode}: ${out.output}'
		for region, expected in {
			'method':    10
			'function':  10
			'same':      4
			'swap':      4
			'duplicate': 4
			'mixed':     4
			'single':    2
			'indirect':  1
		} {
			trace := out.output.all_after('BEGIN ${region}\n').all_before('END ${region}\n')
			assert trace.count('free ptr:') == expected, '${mode} ${region}: ${out.output}'
		}
	}
}
