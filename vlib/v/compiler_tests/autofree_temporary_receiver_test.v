import arrays.parallel
import os

const autofree_temporary_receiver_source = r"import time

struct Num { digits []u64 }
struct OptionalReference {
mut:
 digit ?&u64
}
fn new_num(x u64) Num {
 eprintln('MAKE NUM')
 return Num{digits: [x]}
}
fn (n Num) twice() Num { return Num{digits: [n.digits[0] * 2]} }
fn (n Num) add(value u64) u64 { return n.digits[0] + value }
fn (n Num) identity() Num { return n }
fn (n Num) projection() []u64 { return n.digits }
fn (n Num) slice() []u64 { return n.digits[0..1] }
fn (n Num) reference() &u64 { return n.digits[0] }
fn (n Num) optional_references() []?&u64 {
 return []?&u64{len: 1, init: n.digits[0]}
}
fn (n Num) optional_reference() OptionalReference {
 return OptionalReference{digit: n.digits[0]}
}
fn (n Num) store(mut reference OptionalReference) {
 reference.digit = n.digits[0]
}
fn temporary() {
 m := new_num(10).twice()
 assert m.digits[0] == 20
}
fn chained() {
 m := new_num(10).twice().twice()
 assert m.digits[0] == 40
}
fn named() {
 n := new_num(10)
 m := n.twice()
 assert n.digits[0] == 10
 assert m.digits[0] == 20
}
fn right_argument() u64 { eprintln('ARGUMENT'); return 3 }
fn ordered() {
 assert new_num(4).add(right_argument()) == 7
}
fn returned() {
 m := new_num(7).identity()
 assert m.digits[0] == 7
 eprintln('IDENTITY LIVE')
}
fn projected() {
 digits := new_num(9).projection()
 assert digits[0] == 9
 eprintln('PROJECTION LIVE')
}
fn ranged() {
 digits := new_num(11).slice()
 assert digits[0] == 11
 eprintln('SLICE LIVE')
}
fn digit_copy(n Num) u64 { return n.digits[0] }
fn digit_ref(n Num) &u64 { return n.digits[0] }
fn copied_argument() {
 assert digit_copy(new_num(29)) == 29
}
fn referenced_argument() {
 digit := digit_ref(new_num(31))
 assert *digit == 31
 eprintln('ARGUMENT REFERENCE LIVE')
}
fn referenced() {
 digit := new_num(13).reference()
 assert *digit == 13
 eprintln('REFERENCE LIVE')
}
fn optional_referenced() {
 digits := new_num(17).optional_references()
 if digit := digits[0] {
  assert *digit == 17
 } else {
  assert false
 }
 eprintln('OPTIONAL REFERENCE LIVE')
}
fn optional_field_referenced() {
 reference := new_num(19).optional_reference()
 if digit := reference.digit {
  assert *digit == 19
 } else {
  assert false
 }
 eprintln('OPTIONAL FIELD LIVE')
}
fn stored_reference() {
 mut reference := OptionalReference{}
 new_num(23).store(mut reference)
 if digit := reference.digit {
  assert *digit == 23
 } else {
  assert false
 }
 eprintln('STORED REFERENCE LIVE')
}
struct Probe { live bool }
fn make_probe() Probe { eprintln('MAKE PROBE'); return Probe{live: true} }
fn (p Probe) read() bool { eprintln('READ PROBE'); return p.live }
fn (mut p Probe) free() { assert p.live; eprintln('DROP PROBE') }
fn automatic_probe() {
 assert make_probe().read()
 eprintln('AFTER READ')
}
@[manualfree]
fn manual_probe() {
 assert make_probe().read()
 eprintln('AFTER READ')
}
fn skipped(enabled bool) {
 if enabled && make_probe().read() { assert false }
}
fn date_parts(date string) int {
 if date.starts_with('M') {
  parts := date[1..].split('.')
  if parts.len != 3 { return -1 }
  return parts[1].int()
 }
 return 0
}
fn main() {
 assert date_parts('M3.2.0') == 2
 assert date_parts('M3.2') == -1
 assert date_parts('J1') == 0
 // Keep time.parse_posix_rule reachable. Its sibling error returns used
 // to drop the split result declared only inside the month branch.
 _ := time.load_location('UTC')!
 eprintln('BEGIN temporary')
 temporary()
 eprintln('END temporary')
 eprintln('BEGIN chained')
 chained()
 eprintln('END chained')
 eprintln('BEGIN named')
 named()
 eprintln('END named')
 eprintln('BEGIN ordered')
 ordered()
 eprintln('END ordered')
 eprintln('BEGIN returned')
 returned()
 eprintln('END returned')
 eprintln('BEGIN projected')
 projected()
 eprintln('END projected')
 eprintln('BEGIN ranged')
 ranged()
 eprintln('END ranged')
 eprintln('BEGIN copied_argument')
 copied_argument()
 eprintln('END copied_argument')
 eprintln('BEGIN referenced_argument')
 referenced_argument()
 eprintln('END referenced_argument')
 eprintln('BEGIN referenced')
 referenced()
 eprintln('END referenced')
 eprintln('BEGIN optional_referenced')
 optional_referenced()
 eprintln('END optional_referenced')
 eprintln('BEGIN optional_field_referenced')
 optional_field_referenced()
 eprintln('END optional_field_referenced')
 eprintln('BEGIN stored_reference')
 stored_reference()
 eprintln('END stored_reference')
 eprintln('BEGIN automatic')
 automatic_probe()
 eprintln('END automatic')
 eprintln('BEGIN manual')
 manual_probe()
 eprintln('END manual')
 eprintln('BEGIN skipped')
 skipped(false)
 eprintln('END skipped')
}
"

const receiver_modes = [['-no-parallel'], []string{}]

fn run_receiver_modes(source string, flags []string) []os.Result {
	return parallel.amap(receiver_modes, fn [source, flags] (mode []string) os.Result {
		name := if mode.len > 0 { 'serial' } else { 'parallel' }
		output := os.join_path(os.dir(source), name)
		return os.exec([@VEXE, '-b', 'c', '-no-retry-compilation', '-nocache', '-autofree', '-gc',
			'none', ...flags, ...mode, '-o', output, 'run', source])
	}, workers: 2)
}

fn test_autofree_releases_temporary_method_receivers_after_the_call() {
	root := os.join_path(os.vtmp_dir(), 'autofree_temporary_receiver_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_temporary_receiver_source)!
	for i, out in run_receiver_modes(source, ['-d', 'trace_free']) {
		mode := receiver_modes[i]
		assert out.exit_code == 0, '${mode}: ${out.output}'
		for region, expected in {
			'temporary':       2
			'chained':         3
			'named':           2
			'ordered':         1
			'copied_argument': 1
		} {
			trace := temporary_receiver_trace(out.output, region)
			assert trace.count('free ptr:') == expected, '${mode} ${region}: ${out.output}'
			assert trace.count('MAKE NUM') == 1, '${mode} ${region}: ${out.output}'
		}
		ordered := temporary_receiver_trace(out.output, 'ordered')
		assert ordered.contains('MAKE NUM\nARGUMENT\n'), '${mode}: ${out.output}'
		for region, marker in {
			'returned':  'IDENTITY LIVE'
			'projected': 'PROJECTION LIVE'
		} {
			// Both methods return independent clones. The temporary is released after
			// the call and the copy stays live until the end of the caller's scope.
			trace := temporary_receiver_trace(out.output, region)
			assert trace.count('MAKE NUM') == 1, '${mode} ${region}: ${out.output}'
			assert trace.count(marker) == 1, '${mode} ${region}: ${out.output}'
			assert trace.all_before(marker).count('free ptr:') == 1, '${mode} ${region}: ${out.output}'
			assert trace.all_after(marker).count('free ptr:') == 1, '${mode} ${region}: ${out.output}'
		}
		for region, marker in {
			'ranged':                    'SLICE LIVE'
			'referenced':                'REFERENCE LIVE'
			'referenced_argument':       'ARGUMENT REFERENCE LIVE'
			'optional_referenced':       'OPTIONAL REFERENCE LIVE'
			'optional_field_referenced': 'OPTIONAL FIELD LIVE'
			'stored_reference':          'STORED REFERENCE LIVE'
		} {
			trace := temporary_receiver_trace(out.output, region)
			assert trace.count('MAKE NUM') == 1, '${mode} ${region}: ${out.output}'
			assert !trace.all_before(marker).contains('free ptr:'), '${mode} ${region}: ${out.output}'
		}
		automatic := temporary_receiver_trace(out.output, 'automatic')
		assert automatic.contains('MAKE PROBE\nREAD PROBE\nDROP PROBE\nAFTER READ\n'), '${mode}: ${out.output}'
		assert automatic.count('DROP PROBE') == 1, '${mode}: ${out.output}'
		manual := temporary_receiver_trace(out.output, 'manual')
		assert manual.contains('MAKE PROBE\nREAD PROBE\nAFTER READ\n'), '${mode}: ${out.output}'
		assert !manual.contains('DROP PROBE'), '${mode}: ${out.output}'
		assert temporary_receiver_trace(out.output, 'skipped').trim_space() == '', '${mode}: ${out.output}'
	}
}

fn temporary_receiver_trace(output string, region string) string {
	return output.all_after('BEGIN ${region}\n').all_before('END ${region}\n')
}

const autofree_temporary_receiver_asan_source = r"struct Num { digits []u64 }
fn new_num(x u64) Num { return Num{digits: [x]} }
fn (n Num) twice() Num { return Num{digits: [n.digits[0] * 2]} }
fn count_params(s string) int {
 parts := s[1..s.len - 1].split(',')
 assert parts[0] == 'a' && parts[1] == 'b' && parts[2] == 'c'
 return parts.len
}
fn count_named_params(s string) int {
 slice := s[1..s.len - 1]
 parts := slice.split(',')
 assert slice == 'a,b,c'
 assert parts[0] == 'a' && parts[1] == 'b' && parts[2] == 'c'
 return parts.len
}
fn main() {
 m := new_num(10).twice()
 assert m.digits[0] == 20
 chained := new_num(10).twice().twice()
 assert chained.digits[0] == 40
 s := '(a,b,c)'.repeat(1)
 assert count_params(s) == 3
 assert count_named_params(s) == 3
 assert s == '(a,b,c)'
}
"

fn test_autofree_temporary_receivers_with_address_sanitizer() {
	if os.getenv('VTEST_AUTOFREE_ASAN') != '1' {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'autofree_temporary_receiver_asan_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_temporary_receiver_asan_source)!
	for i, out in run_receiver_modes(source, ['-no-memory-limit', '-cc', 'clang', '-cflags',
		'-fsanitize=address -g']) {
		mode := receiver_modes[i]
		assert out.exit_code == 0, '${mode}: ${out.output}'
	}
}
