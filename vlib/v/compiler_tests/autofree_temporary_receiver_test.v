import os

const autofree_temporary_receiver_source = r"struct Num { digits []u64 }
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
fn referenced() {
 digit := new_num(13).reference()
 assert *digit == 13
 eprintln('REFERENCE LIVE')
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
fn main() {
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
 eprintln('BEGIN referenced')
 referenced()
 eprintln('END referenced')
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

fn test_autofree_releases_temporary_method_receivers_after_the_call() {
	root := os.join_path(os.vtmp_dir(), 'autofree_temporary_receiver_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_temporary_receiver_source)!
	for mode in [['-no-parallel'], []string{}] {
		out := os.exec([@VEXE, '-b', 'c', '-no-retry-compilation', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', ...mode, 'run', source])
		assert out.exit_code == 0, '${mode}: ${out.output}'
		for region, expected in {
			'temporary': 2
			'chained':   3
			'named':     2
			'ordered':   1
		} {
			trace := temporary_receiver_trace(out.output, region)
			assert trace.count('free ptr:') == expected, '${mode} ${region}: ${out.output}'
			assert trace.count('MAKE NUM') == 1, '${mode} ${region}: ${out.output}'
		}
		ordered := temporary_receiver_trace(out.output, 'ordered')
		assert ordered.contains('MAKE NUM\nARGUMENT\n'), '${mode}: ${out.output}'
		for region, marker in {
			'returned':   'IDENTITY LIVE'
			'projected':  'PROJECTION LIVE'
			'ranged':     'SLICE LIVE'
			'referenced': 'REFERENCE LIVE'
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
