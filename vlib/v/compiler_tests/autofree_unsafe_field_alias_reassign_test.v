import arrays.parallel
import os

const autofree_unsafe_field_alias_reassign_source = r"struct Op {
	keys      []string
	scan_keys []string
	m         map[string]string
}

fn mk(n int) []string {
	return ['x'.repeat(n)]
}

fn (o &Op) field_alias() int {
	mut keys := unsafe { o.keys }
	keys = unsafe { o.scan_keys }
	return keys.len
}

fn (o &Op) loop_alias() int {
	mut keys := unsafe { o.keys }
	for i in 0 .. 3 {
		if i % 2 == 0 {
			keys = unsafe { o.scan_keys }
		} else {
			keys = unsafe { o.keys }
		}
	}
	return keys.len
}

fn (o &Op) map_alias() int {
	mut m := unsafe { o.m }
	m = unsafe { o.m }
	return m.len
}

fn param_alias(a []string, b []string) int {
	mut x := unsafe { a }
	x = unsafe { b }
	return x.len
}

fn (o &Op) alias_then_owned() int {
	mut keys := unsafe { o.keys }
	keys = mk(3)
	keys = mk(4)
	return keys.len
}

fn main() {
	o := Op{['a'.repeat(2)], ['b'.repeat(2)], {
		'k': 'v'.repeat(2)
	}}
	eprintln('BEGIN field_alias')
	assert o.field_alias() == 1
	eprintln('END field_alias')
	eprintln('BEGIN loop_alias')
	assert o.loop_alias() == 1
	eprintln('END loop_alias')
	eprintln('BEGIN map_alias')
	assert o.map_alias() == 1
	eprintln('END map_alias')
	eprintln('BEGIN param_alias')
	assert param_alias(o.keys, o.scan_keys) == 1
	eprintln('END param_alias')
	eprintln('BEGIN alias_then_owned')
	assert o.alias_then_owned() == 1
	eprintln('END alias_then_owned')
	assert o.keys == ['aa']
	assert o.scan_keys == ['bb']
	assert o.m['k'] == 'vv'
	println('ok')
}
"

// A local set from `unsafe { o.field }` shares the field's storage under -autofree,
// so assigning another value to it must not free the field (issue #33519).
fn test_autofree_reassigning_unsafe_field_alias_keeps_the_field() {
	root := os.join_path(os.vtmp_dir(), 'autofree_unsafe_field_alias_reassign_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_unsafe_field_alias_reassign_source)!
	modes := [['-no-parallel'], []string{}]
	results := parallel.amap(modes, fn [root, source] (mode []string) os.Result {
		name := if mode.len == 0 { 'parallel' } else { 'serial' }
		return os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', ...mode, '-o', os.join_path(root, name), 'run',
			source])
	}, workers: 2)
	for i, out in results {
		mode := modes[i]
		assert out.exit_code == 0, '${mode}: ${out.output}'
		assert out.output.contains('\nok\n'), '${mode}: ${out.output}'
		for region, expected in {
			'field_alias':      0
			'loop_alias':       0
			'map_alias':        0
			'param_alias':      0
			'alias_then_owned': 4
		} {
			trace := out.output.all_after('BEGIN ${region}\n').all_before('END ${region}\n')
			assert trace.count('free ptr:') == expected, '${mode} ${region}: ${out.output}'
		}
	}
}
