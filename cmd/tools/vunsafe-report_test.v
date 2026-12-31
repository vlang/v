import os

const tdir = os.join_path(os.vtmp_dir(), 'vunsafe_report_test_${os.getpid()}')

fn testsuite_end() {
	os.rmdir_all(tdir)!
}

fn write_project(name string, files map[string]string) !string {
	root := os.join_path(tdir, name)
	os.rmdir_all(root) or {}
	for rel, content in files {
		full := os.join_path(root, rel)
		os.mkdir_all(os.dir(full))!
		os.write_file(full, content)!
	}
	return root
}

fn test_unsafe_report_counts_the_surface() {
	root := write_project('counts', {
		'clean.v': 'module main\n\nfn main() {\n\tprintln("ok")\n}\n'
		'risky.v': 'module main\n\n#include "foo.h"\n\n@[direct_array_access]\nfn f(p &int) int {\n\tx := unsafe { *p }\n\tC.free(voidptr(0))\n\tasm x86 {\n\t\tnop\n\t}\n\treturn x\n}\n'
	})!
	res := os.exec([@VEXE, 'unsafe-report', '--json', root])
	assert res.exit_code == 0, res.output
	assert res.output.contains('"scanned":2'), res.output
	assert res.output.contains('"unsafe_count":1'), res.output
	assert res.output.contains('"c_calls":1'), res.output
	assert res.output.contains('"asm_count":1'), res.output
	assert res.output.contains('"direct_array_access":1'), res.output
	assert res.output.contains('"c_includes":1'), res.output
	assert res.output.contains('"total":5'), res.output
}

fn test_unsafe_report_fail_flag() {
	dirty := write_project('dirty', {
		'main.v': 'module main\n\nfn f(p &int) int {\n\treturn unsafe { *p }\n}\n'
	})!
	res := os.exec([@VEXE, 'unsafe-report', '--fail', dirty])
	assert res.exit_code == 1, res.output
	clean := write_project('clean', {
		'main.v': 'module main\n\nfn main() {}\n'
	})!
	ok := os.exec([@VEXE, 'unsafe-report', '--fail', clean])
	assert ok.exit_code == 0, ok.output
}

fn test_unsafe_report_is_a_v_command() {
	res := os.exec([@VEXE, 'unsafe-report', '-h'])
	assert res.exit_code == 0, res.output
	assert res.output.contains('v unsafe-report'), res.output
}

fn test_unsafe_report_gates() {
	root := write_project('gates', {
		'main.v': 'module main\n\nfn f(p &int) int {\n\treturn unsafe { *p }\n}\n'
	})!
	denied := os.exec([@VEXE, 'unsafe-report', '--deny', 'unsafe', root])
	assert denied.exit_code == 1, denied.output
	not_denied := os.exec([@VEXE, 'unsafe-report', '--deny', 'asm', root])
	assert not_denied.exit_code == 0, not_denied.output
	budget := os.exec([@VEXE, 'unsafe-report', '--max', '0', root])
	assert budget.exit_code == 1, budget.output
	fits := os.exec([@VEXE, 'unsafe-report', '--max', '1', root])
	assert fits.exit_code == 0, fits.output
	unknown := os.exec([@VEXE, 'unsafe-report', '--deny', 'nope', root])
	assert unknown.exit_code == 2, unknown.output
}

fn test_unsafe_report_counts_only_calls_and_attribute_names() {
	root := write_project('tokens', {
		'borrow.v': "module main\nfn borrow['a](x &'a int) &'a int { return x }\n"
		'main.v':   'module main\n\nfn C.touch(ptr &C.FILE)\n\n@[inline; direct_array_access]\nfn f(ptr &C.FILE) {\n\tdirect_array_access := C.EINVAL\n\tprintln(direct_array_access)\n\tC.touch(ptr)\n}\n'
	})!
	res := os.exec([@VEXE, 'unsafe-report', '--json', root])
	assert res.exit_code == 0, res.output
	assert res.output.contains('"c_calls":1'), res.output
	assert res.output.contains('"direct_array_access":1'), res.output
	assert res.output.contains('"total":2'), res.output
}

fn test_unsafe_report_rejects_an_incomplete_scan() {
	root := write_project('broken', {
		'main.v': 'module main\n/* unfinished'
	})!
	res := os.exec([@VEXE, 'unsafe-report', '--fail', root])
	assert res.exit_code == 1, res.output
	assert res.output.contains('main.v'), res.output
	assert !res.output.contains('file(s) scanned'), res.output
}
