import json2
import os

const audit_tdir = os.join_path(os.vtmp_dir(), 'vcontract_audit_test_${os.getpid()}')
const audit_bin = os.join_path(audit_tdir, 'vcontract_audit.exe')

const violating_fixture = 'module sample\n\nimport sync\n\n' +
	'// wait_forever blocks until the mutex is acquired.\n' +
	'pub fn wait_forever(mut m sync.Mutex) {\n\tm.lock()\n}\n\n' +
	'// bad_nosuspend claims not to suspend while spawning.\n' +
	'@[nosuspend]\npub fn bad_nosuspend() {\n\tspawn worker()\n}\n\n' +
	'fn worker() {}\n'

const compliant_fixture = 'module sample\n\nimport sync\n\n' +
	'// try_acquire attempts to acquire the mutex without waiting.\n' +
	'pub fn try_acquire(mut m sync.Mutex) bool {\n\treturn m.try_lock()\n}\n\n' +
	'// acquire blocks until the mutex is acquired.\n' +
	'pub fn acquire(mut m sync.Mutex) {\n\tm.lock()\n}\n\n' +
	'// pure_sum adds two numbers without suspending.\n' +
	'@[nosuspend]\npub fn pure_sum(a int, b int) int {\n\treturn a + b\n}\n\n' +
	'// read_byte reads a raw byte; the caller must ensure p is valid.\n' +
	'@[unsafe]\npub fn read_byte(p &u8) u8 {\n\treturn unsafe { *p }\n}\n\n' +
	'fn private_helper() {}\n'

struct AuditContract {
	path            string
	line            int
	module_name     string
	name            string
	is_unsafe       bool
	is_nosuspend    bool
	blocking        []string
	bounded_sibling string
	violations      []string
}

struct AuditReport {
	paths         []string
	files         int
	functions     int
	unsafe_fns    int
	nosuspend_fns int
	blocking_fns  int
	bounded_fns   int
	violations    int
	contracts     []AuditContract
}

fn testsuite_begin() {
	os.rmdir_all(audit_tdir) or {}
	os.mkdir_all(audit_tdir)!
	res := os.exec([@VEXE, '-o', audit_bin, 'cmd/tools/vcontract_audit.v'])
	assert res.exit_code == 0, res.output
}

fn testsuite_end() {
	os.rmdir_all(audit_tdir) or {}
}

fn write_audit_fixture(name string, content string) !string {
	root := os.join_path(audit_tdir, name)
	os.rmdir_all(root) or {}
	os.mkdir_all(root)!
	os.write_file(os.join_path(root, 'api.v'), content)!
	return root
}

fn test_vcontract_audit_detects_violations() {
	root := write_audit_fixture('violating', violating_fixture)!
	res := os.exec([audit_bin, '--check', '--json', root])
	assert res.exit_code == 1, res.output
	report := json2.decode[AuditReport](res.output)!
	assert report.files == 1
	assert report.functions == 2, res.output
	assert report.violations == 2, res.output
	first := report.contracts[0]
	assert first.name == 'sample.wait_forever', first.name
	assert 'm.lock' in first.blocking, first.blocking.str()
	assert first.violations == ['unbounded_blocking'], first.violations.str()
	second := report.contracts[1]
	assert second.name == 'sample.bad_nosuspend', second.name
	assert 'spawn' in second.blocking, second.blocking.str()
	assert second.violations == ['invalid_nosuspend'], second.violations.str()
}

fn test_vcontract_audit_passes_compliant_fixture() {
	root := write_audit_fixture('compliant', compliant_fixture)!
	res := os.exec([audit_bin, '--check', '--json', root])
	assert res.exit_code == 0, res.output
	report := json2.decode[AuditReport](res.output)!
	assert report.files == 1
	assert report.functions == 4, res.output
	assert report.violations == 0, res.output
	assert report.unsafe_fns == 1, res.output
	assert report.nosuspend_fns == 1, res.output
	assert report.blocking_fns == 1, res.output
	assert report.bounded_fns == 1, res.output
	acquire := report.contracts[1]
	assert acquire.name == 'sample.acquire', acquire.name
	assert acquire.bounded_sibling == 'sample.try_acquire', acquire.bounded_sibling
	read_byte := report.contracts[3]
	assert read_byte.is_unsafe
	assert read_byte.blocking.len == 0
}

fn test_vcontract_audit_markdown_and_text_output() {
	bad := write_audit_fixture('md_bad', violating_fixture)!
	good := write_audit_fixture('md_good', compliant_fixture)!
	res_md := os.exec([audit_bin, '--check', '--markdown', good])
	assert res_md.exit_code == 0, res_md.output
	assert res_md.output.contains('# API contract audit'), res_md.output
	assert res_md.output.contains('sample.try_acquire'), res_md.output
	res_text := os.exec([audit_bin, bad])
	assert res_text.exit_code == 0, res_text.output
	assert res_text.output.contains('sample.wait_forever'), res_text.output
	assert res_text.output.contains('unbounded_blocking'), res_text.output
}
