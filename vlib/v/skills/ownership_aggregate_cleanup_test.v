import os

// v-memory's references/OWNERSHIP.md says that under `-ownership` an owning struct local is
// destroyed at scope exit, except for a field the function passes on: here `read_name`
// releases `request.name`, and the scope exit releases only `request.label`.
const skill_aggregate_source = "struct Request {
	name  string
	label string
}

fn read_name(name string) int {
	return name.len
}

fn main() {
	request := Request{
		name:  'a'.clone()
		label: 'b'.clone()
	}
	eprintln('BEGIN call')
	assert read_name(request.name) == 1
	eprintln('END call')
}
"

fn test_ownership_skill_aggregate_cleanup_claim() {
	root := os.join_path(os.vtmp_dir(), 'skill_aggregate_cleanup_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, skill_aggregate_source)!
	out := os.exec([@VEXE, '-no-retry-compilation', '-nocache', '-ownership', '-gc', 'none', '-d',
		'trace_free', 'run', source])
	assert out.exit_code == 0, out.output
	call := out.output.all_after('BEGIN call\n').all_before('END call\n')
	after := out.output.all_after('END call\n')
	// `read_name` releases its parameter, and the scope exit releases only the label.
	assert call.count('free ptr:') == 1, out.output
	assert after.count('free ptr:') == 1, out.output
}
