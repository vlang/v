import os

fn test_ownership_json2_encode_preserves_input() {
	root := os.join_path(os.vtmp_dir(), 'ownership_json2_encode_borrows_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, 'import json2

struct Record {
	name string
}

fn main() {
	values := {"a": "one".to_owned()}
	assert json2.encode(values) == \'{"a":"one"}\'
	assert values["a"] == "one"
	item := Record{name: "two".to_owned()}
	assert json2.encode(item) == \'{"name":"two"}\'
	assert item.name == "two"
	bytes := [u8(1), 2]
	assert json2.encode(bytes) == "[1,2]"
	assert bytes == [u8(1), 2]
}
')!
	modes := [['-no-parallel'], []string{}]
	mut jobs := []thread os.Result{}
	for i, mode in modes {
		output := os.join_path(root, 'program_${i}')
		jobs << spawn os.exec([@VEXE, '-nocache', '-ownership', '-gc', 'none', ...mode, '-o', output,
			'run', source])
	}
	results := jobs.wait()
	for i, out in results {
		assert out.exit_code == 0, '${modes[i]}: ${out.output}'
	}
}

fn test_ownership_user_json2_encode_still_consumes_input() {
	root := os.join_path(os.vtmp_dir(), 'ownership_user_json2_encode_${os.getpid()}')
	os.mkdir_all(os.join_path(root, 'json2'))!
	defer { os.rmdir_all(root) or {} }
	os.write_file(os.join_path(root, 'json2', 'json2.v'), 'module json2
pub fn encode[T](value T) string { return value.str() }
')!
	source := os.join_path(root, 'main.v')
	os.write_file(source, 'import json2
fn main() {
	values := [1, 2]
	_ := json2.encode(values)
	assert values.len == 2
}
')!
	out := os.exec([@VEXE, '-nocache', '-ownership', '-gc', 'none', '-check', source])
	assert out.exit_code != 0, out.output
	assert out.output.contains('use of moved value: `values`'), out.output
}
