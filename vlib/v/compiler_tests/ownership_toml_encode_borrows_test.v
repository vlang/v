import os

fn test_ownership_toml_encode_preserves_input() {
	root := os.join_path(os.vtmp_dir(), 'ownership_toml_encode_borrows_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, 'import toml

struct Item {
	name string
}

fn main() {
	item := Item{name: "one".to_owned()}
	text := toml.encode(item)
	assert text.contains(\'name = "one"\')
	assert item.name == "one"
	assert toml.encode(item) == text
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

fn test_ownership_user_toml_encode_still_consumes_input() {
	root := os.join_path(os.vtmp_dir(), 'ownership_user_toml_encode_${os.getpid()}')
	os.mkdir_all(os.join_path(root, 'toml'))!
	defer { os.rmdir_all(root) or {} }
	os.write_file(os.join_path(root, 'toml', 'toml.v'), 'module toml
pub fn encode[T](value T) string { return value.str() }
')!
	source := os.join_path(root, 'main.v')
	os.write_file(source, 'import toml
fn main() {
	values := [1, 2]
	_ := toml.encode(values)
	assert values.len == 2
}
')!
	out := os.exec([@VEXE, '-nocache', '-ownership', '-gc', 'none', '-check', source])
	assert out.exit_code != 0, out.output
	assert out.output.contains('use of moved value: `values`'), out.output
}
