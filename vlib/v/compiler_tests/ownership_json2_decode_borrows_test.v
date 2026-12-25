import os

fn test_ownership_json2_decode_preserves_source() {
	root := os.join_path(os.vtmp_dir(), 'ownership_json2_decode_borrows_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, 'import json2

struct Item {
	name string
}

fn main() {
	mut text := "{\\"name\\":\\"one\\"}".to_owned()
	item := json2.decode[Item](text)!
	assert text == "{\\"name\\":\\"one\\"}"
	standard := json2.decode_standard[Item](text)!
	assert text == "{\\"name\\":\\"one\\"}"
	mut buffer := json2.DecodeBuffer{}
	reused := json2.decode_reuse[Item](text, mut buffer)!
	assert text == "{\\"name\\":\\"one\\"}"
	text = "replacement".to_owned()
	assert item.name == "one"
	assert standard.name == "one"
	assert reused.name == "one"
	assert text == "replacement"
	json5 := "{name: \'two\'}".to_owned()
	other := json2.decode_reuse[Item](json5, mut buffer, json5: true)!
	assert json5 == "{name: \'two\'}"
	assert other.name == "two"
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
