import os

fn test_ownership_csv_reader_preserves_file_path() {
	root := os.join_path(os.vtmp_dir(), 'ownership_csv_reader_path_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	os.write_file(os.join_path(root, 'data.csv'), 'one,two\n')!
	source := os.join_path(root, 'main.v')
	os.write_file(source, 'import encoding.csv
import os

fn main() {
	path := os.join_path(os.dir(@FILE), "data.csv").to_owned()
	mut reader := csv.new_reader_from_file(path)!
	assert path.ends_with("data.csv")
	assert reader.read()! == ["one", "two"]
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
