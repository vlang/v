import os

fn test_ownership_csv_writer_preserves_record() {
	root := os.join_path(os.vtmp_dir(), 'ownership_csv_writer_borrows_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, 'import encoding.csv

fn main() {
	mut writer := csv.new_writer()
	record := ["one".to_owned(), "two,three".to_owned()]
	writer.write(record)!
	assert record.len == 2
	writer.write(record)!
	assert record[0] == "one"
	assert record[1] == "two,three"
	assert writer.str() == "one,\\"two,three\\"\\none,\\"two,three\\"\\n"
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
