import os

fn test_ownership_time_parsers_borrow_owned_strings() {
	root := os.join_path(os.vtmp_dir(), 'ownership_time_parse_borrow_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, 'import time

fn main() {
	text := "2026-12-13 00:00:00".to_owned()
	assert time.parse(text)!.year == 2026
	assert text == "2026-12-13 00:00:00"
	duration := "1h30m".to_owned()
	assert time.parse_duration(duration)! == 90 * time.minute
	assert duration == "1h30m"
	format := "YYYY-MM-DD HH:mm:ss".to_owned()
	assert time.parse_format(text, format)!.day == 13
	assert text == "2026-12-13 00:00:00"
	assert format == "YYYY-MM-DD HH:mm:ss"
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
