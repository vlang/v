module cache_refresh

import os

fn test_run_refresh_command_reports_the_child_result() {
	root := os.join_path(os.vtmp_dir(), 'refresh_command_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root)!
	defer {
		os.rmdir_all(root) or {}
	}
	source := os.join_path(root, 'child.v')
	text := [
		'import os',
		'',
		'fn main() {',
		'\treport := if os.args.len > 1 { os.args[1] } else { "" }',
		'\tmode := if os.args.len > 2 { os.args[2] } else { "" }',
		'\tif mode != "quiet" {',
		'\t\tprintln("child output")',
		'\t\teprintln("child error")',
		'\t}',
		'\tif mode == "disk-full" {',
		'\t\teprintln("write failed: There is not enough space on the disk")',
		'\t}',
		'\tif report != "" {',
		'\t\tprobe := os.getenv("REFRESH_PROBE")',
		'\t\tos.write_file(report, os.getwd() + "\\n" + probe + "\\n") or {}',
		'\t}',
		'\texit(3)',
		'}',
	].join('\n')
	os.write_file(source, text)!
	exe_ext := $if windows { '.exe' } $else { '' }
	binary := os.join_path(root, 'child${exe_ext}')
	build := os.exec([@VEXE, '-cc', 'gcc', '-memory-limit', '2G', '-o', binary, source])
	assert build.exit_code == 0, build.output
	report := os.join_path(root, 'report.txt')
	work := os.join_path(root, 'work')
	os.mkdir_all(work)!
	mut environment := map[string]string{}
	environment['REFRESH_PROBE'] = 'expected'
	$if windows {
		// A custom environment replaces the inherited one entirely.
		environment['SystemRoot'] = os.getenv('SystemRoot')
	}
	code, disk_full, reported := run_refresh_command(binary, [report], work, environment,
		'> refreshing', false)
	assert code == 3
	assert !disk_full
	assert reported
	lines := os.read_file(report)!.split_into_lines()
	assert os.real_path(lines[0]) == os.real_path(work)
	assert lines[1] == 'expected'
	code_disk_full, disk_full_seen, _ := run_refresh_command(binary, [report, 'disk-full'], work,
		environment, '> refreshing', false)
	assert code_disk_full == 3
	assert disk_full_seen
	_, _, quiet_reported := run_refresh_command(binary, [report, 'quiet'], work, environment,
		'> refreshing', false)
	assert !quiet_reported
	_, _, verbose_reported := run_refresh_command(binary, [report, 'quiet'], work, environment,
		'> refreshing', true)
	assert verbose_reported
}
