import io.util
import os

const probe_source = "import os

@[manualfree]
fn check_read_lines() {
	mut lines := os.read_lines('lines.txt') or { panic(err) }
	assert lines.len == 1003
	assert lines[0].len == 300000
	assert lines[1] == 'crlf' && lines[2] == 'cr'
	// The caller may slice the result, so it must not free outgrown buffers.
	assert !lines.flags.has(.noslices)
	unsafe { lines.free() }
	// A directory can be opened, but not read.
	mut failed := false
	nothing := os.read_lines('tree') or {
		failed = true
		unsafe { err.free() }
		[]string{}
	}
	assert failed
	unsafe { nothing.free() }
}

@[manualfree]
fn check_walk_ext() {
	mut files := os.walk_ext('tree', '.v')
	assert files.len == 61
	assert !files.flags.has(.noslices)
	unsafe { files.free() }
	mut names := os.ls('tree/sub') or { panic(err) }
	assert names.len == 61
	assert !names.flags.has(.noslices)
	unsafe { names.free() }
	\$if unreadable ? {
		skipped := os.walk_ext('locked', '.v')
		unsafe { skipped.free() }
	}
}

fn main() {
	for _ in 0 .. 3 {
		check_read_lines()
		check_walk_ext()
	}
}
"

fn test_read_lines_and_walk_ext_do_not_leak_without_gc() ! {
	gcc := os.find_abs_path_of_executable('gcc') or { return }
	work := util.temp_dir(pattern: 'v-os-read-lines-walk-ext-')!
	previous_dir := os.getwd()
	defer {
		os.chdir(previous_dir) or {}
		os.chmod(os.join_path(work, 'locked'), 0o700) or {}
		os.rmdir_all(work) or {}
	}
	os.chdir(work)!
	// Only a LeakSanitizer runtime that starts can test V.
	os.write_file('control.c', 'int main(void) { return 0; }\n')!
	control_build := os.exec([gcc, '-fsanitize=address', '-o', 'control', 'control.c'])
	if control_build.exit_code != 0
		|| os.exec(['/usr/bin/env', 'ASAN_OPTIONS=detect_leaks=1', './control']).exit_code != 0 {
		eprintln('> skipping: LeakSanitizer does not work on this host')
		return
	}
	os.write_file('lines.txt', 'a'.repeat(300000) + '\ncrlf\r\ncr\r' + 'x\n'.repeat(999) + 'x')!
	os.mkdir_all('tree/sub/deeper')!
	os.mkdir('locked', mode: 0o000)!
	os.write_file('tree/a.txt', '')!
	os.write_file('tree/sub/deeper/a.v', '')!
	// More entries than the initial capacity of the array that `os.ls` returns.
	for i in 0 .. 60 {
		os.write_file('tree/sub/${i}.v', '')!
	}
	os.write_file('probe.v', probe_source)!
	// With `-autofree`, `os.ls` still leaks the message of the error for a directory
	// that it can not open, so that case runs only without it.
	for flags in [['-gc', 'none', '-d', 'unreadable'], ['-autofree', '-gc', 'none']] {
		mut args := [@VEXE]
		args << flags
		args << ['-cc', gcc, '-cflags', '-fsanitize=address -g', '-o', 'probe', 'probe.v']
		build := os.exec(args)
		assert build.exit_code == 0, build.output
		result := os.exec(['/usr/bin/env', 'ASAN_OPTIONS=detect_leaks=1', 'LSAN_OPTIONS=exitcode=23',
			'./probe'])
		assert result.exit_code == 0, '${flags}: ${result.output}'
	}
}
