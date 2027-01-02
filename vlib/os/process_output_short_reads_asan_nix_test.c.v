import io.util
import os

// `os.exec` and the slurp methods of `os.Process` read the output of a child into blocks, fill
// each block with as many reads as it takes, copy the blocks into the text that they return, and
// free them. The text is the same whether the blocks are freed or not, and a read that is given
// more room than its block has left can go unnoticed. A plain test can not tell these apart.
// AddressSanitizer can: this probe is built without a collector, so that what is not freed is
// reported, and it reads outputs that end before, at and after the end of a block, in reads
// that are shorter than a block. With `auto` it leaves the texts to the frees that autofree adds
// to the caller.
// On Linux the leaks are counted too. On macOS AddressSanitizer reports no leaks, so only wrong
// uses of memory are tested there. On other systems the test does nothing.
const probe_source = 'import os

fn script(size int) string {
	if size == 0 {
		// The `head` of macOS refuses a count of 0.
		return \':\'
	}
	return \'head -c \${size} /dev/zero | tr "\\\\0" x\'
}

// split_script writes 1000 bytes, waits, and writes 200000 more, so that a read finds more
// waiting than fits in what is left of its block.
fn split_script() string {
	return \'(head -c 1000 /dev/zero; sleep 0.3; head -c 200000 /dev/zero) | tr "\\\\0" x\'
}

fn slurp(script string) string {
	mut p := os.new_process(\'/bin/sh\')
	p.set_args([\'-c\', script])
	p.set_redirect_stdio()
	p.run()
	slurped := p.stdout_slurp()
	p.wait()
	p.close()
	return slurped
}

fn check_text(text string, size int) {
	assert text.len == size
	assert text.count(\'x\') == size
	// A 0 ends the text.
	assert unsafe { text.str[size] } == 0
}

@[manualfree]
fn check(script string, size int) {
	slurped := slurp(script)
	result := os.exec([\'/bin/sh\', \'-c\', script])
	check_text(result.output, size)
	check_text(slurped, size)
	unsafe {
		slurped.free()
		result.output.free()
	}
}

fn check_freed_by_the_caller(script string, size int) {
	slurped := slurp(script)
	assert slurped.len == size
	result := os.exec([\'/bin/sh\', \'-c\', script])
	assert result.output.len == size
}

fn main() {
	for size in [0, 1, 100, 5000, 40000, 65535, 65536, 65537, 70000, 131072, 300000, 1500000] {
		if os.args.len > 1 {
			check_freed_by_the_caller(script(size), size)
		} else {
			check(script(size), size)
		}
	}
	check(split_script(), 201000)
	println(\'probe done\')
}
'

fn test_reads_of_process_output_stay_in_their_block_and_do_not_leak() ! {
	$if !linux && !macos {
		return
	}
	// Apple's AddressSanitizer stops at once when it is asked for a leak check.
	leak_check := $if linux { 'ASAN_OPTIONS=detect_leaks=1 LSAN_OPTIONS=exitcode=0' } $else { 'ASAN_OPTIONS=detect_leaks=0' }
	gcc := os.find_abs_path_of_executable('gcc') or { return }
	work := util.temp_dir(pattern: 'v-os-process-output-short-reads-')!
	previous_dir := os.getwd()
	defer {
		os.chdir(previous_dir) or {}
		os.rmdir_all(work) or {}
	}
	os.chdir(work)!
	// Only an AddressSanitizer runtime that starts, with its leak check where it has one, can
	// test V.
	os.write_file('control.c', 'int main(void) { return 0; }\n')!
	control_build := os.exec([gcc, '-fsanitize=address', '-o', 'control', 'control.c'])
	if control_build.exit_code != 0
		|| os.exec(['/usr/bin/env', leak_check.all_before(' '), './control']).exit_code != 0 {
		eprintln('> skipping: AddressSanitizer does not work on this host')
		return
	}
	os.write_file('probe.v', probe_source)!
	// Wrong uses of memory stop the probe. Its leaks are listed when it ends, and do not change
	// its exit code here, because other parts of `os.exec` leak without a collector. Every leak
	// is listed with the functions that allocated it.
	// The report is long, so a shell counts the lines that matter, and the test reads the counts
	// and the start of the report.
	os.write_file('run.sh', leak_check + ' ./probe $1 > report.txt 2>&1
echo "exit=$? done=$(grep -c "probe done" report.txt) leaks=$(grep -c "fd_slurp_string" report.txt)"
head -c 3000 report.txt
')!
	// Without a collector: once with the frees as written, and once with those that autofree
	// adds, where the probe also leaves the texts to its own autofree.
	for mode in [['-gc', 'none'], ['-autofree', '-gc', 'none']] {
		mut build_args := [@VEXE]
		build_args << mode
		build_args << ['-cc', gcc, '-cflags', '-fsanitize=address -g', '-o', 'probe', 'probe.v']
		build := os.exec(build_args)
		assert build.exit_code == 0, '${mode}: ${build.output}'
		mut runs := ['']
		if '-autofree' in mode {
			runs << 'auto'
		}
		for run in runs {
			result := os.exec(['/bin/sh', 'run.sh', run])
			assert result.exit_code == 0, '${mode} ${run}: ${result.output}'
			assert result.output.starts_with('exit=0 done=1 leaks=0\n'), '${mode} ${run}: ${result.output}'
		}
	}
}
