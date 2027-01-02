import os
import time

// os.exec and the slurp methods of os.Process collect the output of a child in pieces of 64 KB.
// These tests check that an output of each size around a piece boundary, and around the older
// 1000 and 4096 byte boundaries, arrives whole and in order. The same check for the deprecated
// os.execute is in execute_legacy_test.v.
const work = os.join_path(os.vtmp_dir(), 'process_output_sizes_${os.getpid()}')
const child = os.join_path(work, 'child' + $if windows { '.exe' } $else { '' })
const child_arg = '--vtest-process-output-sizes'
const sizes = [0, 1, 999, 1000, 1001, 4095, 4096, 4097, 65535, 65536, 65537, 131072, 131073, 1500000]
// Where a child pauses in its output: early in a piece of 64 KB, and one byte before its end.
const pauses = [1000, 65535]

// sized_text returns `size` bytes in which every 8 bytes hold their own position, as 7 digits and
// a semicolon, so that a lost, doubled or misplaced piece changes the text. It allocates once.
fn sized_text(size int) []u8 {
	mut text := []u8{len: size}
	for i in 0 .. size {
		at := i % 8
		if at == 7 {
			text[i] = `;`
			continue
		}
		mut rest := i - at
		for _ in at .. 6 {
			rest /= 10
		}
		text[i] = u8(`0`) + u8(rest % 10)
	}
	return text
}

fn expected(size int) string {
	return sized_text(size).bytestr()
}

// run_as_child writes `os.args[3]` bytes to the stream that `os.args[2]` names, and exits with
// the code in `os.args[4]`, or with 0 when there is none. For a stream named `split` and a number,
// it writes that many bytes to stdout, waits, and then writes the rest.
fn run_as_child() {
	mut out := if os.args[2] == 'err' { os.stderr() } else { os.stdout() }
	text := sized_text(os.args[3].int())
	if os.args[2].starts_with('split') {
		split_at := os.args[2].all_after('split').int()
		out.write(text[..split_at]) or { exit(3) }
		out.flush()
		time.sleep(300 * time.millisecond)
		out.write(text[split_at..]) or { exit(3) }
	} else {
		out.write(text) or { exit(3) }
	}
	out.flush()
	exit(if os.args.len > 4 { os.args[4].int() } else { 0 })
}

fn testsuite_begin() {
	if os.args.len >= 4 && os.args[1] == child_arg {
		run_as_child()
	}
	os.rmdir_all(work) or {}
	os.mkdir_all(work)!
	// The child is this test program, started with `child_arg`.
	os.cp(os.executable(), child)!
}

fn testsuite_end() {
	os.rmdir_all(work) or {}
}

fn test_the_expected_text_holds_its_own_positions() {
	assert expected(0) == ''
	assert expected(3) == '000'
	assert expected(17) == '0000000;0000008;0'
	assert expected(1500000).len == 1500000
	assert expected(1500000).ends_with(';1499992;')
}

fn test_exec_returns_output_of_every_size_whole() {
	for size in sizes {
		result := os.exec([child, child_arg, 'out', size.str()])
		assert result.exit_code == 0, 'size ${size}'
		assert result.output.len == size, 'size ${size}'
		assert result.output == expected(size), 'size ${size}'
	}
}

fn test_exec_returns_the_output_of_a_child_that_fails() {
	result := os.exec([child, child_arg, 'out', '70000', '7'])
	assert result.exit_code == 7
	assert result.output == expected(70000)
}

fn test_output_that_pauses_inside_a_piece_arrives_whole() {
	// The child writes, waits and writes the rest, so a read after the pause finds far more
	// waiting than the read before it took. On Unix, where the output is read into blocks of
	// 64 KB, that is more than fits in what is left of a block: nearly all of it, or one byte.
	for pause in pauses {
		result := os.exec([child, child_arg, 'split${pause}', '300000'])
		assert result.exit_code == 0, 'pause ${pause}'
		assert result.output == expected(300000), 'pause ${pause}'
		text := slurp('split${pause}', 300000)
		assert text == expected(300000), 'pause ${pause}'
	}
}

fn slurp(stream string, size int) string {
	mut p := os.new_process(child)
	p.set_args([child_arg, stream, size.str()])
	p.set_redirect_stdio()
	p.run()
	text := if stream == 'err' { p.stderr_slurp() } else { p.stdout_slurp() }
	p.wait()
	assert p.code == 0, '${stream} size ${size}'
	p.close()
	return text
}

fn test_stdout_slurp_returns_output_of_every_size_whole() {
	for size in sizes {
		text := slurp('out', size)
		assert text.len == size, 'size ${size}'
		assert text == expected(size), 'size ${size}'
	}
}

fn test_stderr_slurp_returns_output_of_every_size_whole() {
	for size in sizes {
		text := slurp('err', size)
		assert text.len == size, 'size ${size}'
		assert text == expected(size), 'size ${size}'
	}
}

fn test_slurp_of_the_other_stream_is_empty() {
	mut p := os.new_process(child)
	p.set_args([child_arg, 'out', '70000'])
	p.set_redirect_stdio()
	p.run()
	text := p.stdout_slurp()
	other := p.stderr_slurp()
	p.wait()
	p.close()
	assert text == expected(70000)
	assert other == ''
}
