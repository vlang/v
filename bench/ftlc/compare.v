// Compare C compilation and linking, excluding the V frontend and program execution.
module main

import crypto.sha256
import math.stats
import os
import time
import v.cmdexec
import v.util.machosign

const pairs = 10

fn checked(program string, args []string) !string {
	result := cmdexec.run_with_timeout(program, args, 120_000)
	if result.exit_code != 0 {
		return error('${program} ${args.join(' ')} exited with ${result.exit_code}\n${result.output}')
	}
	return result.output
}

// Match the V driver's macOS signing path. Standalone tcc invokes Apple's
// codesign, which can take longer than compiling these programs.
fn compile_tcc(tcc string, args []string, exe string) ! {
	shim := machosign.codesign_shim_dir()
	if shim.dir == '' {
		return error('could not set up in-process signing')
	}
	defer {
		machosign.remove_codesign_shim_dir(shim)
	}
	checked(tcc, args)!
	machosign.sign_adhoc(exe)!
}

fn compare(dir string, input string, opt string) ! {
	src := os.join_path(dir, 'input.c')
	exe := os.join_path(dir, 'program')
	needs_streams := input != 'examples/hello_world.v'
	mut flags := ['-nocache', '-gc', 'none']
	if needs_streams {
		flags << ['-d', 'no_segfault_handler', '-d', 'no_backtrace']
	}
	checked(@VEXE, [...flags, '-o', src, input])!
	println('${input}  C sha256=${sha256.sum256(os.read_bytes(src)!).hex()}')
	common := ['-std=gnu11', '-w', '-o', exe, src, '-lm', '-lpthread']
	tcc := os.join_path(@VEXEROOT, 'thirdparty', 'tcc')
	compilers := [os.join_path(tcc, 'tcc.exe'), 'ftlc']
	mut ftlc_args := [opt, ...common]
	if needs_streams {
		ftlc_args << 'bench/ftlc/streams.c'
	}
	args := [['-B${tcc}/lib', ...common], ftlc_args]
	mut expected := ''
	mut times := [][]f64{len: 2}
	for round in 0 .. pairs + 1 {
		for turn in 0 .. 2 {
			i := (turn + round) % 2
			if os.exists(exe) {
				os.rm(exe)!
			}
			sw := time.new_stopwatch()
			if i == 0 {
				compile_tcc(compilers[i], args[i], exe)!
			} else {
				checked(compilers[i], args[i])!
			}
			elapsed := sw.elapsed().seconds() * 1000
			output := checked(exe, [])!
			if round == 0 && turn == 0 {
				expected = output
			}
			if output == '' || output != expected {
				return error('${compilers[i]} output mismatch: expected ${expected}, got ${output}')
			}
			if round > 0 {
				times[i] << elapsed
			}
		}
	}
	println('TCC ms ${times[0]}')
	println('FTLC ${opt} ms ${times[1]}')
	base := stats.median(times[0].sorted())
	candidate := stats.median(times[1].sorted())
	println('Median TCC ${base:.2f} ms, FTLC ${opt} ${candidate:.2f} ms, FTLC speedup ${base / candidate:.2f}x')
}

fn main() {
	run() or {
		eprintln(err)
		exit(1)
	}
}

fn run() ! {
	$if !macos || !arm64 {
		return error('this experiment targets macOS on Apple silicon')
	}
	os.chdir(@VEXEROOT)!
	println(checked('ftlc', ['--version'])!.trim_space())
	println(checked('thirdparty/tcc/tcc.exe', ['-v'])!.trim_space())
	os.setenv('FTLC_NOCACHE', '1', true)
	os.setenv('VFLAGS', '', true)
	os.setenv('VJOBS', '1', true)
	os.setenv('SOURCE_DATE_EPOCH', '0', true)
	dir := os.join_path(os.vtmp_dir(), 'bench_ftlc_${os.getpid()}')
	os.mkdir(dir, mode: 0o700)!
	defer {
		os.rmdir_all(dir) or {}
	}
	opt := os.args[1] or { '-O0' }
	if opt !in ['-O0', '-O3'] {
		return error('expected -O0 or -O3')
	}
	for input in ['examples/hello_world.v', 'examples/sudoku.v', 'bench/native/workloads/fib.v'] {
		compare(dir, input, opt)!
	}
}
