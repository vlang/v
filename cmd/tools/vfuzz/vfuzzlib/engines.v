// Engine orchestration: the external mutators vfuzz drives. No mutation code
// lives here; radamsa is the only engine whose loop vfuzz has to run itself,
// because it is a mutator rather than a fuzzing process.
module vfuzzlib

import os
import strings
import time

// Engine is one supported external fuzz engine.
pub enum Engine {
	afl
	honggfuzz
	radamsa
}

// parse_engine turns the `--engine` value into an Engine.
pub fn parse_engine(name string) !Engine {
	return match name {
		'afl' { Engine.afl }
		'honggfuzz' { Engine.honggfuzz }
		'radamsa' { Engine.radamsa }
		else { error('unknown engine `${name}` (use afl, honggfuzz or radamsa)') }
	}
}

// engine_executable is the program name looked up on PATH for an engine.
fn engine_executable(engine Engine) string {
	return match engine {
		.afl { 'afl-fuzz' }
		.honggfuzz { 'honggfuzz' }
		.radamsa { 'radamsa' }
	}
}

// find_engine returns the absolute path of an engine, or none when it is not
// installed.
fn find_engine(engine Engine) ?string {
	path := os.find_abs_path_of_executable(engine_executable(engine)) or { return none }
	return path
}

// install_hint says where to get an engine.
fn install_hint(engine Engine) string {
	return match engine {
		.afl { 'afl++ (https://github.com/AFLplusplus/AFLplusplus)' }
		.honggfuzz { 'honggfuzz (https://github.com/google/honggfuzz)' }
		.radamsa { 'radamsa (https://gitlab.com/akihe/radamsa)' }
	}
}

// missing_engine_message is the one message printed when an engine is not on
// PATH. On Windows it points at WSL instead of leaving the user with a Unix
// tool that will not run natively.
pub fn missing_engine_message(engine Engine) string {
	mut sb := strings.new_builder(256)
	sb.writeln('vfuzz: engine `${engine_executable(engine)}` was not found on PATH.')
	sb.writeln('  install ${install_hint(engine)}')
	sb.writeln('  docs: ${vfuzz_docs}')
	$if windows {
		sb.writeln('  on Windows, run vfuzz inside WSL: afl++, honggfuzz and radamsa are Unix tools.')
	}
	return sb.str().trim_right('\n')
}

// engine_command is the argv of an engine run. The harness receives the input
// file path in the placeholder the engine substitutes: `@@` for afl,
// `___FILE___` for honggfuzz. radamsa is a mutator, not a fuzzing process, and
// is driven by run_radamsa instead.
pub fn engine_command(engine Engine, harness_exe string, corpus string, out string) []string {
	return match engine {
		.afl {
			['afl-fuzz', '-i', corpus, '-o', out, '--', harness_exe, '@@']
		}
		.honggfuzz {
			['honggfuzz', '-i', corpus, '-W', out, '--', harness_exe, '___FILE___']
		}
		.radamsa {
			['radamsa']
		}
	}
}

// run_radamsa is the small loop for radamsa: mutate a corpus file, run the
// harness on the mutation with a timeout, and keep the inputs that exit
// non-zero. iterations <= 0 means until interrupted.
fn run_radamsa(radamsa_exe string, harness string, harness_exe string, corpus string, out string,
	timeout_s int, iterations int) int {
	seeds := corpus_files(corpus) or { return fail('cannot list `${corpus}`: ${err.msg()}') }
	if seeds.len == 0 {
		return fail('the corpus folder `${corpus}` is empty; add at least one seed file')
	}
	work_dir := os.join_path(out, 'radamsa')
	crash_dir := os.join_path(work_dir, 'crashes')
	os.mkdir_all(crash_dir) or { return fail('cannot create `${crash_dir}`: ${err.msg()}') }
	current_input := os.join_path(work_dir, 'current_input')
	mut runs := 0
	mut executed := 0
	mut crashes := 0
	for iterations <= 0 || runs < iterations {
		seed := seeds[runs % seeds.len]
		mutated := os.exec([radamsa_exe, seed])
		runs++
		if mutated.exit_code != 0 {
			eprintln('vfuzz: radamsa failed on `${seed}` (exit ${mutated.exit_code}), skipping')
			continue
		}
		input := mutated.output.bytes()
		os.write_bytes(current_input, input) or {
			return fail('cannot write `${current_input}`: ${err.msg()}')
		}
		executed++
		res := run_with_timeout([harness_exe, current_input], timeout_s)
		if res.timed_out {
			println('vfuzz: timeout on a mutation of `${seed}` (not saved)')
			continue
		}
		if res.code != 0 {
			crashes++
			crash_path := os.join_path(crash_dir,
				'crash_${time.now().unix()}_${os.getpid()}_${crashes}')
			os.write_bytes(crash_path, input) or {
				return fail('cannot write `${crash_path}`: ${err.msg()}')
			}
			println('vfuzz: crash saved to `${crash_path}` (exit ${res.code})')
			println('vfuzz: repro with: vfuzz repro ${harness} ${crash_path}')
		}
	}
	println('vfuzz: ${runs} mutations, ${executed} inputs executed, ${crashes} crashes saved in `${crash_dir}`')
	return 0
}
