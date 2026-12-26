// soak_gc_matrix.v - S0 soak matrix driver (tracker vlang/v#32525).
//
// Compiles bench/soak_gc.v once per mode and runs the cross-product:
//   v run bench/soak_gc_matrix.v
//   v run bench/soak_gc_matrix.v --asan   // opt-in ASan arm, BLOCKED where unsupported
//   v run bench/soak_gc_matrix.v --asan --asan-cc clang
//
// Matrix (S0 scope; tree 12..20 is the expensive end, run when quiet):
//   modes: vgc | vgc+gt (-d vgc_greentea) | vgc+par (-d vgc_parallel_mark)
//   scenarios: tree depth 12..20 | mutate depth 13+16 | threads depth 12 | fork depth 12
// Each cell prints PASS / FAIL / BLOCKED. Env/toolchain limits (fork on
// Windows, ASan without a sanitizer runtime) are BLOCKED, never FAIL.
module main

import os

struct SoakMode {
	name string
	defs []string
	bin  string
mut:
	built bool
}

struct SoakCase {
	mode     string
	scenario string
	depth    int
	rounds   int
	threads  int
	seed     u64
}

// AsanProbe is what one C compiler answered to "can you build with
// AddressSanitizer?". ok is false with a reason when it cannot.
struct AsanProbe {
	cc     string
	ok     bool
	reason string
}

// asan_probe_c only has to compile and link against the ASan runtime; it is
// never run.
const asan_probe_c = '#include <stdlib.h>\nint main(void) { char *p = malloc(8); free(p); return 0; }\n'

// arg_val returns the value of `name` (`--name value` or `--name=value`), or fallback.
fn arg_val(name string, fallback string) string {
	args := os.args
	for i, a in args {
		if a == name && i + 1 < args.len {
			return args[i + 1]
		}
		if a.starts_with(name + '=') {
			return a[name.len + 1..]
		}
	}
	return fallback
}

// asan_cc_candidates lists the C compilers worth probing for ASan support.
// V's default Windows compiler is bundled tcc, which has no ASan runtime, so
// it is never a candidate there.
fn asan_cc_candidates() []string {
	$if windows {
		return ['cl', 'clang-cl', 'clang', 'gcc']
	} $else {
		return ['cc', 'gcc', 'clang']
	}
}

// is_msvc_style reports whether `cc` is driven like MSVC (cl.exe or clang-cl),
// which spells the sanitizer flag `/fsanitize=address`.
fn is_msvc_style(cc string) bool {
	name := os.file_name(cc).to_lower_ascii()
	return name in ['cl', 'cl.exe', 'clang-cl', 'clang-cl.exe', 'msvc']
}

// asan_build_flags are the V flags that compile AND link the soak target with
// AddressSanitizer: -cflags reaches every C compilation, -ldflags the link.
fn asan_build_flags(cc string) []string {
	if is_msvc_style(cc) {
		return ['-cc', cc, '-cflags', '/fsanitize=address', '-ldflags', '/fsanitize=address']
	}
	return ['-cc', cc, '-cflags', '-fsanitize=address -fno-omit-frame-pointer', '-ldflags',
		'-fsanitize=address']
}

// cc_path resolves a compiler name through PATH, or accepts an explicit path.
fn cc_path(cc string) ?string {
	if os.is_abs_path(cc) || cc.contains('/') || cc.contains('\\') {
		if os.is_file(cc) {
			return cc
		}
		return none
	}
	return os.find_abs_path_of_executable(cc) or { return none }
}

// probe_asan checks for real that `cc` can compile and link
// -fsanitize=address, instead of assuming every GCC/Clang can. A compiler may
// exist without the ASan runtime libraries, and that has to be reported as
// BLOCKED up front, not discovered later as a mysterious build failure.
fn probe_asan(cc string, work_dir string) AsanProbe {
	path := cc_path(cc) or {
		return AsanProbe{
			cc:     cc
			ok:     false
			reason: 'C compiler `${cc}` not found'
		}
	}
	src := os.join_path(work_dir, 'asan_probe.c')
	mut exe := os.join_path(work_dir, 'asan_probe')
	$if windows {
		exe += '.exe'
	}
	os.write_file(src, asan_probe_c) or {
		return AsanProbe{
			cc:     path
			ok:     false
			reason: 'cannot write the ASan probe source: ${err}'
		}
	}
	sanitize_flag := if is_msvc_style(cc) { '/fsanitize=address' } else { '-fsanitize=address' }
	mut cmd := [path]
	if is_msvc_style(cc) {
		obj := os.join_path(work_dir, 'asan_probe.obj')
		cmd << ['/nologo', sanitize_flag, src, '/Fe:${exe}', '/Fo:${obj}']
	} else {
		cmd << [sanitize_flag, '-fno-omit-frame-pointer', src, '-o', exe]
	}
	r := os.exec(cmd)
	if r.exit_code == 0 {
		return AsanProbe{
			cc: path
			ok: true
		}
	}
	mut detail := ''
	for line in r.output.split_into_lines() {
		if line.trim_space() != '' {
			detail = line.trim_space()
			break
		}
	}
	if detail == '' {
		detail = 'exit code ${r.exit_code}'
	}
	return AsanProbe{
		cc:     path
		ok:     false
		reason: '`${path}` cannot link ${sanitize_flag}: ${detail}'
	}
}

// find_asan_compiler probes `override` when given, else the platform
// candidates, and returns the first compiler that really supports ASan.
fn find_asan_compiler(override string, work_dir string) AsanProbe {
	if override != '' {
		return probe_asan(override, work_dir)
	}
	mut reasons := []string{}
	for cc in asan_cc_candidates() {
		probe := probe_asan(cc, work_dir)
		if probe.ok {
			return probe
		}
		reasons << probe.reason
	}
	return AsanProbe{
		ok:     false
		reason: reasons.join('; ')
	}
}

// classify_asan_case maps one ASan soak run to the matrix result. A
// sanitizer report is FAIL even when the process still exits 0, and a
// platform skip (fork on Windows) is BLOCKED only when the run stayed clean.
fn classify_asan_case(exit_code int, output string, last_line string) string {
	if output.contains('AddressSanitizer') || output.contains('LeakSanitizer')
		|| output.contains('Sanitizer CHECK failed') {
		return 'FAIL'
	}
	if exit_code == 0 && last_line.starts_with('PASS') {
		return 'PASS'
	}
	if exit_code == 0 && last_line.starts_with('BLOCKED') {
		return 'BLOCKED'
	}
	return 'FAIL'
}

fn run_one(bin string, c SoakCase) string {
	args := [bin, '--scenario', c.scenario, '--depth', c.depth.str(), '--rounds', c.rounds.str(),
		'--threads', c.threads.str(), '--seed', c.seed.str()]
	r := os.exec(args)
	out := r.output.trim_space()
	// The harness prints SCENARIO first, then PASS. Keep the last line.
	mut last := ''
	for line in out.split_into_lines() {
		if line.trim_space() != '' {
			last = line.trim_space()
		}
	}
	mut result := 'FAIL'
	if c.mode == 'asan' {
		result = classify_asan_case(r.exit_code, out, last)
	} else if r.exit_code == 0 && last.starts_with('PASS') {
		result = 'PASS'
	} else if r.exit_code == 0 && last.starts_with('BLOCKED') {
		result = 'BLOCKED'
	}
	if result == 'FAIL' {
		eprintln('--- FAIL detail [${c.mode} ${c.scenario} depth=${c.depth}] exit=${r.exit_code}')
		eprintln(out)
	}
	return result
}

fn main() {
	v_exe := os.getenv_opt('VEXE') or { @VEXE }
	src := os.join_path(@VMODROOT, 'bench', 'soak_gc.v')
	tmp := os.temp_dir()
	want_asan := '--asan' in os.args
	asan_cc := arg_val('--asan-cc', '')

	mut modes := [
		SoakMode{
			name: 'vgc'
			defs: []string{}
			bin:  os.join_path(tmp, 'soak_matrix_vgc')
		},
		SoakMode{
			name: 'vgc+gt'
			defs: ['-d', 'vgc_greentea']
			bin:  os.join_path(tmp, 'soak_matrix_gt')
		},
		SoakMode{
			name: 'vgc+par'
			defs: ['-d', 'vgc_parallel_mark']
			bin:  os.join_path(tmp, 'soak_matrix_par')
		},
	]

	// The ASan arm needs a C compiler that really supports the sanitizer
	// runtime. Probe before adding the mode so an unsupported host reports
	// BLOCKED (attempted, unsupported) rather than a fake result.
	mut asan_probe := AsanProbe{}
	if want_asan {
		probe_dir := os.join_path(tmp, 'soak_matrix_asan_${os.getpid()}')
		os.mkdir_all(probe_dir) or {}
		asan_probe = find_asan_compiler(asan_cc, probe_dir)
		os.rmdir_all(probe_dir) or {}
		if asan_probe.ok {
			modes << SoakMode{
				name: 'asan'
				defs: asan_build_flags(asan_probe.cc)
				bin:  os.join_path(tmp, 'soak_matrix_asan')
			}
		}
	}

	// Compile each mode once.
	mut build_fail_n := 0
	mut unbuilt := []string{}
	for i in 0 .. modes.len {
		mut cmd := [v_exe, '-gc', 'vgc']
		for d in modes[i].defs {
			cmd << d
		}
		cmd << '-prod'
		cmd << '-o'
		cmd << modes[i].bin
		cmd << src
		print('compiling ${modes[i].name}...')
		flush_stdout()
		r := os.exec(cmd)
		if r.exit_code != 0 {
			eprintln(' FAILED')
			eprintln(r.output)
			modes[i].built = false
			build_fail_n++
			unbuilt << modes[i].name
			continue
		}
		modes[i].built = true
		println(' ok')
	}

	mut cases := []SoakCase{}
	for m in modes {
		if !m.built {
			continue
		}
		for depth in 12 .. 21 {
			cases << SoakCase{
				mode:     m.name
				scenario: 'tree'
				depth:    depth
				rounds:   2
				threads:  4
				seed:     42
			}
		}
		for mdepth in [13, 16] {
			cases << SoakCase{
				mode:     m.name
				scenario: 'mutate'
				depth:    mdepth
				rounds:   3
				threads:  4
				seed:     42
			}
		}
		cases << SoakCase{
			mode:     m.name
			scenario: 'threads'
			depth:    12
			rounds:   1
			threads:  4
			seed:     42
		}
		cases << SoakCase{
			mode:     m.name
			scenario: 'fork'
			depth:    12
			rounds:   1
			threads:  0
			seed:     42
		}
	}

	println('')
	println('mode\tscenario\tdepth\trounds\tthreads\tseed\tresult')
	mut pass_n := 0
	mut fail_n := 0
	mut blocked_n := 0
	for c in cases {
		mut bin := ''
		for m in modes {
			if m.name == c.mode {
				bin = m.bin
			}
		}
		res := run_one(bin, c)
		if res == 'PASS' {
			pass_n++
		} else if res == 'BLOCKED' {
			blocked_n++
		} else {
			fail_n++
		}
		println('${c.mode}\t${c.scenario}\t${c.depth}\t${c.rounds}\t${c.threads}\t${c.seed}\t${res}')
	}
	// Every mode that failed to build is a row of its own, so no failure is
	// silent when every build fails and no cases run at all.
	for name in unbuilt {
		println('${name}\t-\t-\t-\t-\t-\tBUILD_FAIL')
	}

	if want_asan {
		if !asan_probe.ok {
			// Nothing was attempted because the toolchain cannot support it:
			// BLOCKED, with the compiler's own error as the reason.
			println('asan\t-\t-\t-\t-\t-\tBLOCKED\t${asan_probe.reason}')
		}
	} else {
		println('(asan arm not requested; pass --asan to run it)')
	}

	println('')
	if unbuilt.len > 0 {
		println('unbuilt modes: ' + unbuilt.join(', '))
	}
	println('soak matrix: ${pass_n} PASS, ${fail_n} FAIL, ${blocked_n} BLOCKED, ${build_fail_n} BUILD_FAIL over ${cases.len} cases')
	if fail_n > 0 || build_fail_n > 0 {
		exit(1)
	}
}
