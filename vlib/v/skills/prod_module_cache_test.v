module main

import os
import v.cmdexec
import v.pref

fn test_production_array_access_does_not_use_native_module_objects() ! {
	$if linux || macos {
		cc := os.find_abs_path_of_executable('cc') or { return }
		root := os.join_path(os.vtmp_dir(), 'prod_cache_lto_${os.getpid()}')
		os.mkdir_all(root)!
		defer { os.rmdir_all(root) or {} }
		source := os.join_path(root, 'hello.v')
		executable := os.join_path(root, 'hello')
		cache := os.join_path(root, 'cache')
		os.write_file(source, 'import os
fn main() {
	mut a := []f32{len: 8}
	b := []f32{len: 8, init: f32(index)}
	for _ in 0 .. 2 {
		for i in 0 .. a.len {
			a[i] = a[i] * f32(0.5) + b[i]
		}
	}
	println(os.args.len)
	println(a[7])
}
')!
		mut args := ['-showcc', '-prod', '-cc', cc, '-gc', 'none']
		if os.getenv('GITHUB_JOB') in ['sanitize-address-clang-without-gc', 'sanitize-memory-clang'] {
			// Keep the production link and its LTO while reducing C optimizer work.
			args << ['-cflags', '-O0']
			$if glibc ? {
				args << ['-d', 'glibc']
			}
		}
		uncached_executable := os.join_path(root, 'hello_uncached')
		uncached_build := spawn cmdexec.run_in_merged_with_env(@VEXE, [...args, '-nocache', '-o',
			uncached_executable, source], '', {
			'VFLAGS':  ''
			'V3CACHE': os.join_path(root, 'uncached')
		})
		build := cmdexec.run_in_merged_with_env(@VEXE, [...args, '-o', executable, source], '', {
			'VFLAGS':  ''
			'V3CACHE': cache
		})
		uncached := uncached_build.wait()
		assert build.exit_code == 0, build.output
		assert build.output.contains('-flto'), build.output
		objects := os.walk_ext(cache, '.o')
		// Imported V bodies must stay in the program translation unit so that
		// the C optimizer can inline array access even with default cache flags.
		assert objects.len == 0, objects.str()
		result := os.exec([executable])
		assert result.exit_code == 0, result.output
		assert result.output.trim_space() == '1\n10.5'
		// Explicitly disabling the cache must preserve the same result.
		assert uncached.exit_code == 0, uncached.output
		uncached_result := os.exec([uncached_executable])
		assert uncached_result.exit_code == 0, uncached_result.output
		assert uncached_result.output == result.output
	}
}

// v-workflow's FLAGS.md says that `-showcc` prints the C command and the post-link steps.
//
// The output is built in a directory whose name has a space: the step line shows its paths the
// way cmdexec.display writes an argument, quoted when a shell would need it, and that is what
// the line is matched by.
fn test_showcc_skill_claim_prints_the_c_command_and_then_the_move_into_place() {
	root := os.join_path(os.vtmp_dir(), 'skill showcc ${os.getpid()}')
	os.mkdir_all(root)!
	defer {
		os.rmdir_all(root) or {}
	}
	source := os.join_path(root, 'main.v')
	os.write_file(source, 'fn main() { println("linked") }')!
	mut executable := os.join_path(root, 'program')
	$if windows {
		executable += '.exe'
	}
	shown_executable := cmdexec.display('mv', [executable]).all_after('mv ')
	assert shown_executable != executable, 'the path has nothing to quote: ${executable}'
	result := os.exec([@VEXE, '-showcc', '-gc', 'none', '-nocache', '-o', executable, source])
	assert result.exit_code == 0, result.output
	shown := result.output.split_into_lines().filter(it.starts_with('  > '))
	assert shown.len >= 2, result.output
	assert !shown[0].starts_with('  > mv '), 'the first line shown is not the C command: ${shown[0]}'
	moves := shown.filter(it.starts_with('  > mv ') && it.ends_with(' ' + shown_executable))
	assert moves.len == 1, result.output
	assert shown.index(moves[0]) > 0
	assert os.exec([executable]).output.trim_space() == 'linked'
}

struct WindowsCTargetCase {
	name         string
	triple       string = 'i686-w64-mingw32'
	arch         string
	args         []string
	cflags       string
	expect_probe bool
}

// The FLAGS.md target guidance is checked without requiring a Windows SDK.
fn test_windows_c_compiler_target_inference_and_explicit_overrides() {
	root := os.join_path(os.vtmp_dir(), 'skill mingw target ${os.getpid()}')
	os.mkdir_all(root)!
	defer {
		os.rmdir_all(root) or {}
	}
	response_file := os.join_path(root, 'target.rsp')
	os.write_file(response_file, '-m64\n')!
	host_arch := pref.host_arch()
	cases := [
		WindowsCTargetCase{
			name:         'i686'
			arch:         'x86'
			expect_probe: true
		},
		WindowsCTargetCase{
			name:         'x86_64'
			triple:       'x86_64-w64-mingw32'
			arch:         'amd64'
			expect_probe: true
		},
		WindowsCTargetCase{
			name:         'aarch64'
			triple:       'aarch64-w64-windows-gnu'
			arch:         'arm64'
			expect_probe: true
		},
		WindowsCTargetCase{
			name: 'explicit_arch'
			arch: 'amd64'
			args: ['-arch', 'amd64']
		},
		WindowsCTargetCase{
			name: 'cflags'
			arch: host_arch
			args: ['-cflags', '-m64']
		},
		WindowsCTargetCase{
			name:   'environment'
			arch:   host_arch
			cflags: '--target=x86_64-w64-mingw32'
		},
		WindowsCTargetCase{
			name: 'response_file'
			arch: host_arch
			args: ['-cflags', os.quoted_path('@' + response_file)]
		},
		WindowsCTargetCase{
			name:         'unknown_target'
			triple:       'unknown-w64-mingw32'
			arch:         host_arch
			expect_probe: true
		},
		WindowsCTargetCase{
			name: 'portable'
			args: ['-cross']
		},
	]
	// Reuse each worker's probe executable, keeping its target and marker private.
	for offset := 0; offset < cases.len; offset += 3 {
		stop := if offset + 3 < cases.len { offset + 3 } else { cases.len }
		batch := cases[offset..stop]
		// Finish writing every stub before spawning. On Linux a child can inherit
		// another stub's writable descriptor and prevent its execution (ETXTBSY).
		mut compilers := []string{cap: batch.len}
		for i, tc in batch {
			dir := os.join_path(root, i.str())
			os.mkdir_all(dir)!
			marker := os.join_path(dir, 'probe.txt')
			os.rm(marker) or {}
			compilers << write_windows_c_target_stub(dir, marker, tc.triple)
		}
		mut workers := []thread os.Result{}
		for i, tc in batch {
			compiler := compilers[i]
			source := os.join_path(root, '${tc.name}.v')
			output := os.join_path(root, '${tc.name}.c')
			os.write_file(source, windows_c_target_source(tc.arch))!
			// Only the i686 implementation and portable output cases need C generation.
			mut args := ['-os', 'windows', '-cc', compiler, '-gc', 'none', ...tc.args]
			if tc.name in ['i686', 'portable'] {
				args << ['-o', output]
			} else {
				args << '-check'
			}
			args << source
			workers << spawn cmdexec.run_in_merged_with_env(@VEXE, args, '', {
				'VFLAGS':  ''
				'CFLAGS':  tc.cflags
				'LDFLAGS': ''
			})
		}
		for i, result in workers.wait() {
			tc := batch[i]
			marker := os.join_path(root, i.str(), 'probe.txt')
			assert result.exit_code == 0, '${tc.name}: ${result.output}'
			assert os.exists(marker) == tc.expect_probe, tc.name
			if tc.name == 'i686' {
				output := os.join_path(root, '${tc.name}.c')
				code := os.read_file(output)!
				start := code.index('inline multi_return_u64_u64 bits__div_64(') or {
					panic('missing generated div_64 function')
				}
				tail := code[start..]
				end := tail.index('\n}\n') or { panic('missing end of div_64 function') }
				function := tail[..end + 3]
				assert function.contains('bits__div_64_default('), function
				assert !function.contains('__asm__'), function
			}
		}
	}
}

fn windows_c_target_source(arch string) string {
	mut source := 'import math.bits\n\nfn main() {\n'
	if arch != '' {
		source += '\t\$if !${arch} { \$compile_error("wrong target architecture") }\n'
	}
	return source + '\tq, r := bits.div_64(1, 0, 2)\n\tprintln(q)\n\tprintln(r)\n}\n'
}

fn write_windows_c_target_stub(root string, marker string, triple string) string {
	$if windows {
		path := os.join_path(root, 'gcc.exe')
		os.write_file(os.join_path(root, 'target.txt'), triple) or { panic(err) }
		if !os.is_file(path) {
			source := os.join_path(root, 'mingw_probe_stub.v')
			os.write_file(source, 'import os

fn main() {
	if os.args.len != 2 || os.args[1] != "-dumpmachine" {
		exit(1)
	}
	root := os.dir(os.executable())
	os.write_file(os.join_path(root, "probe.txt"), "probe") or { exit(1) }
	triple := os.read_file(os.join_path(root, "target.txt")) or { exit(1) }
	println(triple)
}
') or { panic(err) }
			result := cmdexec.run_in_merged_with_env(@VEXE, ['-gc', 'none', '-o', path, source],
				'', {
					'VFLAGS':  ''
					'CFLAGS':  ''
					'LDFLAGS': ''
				})
			assert result.exit_code == 0, result.output
		}
		return path
	} $else {
		path := os.join_path(root, 'gcc')
		os.write_file(path, '#!/bin/sh\nif [ "\$1" = "-dumpmachine" ]; then\n echo probe > ${os.quoted_path(marker)}\n echo ${triple}\n exit 0\nfi\nexit 1\n') or {
			panic(err)
		}
		os.chmod(path, 0o700) or { panic(err) }
		return path
	}
}

fn test_windows_x86_default_build_with_mingw_when_available() {
	mut compiler := ''
	for name in ['i686-w64-mingw32-gcc', 'gcc'] {
		path := os.find_abs_path_of_executable(name) or { continue }
		probe := cmdexec.run_with_timeout(path, ['-dumpmachine'], 5000)
		triple := probe.output.trim_space()
		if probe.exit_code == 0 && triple.all_before('-') in ['i386', 'i486', 'i586', 'i686']
			&& (triple.ends_with('-mingw32') || triple.ends_with('-windows-gnu')) {
			compiler = path
			break
		}
	}
	if compiler == '' {
		eprintln('Skipping Windows x86 executable check: i686 MinGW GCC is not installed')
		return
	}
	root := os.join_path(os.vtmp_dir(), 'skill mingw executable ${os.getpid()}')
	os.mkdir_all(root)!
	defer {
		os.rmdir_all(root) or {}
	}
	source := os.join_path(root, 'divide.v')
	output := os.join_path(root, 'divide.exe')
	os.write_file(source, windows_c_target_source('x86'))!
	// Exercise the user's default build twice, including GC and cache selection.
	for _ in 0 .. 2 {
		result := cmdexec.run_in_merged_with_env(@VEXE, ['-os', 'windows', '-cc', compiler, '-o',
			output, source], '', {
			'VFLAGS':  ''
			'CFLAGS':  ''
			'LDFLAGS': ''
			'V3CACHE': os.join_path(root, 'cache')
		})
		assert result.exit_code == 0, result.output
		exe := os.read_bytes(output)!
		assert exe.len > 0x40 && exe[0] == 0x4d && exe[1] == 0x5a
		pe := int(u32(exe[0x3c]) | (u32(exe[0x3d]) << 8) | (u32(exe[0x3e]) << 16) | (u32(exe[0x3f]) << 24))
		assert pe + 6 <= exe.len
		assert exe[pe..pe + 4] == [u8(0x50), 0x45, 0, 0]
		assert u16(exe[pe + 4]) | (u16(exe[pe + 5]) << 8) == 0x14c
	}
}

// The v-veb skill documents preserving include paths and adding .html only
// when the included filename has no extension.
fn test_veb_skill_template_include_paths() {
	root := os.join_path(os.temp_dir(), 'v_skill_template_include_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	os.mkdir_all(os.join_path(root, 'partials.txt'))!
	os.mkdir_all(os.join_path(root, 'partials.html'))!
	os.write_file(os.join_path(root, 'v.mod'), "Module { name: 'skill_template_include' }\n")!
	os.write_file(os.join_path(root, 'main.v'), "fn main() { print(\$tmpl('page.txt')) }\n")!
	os.write_file(os.join_path(root, 'page.txt'), '@include "partials.txt/header.txt"\n@include "partials.html/footer"\n' +
		r"${'abc'.contains_u8(`{`)}" + '\n')!
	os.write_file(os.join_path(root, 'partials.txt', 'header.txt'), 'header\n')!
	os.write_file(os.join_path(root, 'partials.html', 'footer.html'), 'footer\n')!
	result := os.exec([@VEXE, '-nocache', '-gc', 'none', 'run', os.join_path(root, 'main.v')])
	assert result.exit_code == 0, result.output
	assert result.output == 'header\nfooter\nfalse\n'
}
