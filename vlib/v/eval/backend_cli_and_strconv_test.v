module eval

import arrays.parallel
import encoding.binary
import os

const eval_cli_dir = os.join_path(os.vtmp_dir(), 'eval_cli_${os.getpid()}')
const eval_cli_compiler = os.join_path(eval_cli_dir, 'compiler' + $if windows { '.exe' } $else { '' })

fn testsuite_begin() {
	// Share one compiler across the CLI and strconv probes. A production launcher
	// could otherwise build all optional backends with -prod on the first eval run.
	os.mkdir_all(eval_cli_dir) or { panic(err) }
	v_dir := os.dir(os.dir(@FILE))
	build := os.exec([@VEXE, '-gc', 'none', '-compile-backend', 'eval,wasm,arm64', '-path',
		'${os.dir(v_dir)}|@vlib|@vmodules', '-o', eval_cli_compiler, os.join_path(v_dir, 'v.v')])
	assert build.exit_code == 0, build.output
}

fn testsuite_end() {
	os.rmdir_all(eval_cli_dir) or {}
}

fn run_eval_strconv_program(code string) !os.Result {
	path := os.join_path(os.vtmp_dir(), 'eval_strconv_${os.getpid()}.v')
	os.write_file(path, code)!
	defer { os.rm(path) or {} }
	return os.exec([eval_cli_compiler, '-b', 'eval', path])
}

fn test_eval_signed_integer_parsing_from_string_loop() ! {
	path := os.join_path(os.vtmp_dir(), 'eval_strconv_loop_${os.getpid()}.v')
	exe := path.all_before_last('.')
	os.write_file(path, 'fn main() {
	for s in ["0", "7", "-7", "+7", "127", "128", "-128", "-129", "32767", "32768",
		"-32768", "-32769", "2147483647", "2147483648", "-2147483648", "-2147483649",
		"3000000000", "9223372036854775807", "9223372036854775808", "-9223372036854775808",
		"-9223372036854775809", "18446744073709551615", "18446744073709551616", "0x7f",
		"0x80", "-0x80", "-0x81", "0x7fffffffffffffff", "0x8000000000000000",
		"-0x8000000000000000", "-0x8000000000000001", "0b1010", "0o17", "017", "1_000",
		"_1", "1__0", "1.5", "12 ", "x", "-", ""] {
		println(s)
		println(s.i8())
		println(s.i16())
		println(s.i32())
		println(s.int())
		println(s.i64())
	}
}
')!
	defer {
		os.rm(path) or {}
		os.rm(exe) or {}
	}
	eval_job := spawn os.exec([eval_cli_compiler, '-b', 'eval', path])
	compiled := os.exec([@VEXE, '-b', 'c', '-o', exe, path])
	evaluated := eval_job.wait()
	assert compiled.exit_code == 0, compiled.output
	c := os.exec([exe])
	assert c.exit_code == 0, c.output
	assert evaluated.exit_code == 0, evaluated.output
	assert evaluated.output == c.output
}

fn test_eval_signed_integer_parsing() ! {
	result := run_eval_strconv_program('import strconv

fn main() {
	assert "7".i64() == i64(7)
	assert strconv.parse_int("7", 0, 0)! == i64(7)
	assert strconv.parse_int("-0x8000000000000000", 0, 64)! == min_i64
	assert strconv.parse_int("0", 0, 64)! == i64(0)
	assert strconv.parse_int("9223372036854775808", 0, 64)! == max_i64
	invalid := strconv.parse_int("x", 0, 64) or { i64(-1) }
	assert invalid == -1
	assert strconv.parse_int("7", 10, 64)! == i64(7)
	assert strconv.parse_int("-128", 10, 8)! == i64(-128)
	assert strconv.parse_int("0x_f", 0, 0)! == i64(15)
	underscored := strconv.parse_int("1_000", 10, 64) or { i64(-1) }
	assert underscored == -1
	println("parsed")
}
')!
	assert result.exit_code == 0, result.output
	assert result.output.trim_space() == 'parsed'
}

fn test_eval_string_int_uses_target_width() ! {
	source := os.read_file(os.join_path(@VROOT, 'vlib', 'builtin', 'string_int_test.v'))!
	result := run_eval_strconv_program(source + '
fn main() {
	test_string_int_uses_target_width()
	println("parsed")
}
')!
	assert result.exit_code == 0, result.output
	assert result.output.trim_space() == 'parsed'
}

fn assert_linux_arm64_object(path string) {
	object := os.read_bytes(path) or { panic(err) }
	assert object.len >= 64
	assert object[..4] == [u8(0x7f), `E`, `L`, `F`]
	assert object[4] == 2 // ELF64
	assert object[5] == 1 // little endian
	assert binary.little_endian_u16(object[16..18]) == 1 // ET_REL
	assert binary.little_endian_u16(object[18..20]) == 183 // EM_AARCH64
	os.rm(path) or { panic(err) }
}

struct PowerProbeBatch {
	backend        string
	start          int
	accepted_start int
	end            int
}

fn test_v_eval_backend_cli() {
	root := os.join_path(os.vtmp_dir(), 'v_eval_backend_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	compiler := eval_cli_compiler
	src := os.join_path(root, 'v_eval_backend_sample.v')
	os.write_file(src, '
fn main() {
	mut total := 0
	for i in 0 .. 7 {
		total += i
	}
	println(int_str(total))
	mut powered := 2
	powered **= 3
	println(int_str(powered))
	println(int_str(2 ** 3 ** 2))
}
') or {
		panic(err)
	}

	empty_vsh := os.join_path(root, 'v_eval_empty_${os.getpid()}.vsh')
	os.write_file(empty_vsh, '') or { panic(err) }

	os_vsh := os.join_path(root, 'v_eval_os_${os.getpid()}.vsh')
	os.write_file(os_vsh, "println(os.join_path('alpha', 'beta'))\nprintln(join_path('gamma', 'delta'))\nprintln(os.is_dir(os.temp_dir()))\n") or {
		panic(err)
	}

	c_enum_src := os.join_path(root, 'v_eval_c_enum_${os.getpid()}.v')
	os.write_file(c_enum_src, 'import os\nfn main() {\n\tprintln(int(os.FileBufferMode.fully_buffered))\n}\n') or {
		panic(err)
	}

	c_enum_short_src := os.join_path(root, 'v_eval_c_enum_short_${os.getpid()}.v')
	os.write_file(c_enum_short_src, 'import os\nfn show(m os.FileBufferMode) {\n\tprintln(int(m))\n}\nfn main() {\n\tshow(.line_buffered)\n}\n') or {
		panic(err)
	}

	c_enum_alias_src := os.join_path(root, 'v_eval_c_enum_alias_${os.getpid()}.v')
	os.write_file(c_enum_alias_src, 'import os\ntype Mode = os.FileBufferMode\nstruct Config {\n\tmode Mode = .line_buffered\n}\nfn main() {\n\tcfg := Config{}\n\tprintln(int(cfg.mode))\n}\n') or {
		panic(err)
	}

	eval_sources := [src, empty_vsh, os_vsh, c_enum_src, c_enum_short_src, c_enum_alias_src]
	mut commands := [][]string{}
	for source in eval_sources {
		commands << [compiler, '-b', 'eval', source]
	}
	mut batches := []PowerProbeBatch{}
	for backend in ['wasm', 'arm64'] {
		extension := if backend == 'arm64' && os.user_os() == 'linux' {
			'.o'
		} else if backend == 'wasm' {
			'.wasm'
		} else {
			''
		}
		unsupported_src := os.join_path(root, 'v_${backend}_unsupported_power.v')
		os.write_file(unsupported_src, 'fn main() {\n\tprintln(2 ** 3)\n}\n')!
		inactive_src := os.join_path(root, 'v_${backend}_inactive_generic_power.v')
		inactive_code := 'fn only_for_int[T](value int) int {
	$if T is int {
		return value ** 2
	} $else {
		return value
	}
}

fn main() {
	println(only_for_int[string](3))
}
'
		os.write_file(inactive_src, inactive_code) or { panic(err) }
		active_src := os.join_path(root, 'v_${backend}_active_generic_power.v')
		os.write_file(active_src, inactive_code.replace('[string]', '[int]')) or { panic(err) }
		// Give each concurrent build a separate output even if it unexpectedly succeeds.
		start := commands.len
		for source in [unsupported_src, active_src] {
			commands << [compiler, '-b', backend, '-o', source.all_before_last('.') + extension,
				source]
		}
		for name, declarations in {
			'direct': '__global v_power_global int = 2 ** 3'
			'const':  'const v_power_const = 2 ** 3\n\n__global v_power_global int = v_power_const'
		} {
			global_src := os.join_path(root, 'v_${backend}_${name}_global_power.v')
			global_use := if backend == 'wasm' {
				'mut value := v_power_global\n\tvalue += 1'
			} else {
				'println(v_power_global)'
			}
			os.write_file(global_src, '${declarations}\n\nfn main() {\n\t${global_use}\n}\n') or {
				panic(err)
			}
			commands << [compiler, '-enable-globals', '-b', backend, '-o',
				global_src.all_before_last('.') + extension, global_src]
		}
		shadowed_src := os.join_path(root, 'v_${backend}_shadowed_const_power.v')
		os.write_file(shadowed_src,
			'const v_unreachable_power_const_27908 = 2 ** 3\n\nfn main() {\n\tv_unreachable_power_const_27908 := 1\n\tprintln(v_unreachable_power_const_27908)\n}\n') or {
			panic(err)
		}
		accepted_start := commands.len
		for source in [inactive_src, shadowed_src] {
			if backend == 'arm64' {
				// Linux ARM64 supports relocatable objects, independently of the host.
				commands << [compiler, '-b', backend, '-os', 'linux', '-arch', 'arm64', '-o',
					source + '.o', source]
			} else {
				commands << [compiler, '-b', backend, '-o', source.all_before_last('.') + extension,
					source]
			}
		}
		batches << PowerProbeBatch{
			backend:        backend
			start:          start
			accepted_start: accepted_start
			end:            commands.len
		}
	}
	// Keep workers busy across backend boundaries. Results retain command order.
	results := parallel.amap(commands, os.exec, workers: 4)
	eval_results := results[..eval_sources.len]
	result := eval_results[0]
	assert result.exit_code == 0, result.output
	assert result.output.contains('21\n8\n512\n')

	empty_vsh_res := eval_results[1]
	assert empty_vsh_res.exit_code == 0, empty_vsh_res.output
	assert empty_vsh_res.output == '', empty_vsh_res.output

	os_vsh_res := eval_results[2]
	assert os_vsh_res.exit_code == 0, os_vsh_res.output
	assert os_vsh_res.output == '${os.join_path('alpha', 'beta')}\n${os.join_path('gamma', 'delta')}\ntrue\n', os_vsh_res.output

	c_enum_res := eval_results[3]
	assert c_enum_res.exit_code != 0, 'reading C-backed os.FileBufferMode must fail under -b eval'
	assert c_enum_res.output.contains('os.FileBufferMode.fully_buffered'), c_enum_res.output

	c_enum_short_res := eval_results[4]
	assert c_enum_short_res.exit_code != 0, 'shorthand C-backed os.FileBufferMode must fail under -b eval'
	assert c_enum_short_res.output.contains('os.FileBufferMode.line_buffered'), c_enum_short_res.output

	c_enum_alias_res := eval_results[5]
	assert c_enum_alias_res.exit_code != 0, 'aliased struct default for C-backed os.FileBufferMode must fail under -b eval'
	assert c_enum_alias_res.output.contains('os.FileBufferMode.line_buffered'), c_enum_alias_res.output

	for batch in batches {
		backend := batch.backend
		diagnostic := 'operator `**` is not supported by the V3 ${backend} backend'
		for i in batch.start .. batch.accepted_start {
			source := commands[i].last()
			failed := results[i]
			assert failed.exit_code != 0, '${source}: ${failed.output}'
			assert failed.output.contains(diagnostic), '${source}: ${failed.output}'
		}
		for i in batch.accepted_start .. batch.end {
			source := commands[i].last()
			built := results[i]
			assert built.exit_code == 0, '${source}: ${built.output}'
			assert !built.output.contains(diagnostic), '${source}: ${built.output}'
			if backend == 'arm64' {
				assert_linux_arm64_object(source + '.o')
			}
		}
	}
}
