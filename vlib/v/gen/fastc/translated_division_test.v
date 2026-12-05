module fastc

import os
import v.cmdexec
import v.pref

fn test_fastc_translated_division_rejects_unproven_or_zero_divisors() {
	for selfhost in [false, true] {
		mut prefs := pref.new_preferences()
		prefs.building_v = selfhost
		for divisor in ['count', '(count)', 'u32(count)', '0', '(0)', 'u32(0)', 'u8(256)', 'u8(0x100)',
			'u16(65536)', 'u32(4294967296)', 'i32(4294967296)', '-1', 'i8(128)', '(1000 - 1000)',
			'u32(1000 - count)', 'u32(1000)(count)', 'u32(1000)[0]', 'u32(1000).field',
			'(u8(255) + u8(1))', '(u32(4294967295) + u32(1))', '(9223372036854775807 + 1)', '0.5'] {
			for body in ['return value / ${divisor}', 'return value % ${divisor}',
				'value /= ${divisor}; return value', 'value %= ${divisor}; return value',
				'*ptr /= ${divisor}; return value', '(*ptr) %= ${divisor}; return value'] {
				mut message := ''
				_ := generate('@[translated]\nmodule main\nfn divide(value int, count int, ptr &int) int { ${body} }\n', 'translated_division.v', prefs) or {
					message = err.msg()
					''
				}
				assert message.contains('division or modulo expressions'), '${selfhost}: ${body}: ${message}'
			}
		}
		if !selfhost {
			mut message := ''
			_ := generate('@[translated]\nmodule main\nfn divide(value int) int { return value / u32(1000) }\n', 'translated_division.v', prefs) or {
				message = err.msg()
				''
			}
			assert message.contains('division or modulo expressions'), message
		}
	}
}

fn test_fastc_translated_positive_constant_division_matches_ordinary_c() {
	$if !macos && !linux {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'fastc_translated_division_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	os.write_file(os.join_path(root, 'main.v'), $embed_file('testdata/oracle_translated_division.vv').to_string()) or { panic(err) }
	mut prefs := pref.new_preferences()
	prefs.vroot = @VEXEROOT
	prefs.building_v = true
	prefs.backend = 'fastc'
	prefs.ccompiler = 'clang'
	prefs.user_defines = ['gc_none', 'no_backtrace', 'v3_backend']
	generated := generate_files([root], prefs) or { panic(err) }
	c_path := os.join_path(root, 'main.c')
	program := os.join_path(root, 'fastc')
	os.write_file(c_path, generated) or { panic(err) }
	build := cmdexec.run('cc', ['-std=gnu11', '-pthread', '-o', program, c_path])
	assert build.exit_code == 0, build.output
	run := cmdexec.run(program, [])
	assert run.exit_code == 0, run.output
	assert run.output == 'translated constant division works\n', run.output
}
