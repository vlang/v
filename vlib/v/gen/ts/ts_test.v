module main

import os
import time
import v.cmdexec

// test_ts_backend_emits_annotations compiles a small program with `-b ts`
// and checks the TypeScript output: annotated signatures and bindings plus
// the shared JSDoc blocks.
fn test_ts_backend_emits_annotations() {
	root := os.join_path(os.vtmp_dir(), 'v ts backend ${os.getpid()}_${time.now().unix_nano()}')
	os.mkdir_all(root)!
	defer {
		os.rmdir_all(root) or { panic(err) }
	}
	program := os.join_path(root, 'annotated.v')
	os.write_file(program, 'fn add(a int, b int) int {\n\treturn a + b\n}\n\nfn main() {\n\ttotal := add(20, 22)\n\tprintln(total)\n}\n')!
	output := os.join_path(root, 'annotated.ts')
	keys := ['VFLAGS', 'VOSARGS', 'V_MACOS_V3_NO_FALLBACK', 'V_C_ERROR_BUG_REPORT_DISABLED']
	mut old_values := map[string]string{}
	for key in keys {
		if value := os.getenv_opt(key) {
			old_values[key] = value
		}
	}
	defer {
		for key in keys {
			if value := old_values[key] {
				os.setenv(key, value, true)
			} else {
				os.unsetenv(key)
			}
		}
	}
	os.unsetenv('VFLAGS')
	os.unsetenv('VOSARGS')
	os.setenv('V_MACOS_V3_NO_FALLBACK', '1', true)
	os.setenv('V_C_ERROR_BUG_REPORT_DISABLED', '1', true)
	vexe := if os.base(@VEXE) in ['v1_fallback', 'v1_fallback.exe'] {
		os.join_path(os.dir(@VEXE), 'v' + $if windows { '.exe' } $else { '' })
	} else {
		@VEXE
	}
	cc := $if windows { 'gcc' } $else { 'cc' }
	compiled := cmdexec.run_with_timeout(vexe, ['-no-retry-compilation', '-nocache', '-cc', cc,
		'-b', 'ts', '-o', output, program], 120_000)
	assert compiled.exit_code == 0, compiled.output
	source := os.read_file(output)!
	assert source.contains('function add(a: number, b: number): number'), source
	assert source.contains('let total: number = add(20, 22);'), source
	assert source.contains('@function add'), source
	assert source.contains('main();'), source
	// Both backends write the sourcemap companion by default.
	assert os.exists(output + '.map'), output
	assert os.read_file(output + '.map')!.contains('"sourcesContent": ['), output
	// `-prod` suppresses the doc blocks but keeps the annotations.
	prod_output := os.join_path(root, 'annotated_prod.ts')
	prod := cmdexec.run_with_timeout(vexe, ['-no-retry-compilation', '-nocache', '-cc', cc, '-prod',
		'-b', 'ts', '-o', prod_output, program], 120_000)
	assert prod.exit_code == 0, prod.output
	prod_source := os.read_file(prod_output)!
	assert !prod_source.contains('@function'), prod_source
	assert prod_source.contains('function add(a: number, b: number): number'), prod_source
	// `-es 5` downgrades the runtime syntax but keeps the annotations.
	es5_output := os.join_path(root, 'annotated_es5.ts')
	es5 := cmdexec.run_with_timeout(vexe, ['-no-retry-compilation', '-nocache', '-cc', cc, '-es',
		'5', '-b', 'ts', '-o', es5_output, program], 120_000)
	assert es5.exit_code == 0, es5.output
	es5_source := os.read_file(es5_output)!
	assert es5_source.contains('var total: number = add(20, 22);'), es5_source
	assert !es5_source.contains('let total'), es5_source
	// Missing entry points fail before the backend writes either output.
	missing := os.join_path(root, 'missing.v')
	os.write_file(missing, 'fn add(a int, b int) int { return a + b }\n')!
	missing_out := os.join_path(root, 'missing.ts')
	rejected := cmdexec.run_with_timeout(vexe, ['-no-retry-compilation', '-nocache', '-cc', cc,
		'-b', 'ts', '-o', missing_out, missing], 120_000)
	assert rejected.exit_code != 0, rejected.output
	assert rejected.output.contains('main function'), rejected.output
	assert !os.exists(missing_out)
	assert !os.exists(missing_out + '.map')
}
