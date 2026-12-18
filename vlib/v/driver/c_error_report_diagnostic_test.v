module driver

import os

fn test_c_error_report_keeps_gnu_linker_cause_without_source_paths() {
	output := "/usr/bin/ld: /private/project/main.o: in function `main__main':
/private/project/main.c:(.text+0x15): undefined reference to `missing_symbol'
collect2: error: ld returned 1 exit status
"
	assert c_error_report_diagnostic(output) == "error: undefined reference to `missing_symbol'"
}

fn test_c_error_report_keeps_apple_linker_symbol_without_reference_context() {
	output := 'Undefined symbols for architecture arm64:
  "_missing_symbol", referenced from:
      _main in /private/project/main.o
ld: symbol(s) not found for architecture arm64
clang: error: linker command failed with exit code 1 (use -v to see invocation)
'
	assert c_error_report_diagnostic(output) == 'error: undefined symbol: _missing_symbol'
}

fn test_c_error_report_keeps_missing_linker_library() {
	assert c_error_report_diagnostic('/usr/bin/ld: cannot find -lmissing: No such file or directory\ncollect2: error: ld returned 1 exit status') == 'error: cannot find -lmissing: No such file or directory'
	assert c_error_report_diagnostic('ld: library not found for -lmissing\nclang: error: linker command failed with exit code 1') == 'error: library not found for -lmissing'
}

fn test_c_error_report_skips_linker_exit_summaries_without_a_cause() {
	for output in ['collect2: error: ld returned 1 exit status',
		'clang: error: linker command failed with exit code 1 (use -v to see invocation)',
		'error: ld returned 1 exit status\nerror: linker command failed with exit code 1',
		'collect2: error: ld returned 8 exit status',
		'lto-wrapper: fatal error: /usr/bin/cc returned 1 exit status\ncompilation terminated.\n/usr/bin/ld: error: lto-wrapper failed\ncollect2: error: ld returned 1 exit status',
		'lto-wrapper.exe: fatal error: D:\\mingw64\\bin\\gcc.exe returned 1 exit status\ncompilation terminated.'] {
		assert c_error_report_diagnostic(output) == ''
	}
}

fn test_c_error_report_does_not_add_private_paths_or_source_excerpts() {
	for cause in ["/usr/bin/ld: undefined reference to `/private/project/symbol'",
		"ld: undefined reference to `C:\\private\\project\\symbol'",
		'  12 | text := "prefix: undefined reference to secret"',
		'ld: undefined reference to ' + 'x'.repeat(1025)] {
		assert c_error_report_diagnostic(cause + '\ncollect2: error: ld returned 1 exit status') == ''
	}
}

fn test_c_error_report_preserves_primary_compiler_and_lld_errors() {
	assert c_error_report_diagnostic('/private/source.c:4:2: error: unknown type name Foo\n  4 | private source excerpt') == 'error: unknown type name Foo'
	assert c_error_report_diagnostic('/private/source.c:1:10: fatal error: missing.h: No such file or directory') == 'fatal error: missing.h: No such file or directory'
	assert c_error_report_diagnostic('ld.lld: error: undefined symbol: missing_symbol\n>>> referenced by /private/source.c:4') == 'error: undefined symbol: missing_symbol'
}

fn test_c_error_report_filters_prefixed_linker_causes() {
	for cause in ['ld.lld: error: undefined symbol: /private/project/secret',
		"ld: error: undefined reference to `/private/project/secret'",
		'ld.lld: error: cannot find -l/private/project/lib',
		'ld.lld: error: undefined symbol: ' + 'x'.repeat(1025)] {
		assert c_error_report_diagnostic(cause + '\nclang: error: linker command failed with exit code 1') == ''
	}
}

fn test_c_error_reporting_requires_an_explicit_url() {
	old_url := os.getenv_opt(c_error_report_url_env)
	old_disabled := os.getenv_opt(c_error_report_disabled_env)
	defer {
		if url := old_url {
			os.setenv(c_error_report_url_env, url, true)
		} else {
			os.unsetenv(c_error_report_url_env)
		}
		if disabled := old_disabled {
			os.setenv(c_error_report_disabled_env, disabled, true)
		} else {
			os.unsetenv(c_error_report_disabled_env)
		}
	}
	os.unsetenv(c_error_report_url_env)
	os.unsetenv(c_error_report_disabled_env)
	assert c_error_report_url(false) == ''

	os.setenv(c_error_report_url_env, 'http://127.0.0.1:8000/report/', true)
	assert c_error_report_url(false) == 'http://127.0.0.1:8000/report'
	os.setenv(c_error_report_disabled_env, '1', true)
	assert c_error_report_url(false) == ''
}
