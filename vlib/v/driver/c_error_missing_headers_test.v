module driver

fn test_missing_header_errors_from_c_compilers() {
	for output in [
		'src.c:38:10: fatal error: EGL/egl.h: No such file or directory\n   38 | #include <EGL/egl.h>\n      |          ^~~~~~~~~~~\ncompilation terminated.\n',
		"src.c:38:10: fatal error: 'EGL/egl.h' file not found\n1 error generated.\n",
		"src.c:38: error: include file 'EGL/egl.h' not found\n",
		"src.c(38): fatal error C1083: Cannot open include file: 'EGL/egl.h': No such file or directory\n",
		'error: fatal error: EGL/egl.h: No such file or directory\n',
	] {
		assert c_error_missing_headers(output) == ['EGL/egl.h'], output
	}
}

fn test_missing_header_errors_are_deduplicated_and_ignore_warnings() {
	output := 'one.c:1: warning: unused variable\none.c:2: fatal error: X11/Xlib.h: No such file or directory\ntwo.c:2: fatal error: EGL/egl.h: No such file or directory\nthree.c:2: fatal error: X11/Xlib.h: No such file or directory\n'
	assert c_error_missing_headers(output) == ['X11/Xlib.h', 'EGL/egl.h']
}

fn test_missing_header_source_excerpts_are_not_additional_errors() {
	for excerpt in [
		'   38 | #include <EGL/egl.h> // note: error: optional dependency',
		'#include <EGL/egl.h> // note: error: optional dependency',
		' # include <EGL/egl.h> // note: error: optional dependency',
	] {
		output := 'src.c:38:10: fatal error: EGL/egl.h: No such file or directory\n${excerpt}\n      |          ^~~~~~~~~~~\ncompilation terminated.\n'
		assert c_error_missing_headers(output) == ['EGL/egl.h'], output
	}
}

fn test_other_c_errors_are_not_hidden_by_a_missing_header() {
	missing := 'src.c:1: fatal error: EGL/egl.h: No such file or directory\n'
	invalid_c := 'src.c:2: error: incompatible types in assignment\n'
	assert c_error_missing_headers(missing + invalid_c).len == 0
	assert c_error_missing_headers(invalid_c + missing).len == 0
	for output in [
		'cc1: fatal error: src.c: No such file or directory',
		'src.c:1: fatal error: generated_input: No such file or directory',
		'src.c:1: fatal error: EGL/egl.h: Permission denied',
		'src.c:1: error: invalid operands to binary <',
		'src.c:1: warning: unused variable',
		'',
	] {
		assert c_error_missing_headers(output).len == 0, output
	}
	assert c_error_report_diagnostic(invalid_c) == 'error: incompatible types in assignment'
}

fn test_missing_header_hints_identify_the_dependency() {
	assert c_error_missing_header_hint('EGL/egl.h', 'linux').contains('libegl-dev')
	assert c_error_missing_header_hint('X11/Xlib.h', 'linux').contains('libx11-dev')
	assert !c_error_missing_header_hint('X11/Xlib.h', 'macos').contains('Debian')
	assert c_error_missing_header_hint('custom/header.h', 'linux').contains('`custom/header.h`')
}
