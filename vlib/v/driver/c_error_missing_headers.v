module driver

// c_error_missing_headers returns headers only when every primary error names a missing header.
// Source excerpts and warnings are not errors; mixed failures still take the usual report path.
fn c_error_missing_headers(output string) []string {
	mut headers := []string{}
	for line in output.split_into_lines() {
		trimmed := line.trim_space()
		if separator := trimmed.index('|') {
			gutter := trimmed[..separator].trim_space()
			if gutter == '' || gutter.bytes().all(it >= `0` && it <= `9`) {
				continue
			}
		}
		// Clang can print the include directive without GCC's numbered source gutter.
		if trimmed.starts_with('#include ') || trimmed.starts_with('# include ') {
			continue
		}
		diagnostic := c_error_report_diagnostic(line)
		if diagnostic == '' {
			continue
		}
		header := c_error_missing_header(diagnostic)
		if header == '' {
			return []string{}
		}
		if header !in headers {
			headers << header
		}
	}
	return headers
}

fn c_error_missing_header(diagnostic string) string {
	mut message := diagnostic
	if message.starts_with('error: ') {
		message = message.all_after('error: ')
	}
	mut header := ''
	if message.starts_with('fatal error: ') {
		message = message.all_after('fatal error: ')
		if message.ends_with(': No such file or directory') {
			header = message.all_before_last(': No such file or directory')
		} else if message.starts_with("'") && message.ends_with("' file not found") {
			header = message[1..].all_before_last("' file not found")
		}
	} else if message.starts_with("include file '") && message.ends_with("' not found") {
		header = message.all_after("include file '").all_before_last("' not found")
	} else if message.starts_with("fatal error C1083: Cannot open include file: '")
		&& message.ends_with("': No such file or directory") {
		header = message.all_after("Cannot open include file: '").all_before_last("': No such file or directory")
	}
	// A missing command-line C source has the same GCC diagnostic shape. Keep reporting those,
	// and leave ambiguous extensionless paths alone rather than hiding a compiler failure.
	if !header.ends_with('.h') && !header.ends_with('.hh') && !header.ends_with('.hpp')
		&& !header.ends_with('.hxx') {
		return ''
	}
	return header
}

fn c_error_missing_header_hint(header string, target_os string) string {
	mut hint := 'hint: C header `${header}` was not found. Install its development files or configure the C compiler include path.'
	if target_os == 'linux' {
		package := match header {
			'EGL/egl.h' { 'libegl-dev' }
			'X11/Xlib.h' { 'libx11-dev' }
			else { '' }
		}
		if package != '' {
			hint += ' On Debian/Ubuntu, the package is `${package}`.'
		}
	}
	return hint
}
