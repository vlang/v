module driver

import os
import strings

fn arm64_live_quote(value string) string {
	return '"' + value.replace('\\', '\\\\').replace('"', '\\"').replace('\n', '\\n').replace('\r', '\\r') + '"'
}

fn arm64_live_host(refs string, files []string, compiler string, options []string, input string) string {
	mut source := strings.new_builder(4096)
	source.writeln(refs)
	source.writeln('static const char *const live_files[] = {')
	for file in files {
		source.writeln(arm64_live_quote(os.real_path(file)) + ',')
	}
	source.writeln('};')
	source.writeln('static char *live_args[] = {')
	mut args := ['/usr/bin/env', 'V_ARM64_LIVE_IMAGE=1', 'VEXE=' + compiler, compiler]
	args << options
	args << ['-live', '-o', '']
	args << os.real_path(input)
	for arg in args { source.writeln(arm64_live_quote(arg) + ',') }
	source.writeln('0};')
	source.writeln($embed_file('arm64_live.c').to_string())
	return source.str()
}
