module driver

import crypto.sha256
import os
import runtime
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
	// Use the build's sources as the baseline. Files can change between
	// linking and launch, and reading them in the constructor delays startup.
	source.writeln('static struct source_digest { unsigned char bytes[32]; int valid; } sources[] = {')
	for file in files {
		data := os.read_bytes(file) or {
			source.writeln('{{0}, 0},')
			continue
		}
		source.writeln('{{' + sha256.sum256(data).map(it.str()).join(',') + '}, 1},')
	}
	source.writeln('};')
	source.writeln('static char *live_args[] = {')
	// Worker count can change how field defaults are lowered. Match the
	// original build when comparing bodies, even if the app sets VJOBS.
	mut args := ['/usr/bin/env', 'V_ARM64_LIVE_IMAGE=1', 'VJOBS=${runtime.nr_jobs()}',
		'VEXE=' + compiler, compiler]
	args << options
	args << ['-live', '-o', '']
	args << os.real_path(input)
	for arg in args { source.writeln(arm64_live_quote(arg) + ',') }
	source.writeln('0};')
	source.writeln($embed_file('arm64_live.c').to_string())
	return source.str()
}

// The watcher owns the temporary output directory. Only stop between
// stages, after workers have finished using the current stage's data.
fn arm64_live_cancelled(output string) bool {
	if !os.is_dir(output + '.cancel') {
		return false
	}
	eprintln('[live] cancelled obsolete build')
	return true
}
