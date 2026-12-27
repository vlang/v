module driver

import crypto.sha256
import os
import runtime
import strings
import v.flat

fn arm64_live_quote(value string) string {
	return '"' + value.replace('\\', '\\\\').replace('"', '\\"').replace('\n', '\\n').replace('\r', '\\r') + '"'
}

fn arm64_live_source_ids(a &flat.FlatAst) map[string]int {
	mut ids := map[string]int{}
	for id, file in a.source_files {
		ids[a.real_source_path(file.name)] = id
	}
	return ids
}

// Only hash a patch when saves overlapped parsing. Match the watcher's
// source_key using the bytes consumed by the parser, even after an undo.
fn arm64_live_verify_sources(a &flat.FlatAst, files []string, output string) {
	if !os.is_dir(output + '.verify') {
		return
	}
	ids := arm64_live_source_ids(a)
	mut digests := []u8{cap: files.len * 32}
	for file in files {
		id := ids[a.real_source_path(file)] or { return }
		parsed := a.source_texts[id] or { return }
		digests << sha256.sum256(parsed.bytes())
	}
	os.write_file_array(output + '.key', sha256.sum256(digests)) or {}
}

fn arm64_live_host(a &flat.FlatAst, refs string, files []string, compiler string, options []string, input string) string {
	mut source := strings.new_builder(4096)
	source.writeln(refs)
	source.writeln('static const char *const live_files[] = {')
	paths := files.map(a.real_source_path(it))
	for path in paths {
		source.writeln(arm64_live_quote(path) + ',')
	}
	source.writeln('};')
	// A save after parsing must not associate the newer bytes with the
	// original executable in the watcher's undo history.
	ids := arm64_live_source_ids(a)
	source.writeln('static struct source_digest { unsigned char bytes[32]; int valid; } sources[] = {')
	for path in paths {
		id := ids[path] or { -1 }
		parsed := a.source_texts[id] or {
			// An unknown baseline forces a check on launch.
			source.writeln('{{0}, 0},')
			continue
		}
		source.writeln('{{' + sha256.sum256(parsed.bytes()).map(it.str()).join(',') + '}, 1},')
	}
	source.writeln('};')
	source.writeln('static char *live_args[] = {')
	// Worker count can change how field defaults are lowered. Match the
	// original build when comparing bodies, even if the app sets VJOBS.
	// The driver already merged build-time VFLAGS into options.
	// Resolve relative options from the build directory even if the game changes cwd.
	mut args := ['/usr/bin/env', '-C', os.getwd(), 'VFLAGS=', 'V_ARM64_LIVE_IMAGE=1',
		'VJOBS=${runtime.nr_jobs()}', 'VEXE=' + compiler, compiler]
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
