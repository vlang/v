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

fn arm64_live_host(a &flat.FlatAst, refs string, files []string, compiler string, options []string, input string, slots map[string]int) string {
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
	mut baseline := [][]u8{cap: paths.len}
	mut candidates := map[int]int{}
	source.writeln('static struct source_digest { unsigned char bytes[32]; int valid; } sources[] = {')
	for path in paths {
		id := ids[path] or { -1 }
		parsed := a.source_texts[id] or {
			// An unknown baseline forces a check on launch.
			source.writeln('{{0}, 0},')
			continue
		}
		if parsed.contains('//return') || parsed.contains('// return') {
			candidates[id] = baseline.len
		}
		digest := sha256.sum256(parsed.bytes())
		baseline << digest
		source.writeln('{{' + digest.map(it.str()).join(',') + '}, 1},')
	}
	source.writeln('};')
	source.writeln('static struct live_return_site { unsigned file, slot, offset; const char *expr; unsigned char enabled[32], disabled[32]; void **parent, **table; } live_returns[] = {')
	if candidates.len > 0 && baseline.len == paths.len {
		for node in a.nodes {
			if node.kind != .fn_decl { continue }
			index := candidates[node.pos.id] or { continue }
			slot := slots[node.value_text()] or { continue }
			text := a.source_texts[node.pos.id]
			at := arm64_live_return_offset(text, node.pos.offset, node.value_text().all_after_last('.')) or { continue }
			offset, expr := arm64_live_unused_initializer(text, node.pos.offset, at)
			enabled := baseline[index].map(it.str()).join(',')
			disabled := sha256.sum256((text[..at] + text[at + 2..]).bytes()).map(it.str()).join(',')
			source.writeln('{${index}, ${slot}, ${offset}, ' + arm64_live_quote(expr) + ', {' + enabled + '}, {' + disabled + '}, 0, 0},')
		}
	}
	source.writeln('{0}};')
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

// Only predict an unconditional return at entry. Unknown syntax, side effects
// and conditional paths always go through the normal compiler.
fn arm64_live_return_offset(text string, pos int, name string) ?int {
	if pos < 0 || pos >= text.len || !text[pos..].starts_with(name + '(') { return none }
	signature := text[pos..].all_before('\n').trim_right(' \t\r')
	if !signature.ends_with(') {') || signature.contains_any('/}') || signature.count('{') != 1 {
		return none
	}
	mut start := pos + text[pos..].all_before('\n').len + 1
	mut guarded := false
	for start < text.len {
		line := text[start..].all_before('\n')
		stmt := line.trim_space()
		if stmt in ['//return', '// return'] {
			return start + line.index('//')?
		}
		if !guarded && stmt == 'if true {' {
			guarded = true
		} else if stmt != '' {
			// The original has already passed checking. Allow local integer
			// arithmetic without calls, reads, division or other effects.
			lhs, rhs := stmt.split_once(':=') or { return none }
			if !lhs.trim_space().bytes().all(it.is_letter() || it == `_`) { return none }
			if !rhs.bytes().all(it.is_digit() || it in [` `, `\t`, `+`, `-`, `*`, `(`, `)`]) {
				return none
			}
			if !rhs.bytes().any(it.is_digit()) { return none }
		}
		start += line.len + 1
	}
	return none
}

// Only a local in a closed, otherwise empty scope is known to be unused.
// Keep the checked operators and parentheses fixed when matching new literals.
fn arm64_live_unused_initializer(text string, pos int, at int) (int, string) {
	lines := text[pos..at].split('\n')
	if lines.len != 4 || lines[1].trim_space() != 'if true {'
		|| text[at..].all_after('\n').all_before('\n').trim_space() != '}' {
		return 0, ''
	}
	_, rhs := lines[2].split_once(':=') or { return 0, '' }
	expr := rhs.trim_space()
	if expr == '' || !expr.bytes().all(it.is_digit() || it in [` `, `\t`, `+`, `-`, `*`, `(`, `)`]) {
		return 0, ''
	}
	column := lines[2].index(expr) or { return 0, '' }
	return pos + lines[0].len + lines[1].len + 2 + column, expr
}
