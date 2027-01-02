// Extra read-only tools ported from gil-silva/v-mcp-server.
//
// `v_build` does a full codegen build (unlike `v_check` which is `-check`
// only), `v_fmt_check`/`v_vet` answer directory-level hygiene in one call,
// `v_repo_brief` orients in one call instead of N file reads, and `v_affected`
// narrows `v test` to the test files a change can reach.
module main

import os
import v.astjson

// brief_char_limit caps `v_repo_brief` output, same token-economy idea as the
// 100 kB cap in gil-silva's server.
const brief_char_limit = 40000

fn spec_build() ToolSpec {
	return read_only_spec('v_build',
		'Full-codegen build of a file or directory. Catches backend and linker failures that v_check misses. Binary goes to a temp dir.',
		input_schema(['path'], {
			'path':            SchemaProperty{
				kind:        'string'
				description: 'The .v file or directory to build.'
			}
			'flags':           SchemaProperty{
				kind:        'array'
				description: 'Extra compiler flags, for example `["-g"]`.'
			}
			'max_diagnostics': SchemaProperty{
				kind:        'integer'
				description: 'Limit (100); counts stay totals.'
			}
		}), tool_build)
}

fn tool_build(ws &Workspace, arguments string) string {
	args := decode_args(arguments)
	path := ws.resolve_arg(args, 'path') or { return error_json(err.msg()) }
	if !os.exists(path) {
		return error_json('`${path}` does not exist')
	}
	suffix := $if windows { '.exe' } $else { '' }
	tmp := os.join_path_single(os.vtmp_dir(), 'v_mcp_build_${os.getpid()}${suffix}')
	mut compiler_args := args.list('flags')
	compiler_args << ['-o', tmp, path]
	run := run_compiler(ws, compiler_args)
	os.rm(tmp) or {}
	items := parse_diagnostics(run.output)
	mut w := astjson.Writer{}
	w.begin_object()
	w.key('path')
	w.string(ws.relative(path))
	w.key('command')
	w.string(run.command)
	if !run.started() {
		w.key('started')
		w.boolean(false)
		w.key('error')
		w.string('the compiler could not be started: ${run.launch_error}')
		w.end_object()
		return w.str()
	}
	w.key('started')
	w.boolean(true)
	w.key('exit_code')
	w.number(run.exit_code)
	w.key('ok')
	w.boolean(run.exit_code == 0)
	w.key('error_count')
	w.number(count_errors(items))
	w.key('warning_count')
	w.number(count_by_kind(items, 'warning'))
	maxd := args.int('max_diagnostics', max_diagnostics_default)
	kept, omitted := page_diagnostics(items, maxd)
	w.key_raw('diagnostics', diagnostics_json(kept))
	w.key('diagnostics_omitted')
	w.number(omitted)
	if items.len == 0 && run.exit_code != 0 {
		w.key('output')
		w.string(trim_output(run.output, 60))
	}
	w.end_object()
	return w.str()
}

fn spec_fmt_check() ToolSpec {
	return read_only_spec('v_fmt_check',
		'Check formatting (v fmt -c) for a file or directory. Never writes anything.',
		input_schema(['path'], {
			'path': SchemaProperty{
				kind:        'string'
				description: 'The .v file or directory to check.'
			}
		}), tool_fmt_check)
}

fn tool_fmt_check(ws &Workspace, arguments string) string {
	args := decode_args(arguments)
	path := ws.resolve_arg(args, 'path') or { return error_json(err.msg()) }
	if !os.exists(path) {
		return error_json('`${path}` does not exist')
	}
	run := run_compiler(ws, ['fmt', '-c', path])
	mut w := astjson.Writer{}
	w.begin_object()
	w.key('path')
	w.string(ws.relative(path))
	w.key('command')
	w.string(run.command)
	if !run.started() {
		w.key('started')
		w.boolean(false)
		w.key('error')
		w.string('the compiler could not be started: ${run.launch_error}')
		w.end_object()
		return w.str()
	}
	w.key('started')
	w.boolean(true)
	w.key('exit_code')
	w.number(run.exit_code)
	w.key('formatted')
	w.boolean(run.exit_code == 0)
	w.key('output')
	w.string(trim_output(run.output, 60))
	w.end_object()
	return w.str()
}

fn spec_vet() ToolSpec {
	return read_only_spec('v_vet', 'Run v vet on a file or directory. Read-only.',
		input_schema(['path'], {
			'path':            SchemaProperty{
				kind:        'string'
				description: 'The .v file or directory to vet.'
			}
			'max_diagnostics': SchemaProperty{
				kind:        'integer'
				description: 'Limit (100); counts stay totals.'
			}
		}), tool_vet)
}

fn tool_vet(ws &Workspace, arguments string) string {
	args := decode_args(arguments)
	path := ws.resolve_arg(args, 'path') or { return error_json(err.msg()) }
	if !os.exists(path) {
		return error_json('`${path}` does not exist')
	}
	run := run_compiler(ws, ['vet', path])
	items := parse_diagnostics(run.output)
	mut w := astjson.Writer{}
	w.begin_object()
	w.key('path')
	w.string(ws.relative(path))
	w.key('command')
	w.string(run.command)
	if !run.started() {
		w.key('started')
		w.boolean(false)
		w.key('error')
		w.string('the compiler could not be started: ${run.launch_error}')
		w.end_object()
		return w.str()
	}
	w.key('started')
	w.boolean(true)
	w.key('exit_code')
	w.number(run.exit_code)
	w.key('warning_count')
	w.number(items.len)
	maxd := args.int('max_diagnostics', max_diagnostics_default)
	kept, omitted := page_diagnostics(items, maxd)
	w.key_raw('diagnostics', diagnostics_json(kept))
	w.key('diagnostics_omitted')
	w.number(omitted)
	if items.len == 0 && run.output.trim_space() != '' {
		w.key('output')
		w.string(trim_output(run.output, 60))
	}
	w.end_object()
	return w.str()
}

fn spec_repo_brief() ToolSpec {
	return read_only_spec('v_repo_brief',
		'One-call repo map: manifest, dependencies, file list with sizes. Output is capped.',
		input_schema([], {
			'path': SchemaProperty{
				kind:        'string'
				description: 'Directory to map, relative to the project root. Defaults to the whole project.'
			}
		}), tool_repo_brief)
}

fn tool_repo_brief(ws &Workspace, arguments string) string {
	args := decode_args(arguments)
	requested := args.text('path', '.')
	dir := ws.resolve_or_root(requested) or { return error_json(err.msg()) }
	if !os.is_dir(dir) {
		return error_json('`${requested}` is not a directory')
	}
	mut w := astjson.Writer{}
	w.begin_object()
	w.key('root')
	w.string(ws.relative(ws.project_root))
	w.key('directory')
	w.string(ws.relative(dir))
	w.key_raw('v_mod', manifest_json(ws))
	w.key_raw('dependencies', string_array(ws.dependencies))
	mut entries := []string{}
	mut entries_len := 0
	mut total_bytes := 0
	mut total_lines := 0
	mut truncated := false
	for file in ws.v_files(dir) {
		contents := os.read_file(file) or { continue }
		lines := contents.split_into_lines().len
		is_test := file.ends_with('_test.v') || file.ends_with('_test.vsh')
		mut ew := astjson.Writer{}
		ew.begin_object()
		ew.key('path')
		ew.string(ws.relative(file))
		ew.key('bytes')
		ew.number(contents.len)
		ew.key('lines')
		ew.number(lines)
		ew.key('is_test')
		ew.boolean(is_test)
		ew.end_object()
		entry := ew.str()
		// Cap the files array on its own; the header above is small next
		// to the limit. Note: never call w.str() before the response is
		// complete, it drains what was written so far.
		if entries_len + entry.len + 1 > brief_char_limit {
			truncated = true
			break
		}
		entries << entry
		entries_len += entry.len + 1
		total_bytes += contents.len
		total_lines += lines
	}
	w.key('file_count')
	w.number(entries.len)
	w.key('total_bytes')
	w.number(total_bytes)
	w.key('total_lines')
	w.number(total_lines)
	// `totals_partial` tells the reader whether the totals above cover the
	// whole directory or only the files listed below.
	w.key('totals_partial')
	w.boolean(truncated)
	w.key_raw('files', '[' + entries.join(',') + ']')
	w.key('truncated')
	w.boolean(truncated)
	w.end_object()
	return w.str()
}

fn spec_affected() ToolSpec {
	return read_only_spec('v_affected',
		'List test files a change can reach through local imports. Without `path`, uses the git worktree (staged, unstaged and untracked files). Only modules under the project root are followed.',
		input_schema([], {
			'path': SchemaProperty{
				kind:        'string'
				description: 'File or directory that changed.'
			}
			'base': SchemaProperty{
				kind:        'string'
				description: 'Git base to diff against. Defaults to HEAD.'
			}
		}), tool_affected)
}

fn tool_affected(ws &Workspace, arguments string) string {
	args := decode_args(arguments)
	base := args.text('base', 'HEAD')
	mut seed := map[string]bool{}
	mut changed := []string{}
	if args.has('path') {
		p := ws.resolve(args.text('path', '')) or { return error_json(err.msg()) }
		if os.is_dir(p) {
			for f in ws.v_files(p) {
				seed[os.dir(os.real_path(f))] = true
			}
		} else if os.is_file(p) {
			seed[os.dir(os.real_path(p))] = true
		} else {
			return error_json('`${args.text('path', '')}` is not a file or directory')
		}
	} else {
		changed = affected_changed_files(ws, base) or { return error_json(err.msg()) }
		for f in changed {
			seed[os.dir(f)] = true
		}
	}
	files := ws.v_files(ws.project_root)
	reached_dirs := propagate(importers_by_module(ws, files), seed)
	mut tests := []string{}
	for file in files {
		if !(file.ends_with('_test.v') || file.ends_with('_test.vsh')) {
			continue
		}
		if os.dir(os.real_path(file)) in reached_dirs {
			tests << ws.relative(file)
		}
	}
	tests.sort()
	mut w := astjson.Writer{}
	w.begin_object()
	w.key('base')
	w.string(base)
	w.key_raw('changed', string_array(changed.map(ws.relative(it))))
	w.key_raw('affected_tests', string_array(tests))
	w.key('count')
	w.number(tests.len)
	w.end_object()
	return w.str()
}

fn affected_changed_files(ws &Workspace, base string) ![]string {
	cdup := os.exec(['git', '-C', ws.project_root, 'rev-parse', '--show-cdup'])
	if cdup.exit_code != 0 {
		return error('`${ws.relative(ws.project_root)}` is not a git checkout: pass `path` explicitly')
	}
	// `--show-cdup` prints only `../` steps, or an empty line at the repository root.
	// Unlike an absolute path, they cannot be confused with the Git warnings that
	// `os.exec` merges into the output.
	up := cdup.output.split_into_lines().filter(it != '' && it.replace('../', '') == '')
	repo_root := if up.len > 0 {
		os.real_path(os.join_path_single(ws.project_root, up[0]))
	} else {
		ws.project_root
	}
	// `status --porcelain` covers staged, unstaged and untracked files at once,
	// which is what `diff --name-only` misses. A non-default base still goes
	// through `diff`, which only sees tracked files.
	// `--untracked-files=all` lists every untracked file: without it Git
	// collapses a new directory to a single `?? fresh/` entry, which the
	// file filter below would discard.
	// Scope both commands to the project while keeping paths relative to the repo root.
	res := if base == 'HEAD' {
		os.exec(['git', '-C', ws.project_root, 'status', '--porcelain', '--untracked-files=all',
			'--', '.'])
	} else {
		// The setting, unlike the `--no-relative` option of git 2.28, is accepted by older gits.
		os.exec(['git', '-c', 'diff.relative=false', '-C', ws.project_root, 'diff', '--name-only',
			'--end-of-options', base, '--', '.'])
	}
	if res.exit_code != 0 {
		return error('Could not determine changes for `${base}`: ${res.output.trim_space()}')
	}
	mut out := []string{}
	for line in res.output.split_into_lines() {
		p := if base == 'HEAD' { changed_path_from_status(line) } else { unquote_git_path(line) }
		if p == '' {
			continue
		}
		full := os.join_path_single(repo_root, p)
		if os.is_file(full) {
			if full.ends_with('.v') || full.ends_with('.vsh') {
				out << os.real_path(full)
			}
			continue
		}
		if os.is_dir(full) {
			// A collapsed untracked directory (or a renamed directory):
			// expand it so new modules contribute their files.
			for f in ws.v_files(full) {
				out << os.real_path(f)
			}
			continue
		}
		// A deleted tracked source no longer exists on disk, but its module
		// still matters: keep its would-be path so same-module tests (found
		// through the directory) and importers are still reported. Only
		// V sources are kept.
		if p.ends_with('.v') || p.ends_with('.vsh') {
			dir := os.dir(full)
			canon := if os.is_dir(dir) {
				os.join_path_single(os.real_path(dir), os.base(full))
			} else {
				full
			}
			out << canon
		}
	}
	return out
}

// changed_path_from_status reads the path out of one `git status --porcelain`
// line, following renames to the new name and unquoting quoted paths.
fn changed_path_from_status(line string) string {
	if line.len < 4 {
		return ''
	}
	mut p := line[3..].trim_space()
	if p.contains(' -> ') {
		p = p.all_after(' -> ').trim_space()
	}
	return unquote_git_path(p)
}

// unquote_git_path removes the C-style quoting Git uses for paths with
// spaces or non-ASCII bytes (e.g. `"fresh file.v"`, `"a\"b.v"`).
// Plain paths are returned unchanged.
fn unquote_git_path(p string) string {
	q := p.trim_space()
	if q.len < 2 || !q.starts_with('"') || !q.ends_with('"') {
		return q
	}
	inner := q[1..q.len - 1]
	mut out := []u8{}
	mut i := 0
	for i < inner.len {
		c := inner[i]
		if c == `\\` && i + 1 < inner.len {
			n := inner[i + 1]
			if n == `n` {
				out << `\n`
				i += 2
				continue
			}
			if n == `t` {
				out << `\t`
				i += 2
				continue
			}
			if n >= `0` && n <= `7` {
				mut val := 0
				mut j := i + 1
				mut cnt := 0
				for j < inner.len && cnt < 3 && inner[j] >= `0` && inner[j] <= `7` {
					val = val * 8 + int(inner[j] - `0`)
					j++
					cnt++
				}
				out << u8(val)
				i = j
				continue
			}
			// `\"`, `\\` and any other escaped byte: keep the byte itself.
			out << n
			i += 2
			continue
		}
		out << c
		i++
	}
	return out.bytestr()
}

// Index module directories, including those whose last source was deleted.
// A prefix match would incorrectly include sibling and nested modules.
fn importers_by_module(ws &Workspace, files []string) map[string][]string {
	mut graph := map[string][]string{}
	for f in files {
		importer := os.dir(os.real_path(f))
		for dep in imported_module_dirs(ws, f) {
			graph[dep] << importer
		}
	}
	return graph
}

fn imported_module_dirs(ws &Workspace, file string) []string {
	src := os.read_file(file) or { return []string{} }
	mut mods := []string{}
	mut in_block := false
	for line in src.split_into_lines() {
		t := line.trim_space()
		if in_block {
			mut body := t
			if body.contains(')') {
				body = body.all_before(')').trim_space()
				in_block = false
			}
			if body != '' {
				mods << import_names(body)
			}
			continue
		}
		if t.starts_with('import')
			&& (t.len == 6 || t[6] == ` ` || t[6] == `\t` || t[6] == `(`) {
			mut rest := t[6..].trim_space()
			if rest.starts_with('(') {
				rest = rest[1..].trim_space()
				if rest.contains(')') {
					rest = rest.all_before(')').trim_space()
				} else {
					in_block = true
				}
			} else {
				rest = rest.all_before('//')
			}
			if rest != '' {
				mods << import_names(rest)
			}
			continue
		}
	}
	mut out := []string{}
	for m in mods {
		// Local module: a directory under project root with the module name.
		path := os.join_path_single(ws.project_root, m.split('.').join(os.path_separator))
		out << if os.is_dir(path) { os.real_path(path) } else { path }
	}
	return out
}

// import_names splits one import list (`os`, `a, b`, `mymod as m`) into names.
fn import_names(text string) []string {
	mut out := []string{}
	for part in text.split(',') {
		mut name := part.trim_space().split(' ')[0].trim_space()
		name = name.all_before(' as ').trim_space()
		if name != '' && name != ')' && !name.starts_with('//') {
			out << name
		}
	}
	return out
}

fn propagate(graph map[string][]string, seed map[string]bool) map[string]bool {
	mut reached := map[string]bool{}
	for k in seed.keys() {
		reached[k] = true
	}
	mut stack := seed.keys()
	for stack.len > 0 {
		cur := stack.pop()
		for importer in graph[cur] {
			if importer !in reached {
				reached[importer] = true
				stack << importer
			}
		}
	}
	return reached
}
