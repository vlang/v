@[has_globals]
module driver

import os
import strings
import v.errors as compiler_errors
import v.flat
import v.pref
import v.scanner
import v.token

const sandbox_root_flag = '-sandbox-root:'

// v_sandbox_roots holds the canonical real paths of the directories named by
// `-sandbox-root:<dir>`. An empty list leaves file resolution unchanged. The
// list is installed once before compile workers start and is read-only
// afterwards, so concurrent import and parse workers can consult it safely.
__global v_sandbox_roots []string

// v_sandbox_generated_dirs holds the canonical directories where the compiler
// itself writes cache and scratch files. Paths already spelled inside one of
// these directories are compiler artifacts, not user-directed file loads.
__global v_sandbox_generated_dirs []string

// v_sandbox_vroot is the resolved V root for this compilation, used to expand
// `@VEXEROOT` in compile-time file load paths.
__global v_sandbox_vroot string

struct SandboxToken {
	kind token.Token
	lit  string
}

// sandbox_root_option_value returns the directory named by a `-sandbox-root:`
// option, or none for an unrelated argument. The option is repeatable.
fn sandbox_root_option_value(arg string) ?string {
	if arg.starts_with(sandbox_root_flag) {
		return arg[sandbox_root_flag.len..]
	}
	return none
}

// parse_sandbox_root_option resolves and validates one `-sandbox-root:<dir>`
// argument. Symlinks and `..` are resolved once here so every later comparison
// uses the real path.
fn parse_sandbox_root_option(value string) string {
	if value.len == 0 {
		sandbox_emit_error('option `${sandbox_root_flag}` requires a directory')
	}
	root := os.real_path(os.abs_path(value))
	if !os.is_dir(root) {
		sandbox_emit_error('`-sandbox-root:${value}` directory does not exist: `${root}`')
	}
	return sandbox_canonical_path(root)
}

// set_sandbox_roots installs the canonical sandbox roots and compiler-generated
// directories for this compilation.
fn set_sandbox_roots(roots []string) {
	v_sandbox_roots = roots.clone()
	mut generated := [os.vtmp_dir()]
	if cache := os.getenv_opt('V3CACHE') {
		generated << cache
	}
	v_sandbox_generated_dirs = generated.map(sandbox_canonical_path)
}

// sandbox_set_vroot records the resolved V root for `@VEXEROOT` expansion.
fn sandbox_set_vroot(vroot string) {
	v_sandbox_vroot = vroot
}

fn sandbox_active() bool {
	return v_sandbox_roots.len > 0
}

// sandbox_canonical_path folds case on Windows so path comparisons match the
// case-insensitive filesystem. Callers pass an already real path.
fn sandbox_canonical_path(path string) string {
	$if windows {
		return path.to_lower()
	} $else {
		return path
	}
}

// sandbox_real_path resolves relative components, `..` and symlinks.
fn sandbox_real_path(path string) string {
	return os.real_path(os.abs_path(path))
}

// sandbox_trim_separator removes a trailing path separator, keeping a Windows
// drive root (`c:\`) intact.
fn sandbox_trim_separator(path string) string {
	mut result := path
	for result.len > 1 && result[result.len - 1] in [`/`, `\\`] {
		$if windows {
			if result.len == 3 && result[1] == `:` {
				break
			}
		}
		result = result[..result.len - 1]
	}
	return result
}

// sandbox_path_in_root reports whether the canonical path is the canonical root
// or lies below it, matching on a path separator boundary.
fn sandbox_path_in_root(canonical_path string, canonical_root string) bool {
	if canonical_path == canonical_root {
		return true
	}
	prefix := sandbox_trim_separator(canonical_root) + os.path_separator
	return canonical_path.starts_with(prefix)
}

// sandbox_is_generated_path reports whether the path as spelled by the compiler
// names a compiler-generated cache header or scratch file inside a compiler-owned
// cache directory. Only those generated filenames are exempt: arbitrary user
// fixtures that happen to live under the system temp directory stay confined.
// Comparing the unresolved spelling prevents a symlink inside a sandbox root
// from escaping through this exemption.
fn sandbox_is_generated_path(path string) bool {
	if !sandbox_active() || path.len == 0 || path == '-' {
		return false
	}
	name := os.base(path)
	if !name.ends_with('.vh') && !name.ends_with('.tmp.c') && !name.starts_with('v_live_reload_') {
		return false
	}
	raw := sandbox_canonical_path(os.abs_path(path))
	for dir in v_sandbox_generated_dirs {
		if sandbox_path_in_root(raw, dir) {
			return true
		}
	}
	return false
}

fn sandbox_emit_error(message string) {
	if compiler_errors.json_output() {
		eprintln(compiler_errors.json_message('error:', message, []string{}))
	} else {
		eprintln('error: ${message}')
	}
	exit(1)
}

// sandbox_check_path fails compilation with the offending real path and the
// configured roots when `path` resolves outside every `-sandbox-root`.
fn sandbox_check_path(path string, kind string) {
	if !sandbox_active() || path.len == 0 || path == '-' {
		return
	}
	if sandbox_is_generated_path(path) {
		return
	}
	real := sandbox_real_path(path)
	canonical := sandbox_canonical_path(real)
	for root in v_sandbox_roots {
		if sandbox_path_in_root(canonical, root) {
			return
		}
	}
	offending := if real != path {
		'`${path}` (resolved to `${real}`)'
	} else {
		'`${path}`'
	}
	sandbox_emit_error('sandbox violation: ${kind} ${offending} is outside -sandbox-root: ${v_sandbox_roots.join(', ')}')
}

// sandbox_check_symlink_escape rejects a path whose spelling lies inside a
// sandbox root but whose real path resolves outside every root. It is used for
// directory probes that the filesystem may not traverse through a symlink.
fn sandbox_check_symlink_escape(path string, kind string) {
	if !sandbox_active() || path.len == 0 {
		return
	}
	raw := sandbox_canonical_path(os.abs_path(path))
	mut inside := false
	for root in v_sandbox_roots {
		if sandbox_path_in_root(raw, root) {
			inside = true
			break
		}
	}
	if !inside {
		return
	}
	real := sandbox_canonical_path(sandbox_real_path(path))
	for root in v_sandbox_roots {
		if sandbox_path_in_root(real, root) {
			return
		}
	}
	sandbox_emit_error('sandbox violation: ${kind} `${path}` (resolved to `${os.real_path(os.abs_path(path))}`) is outside -sandbox-root: ${v_sandbox_roots.join(', ')}')
}

// sandbox_check_roots_of_paths checks a list of user-supplied search or include
// directories against the sandbox.
fn sandbox_check_roots_of_paths(paths []string, kind string) {
	if !sandbox_active() {
		return
	}
	for path in paths {
		sandbox_check_path(path, kind)
	}
}

// sandbox_check_user_c_flags rejects user `-I`/`-isystem`/`-include`/`-iquote`
// paths that point outside the sandbox roots.
fn sandbox_check_user_c_flags(flags []string) {
	if !sandbox_active() {
		return
	}
	for i, flag in flags {
		if flag in ['-I', '-isystem', '-include', '-iquote'] && i + 1 < flags.len {
			sandbox_check_path(flags[i + 1], 'C include path `${flags[i + 1]}`')
		} else if flag.len > 2 && flag.starts_with('-I') {
			sandbox_check_path(flag[2..], 'C include path `${flag[2..]}`')
		}
	}
}

// sandbox_unquote_string_literal strips the delimiters of a V string literal
// token and decodes the simple escapes used in file paths.
fn sandbox_unquote_string_literal(lit string) string {
	if lit.len < 2 {
		return ''
	}
	quote := lit[0]
	if quote != `\'` && quote != `"` && quote != `\`` {
		return ''
	}
	inner := lit[1..lit.len - 1]
	if quote == `\`` {
		return inner
	}
	mut out := strings.new_builder(inner.len)
	for i := 0; i < inner.len; i++ {
		if inner[i] == `\\` && i + 1 < inner.len {
			i++
			match inner[i] {
				`n` { out.write_u8(`\n`) }
				`t` { out.write_u8(`\t`) }
				`r` { out.write_u8(`\r`) }
				`\\` { out.write_u8(`\\`) }
				`"` { out.write_u8(`"`) }
				else {
					out.write_u8(`\\`)
					out.write_u8(inner[i])
				}
			}
		} else {
			out.write_u8(inner[i])
		}
	}
	return out.str()
}

// sandbox_resolve_embed_path reproduces the parser's path resolution for
// `$embed_file`, `$embed_dir`, `$embed_files` and `$tmpl` arguments so the
// check sees the same file the parser would open.
fn sandbox_resolve_embed_path(raw string, source_path string, vroot string) string {
	mut full_path := raw
	if full_path.starts_with('@VEXEROOT/') {
		full_path = os.join_path_single(vroot, full_path['@VEXEROOT/'.len..])
	} else if full_path == '@VEXEROOT' {
		full_path = vroot
	} else if full_path.starts_with('@VMODROOT/') {
		if root := pref.vmod_root_for_dir(os.dir(source_path)) {
			full_path = os.join_path_single(root, full_path['@VMODROOT/'.len..])
		}
	} else if full_path == '@VMODROOT' {
		full_path = pref.vmod_root_for_dir(os.dir(source_path)) or { full_path }
	} else if !os.is_abs_path(full_path) {
		full_path = os.join_path_single(os.dir(source_path), full_path)
	}
	return full_path
}

// sandbox_check_load_directives_in_source checks literal compile-time file load
// paths and quoted C `#include` paths before the parser reads them.
fn sandbox_check_load_directives_in_source(source string, source_path string) {
	if !sandbox_active() {
		return
	}
	vroot := v_sandbox_vroot
	mut lex := scanner.new_scanner(pref.new_preferences(), .normal)
	lex.init(token.File.unindexed(source_path, source.len), source)
	mut toks := []SandboxToken{cap: 64}
	for {
		kind := lex.scan()
		if kind == .eof {
			break
		}
		toks << SandboxToken{
			kind: kind
			lit:  lex.lit.clone()
		}
	}
	for i, tok in toks {
		if tok.kind != .dollar || i + 1 >= toks.len {
			continue
		}
		mut directive := ''
		mut next := i + 1
		if toks[next].kind == .name
			&& toks[next].lit in ['embed_file', 'embed_dir', 'embed_files', 'tmpl', 'html'] {
			directive = toks[next].lit
			next++
		} else if toks[next].kind == .name && toks[next].lit == 'veb' && next + 2 < toks.len
			&& toks[next + 1].kind == .dot && toks[next + 2].lit == 'html' {
			directive = 'veb.html'
			next += 3
		}
		if directive == '' || next >= toks.len || toks[next].kind != .lpar {
			continue
		}
		if next + 1 < toks.len && toks[next + 1].kind == .string {
			raw := sandbox_unquote_string_literal(toks[next + 1].lit)
			if raw.len > 0 {
				resolved := sandbox_resolve_embed_path(raw, source_path, vroot)
				sandbox_check_path(resolved, 'comptime ${directive} load `${raw}`')
			}
		}
	}
	for name in v_quoted_include_names(source) {
		candidate := os.join_path_single(os.dir(source_path), name)
		if os.exists(candidate) {
			sandbox_check_path(candidate, 'quoted #include `${name}`')
		}
	}
}

// sandbox_check_parsed_resources checks the resolved paths of `$embed_file`,
// `$embed_dir`, `$embed_files` and template loads recorded in the flat AST,
// catching paths built from compile-time expressions rather than literals.
fn sandbox_check_parsed_resources(a &flat.FlatAst) {
	if !sandbox_active() {
		return
	}
	for path in embedded_resource_paths(a) {
		sandbox_check_path(path, 'embedded file')
	}
	for path in embedded_dir_paths(a) {
		sandbox_check_path(path, 'embedded directory')
	}
	for path in template_input_paths(a) {
		sandbox_check_path(path, 'template file')
	}
}
