module script

import os
import time
import v.flat
import v.parser
import v.pref
import v.types
import v.util

fn target_matches_host(t pref.Target, host pref.Target) bool {
	return (t.os == '' || t.os == host.os) && (t.arch == '' || t.arch == host.arch)
		&& (t.abi == '' || t.abi == host.abi) && (t.endian == '' || t.endian == host.endian)
		&& (t.pointer_bits == 0 || t.pointer_bits == host.pointer_bits)
		&& (t.object_format == '' || t.object_format == host.object_format)
}

fn is_backend_specific_file(name string) bool {
	return name.ends_with('.c.v') || name.ends_with('.js.v') || name.ends_with('.c.vsh')
		|| name.ends_with('.js.vsh')
}

fn user_declares_non_main_top_level_symbol(a &flat.FlatAst) bool {
	for node in a.nodes {
		if (node.kind == .fn_decl && node.value !in ['', 'main'])
			|| node.kind in [.struct_decl, .enum_decl, .type_decl, .interface_decl, .const_decl] {
			return true
		}
	}
	return false
}

fn fn_has_params(a &flat.FlatAst, node flat.Node) bool {
	for ci in 0 .. int(node.children_count) {
		if a.child_node(&node, ci).kind == .param {
			return true
		}
	}
	return false
}

fn compile_req(reasons []FallbackReason, mut timings PhaseTimings, sw time.StopWatch, checked bool) PrepareResult {
	timings.total_us = sw.elapsed().microseconds()
	return PrepareResult(CompileRequired{reasons, timings, checked})
}

fn invalid_prog(diags []ScriptDiagnostic, mut timings PhaseTimings, sw time.StopWatch) PrepareResult {
	timings.total_us = sw.elapsed().microseconds()
	return PrepareResult(InvalidProgram{diags, timings})
}

fn collect_parser_diagnostics(diags []parser.Diagnostic, user_files map[string]bool, want_warnings bool) []ScriptDiagnostic {
	mut out := []ScriptDiagnostic{}
	for d in diags {
		is_warn := d.severity in ['warning', 'notice']
		if is_warn != want_warnings {
			continue
		}
		if d.file.len == 0 || d.file in user_files {
			out << ScriptDiagnostic{d.file, d.line, d.column, if d.severity.len > 0 {
				d.severity
			} else if want_warnings {
				'warning'
			} else {
				'error'
			}, d.message}
		}
	}
	return out
}

fn collect_checker_diagnostics(a &flat.FlatAst, items []types.TypeError, user_files map[string]bool, def_sev string, inc_empty bool) []ScriptDiagnostic {
	mut out := []ScriptDiagnostic{}
	for item in items {
		if (item.file.len == 0 && !inc_empty) || (item.file.len > 0 && item.file !in user_files) {
			continue
		}
		mut line, mut col := 0, 0
		if sp := a.source_position(item.pos) {
			line, col = sp.line, sp.column
		}
		out << ScriptDiagnostic{item.file, line, col, if item.severity.len > 0 {
			item.severity
		} else {
			def_sev
		}, item.msg}
	}
	return out
}

// Script entries can be nested below a v.mod. As in the driver, check the
// project before accepting a module from the configured or bundled roots.
fn script_module_path(prefs &pref.Preferences, mod string, importer string, project string) string {
	if project != '' {
		if alias := pref.resolve_module_alias_path(project, mod) {
			return alias
		}
		dir := os.join_path(project, mod.replace('.', os.path_separator))
		if os.is_dir(dir) && pref.get_v_files_from_dir_for_backend_target(dir, []string{}, 'c',
			prefs.target).len > 0 {
			return dir
		}
	}
	return prefs.get_module_path(mod, importer)
}

struct ParseCheckPass {
	ast             &flat.FlatAst = unsafe { nil }
	tc              types.TypeChecker
	parse_errs      []ScriptDiagnostic
	check_errs      []ScriptDiagnostic
	warnings        []ScriptDiagnostic
	parse_us        i64
	stdlib_image_us i64
	check_us        i64
	used_image      bool
}

fn run_parse_and_check(prefs &pref.Preferences, vroot string, host pref.Target, fname string, source string, user_files map[string]bool, needs_os bool, use_image bool) ParseCheckPass {
	parse_sw := time.new_stopwatch()
	mut p := parser.Parser.new(prefs)
	mut lib_files := map[string]bool{}
	mut img_us := i64(0)
	if use_image {
		img_sw := time.new_stopwatch()
		for mod_sub in if needs_os { ['builtin', 'os'] } else { ['builtin'] } {
			if iface := stdlib_module_interface(mod_sub) {
				vfile := '<stdlib:${mod_sub}>.vh'
				p.parse_text(vfile, iface)
				lib_files[vfile] = true
			}
		}
		img_us = img_sw.elapsed().microseconds()
	} else {
		for mod_sub in if needs_os { ['builtin', 'os'] } else { ['builtin'] } {
			for f in pref.get_v_files_from_dir_for_backend_target(os.join_path(vroot, 'vlib',
				mod_sub), []string{}, 'c', host) {
				if content := os.read_file(f) {
					p.parse_text(f, content)
					lib_files[f] = true
				}
			}
		}
	}
	p.a.user_code_start = p.a.nodes.len
	p.parse_text(fname, source)
	parse_us := parse_sw.elapsed().microseconds()
	parse_errs := collect_parser_diagnostics(p.diagnostics, user_files, false)
	if parse_errs.len > 0 {
		return ParseCheckPass{
			ast:             p.a
			parse_errs:      parse_errs
			parse_us:        parse_us
			stdlib_image_us: img_us
			used_image:      use_image
		}
	}
	mut warnings := collect_parser_diagnostics(p.diagnostics, user_files, true)
	check_sw := time.new_stopwatch()
	mut a := p.a
	mut tc := types.TypeChecker.new(a)
	tc.compiler_vroot, tc.diagnose_unknown_calls, tc.diagnostic_files = vroot, true, user_files.clone()
	tc.collect(a)
	if lib_files.len > 0 {
		tc.skip_library_bodies_for_reachability(lib_files, []string{}, false)
	}
	_ = tc.check_semantics_opt(false)
	tc.check_main_module_requirement(false)
	tc.warn_unhandled_result_calls()
	check_us := check_sw.elapsed().microseconds()
	check_errs := collect_checker_diagnostics(a, tc.errors, user_files, 'error', true)
	warnings << collect_checker_diagnostics(a, tc.notices, user_files, 'warning', false)
	return ParseCheckPass{
		ast:             a
		tc:              tc
		check_errs:      check_errs
		warnings:        warnings
		parse_us:        parse_us
		stdlib_image_us: img_us
		check_us:        check_us
		used_image:      use_image
	}
}

// prepare validates, parses, resolves, type-checks, and preflight-checks input for v.eval.
pub fn prepare(input SourceInput, config ProgramConfig) PrepareResult {
	total_sw := time.new_stopwatch()
	mut timings := PhaseTimings{}
	effective_vsh := input.is_vsh || input.canonical_path.ends_with('.vsh')
		|| input.logical_name.ends_with('.vsh')
	fname := if input.canonical_path.len > 0 {
		input.canonical_path
	} else if input.logical_name.len > 0 {
		input.logical_name
	} else if effective_vsh {
		'<stdin>.vsh'
	} else {
		'<stdin>.v'
	}
	if config.mode == .compile {
		return compile_req([FallbackReason{'forced_compile', fname, 1, 'compile mode'}], mut
			timings, total_sw, false)
	}
	if os.getenv('VFLAGS').len > 0 {
		return compile_req([FallbackReason{'vflags_set', fname, 1, 'non-empty VFLAGS'}], mut
			timings, total_sw, false)
	}
	if config.user_defines.len > 0 {
		return compile_req([FallbackReason{'user_defines', fname, 1, 'custom user_defines'}], mut
			timings, total_sw, false)
	}
	host := pref.host_target()
	if !target_matches_host(config.target, host) {
		return compile_req([FallbackReason{'foreign_target', fname, 1, 'non-host target'}], mut
			timings, total_sw, false)
	}
	if is_backend_specific_file(fname) || is_backend_specific_file(input.logical_name) {
		return compile_req([FallbackReason{'backend_specific_file', fname, 1, 'backend file'}], mut
			timings, total_sw, false)
	}
	resolve_sw := time.new_stopwatch()
	vroot := resolve_vroot(config)
	if vroot.len == 0 {
		timings.resolve_us = resolve_sw.elapsed().microseconds()
		return compile_req([FallbackReason{'missing_vroot', fname, 1, 'missing vroot'}], mut
			timings, total_sw, false)
	}
	mut prefs := pref.new_preferences()
	prefs.target, prefs.backend, prefs.vroot = host, 'c', vroot
	configure_effective_search_paths(mut prefs, config, vroot)
	base_dir := if input.canonical_path.len > 0 && os.exists(input.canonical_path) {
		os.dir(os.real_path(input.canonical_path))
	} else if input.base_dir.len > 0 {
		os.real_path(input.base_dir)
	} else if input.canonical_path.len > 0 && os.dir(input.canonical_path) != '.' {
		os.real_path(os.dir(input.canonical_path))
	} else {
		os.real_path(os.getwd())
	}
	importing_path := if input.canonical_path.len > 0 && os.exists(input.canonical_path) {
		os.real_path(input.canonical_path)
	} else {
		os.join_path(base_dir, os.base(fname))
	}
	prefs.module_resolution_root = base_dir
	if effective_vsh && !fname.ends_with('.vsh') {
		prefs.raw_vsh_file = os.real_path(fname)
	}
	timings.resolve_us = resolve_sw.elapsed().microseconds()

	pf_lex_sw := time.new_stopwatch()
	if r := source_check_restricted_syntax(prefs, input.source, fname) {
		timings.preflight_us = pf_lex_sw.elapsed().microseconds()
		return compile_req([r], mut timings, total_sw, false)
	}
	timings.preflight_us = pf_lex_sw.elapsed().microseconds()

	mut user_files := {
		fname: true
	}
	parse_sw := time.new_stopwatch()
	mut scan_p := parser.Parser.new(prefs)
	scan_p.parse_text(fname, input.source)
	scan_errs := collect_parser_diagnostics(scan_p.diagnostics, user_files, false)
	if scan_errs.len > 0 {
		timings.parse_us = parse_sw.elapsed().microseconds()
		return invalid_prog(scan_errs, mut timings, total_sw)
	}
	imp_sw := time.new_stopwatch()
	project := util.nearest_vmod_root(base_dir) or { '' }
	mut missing_diags, mut import_reasons, mut needs_os := []ScriptDiagnostic{}, []FallbackReason{}, effective_vsh
	for node in scan_p.a.nodes {
		if node.kind != .import_decl || node.value == 'builtin' {
			continue
		}
		mod := node.value
		mut line, mut col := 1, 1
		if sp := scan_p.a.source_position(node.pos) {
			line, col = sp.line, sp.column
		}
		resolved := script_module_path(prefs, mod, importing_path, project)
		if resolved.len == 0 {
			missing_diags << ScriptDiagnostic{fname, line, col, 'error', 'cannot find module `${mod}`'}
		} else if mod != 'os' {
			import_reasons << FallbackReason{'unadapted_module', fname, line, 'module `${mod}`'}
		} else if !is_canonical_vlib_dir(vroot, resolved, 'os') {
			import_reasons << FallbackReason{'shadowed_os_module', fname, line, 'non-stdlib `os`'}
		} else {
			needs_os = true
		}
	}
	if effective_vsh && missing_diags.len == 0 && import_reasons.len == 0 {
		os_dir := script_module_path(prefs, 'os', importing_path, project)
		if os_dir.len == 0 {
			import_reasons << FallbackReason{'unadapted_module', fname, 1, 'module `os` unavailable'}
		} else if !is_canonical_vlib_dir(vroot, os_dir, 'os') {
			import_reasons << FallbackReason{'shadowed_os_module', fname, 1, 'non-stdlib `os`'}
		}
	}
	timings.resolve_us += imp_sw.elapsed().microseconds()
	if missing_diags.len > 0 {
		timings.parse_us = parse_sw.elapsed().microseconds()
		return invalid_prog(missing_diags, mut timings, total_sw)
	}
	if import_reasons.len > 0 {
		timings.parse_us = parse_sw.elapsed().microseconds()
		return compile_req(import_reasons, mut timings, total_sw, false)
	}

	scan_parse_us := parse_sw.elapsed().microseconds()
	try_image := stdlib_image_compatible(config)
		&& !user_declares_non_main_top_level_symbol(scan_p.a)
	mut pass := run_parse_and_check(prefs, vroot, host, fname, input.source, user_files,
		needs_os, try_image)
	timings.parse_us = scan_parse_us + pass.parse_us
	timings.stdlib_image_us = pass.stdlib_image_us
	timings.check_us = pass.check_us
	if pass.parse_errs.len > 0 {
		return invalid_prog(pass.parse_errs, mut timings, total_sw)
	}
	if pass.used_image && pass.check_errs.len > 0 {
		live_pass := run_parse_and_check(prefs, vroot, host, fname, input.source, user_files,
			needs_os, false)
		timings.parse_us += live_pass.parse_us
		timings.stdlib_image_us = 0
		timings.check_us += live_pass.check_us
		if live_pass.parse_errs.len > 0 {
			return invalid_prog(live_pass.parse_errs, mut timings, total_sw)
		}
		pass = live_pass
	}
	if pass.check_errs.len > 0 {
		return invalid_prog(pass.check_errs, mut timings, total_sw)
	}

	mut a := pass.ast
	if effective_vsh {
		for node in a.nodes[a.user_code_start..] {
			if node.kind == .module_decl && node.value != 'main' {
				mut line, mut col := 1, 1
				if sp := a.source_position(node.pos) {
					line, col = sp.line, sp.column
				}
				return invalid_prog([
					ScriptDiagnostic{fname, line, col, 'error', 'script module must be `main`, not `${node.value}`'},
				], mut timings, total_sw)
			}
		}
	}
	pf_sw := time.new_stopwatch()
	mut reasons := preflight_check(a, &pass.tc, user_files, effective_vsh)
	for node in a.nodes[a.user_code_start..] {
		if node.kind == .fn_decl && node.value == 'cleanup' && !node.is_static_type_method()
			&& !fn_has_params(a, node) {
			line := if sp := a.source_position(node.pos) { sp.line } else { 1 }
			reasons << FallbackReason{'unsupported_construct', fname, line, 'lifecycle hook `cleanup`'}
		}
	}
	timings.preflight_us += pf_sw.elapsed().microseconds()
	if reasons.len > 0 {
		return compile_req(reasons, mut timings, total_sw, true)
	}
	for mut node in a.nodes {
		if node.kind == .file && node.value !in user_files {
			node.children_count = 0
		}
	}
	timings.total_us = total_sw.elapsed().microseconds()
	return PrepareResult(CheckedProgram{a, prefs, [fname], pass.warnings, timings, pass.used_image})
}
