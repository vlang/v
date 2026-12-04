module script

import os
import v.pref

// is_valid_vroot reports whether dir contains a canonical V stdlib (vlib/builtin and vlib/os).
pub fn is_valid_vroot(dir string) bool {
	return dir.len > 0 && os.is_dir(dir)
		&& os.is_file(os.join_path(dir, 'vlib', 'builtin', 'builtin.v'))
		&& os.is_dir(os.join_path(dir, 'vlib', 'os'))
}

fn find_vroot_from_path(path string) string {
	if path.len == 0 || (!os.is_dir(path) && !os.is_file(path)) {
		return ''
	}
	mut cur := if os.is_dir(path) { os.real_path(path) } else { os.dir(os.real_path(path)) }
	for _ in 0 .. 12 {
		if is_valid_vroot(cur) {
			return os.real_path(cur)
		}
		parent := os.dir(cur)
		if parent == cur {
			break
		}
		cur = parent
	}
	return ''
}

fn is_usable_v_exe(path string) bool {
	if path.len == 0 || !os.is_file(path) {
		return false
	}
	$if windows {
		return true
	} $else {
		return os.is_executable(path)
	}
}

// resolve_vroot locates the canonical V toolchain root for config.
pub fn resolve_vroot(config ProgramConfig) string {
	if config.vroot.len > 0 {
		return if is_valid_vroot(config.vroot) { os.real_path(config.vroot) } else { '' }
	}
	for cand in [config.paired_v_exe, os.getenv('VROOT'), os.getenv('VEXE'), os.executable(),
		@VEXEROOT] {
		found := find_vroot_from_path(cand)
		if found.len > 0 {
			return found
		}
	}
	return ''
}

// resolve_paired_v_exe locates the paired V compiler executable for config.
pub fn resolve_paired_v_exe(config ProgramConfig) string {
	if config.paired_v_exe.len > 0 {
		return if is_usable_v_exe(config.paired_v_exe) {
			os.real_path(config.paired_v_exe)
		} else {
			''
		}
	}
	vname := $if windows { 'v.exe' } $else { 'v' }
	expected_vroot := resolve_vroot(config)
	if expected_vroot.len == 0 {
		return ''
	}
	if config.vroot.len > 0 {
		cand := os.join_path(expected_vroot, vname)
		return if is_usable_v_exe(cand) && find_vroot_from_path(cand) == expected_vroot {
			os.real_path(cand)
		} else {
			''
		}
	}
	for cand in [os.getenv('VEXE'), os.join_path(expected_vroot, vname),
		os.find_abs_path_of_executable('v') or { '' }] {
		if is_usable_v_exe(cand) && find_vroot_from_path(cand) == expected_vroot {
			return os.real_path(cand)
		}
	}
	return ''
}

// is_canonical_vlib_dir reports whether dir resolves to <vroot>/vlib/<mod>.
pub fn is_canonical_vlib_dir(vroot string, dir string, mod string) bool {
	if vroot.len == 0 || dir.len == 0 || mod.len == 0 || mod.contains('..') || mod.contains('/')
		|| mod.contains('\\') {
		return false
	}
	expected := os.join_path(os.real_path(vroot), 'vlib', mod.replace('.', os.path_separator))
	return os.is_dir(expected) && os.is_dir(dir) && os.real_path(dir) == os.real_path(expected)
}

// configure_effective_search_paths expands config.module_search_paths via v.pref.
pub fn configure_effective_search_paths(mut prefs pref.Preferences, config ProgramConfig, vroot string) {
	mut out := []string{}
	for spec in config.module_search_paths {
		for p in pref.expand_module_search_paths(spec, vroot) {
			if p.len > 0 && p !in out {
				out << p
			}
		}
	}
	prefs.module_search_paths = out
}
