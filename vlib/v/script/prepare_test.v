module script

import os
import time
import v.eval
import v.pref

fn prepare_result_kind(res PrepareResult) string {
	return match res {
		CheckedProgram { 'CheckedProgram' }
		CompileRequired { 'CompileRequired' }
		InvalidProgram { 'InvalidProgram' }
	}
}

fn test_resolver_vroot_paired_v_canonical_and_search_paths() {
	vroot := resolve_vroot(ProgramConfig{})
	assert vroot != ''
	assert is_valid_vroot(vroot)
	assert resolve_vroot(ProgramConfig{ vroot: vroot }) == os.real_path(vroot)
	assert resolve_vroot(ProgramConfig{ vroot: os.join_path(vroot, '__no_such_vroot__') }) == ''
	vexe := resolve_paired_v_exe(ProgramConfig{ vroot: vroot })
	assert vexe != ''
	assert resolve_paired_v_exe(ProgramConfig{ vroot: os.join_path(vroot, '__no_such_vroot__') }) == ''
	assert resolve_paired_v_exe(ProgramConfig{ paired_v_exe: os.join_path(vroot, '__no_such_v__') }) == ''
	fake_v := os.join_path(os.vtmp_dir(), 'v_script_fake_v_${os.getpid()}')
	os.write_file(fake_v, '#!/bin/sh\nexit 0\n') or { panic(err) }
	$if !windows {
		os.chmod(fake_v, 0o755) or { panic(err) }
	}
	old_vexe := os.getenv('VEXE')
	old_vroot := os.getenv('VROOT')
	os.setenv('VEXE', fake_v, true)
	fake_vroot := os.join_path(os.vtmp_dir(), 'v_script_fake_vroot_${os.getpid()}_${time.now().unix_nano()}')
	os.mkdir_all(os.join_path(fake_vroot, 'vlib', 'builtin')) or { panic(err) }
	os.mkdir_all(os.join_path(fake_vroot, 'vlib', 'os')) or { panic(err) }
	os.write_file(os.join_path(fake_vroot, 'vlib', 'builtin', 'builtin.v'), 'module builtin\n') or {
		panic(err)
	}
	defer {
		os.rm(fake_v) or {}
		os.rmdir_all(fake_vroot) or {}
		if old_vexe.len > 0 {
			os.setenv('VEXE', old_vexe, true)
		} else {
			os.unsetenv('VEXE')
		}
		if old_vroot.len > 0 {
			os.setenv('VROOT', old_vroot, true)
		} else {
			os.unsetenv('VROOT')
		}
	}
	assert resolve_paired_v_exe(ProgramConfig{ vroot: vroot }) == vexe
	assert resolve_vroot(ProgramConfig{ paired_v_exe: vexe }) == os.real_path(vroot)
	// Explicit vroot lacking a v binary must return '' rather than falling back to ambient VEXE/PATH.
	os.setenv('VEXE', vexe, true)
	assert resolve_vroot(ProgramConfig{ vroot: fake_vroot }) == os.real_path(fake_vroot)
	assert resolve_paired_v_exe(ProgramConfig{ vroot: fake_vroot }) == ''
	// Explicit vroot whose v binary is a symlink to another install must also return ''.
	$if !windows {
		fake_v_link := os.join_path(fake_vroot, 'v')
		os.symlink(vexe, fake_v_link) or { panic(err) }
		assert resolve_paired_v_exe(ProgramConfig{ vroot: fake_vroot }) == ''
		os.rm(fake_v_link) or {}
	}
	// Discovery mode must refuse mismatched VROOT vs VEXE pairs.
	os.setenv('VROOT', fake_vroot, true)
	assert resolve_vroot(ProgramConfig{}) == os.real_path(fake_vroot)
	assert resolve_paired_v_exe(ProgramConfig{}) == ''
	os.unsetenv('VROOT')
	assert resolve_paired_v_exe(ProgramConfig{}) == vexe
	assert is_canonical_vlib_dir(vroot, os.join_path(vroot, 'vlib', 'os'), 'os')
	assert !is_canonical_vlib_dir(vroot, os.join_path(vroot, 'vlib', 'builtin'), 'os')
	assert !is_canonical_vlib_dir(vroot, os.join_path(vroot, 'vlib', 'os'), '../os')
	mut prefs := pref.new_preferences()
	configure_effective_search_paths(mut prefs, ProgramConfig{
		module_search_paths: ['@vlib', '@vmodules', '@vroot/examples']
	}, vroot)
	assert os.join_path(vroot, 'vlib') in prefs.module_search_paths
	assert '${vroot}/examples' in prefs.module_search_paths
	for vm in os.vmodules_paths() {
		assert vm in prefs.module_search_paths
	}
}

fn test_prepare_admits_pure_os_vsh_extensionless_and_forwards_warnings() {
	vroot := resolve_vroot(ProgramConfig{})
	assert vroot != ''
	old_vflags := os.getenv('VFLAGS')
	os.unsetenv('VFLAGS')
	defer {
		if old_vflags.len > 0 {
			os.setenv('VFLAGS', old_vflags, true)
		}
	}
	cfg := ProgramConfig{
		vroot: vroot
	}
	// Pure .v program executes with detached stdlib roots and exact output.
	res1 := prepare(SourceInput{
		source:       'fn main() {\n\tprintln("hi:\${1 + 2}")\n}\n'
		logical_name: 'pure.v'
	}, cfg)
	match res1 {
		CheckedProgram {
			assert res1.user_files == ['pure.v']
			assert res1.warnings.len == 0
			for node in res1.ast.nodes {
				if node.kind == .file && node.value != 'pure.v' {
					assert node.children_count == 0
				}
			}
			out, stdout, stderr := execute_captured(&res1, eval.ExecutionContext{
				args:           ['pure.v']
				capture_output: true
			})
			assert out.kind == .ok
			assert stdout == 'hi:3\n'
			assert stderr == ''
		}
		else {
			assert false, 'expected CheckedProgram for pure.v, got ${res1}'
		}
	}
	// Explicit import os + os.args + partial host target metadata preserved.
	host := pref.host_target()
	res2 := prepare(SourceInput{
		source:       'import os\nfn main() {\n\trest := os.args[1..]\n\tprintln("\${os.base("/a/b/c.v")}:\${rest.join(",")}")\n}\n'
		logical_name: 'with_os.v'
	}, ProgramConfig{
		vroot:  vroot
		target: pref.Target{
			os: host.os
		}
	})
	match res2 {
		CheckedProgram {
			assert res2.prefs.target == host
			out, stdout, _ := execute_captured(&res2, eval.ExecutionContext{
				args:           ['with_os.v', 'p', 'q']
				capture_output: true
			})
			assert out.kind == .ok
			assert stdout == 'c.v:p,q\n'
		}
		else {
			assert false, 'expected CheckedProgram for with_os.v, got ${res2}'
		}
	}
	// Extensionless .vsh script with shebang runs top-level statements via raw_vsh_file.
	res3 := prepare(SourceInput{
		source:       '#!/usr/bin/env -S v run\nprintln(os.base("/x/y/extless"))\n'
		logical_name: 'extless_tool'
		is_vsh:       true
	}, cfg)
	match res3 {
		CheckedProgram {
			out, stdout, _ := execute_captured(&res3, eval.ExecutionContext{
				args:           ['extless_tool']
				capture_output: true
			})
			assert out.kind == .ok
			assert stdout == 'extless\n'
		}
		else {
			assert false, 'expected CheckedProgram for extensionless vsh, got ${res3}'
		}
	}
	// Unhandled Result call warning is forwarded in CheckedProgram.warnings.
	res4 := prepare(SourceInput{
		source:       'import os\nfn helper() !int { return 1 }\nfn main() {\n\thelper()\n\tprintln(os.base("/k/m"))\n}\n'
		logical_name: 'warn_unhandled.v'
	}, cfg)
	match res4 {
		CheckedProgram {
			assert res4.warnings.len > 0, 'expected unhandled Result warning'
		}
		else {
			assert false, 'expected CheckedProgram with warning, got ${res4}'
		}
	}
	// Unused import warning is forwarded in CheckedProgram.warnings.
	res5 := prepare(SourceInput{
		source:       'import os\nfn main() {\n\tprintln(1)\n}\n'
		logical_name: 'warn_unused_os.v'
	}, cfg)
	match res5 {
		CheckedProgram {
			assert res5.warnings.any(it.message.contains("module 'os' is imported but never used")), 'expected unused os import warning, got ${res5.warnings}'
		}
		else {
			assert false, 'expected CheckedProgram with unused import warning, got ${res5}'
		}
	}
	// Struct method named cleanup() is still admitted (only parameterless top-level fn cleanup() is a lifecycle hook).
	res6 := prepare(SourceInput{
		source:       'struct Box {}\nfn (b Box) cleanup() { println("method_ok") }\nfn main() {\n\tb := Box{}\n\tb.cleanup()\n}\n'
		logical_name: 'method_cleanup.v'
	}, cfg)
	match res6 {
		CheckedProgram {
			out, stdout, _ := execute_captured(&res6, eval.ExecutionContext{
				args:           ['method_cleanup.v']
				capture_output: true
			})
			assert out.kind == .ok
			assert stdout == 'method_ok\n'
		}
		else {
			assert false, 'expected CheckedProgram for struct method cleanup, got ${prepare_result_kind(res6)}'
		}
	}
	// Parameterized top-level fn cleanup(value int) is an ordinary function and remains admitted.
	res7 := prepare(SourceInput{
		source:       'fn cleanup(value int) {\n\tprintln(value)\n}\nfn main() {\n\tcleanup(7)\n}\n'
		logical_name: 'param_cleanup.v'
	}, cfg)
	match res7 {
		CheckedProgram {
			out, stdout, _ := execute_captured(&res7, eval.ExecutionContext{
				args:           ['param_cleanup.v']
				capture_output: true
			})
			assert out.kind == .ok
			assert stdout == '7\n'
		}
		else {
			assert false, 'expected CheckedProgram for parameterized cleanup, got ${prepare_result_kind(res7)}'
		}
	}
}

fn test_prepare_refuses_config_env_target_files_shadow_os_and_unadapted_modules() {
	vroot := resolve_vroot(ProgramConfig{})
	assert vroot != ''
	host := pref.host_target()
	base_src := 'fn main() { println("ok") }\n'
	old_vflags := os.getenv('VFLAGS')
	os.unsetenv('VFLAGS')
	defer {
		if old_vflags.len > 0 {
			os.setenv('VFLAGS', old_vflags, true)
		} else {
			os.unsetenv('VFLAGS')
		}
	}
	// Explicit compile mode.
	assert prepare(SourceInput{ source: base_src, logical_name: 'a.v' }, ProgramConfig{
		vroot: vroot
		mode:  .compile
	}) is CompileRequired
	// Non-empty VFLAGS refused unconditionally without shadow-parsing.
	os.setenv('VFLAGS', '-prod', true)
	r_vflags := prepare(SourceInput{ source: base_src, logical_name: 'a.v' }, ProgramConfig{
		vroot: vroot
	})
	os.unsetenv('VFLAGS')
	assert r_vflags is CompileRequired
	assert (r_vflags as CompileRequired).reasons[0].kind == 'vflags_set'
	// Non-empty user_defines refused unconditionally.
	r_def := prepare(SourceInput{ source: base_src, logical_name: 'a.v' }, ProgramConfig{
		vroot:        vroot
		user_defines: ['demo']
	})
	assert r_def is CompileRequired
	assert (r_def as CompileRequired).reasons[0].kind == 'user_defines'
	// Missing/invalid vroot refused cleanly.
	r_vroot := prepare(SourceInput{ source: base_src, logical_name: 'a.v' }, ProgramConfig{
		vroot: os.join_path(vroot, '__missing_vroot__')
	})
	assert r_vroot is CompileRequired
	assert (r_vroot as CompileRequired).reasons[0].kind == 'missing_vroot'
	// All 6 pref.Target fields validated against host.
	foreign_targets := [
		pref.Target{
			os: if host.os == 'linux' { 'macos' } else { 'linux' }
		},
		pref.Target{
			arch: if host.arch == 'amd64' { 'arm64' } else { 'amd64' }
		},
		pref.Target{
			abi: 'foreign_abi'
		},
		pref.Target{
			endian: if host.endian == 'little' { 'big' } else { 'little' }
		},
		pref.Target{
			pointer_bits: if host.pointer_bits == 64 { 32 } else { 64 }
		},
		pref.Target{
			object_format: 'foreign_fmt'
		},
	]
	for ft in foreign_targets {
		r_ft := prepare(SourceInput{ source: base_src, logical_name: 'a.v' }, ProgramConfig{
			vroot:  vroot
			target: ft
		})
		assert r_ft is CompileRequired, 'expected CompileRequired for target ${ft}'
		assert (r_ft as CompileRequired).reasons[0].kind == 'foreign_target'
	}
	// Backend-specific entry files (.c.v, .js.v, .c.vsh, .js.vsh) refused.
	for bname in ['entry.c.v', 'entry.js.v', 'entry.c.vsh', 'entry.js.vsh'] {
		r_be := prepare(SourceInput{ source: base_src, logical_name: bname }, ProgramConfig{
			vroot: vroot
		})
		assert r_be is CompileRequired
		assert (r_be as CompileRequired).reasons[0].kind == 'backend_specific_file'
	}
	// Non-builtin/os module import returns CompileRequired.
	r_mod := prepare(SourceInput{
		source:       'import strings\nfn main() { println(strings.repeat(`a`, 2)) }\n'
		logical_name: 'str_mod.v'
	}, ProgramConfig{
		vroot: vroot
	})
	assert r_mod is CompileRequired
	assert (r_mod as CompileRequired).reasons[0].kind == 'unadapted_module'
	// Local ./os module shadowing canonical vlib/os returns CompileRequired.
	tmp := os.join_path(os.vtmp_dir(), 'v_script_prep_${os.getpid()}_${time.now().unix_nano()}')
	os.mkdir_all(os.join_path(tmp, 'os'))!
	defer {
		os.rmdir_all(tmp) or {}
	}
	os.write_file(os.join_path(tmp, 'os', 'os.v'), 'module os\npub fn base(p string) string { return "shadow" }\n')!
	shadow_file := os.join_path(tmp, 'app.v')
	os.write_file(shadow_file, 'import os\nfn main() { println(os.base("/a/b")) }\n')!
	r_sh := prepare(SourceInput{
		source:         'import os\nfn main() { println(os.base("/a/b")) }\n'
		logical_name:   'app.v'
		canonical_path: shadow_file
		base_dir:       tmp
	}, ProgramConfig{
		vroot: vroot
	})
	assert r_sh is CompileRequired
	assert (r_sh as CompileRequired).reasons[0].kind == 'shadowed_os_module'
	// Implicit vsh os shadow also returns CompileRequired.
	r_sh_vsh := prepare(SourceInput{
		source:       'println(os.base("/a/b"))\n'
		logical_name: 'app.vsh'
		base_dir:     tmp
		is_vsh:       true
	}, ProgramConfig{
		vroot: vroot
	})
	assert r_sh_vsh is CompileRequired
	assert (r_sh_vsh as CompileRequired).reasons[0].kind == 'shadowed_os_module'
	// The project also shadows the adapter for scripts in a subdirectory.
	os.write_file(os.join_path(tmp, 'v.mod'), "Module {\n	name: 'shadow'\n}\n")!
	scripts := os.join_path(tmp, 'scripts')
	os.mkdir_all(scripts)!
	for entry in ['nested.v', 'nested.vsh'] {
		src := if entry.ends_with('.vsh') {
			'println(os.base("/a/b"))\n'
		} else {
			'import os\nfn main() { println(os.base("/a/b")) }\n'
		}
		path := os.join_path(scripts, entry)
		os.write_file(path, src)!
		nested := prepare(SourceInput{ source: src, canonical_path: path }, ProgramConfig{ vroot: vroot })
		assert nested is CompileRequired
		assert (nested as CompileRequired).reasons[0].kind == 'shadowed_os_module'
	}
	// Valid program rejected by AST/type preflight returns CompileRequired with semantically_checked == true.
	r_pf := prepare(SourceInput{
		source:       'fn main() {\n\tmut a := [1]\n\tb := a\n\ta[0] = 2\n\tprintln(b[0])\n}\n'
		logical_name: 'alias.v'
	}, ProgramConfig{
		vroot: vroot
	})
	assert r_pf is CompileRequired
	assert (r_pf as CompileRequired).semantically_checked
	// Lifecycle hook fn cleanup() is not executed by v.eval and must return CompileRequired.
	r_cleanup := prepare(SourceInput{
		source:       'fn init() { println("init") }\nfn cleanup() { println("cleanup") }\nfn main() { println("main") }\n'
		logical_name: 'lifecycle.v'
	}, ProgramConfig{
		vroot: vroot
	})
	assert r_cleanup is CompileRequired
	assert (r_cleanup as CompileRequired).semantically_checked
	assert (r_cleanup as CompileRequired).reasons.any(it.kind == 'unsupported_construct'
		&& it.message.contains('cleanup'))
}

fn test_prepare_reports_invalid_programs_for_syntax_type_module_and_missing_imports() {
	vroot := resolve_vroot(ProgramConfig{})
	assert vroot != ''
	old_vflags := os.getenv('VFLAGS')
	os.unsetenv('VFLAGS')
	defer {
		if old_vflags.len > 0 {
			os.setenv('VFLAGS', old_vflags, true)
		}
	}
	cfg := ProgramConfig{
		vroot: vroot
	}
	invalid_cases := {
		'syntax_error.v':             'fn main() { if }\n'
		'type_error.v':               'fn main() {\n\tx := 1 + "bad"\n\tprintln(x)\n}\n'
		'non_main_mod.v':             'module mylib\npub fn add(a int, b int) int { return a + b }\n'
		'non_main_mod.vsh':           'module mylib\nfn main() { println(1) }\n'
		'missing_import.v':           'import nonexistent_script_mod_xyz\nfn main() { println(1) }\n'
		'mixed_missing.v':            'import strings\nimport nonexistent_script_mod_xyz\nfn main() { println(1) }\n'
		'selective_builtin_import.v': 'import os { int }\nfn main() { println(1) }\n'
		'selective_missing_symbol.v': 'import os { nonexistent_script_symbol }\nfn main() { println(1) }\n'
		'selective_missing_type.v':   'import os { NonexistentScriptType }\nfn main() { println(1) }\n'
	}
	for lname, src in invalid_cases {
		res := prepare(SourceInput{
			source:       src
			logical_name: lname
			is_vsh:       lname.ends_with('.vsh')
		}, cfg)
		assert res is InvalidProgram, 'expected InvalidProgram for ${lname}, got ${prepare_result_kind(res)}'
		assert (res as InvalidProgram).diagnostics.len > 0
	}
}
