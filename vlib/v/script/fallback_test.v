module script

import os
import v.pref

fn fallback_test_config() ProgramConfig {
	return ProgramConfig{
		vroot:        @VEXEROOT
		paired_v_exe: @VEXE
	}
}

fn test_build_paired_v_command_and_safe_snapshot_names() {
	host := pref.host_target()
	other_os := if host.os == 'linux' { 'macos' } else { 'linux' }
	other_arch := if host.arch == 'amd64' { 'arm64' } else { 'amd64' }

	// Validated host target always passes explicit -os/-arch (overriding ambient VFLAGS); plain .vsh omits -raw-vsh-tmp-prefix.
	host_cmd := build_paired_v_command('/fake/v', 'build', SourceInput{
		canonical_path: '/tmp/a.vsh'
		is_vsh:         true
	}, ProgramConfig{
		target:       host
		user_defines: ['alpha', 'beta=2']
	}, '/tmp/a.vsh', false, '/tmp/out')
	assert host_cmd == ['/fake/v', 'build', '-os', host.os, '-arch', host.arch, '-d', 'alpha',
		'-d', 'beta=2', '-o', '/tmp/out', '/tmp/a.vsh']

	// Foreign os with host arch (e.g. linux/arm64 on macos/arm64) still passes explicit -arch.
	foreign_same_arch := build_paired_v_command('/fake/v', '-check', SourceInput{
		logical_name: 'a.v'
	}, ProgramConfig{
		target: pref.Target{
			os:   other_os
			arch: host.arch
		}
	}, '/tmp/work/a.v', false, '')
	assert foreign_same_arch == ['/fake/v', '-check', '-os', other_os, '-arch', host.arch,
		'/tmp/work/a.v']

	// Foreign os/arch and extensionless .vsh emit -os, -arch, and -raw-vsh-tmp-prefix.
	foreign_cmd := build_paired_v_command('/fake/v', '-check', SourceInput{
		logical_name: 'mytool'
		is_vsh:       true
	}, ProgramConfig{
		target:              pref.Target{
			os:   other_os
			arch: other_arch
		}
		module_search_paths: ['/custom/mods', '@vlib', '@vroot/examples']
	}, '/tmp/work/mytool', false, '')
	assert foreign_cmd == ['/fake/v', '-check', '-os', other_os, '-arch', other_arch, '-path',
		'${os.abs_path('/custom/mods')}|@vlib|@vroot/examples', '-raw-vsh-tmp-prefix', 'vsh_raw_',
		'/tmp/work/mytool']

	// Materialized snapshot inside a v.mod tree puts v.mod root first, then base, @vlib, @vmodules (matching v build).
	tmp := os.join_path(os.vtmp_dir(), 'v_script_fb_cmd_${os.getpid()}')
	os.rmdir_all(tmp) or {}
	sub := os.join_path(tmp, 'nested', 'dir')
	os.mkdir_all(sub) or { panic(err) }
	defer {
		os.rmdir_all(tmp) or {}
	}
	os.write_file(os.join_path(tmp, 'v.mod'), "Module {\n\tname: 'demo'\n}\n") or { panic(err) }
	snap_cmd := build_paired_v_command('/fake/v', 'build', SourceInput{
		base_dir:  sub
		is_inline: true
	}, ProgramConfig{}, '/tmp/work/entry.v', true, '/tmp/work/bin')
	path_idx := snap_cmd.index('-path')
	assert path_idx >= 0 && path_idx + 1 < snap_cmd.len
	parts := snap_cmd[path_idx + 1].split('|')
	assert parts == [os.real_path(tmp), os.real_path(sub), '@vlib', '@vmodules'], parts.str()

	// Explicit module_search_paths split on '|' and os.path_delimiter, preserve leading/trailing spaces, and keep v.mod root first.
	sep := os.path_delimiter
	explicit_cmd := build_paired_v_command('/fake/v', 'build', SourceInput{
		base_dir:  sub
		is_inline: true
	}, ProgramConfig{
		module_search_paths: [' rel_a ${sep}@vlib|rel_b']
	}, '/tmp/work/entry.v', true, '/tmp/work/bin')
	exp_idx := explicit_cmd.index('-path')
	assert exp_idx >= 0
	assert explicit_cmd[exp_idx + 1] == '${os.real_path(tmp)}|${os.real_path(sub)}|${os.abs_path(' rel_a ')}|@vlib|${os.abs_path('rel_b')}'

	// Safe snapshot basename normalization.
	assert safe_snapshot_filename(SourceInput{ canonical_path: '/a/b/deploy.vsh', is_vsh: true },
		true) == 'deploy.vsh'
	assert safe_snapshot_filename(SourceInput{ canonical_path: '/a/b/mytool', is_vsh: true },
		true) == 'mytool'
	assert safe_snapshot_filename(SourceInput{ logical_name: 'runme', is_vsh: true },
		true) == 'runme'
	assert safe_snapshot_filename(SourceInput{ canonical_path: '/a/b/app.c.v' }, false) == 'app.c.v'
	assert safe_snapshot_filename(SourceInput{ logical_name: 'plain.v' }, false) == 'plain.v'
	for bad in ['.', '..', '-evil.v', '<stdin>.v', 'a:b.v', '../escape.v', 'dir\\bad.v', 'notes.txt',
		'.v', ''] {
		assert safe_snapshot_filename(SourceInput{ logical_name: bad }, false) == 'entry.v', bad
	}
	for bad_vsh in ['.', '..', '-evil', '<stdin>.vsh', 'a:b.vsh', '../escape.vsh', 'dir\\bad.vsh',
		'wrong.v', 'notes.txt', '.vsh', ''] {
		assert safe_snapshot_filename(SourceInput{ logical_name: bad_vsh, is_vsh: true },
			true) == 'entry.vsh', bad_vsh
	}
}

fn test_fallback_refuses_missing_vexe_and_unrepresentable_or_foreign_targets() {
	src := SourceInput{
		source:    'println(1)\n'
		is_inline: true
	}

	// Missing paired compiler executable returns infra FallbackCompileError.
	missing_cfg := ProgramConfig{
		vroot:        @VEXEROOT
		paired_v_exe: os.join_path(os.vtmp_dir(), 'definitely_missing_v_${os.getpid()}')
	}
	if _, _ := check_with_paired_compiler(src, missing_cfg) {
		assert false, 'expected check failure for missing paired_v_exe'
	} else {
		assert err is FallbackCompileError
		if err is FallbackCompileError {
			assert err.is_infra
		}
	}
	if _ := run_with_paired_compiler(src, missing_cfg) {
		assert false, 'expected run failure for missing paired_v_exe'
	} else {
		assert err is FallbackCompileError
		if err is FallbackCompileError {
			assert err.is_infra
		}
	}

	// Non-executable plain text file returns infra FallbackCompileError on all OSes.
	plain_txt := os.join_path(os.vtmp_dir(), 'v_script_non_exec_${os.getpid()}.txt')
	os.write_file(plain_txt, 'not a compiler\n') or { panic(err) }
	$if !windows {
		os.chmod(plain_txt, 0o644) or { panic(err) }
	}
	defer {
		os.rm(plain_txt) or {}
	}
	non_exec_cfg := ProgramConfig{
		vroot:        @VEXEROOT
		paired_v_exe: plain_txt
	}
	if _, _ := check_with_paired_compiler(src, non_exec_cfg) {
		assert false, 'expected non-executable check refusal'
	} else {
		assert err is FallbackCompileError
		if err is FallbackCompileError {
			assert err.is_infra
		}
	}
	if _ := run_with_paired_compiler(src, non_exec_cfg) {
		assert false, 'expected non-executable run refusal'
	} else {
		assert err is FallbackCompileError
		if err is FallbackCompileError {
			assert err.is_infra
		}
	}

	// Unrepresentable target fields (abi, endian, pointer_bits, object_format) refused in both check and run.
	host := pref.host_target()
	bad_targets := [
		pref.Target{ os: host.os, arch: host.arch, abi: 'musl' },
		pref.Target{
			os:     host.os
			arch:   host.arch
			endian: if host.endian == 'little' {
				'big'
			} else {
				'little'
			}
		},
		pref.Target{
			os:           host.os
			arch:         host.arch
			pointer_bits: if host.pointer_bits == 64 {
				32
			} else {
				64
			}
		},
		pref.Target{
			os:            host.os
			arch:          host.arch
			object_format: if host.object_format == 'elf' {
				'coff'
			} else {
				'elf'
			}
		},
		pref.Target{ os: 'not_an_os', arch: host.arch },
		pref.Target{ os: host.os, arch: 'not_an_arch' },
	]
	for bad_t in bad_targets {
		bad_cfg := ProgramConfig{
			vroot:        @VEXEROOT
			paired_v_exe: @VEXE
			target:       bad_t
		}
		if _, _ := check_with_paired_compiler(src, bad_cfg) {
			assert false, 'expected check refusal for ${bad_t}'
		} else {
			assert err is FallbackCompileError
			if err is FallbackCompileError {
				assert err.is_infra
			}
		}
		if _ := run_with_paired_compiler(src, bad_cfg) {
			assert false, 'expected run refusal for ${bad_t}'
		} else {
			assert err is FallbackCompileError
			if err is FallbackCompileError {
				assert err.is_infra
			}
		}
	}

	// Foreign os/arch: run_with_paired_compiler refuses with is_infra, check_with_paired_compiler validates exact requested target.
	other_os := if host.os == 'linux' { 'macos' } else { 'linux' }
	other_arch := if host.arch == 'amd64' { 'arm64' } else { 'amd64' }
	foreign_target := pref.target_from(other_os, host.arch) or { panic(err) }
	foreign_cfg := ProgramConfig{
		vroot:        @VEXEROOT
		paired_v_exe: @VEXE
		target:       foreign_target
	}
	if _ := run_with_paired_compiler(src, foreign_cfg) {
		assert false, 'expected run refusal for foreign target'
	} else {
		assert err is FallbackCompileError
		if err is FallbackCompileError {
			assert err.is_infra
		}
	}
	arch_src := SourceInput{
		source:    'fn main() {\n\t\$if ${other_arch} { missing_on_${other_arch}() }\n}\n'
		is_inline: true
	}
	chk_rc, chk_out := check_with_paired_compiler(arch_src, foreign_cfg) or {
		panic('unexpected cross-target check error: ${err}')
	}
	assert chk_rc == 0, chk_out

	// Ambient VFLAGS='-os <other_os>' must not override explicit/default host target check.
	old_vflags := os.getenv('VFLAGS')
	os.setenv('VFLAGS', '-os ${other_os}', true)
	defer {
		if old_vflags.len > 0 {
			os.setenv('VFLAGS', old_vflags, true)
		} else {
			os.unsetenv('VFLAGS')
		}
	}
	host_guard_src := SourceInput{
		source:    'fn main() {\n\t\$if ${other_os} { missing_on_${other_os}() }\n}\n'
		is_inline: true
	}
	h_rc, h_out := check_with_paired_compiler(host_guard_src, fallback_test_config()) or {
		panic('unexpected host check error with VFLAGS: ${err}')
	}
	assert h_rc == 0, h_out

	// Compiler exiting 0 without producing out_bin returns infra FallbackCompileError.
	$if !windows {
		noop_v := os.join_path(os.vtmp_dir(), 'v_script_noop_v_${os.getpid()}')
		os.write_file(noop_v, '#!/bin/sh\nexit 0\n') or { panic(err) }
		os.chmod(noop_v, 0o755) or { panic(err) }
		defer {
			os.rm(noop_v) or {}
		}
		if _ := run_with_paired_compiler(src, ProgramConfig{
			vroot:        @VEXEROOT
			paired_v_exe: noop_v
		}) {
			assert false, 'expected infra failure when compiler produces no binary'
		} else {
			assert err is FallbackCompileError
			if err is FallbackCompileError {
				assert err.is_infra
			}
		}
	}
}

fn test_fallback_direct_file_runs_once_and_preserves_embed_vmod_and_raw_vsh() {
	cfg := fallback_test_config()
	tmp := os.join_path(os.vtmp_dir(), 'v_script_fb_direct_${os.getpid()}')
	os.rmdir_all(tmp) or {}
	sub := os.join_path(tmp, 'scripts')
	mod_dir := os.join_path(tmp, 'greeter')
	os.mkdir_all(sub) or { panic(err) }
	os.mkdir_all(mod_dir) or { panic(err) }
	defer {
		os.rmdir_all(tmp) or {}
	}
	os.write_file(os.join_path(tmp, 'v.mod'), "Module {\n\tname: 'fb_demo'\n}\n") or { panic(err) }
	os.write_file(os.join_path(mod_dir, 'greeter.v'), "module greeter\n\npub fn hello() string {\n\treturn 'from_vmod'\n}\n") or {
		panic(err)
	}
	os.write_file(os.join_path(sub, 'payload.txt'), 'embedded_ok') or { panic(err) }

	// 1. .vsh file with side-effect counter, $embed_file, @FILE, v.mod import, literal args, exit(7).
	marker := os.join_path(tmp, 'runs.log')
	out_file := os.join_path(tmp, 'direct_out.txt')
	marker_v := marker.replace('\\', '/')
	out_v := out_file.replace('\\', '/')
	vsh_path := os.join_path(sub, 'once.vsh')
	vsh_src := "import greeter\n\nconst embedded = \$embed_file('payload.txt')\n\nmut prev := ''\nif exists('${marker_v}') {\n\tprev = read_file('${marker_v}') or { '' }\n}\nwrite_file('${marker_v}', prev + 'X')!\nwrite_file('${out_v}', greeter.hello() + '|' + embedded.to_string().trim_space() + '|' + base(@FILE) + '|' + os.args[1..].join(','))!\nexit(7)\n"
	os.write_file(vsh_path, vsh_src) or { panic(err) }
	vsh_in := SourceInput{
		source:         vsh_src
		logical_name:   vsh_path
		canonical_path: vsh_path
		is_vsh:         true
		args:           ['a b', '\$HOME', '-flag']
	}
	chk_rc, chk_out := check_with_paired_compiler(vsh_in, cfg) or { panic(err) }
	assert chk_rc == 0, chk_out
	assert !os.exists(marker), 'check_with_paired_compiler must not execute .vsh'

	rc := run_with_paired_compiler(vsh_in, cfg) or { panic(err) }
	assert rc == 7
	assert (os.read_file(out_file) or { '' }) == 'from_vmod|embedded_ok|once.vsh|a b,\$HOME,-flag'
	assert (os.read_file(marker) or { '' }) == 'X', 'vsh must execute exactly once'

	// Changing the disk script must not move its captured resource paths.
	os.write_file(vsh_path, 'exit(99)\n')!
	os.rm(out_file)!
	assert run_with_paired_compiler(vsh_in, cfg)! == 7
	assert os.read_file(out_file)! == 'from_vmod|embedded_ok|once.vsh|a b,\$HOME,-flag'
	assert os.read_file(marker)! == 'XX'
	assert os.read_file(vsh_path)! == 'exit(99)\n'

	// 2. Extensionless .vsh script compiles directly with -raw-vsh-tmp-prefix without littering script dir.
	ext_dir := os.join_path(tmp, 'extless_dir')
	os.mkdir_all(ext_dir) or { panic(err) }
	ext_out := os.join_path(tmp, 'ext_out.txt')
	ext_out_v := ext_out.replace('\\', '/')
	ext_path := os.join_path(ext_dir, 'mytool')
	ext_src := "#!/usr/bin/env vsh\nwrite_file('${ext_out_v}', 'raw:' + os.args[1..].join(':'))!\n"
	os.write_file(ext_path, ext_src) or { panic(err) }
	ext_in := SourceInput{
		source:         ext_src
		logical_name:   ext_path
		canonical_path: ext_path
		is_vsh:         true
		args:           ['one', 'two']
	}
	ext_chk, ext_chk_out := check_with_paired_compiler(ext_in, cfg) or { panic(err) }
	assert ext_chk == 0, ext_chk_out
	ext_rc := run_with_paired_compiler(ext_in, cfg) or { panic(err) }
	assert ext_rc == 0
	assert (os.read_file(ext_out) or { '' }) == 'raw:one:two'
	entries := os.ls(ext_dir) or { panic(err) }
	assert entries == ['mytool'], entries.str()

	// 3. Compiler runs inside the disposable temp directory on POSIX, not caller cwd.
	$if !windows {
		stub_v := os.join_path(tmp, 'stub_v')
		os.write_file(stub_v, '#!/bin/sh\npwd -P\nexit 1\n') or { panic(err) }
		os.chmod(stub_v, 0o755) or { panic(err) }
		caller_cwd := os.real_path(os.getwd())
		stub_cfg := ProgramConfig{
			vroot:        @VEXEROOT
			paired_v_exe: stub_v
		}
		if _ := run_with_paired_compiler(SourceInput{
			source:    'println(1)\n'
			is_inline: true
		}, stub_cfg) {
			assert false, 'expected stub compiler to exit 1'
		} else {
			assert err is FallbackCompileError
			if err is FallbackCompileError {
				assert !err.is_infra
				got_dir := err.msg().trim_space()
				assert got_dir != caller_cwd, 'compiler ran in caller cwd: ${got_dir}'
				assert os.base(got_dir).starts_with('v_script_fb_'), got_dir
			}
		}
	}
}

fn test_fallback_snapshots_precedence_paths_vtmp_errors_and_signals() {
	cfg := fallback_test_config()
	tmp := os.join_path(os.vtmp_dir(), 'v_script_fb_snap_${os.getpid()}')
	os.rmdir_all(tmp) or {}
	sub := os.join_path(tmp, 'sub')
	mod_dir := os.join_path(tmp, 'helpermod')
	cache_dir := os.join_path(tmp, 'cache')
	os.mkdir_all(sub) or { panic(err) }
	os.mkdir_all(mod_dir) or { panic(err) }
	os.mkdir_all(cache_dir) or { panic(err) }
	defer {
		os.rmdir_all(tmp) or {}
	}
	os.write_file(os.join_path(tmp, 'v.mod'), "Module {\n\tname: 'snap_demo'\n}\n") or { panic(err) }
	os.write_file(os.join_path(mod_dir, 'helpermod.v'), "module helpermod\n\npub fn tag() string {\n\treturn 'snap_vmod_ok'\n}\n") or {
		panic(err)
	}
	// Project module sharing a stdlib vlib module name (`cache`).
	os.write_file(os.join_path(cache_dir, 'cache.v'), "module cache\n\npub fn tag() string {\n\treturn 'project_cache'\n}\n") or {
		panic(err)
	}

	// 1. Post-prepare-modified file compiles checked input.source snapshot (NOT disk) and keeps v.mod import.
	mod_out := os.join_path(tmp, 'mod_out.txt')
	mod_out_v := mod_out.replace('\\', '/')
	mod_path := os.join_path(sub, 'changed.v')
	os.write_file(mod_path, "fn main() {\n\tprintln('STALE_DISK')\n}\n") or { panic(err) }
	mod_rc := run_with_paired_compiler(SourceInput{
		source:         "import helpermod\nimport os\n\nfn main() {\n\tos.write_file('${mod_out_v}', 'FRESH_MEM:' + helpermod.tag() + ':' + os.base(@FILE))!\n}\n"
		canonical_path: mod_path
		logical_name:   mod_path
	}, cfg) or { panic(err) }
	assert mod_rc == 0
	assert (os.read_file(mod_out) or { '' }) == 'FRESH_MEM:snap_vmod_ok:changed.v'

	// 1b. Project v.mod root beats vlib (matching v build) even for stdlib-named modules like `cache`.
	cache_out := os.join_path(tmp, 'cache_out.txt')
	cache_out_v := cache_out.replace('\\', '/')
	cache_rc := run_with_paired_compiler(SourceInput{
		source:    "import cache\nimport os\n\nfn main() {\n\tos.write_file('${cache_out_v}', cache.tag())!\n}\n"
		base_dir:  sub
		is_inline: true
	}, cfg) or { panic(err) }
	assert cache_rc == 0
	assert (os.read_file(cache_out) or { '' }) == 'project_cache'

	// 1c. Project v.mod root beats VMODULES when both define the same module (matching v build).
	inst_dir := os.join_path(tmp, 'installed_vmodules')
	inst_mod := os.join_path(inst_dir, 'helpermod')
	os.mkdir_all(inst_mod) or { panic(err) }
	os.write_file(os.join_path(inst_mod, 'helpermod.v'), "module helpermod\n\npub fn tag() string {\n\treturn 'installed_shadow'\n}\n") or {
		panic(err)
	}
	old_vmodules := os.getenv('VMODULES')
	os.setenv('VMODULES', inst_dir, true)
	defer {
		if old_vmodules.len > 0 {
			os.setenv('VMODULES', old_vmodules, true)
		} else {
			os.unsetenv('VMODULES')
		}
	}
	prec_out := os.join_path(tmp, 'prec_out.txt')
	prec_out_v := prec_out.replace('\\', '/')
	prec_rc := run_with_paired_compiler(SourceInput{
		source:    "import helpermod\nimport os\n\nfn main() {\n\tos.write_file('${prec_out_v}', helpermod.tag())!\n}\n"
		base_dir:  sub
		is_inline: true
	}, cfg) or { panic(err) }
	assert prec_rc == 0
	assert (os.read_file(prec_out) or { '' }) == 'snap_vmod_ok'

	// 1d. Explicit module_search_paths preserve leading/trailing spaces and split on both '|' and os.path_delimiter.
	grp_root := os.join_path(tmp, 'grp_cwd')
	os.mkdir_all(os.join_path(grp_root, 'empty')) or { panic(err) }
	os.mkdir_all(os.join_path(grp_root, 'localmods', 'path_mod')) or { panic(err) }
	os.mkdir_all(os.join_path(grp_root, ' localmods ', 'path_mod')) or { panic(err) }
	os.write_file(os.join_path(grp_root, 'localmods', 'path_mod', 'mod.v'), "module path_mod\n\npub fn value() string {\n\treturn 'plain'\n}\n") or {
		panic(err)
	}
	os.write_file(os.join_path(grp_root, ' localmods ', 'path_mod', 'mod.v'), "module path_mod\n\npub fn value() string {\n\treturn 'spaced'\n}\n") or {
		panic(err)
	}
	old_cwd := os.getwd()
	os.chdir(grp_root) or { panic(err) }
	defer {
		os.chdir(old_cwd) or {}
	}
	sp_out := os.join_path(tmp, 'sp_out.txt')
	sp_out_v := sp_out.replace('\\', '/')
	sp_rc := run_with_paired_compiler(SourceInput{
		source:    "import path_mod\nimport os\n\nfn main() {\n\tos.write_file('${sp_out_v}', path_mod.value())!\n}\n"
		base_dir:  grp_root
		is_inline: true
	}, ProgramConfig{
		vroot:               @VEXEROOT
		paired_v_exe:        @VEXE
		module_search_paths: [' localmods ', '@vlib']
	}) or { panic(err) }
	assert sp_rc == 0
	assert (os.read_file(sp_out) or { '' }) == 'spaced'

	delim_out := os.join_path(tmp, 'delim_out.txt')
	delim_out_v := delim_out.replace('\\', '/')
	delim_rc := run_with_paired_compiler(SourceInput{
		source:    "import path_mod\nimport os\n\nfn main() {\n\tos.write_file('${delim_out_v}', path_mod.value())!\n}\n"
		base_dir:  grp_root
		is_inline: true
	}, ProgramConfig{
		vroot:               @VEXEROOT
		paired_v_exe:        @VEXE
		module_search_paths: ['empty${os.path_delimiter}localmods${os.path_delimiter}@vlib']
	}) or { panic(err) }
	assert delim_rc == 0
	assert (os.read_file(delim_out) or { '' }) == 'plain'

	pipe_out := os.join_path(tmp, 'pipe_out.txt')
	pipe_out_v := pipe_out.replace('\\', '/')
	pipe_rc := run_with_paired_compiler(SourceInput{
		source:    "import path_mod\nimport os\n\nfn main() {\n\tos.write_file('${pipe_out_v}', path_mod.value())!\n}\n"
		base_dir:  grp_root
		is_inline: true
	}, ProgramConfig{
		vroot:               @VEXEROOT
		paired_v_exe:        @VEXE
		module_search_paths: ['empty|localmods|@vlib']
	}) or { panic(err) }
	assert pipe_rc == 0
	assert (os.read_file(pipe_out) or { '' }) == 'plain'

	// 1e. Relative VTMP resolves cleanly even when compiler changes into disposable work_dir.
	old_vtmp := os.getenv('VTMP')
	os.setenv('VTMP', 'rel_vtmp', true)
	defer {
		if old_vtmp.len > 0 {
			os.setenv('VTMP', old_vtmp, true)
		} else {
			os.unsetenv('VTMP')
		}
	}
	vtmp_out := os.join_path(tmp, 'vtmp_out.txt')
	vtmp_out_v := vtmp_out.replace('\\', '/')
	vtmp_rc := run_with_paired_compiler(SourceInput{
		source:    "import os\n\nfn main() {\n\tos.write_file('${vtmp_out_v}', 'rel_vtmp_ok')!\n}\n"
		is_inline: true
	}, cfg) or { panic(err) }
	if old_vtmp.len > 0 {
		os.setenv('VTMP', old_vtmp, true)
	} else {
		os.unsetenv('VTMP')
	}
	assert vtmp_rc == 0
	assert (os.read_file(vtmp_out) or { '' }) == 'rel_vtmp_ok'

	// 2. Inline and stdin snapshots normalize unsafe logical_names and pass -d defines + args.
	def_out := os.join_path(tmp, 'def_out.txt')
	def_out_v := def_out.replace('\\', '/')
	def_rc := run_with_paired_compiler(SourceInput{
		source:       "\$if custom_flag {\n\twrite_file('${def_out_v}', 'def_on:' + os.args[1])!\n} \$else {\n\twrite_file('${def_out_v}', 'def_off')!\n}\n"
		logical_name: '<eval>.vsh'
		is_vsh:       true
		is_inline:    true
		args:         ['arg1']
	}, ProgramConfig{
		vroot:        @VEXEROOT
		paired_v_exe: @VEXE
		user_defines: ['custom_flag']
	}) or { panic(err) }
	assert def_rc == 0
	assert (os.read_file(def_out) or { '' }) == 'def_on:arg1'

	// 3. Compile error returns non-infra FallbackCompileError with diagnostic detail.
	if _ := run_with_paired_compiler(SourceInput{
		source:    'fn main() {\n\tbad := 1 + "oops"\n\tprintln(bad)\n}\n'
		is_inline: true
	}, cfg) {
		assert false, 'expected compile error'
	} else {
		assert err is FallbackCompileError
		if err is FallbackCompileError {
			assert !err.is_infra
			assert err.msg().len > 0
		}
	}

	// 4. Signal termination on POSIX returns exit code 128 + sig, NOT infra FallbackCompileError.
	$if !windows {
		sig_rc := run_with_paired_compiler(SourceInput{
			source:    'fn C.raise(sig int) int\nfn main() {\n\tC.raise(9)\n}\n'
			is_inline: true
		}, cfg) or {
			assert false, 'signal death misreported as infra: ${err.msg()}'
			return
		}
		assert sig_rc == 137, '${sig_rc}'
	}
}
