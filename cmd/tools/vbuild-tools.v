module main

import os
import testing
import v.util
import v.util.vprocessguard

// Note: tools like vdoc are compiled in their own subfolder
// => cmd/tools/vdoc/vdoc.exe
// Usually, they have several top level .v files in the subfolder,
// that cannot be compiled separately, but instead, the whole folder,
// should be compiled (v folder).
// To implement that, these folders are initially skipped, then added
// as a whole *after the testing.prepare_test_session call*.
const tools_in_subfolders = ['vagent_ir', 'fast', 'gen_vc', 'vast', 'vcreate', 'vdoc', 'vpbgen',
	'vpm', 'vsqlite', 'vsymlink', 'vvet', 'vwhere', 'vcover', 'vmcp', 'vskills', 'vgenerate', 'vverify',
	'vbrowser', 'vcompute', 'vgpu', 'vorm']

// v2 is temporarily disabled, so tools that depend on it are skipped too.
const temporarily_disabled_tool_subfolders = ['vast2']

// non_packaged_tools are tools that should not be packaged with
// prebuild versions of V, to keep the size smaller.
// They are mainly useful for the V project itself, not to end users.
const non_packaged_tools = ['gen1m', 'gen_vc', 'fast', 'wyhash']

fn main() {
	if os.getenv('VTEST_SANDBOXED_PACKAGING') == '' {
		util.ensure_modules_for_all_tools_are_installed('-v' in os.args)
	}
	parsed_guard := vprocessguard.parse_options(os.args[1..]) or {
		eprintln(err.msg())
		exit(1)
	}
	args_string := parsed_guard.rest.join(' ')
	vexe := os.getenv('VEXE')
	vroot := os.dir(vexe)
	os.chdir(vroot)!
	folder := os.join_path('cmd', 'tools')
	tfolder := os.join_path(vroot, 'cmd', 'tools')
	main_label := 'Building ${folder} ...'
	finish_label := 'building ${folder}'

	// The allocation profiler GUI is built manually with graphics dependencies and -enable-globals.
	mut skips := [os.join_path(tfolder, 'guiprof').replace('\\', '/')]
	for stool in tools_in_subfolders {
		skips << os.join_path(tfolder, stool).replace('\\', '/')
	}
	for stool in temporarily_disabled_tool_subfolders {
		skips << os.join_path(tfolder, stool).replace('\\', '/')
	}
	buildopts := args_string.all_before('build-tools')
	mut session := testing.prepare_test_session(buildopts, folder, skips, main_label)
	session.rm_binaries = false
	session.build_tools = true
	for stool in tools_in_subfolders {
		session.add(os.join_path(tfolder, stool))
	}
	// eprintln('> session.files: ${session.files}')
	// eprintln('> session.skip_files: ${session.skip_files}')
	session.test()
	eprintln(session.benchmark.total_message(finish_label))
	if session.has_failures() {
		exit(1)
	}
	// Check-only invocations do not produce a temporary directory of executables to install.
	if parsed_guard.rest.any(it in ['-check', '-c']) {
		return
	}

	mut executables := os.ls(session.vtmp_dir)!
	executables.sort()
	if os.user_os() == 'windows' {
		mut outputs := []string{}
		for exe in executables {
			name := exe.all_before_last('.exe')
			if !exe.ends_with('.exe') || name in non_packaged_tools || os.is_dir(os.join_path(session.vtmp_dir, exe)) {
				continue
			}
			target_dir := if name.ends_with('_builder') {
				os.join_path(tfolder, 'builders')
			} else if name in tools_in_subfolders {
				os.join_path(tfolder, name)
			} else {
				tfolder
			}
			outputs << os.join_path(target_dir, exe)
		}
		vprocessguard.stop_managed(vprocessguard.discover_outputs(outputs, parsed_guard.opts), parsed_guard.opts,
			os.is_atty(0) == 1, vprocessguard.ask_default, vprocessguard.kill_default)
	}
	for texe in executables {
		if texe == '.v.mod.stop' {
			continue
		}
		if texe.ends_with('.manifest') {
			binary_name := texe[..texe.len - '.manifest'.len]
			if binary_name in executables {
				// The executable's move also routes its sidecar into the tool's subfolder.
				continue
			}
		}
		tname := texe.replace(os.file_ext(texe), '')
		if tname in non_packaged_tools {
			continue
		}
		//
		tpath := os.join_path(session.vtmp_dir, texe)
		if texe.ends_with('_builder') || texe.ends_with('_builder.exe') {
			move_tool_executable(tpath, os.join_path(tfolder, 'builders', texe)) or { panic(err) }
			continue
		}
		if tname in tools_in_subfolders {
			move_tool_executable(tpath, os.join_path(tfolder, tname, texe)) or { panic(err) }
			continue
		}
		if os.is_dir(tpath) {
			continue
		}
		target_path := os.join_path(tfolder, texe)
		move_tool_executable(tpath, target_path) or {
			emsg := err.msg()
			if !emsg.contains('vbuild-tools') && !emsg.contains('vtest-all') {
				eprintln('error while moving ${tpath} to ${target_path}: ${emsg}')
			}
			continue
		}
	}
}

fn move_tool_executable(source string, target string) ! {
	os.mv_by_cp(source, target)!
	if os.is_file('${source}.manifest') {
		os.mv_by_cp('${source}.manifest', '${target}.manifest')!
	} else if os.exists('${target}.manifest') {
		os.rm('${target}.manifest')!
	}
	$if !windows {
		os.chmod(target, 0o755)!
	}
}
