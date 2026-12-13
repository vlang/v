module driver

import os
import v.cmdexec
import v.pref

fn manifest_test_root(name string) !string {
	root := os.join_path(os.vtmp_dir(), '${name}_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root)!
	return root
}

// test_manifest_is_added_once_to_an_executable_without_one links a program with the bundled
// tcc, which gives it no manifest of its own.
fn test_manifest_is_added_once_to_an_executable_without_one() ! {
	tcc := os.join_path(@VEXEROOT, 'thirdparty', 'tcc', 'tcc.exe')
	if !os.is_file(tcc) {
		eprintln('skipped: no bundled tcc at ${tcc}')
		return
	}
	root := manifest_test_root('v3_long_path_manifest')!
	defer {
		os.rmdir_all(root) or {}
	}
	src := os.join_path(root, 'main.c')
	exe := os.join_path(root, 'main.exe')
	os.write_file(src, 'int main(void) { return 0; }\n')!
	res := cmdexec.run(tcc, ['-o', exe, src])
	assert res.exit_code == 0, res.output
	assert !windows_executable_has_manifest(exe)!
	before := os.read_bytes(exe)!
	assert ensure_windows_long_path_manifest(exe, false, false) == ''
	assert os.read_bytes(exe)! == before
	assert !windows_executable_has_manifest(exe)!
	assert os.read_file('${exe}.manifest')! == windows_long_path_manifest
	// A second call finds the sidecar and leaves both files alone.
	assert ensure_windows_long_path_manifest(exe, false, false) == ''
	assert os.read_bytes(exe)! == before
	assert os.read_file('${exe}.manifest')! == windows_long_path_manifest
	assert cmdexec.run(exe, []).exit_code == 0
}

// test_existing_manifest_is_kept checks a system executable, which carries its own manifest.
fn test_existing_manifest_is_kept() ! {
	root := manifest_test_root('v3_long_path_manifest_kept')!
	defer {
		os.rmdir_all(root) or {}
	}
	exe := os.join_path(root, 'hostname.exe')
	os.cp(os.join_path(os.getenv('SystemRoot'), 'System32', 'hostname.exe'), exe)!
	assert windows_executable_has_manifest(exe)!
	before := os.read_bytes(exe)!
	assert ensure_windows_long_path_manifest(exe, false, false) == ''
	assert os.read_bytes(exe)! == before
	assert !os.exists('${exe}.manifest')
}

fn test_msvc_removes_only_the_generated_sidecar() ! {
	root := manifest_test_root('v3_msvc_manifest')!
	defer { os.rmdir_all(root) or {} }
	exe := os.join_path(root, 'main.exe')
	os.write_file('${exe}.manifest', windows_long_path_manifest)!
	assert ensure_windows_long_path_manifest(exe, true, false) == ''
	assert !os.exists('${exe}.manifest')
	os.write_file('${exe}.manifest', 'user manifest')!
	assert ensure_windows_long_path_manifest(exe, true, false) == ''
	assert os.read_file('${exe}.manifest')! == 'user manifest'
}

// test_unreadable_executable_with_a_sidecar_beside_it_is_not_reported: an executable whose
// resources cannot be read is reported only when no `.manifest` file is beside it; one that is
// there (the user's, or one an earlier build wrote) may be longPathAware, as before this change.
fn test_unreadable_executable_with_a_sidecar_beside_it_is_not_reported() ! {
	root := manifest_test_root('v3_manifest_unreadable')!
	defer { os.rmdir_all(root) or {} }
	exe := os.join_path(root, 'main.exe')
	os.write_file(exe, 'not a PE executable')!
	assert ensure_windows_long_path_manifest(exe, false, false).contains('is not longPathAware')
	assert !os.exists('${exe}.manifest')
	os.write_file('${exe}.manifest', 'user manifest')!
	assert ensure_windows_long_path_manifest(exe, false, false) == ''
	assert os.read_file('${exe}.manifest')! == 'user manifest'
	os.write_file('${exe}.manifest', windows_long_path_manifest)!
	assert ensure_windows_long_path_manifest(exe, false, false) == ''
	assert os.read_file('${exe}.manifest')! == windows_long_path_manifest
}

// test_unchanged_build_key_changes_with_a_user_manifest_beside_the_output: a cached executable
// may embed V's manifest, which a user's `<exe>.manifest` must not meet, so the key of the
// unchanged-build cache tells the two apart. V's own sidecar text does not change the key.
fn test_unchanged_build_key_changes_with_a_user_manifest_beside_the_output() ! {
	root := manifest_test_root('v3_manifest_cache_key')!
	defer { os.rmdir_all(root) or {} }
	exe := os.join_path(root, 'main.exe')
	prefs := &pref.Preferences{
		vexe: @VEXE
	}
	c_compiler := 'no_such_compiler_v3_manifest_test'
	plain := v3_unchanged_build_key(prefs, c_compiler, exe)
	os.write_file('${exe}.manifest', windows_long_path_manifest)!
	assert v3_unchanged_build_key(prefs, c_compiler, exe) == plain
	os.write_file('${exe}.manifest', 'user manifest')!
	assert v3_unchanged_build_key(prefs, c_compiler, exe) != plain
}

// embeds_long_path_manifest reports whether `exe` carries V's manifest as a resource. The
// resource data is stored verbatim, so its exact text appears in the file.
fn embeds_long_path_manifest(exe string) !bool {
	return windows_executable_has_manifest(exe)!
		&& os.read_bytes(exe)!.bytestr().contains(windows_long_path_manifest)
}

// test_v_builds_get_the_manifest builds a program through the driver with the bundled tcc,
// whose linker adds no manifest of its own, and checks that V linked its manifest into the
// executable instead of writing a sidecar.
fn test_v_builds_get_the_manifest() ! {
	root := manifest_test_root('v3_long_path_manifest_build')!
	defer {
		os.rmdir_all(root) or {}
	}
	src := os.join_path(@VEXEROOT, 'examples', 'hello_world.v')
	exe := os.join_path(root, 'hello_tcc.exe')
	for flags in [[]string{}, []string{}, ['-nocache'], ['-g']] {
		os.rm('${exe}.manifest') or {}
		res := cmdexec.run(@VEXE, ['-cc', 'tcc', ...flags, '-o', exe, src])
		assert res.exit_code == 0, res.output
		assert embeds_long_path_manifest(exe)!, flags.str()
		assert !os.exists('${exe}.manifest'), flags.str()
		assert cmdexec.run(exe, []).output.contains('Hello, World!')
	}
}

// test_tcc_build_removes_the_sidecar_of_an_earlier_build: a sidecar with V's exact text, left
// by an older V, is removed once the executable embeds the manifest itself.
fn test_tcc_build_removes_the_sidecar_of_an_earlier_build() ! {
	root := manifest_test_root('v3_long_path_manifest_old_sidecar')!
	defer {
		os.rmdir_all(root) or {}
	}
	src := os.join_path(@VEXEROOT, 'examples', 'hello_world.v')
	exe := os.join_path(root, 'hello_old.exe')
	for flags in [[]string{}, ['-nocache']] {
		os.write_file('${exe}.manifest', windows_long_path_manifest)!
		res := cmdexec.run(@VEXE, ['-cc', 'tcc', ...flags, '-o', exe, src])
		assert res.exit_code == 0, res.output
		assert embeds_long_path_manifest(exe)!
		assert !os.exists('${exe}.manifest'), flags.str()
	}
}

// test_tcc_icon_build_embeds_the_icon_and_the_manifest: with `-icon`, one resource object
// carries both, and neither is lost.
fn test_tcc_icon_build_embeds_the_icon_and_the_manifest() ! {
	root := manifest_test_root('v3_long_path_manifest_icon')!
	defer {
		os.rmdir_all(root) or {}
	}
	src := os.join_path(@VEXEROOT, 'examples', 'hello_world.v')
	ico := os.join_path(@VEXEROOT, 'cmd', 'tools', 'vdoc', 'theme', 'favicons', 'favicon.ico')
	exe := os.join_path(root, 'hello_icon.exe')
	res := cmdexec.run(@VEXE, ['-cc', 'tcc', '-icon', ico, '-o', exe, src])
	assert res.exit_code == 0, res.output
	assert embeds_long_path_manifest(exe)!
	assert !os.exists('${exe}.manifest')
	contents := os.read_bytes(exe)!.bytestr()
	for image in parse_ico_file(ico)! {
		assert contents.contains(image.image_data.bytestr())
	}
	assert cmdexec.run(exe, []).output.contains('Hello, World!')
}

// test_tcc_build_with_another_arch_embeds_for_the_tcc_machine: the bundled TinyCC ignores
// `-arch` and builds for its own machine, so the manifest object is built for that machine
// too. An object for the `-arch` machine would make TinyCC fail and V fall back to GCC.
// The bundled TinyCC is named by its path: for another `-arch`, `-cc tcc` is not the bundled
// one, but the `tcc` on PATH, which only the TinyCC CI job has.
fn test_tcc_build_with_another_arch_embeds_for_the_tcc_machine() ! {
	tcc := os.join_path(@VEXEROOT, 'thirdparty', 'tcc', 'tcc.exe')
	if !os.is_file(tcc) {
		eprintln('skipped: no bundled tcc')
		return
	}
	root := manifest_test_root('v3_long_path_manifest_arch')!
	defer {
		os.rmdir_all(root) or {}
	}
	src := os.join_path(@VEXEROOT, 'examples', 'hello_world.v')
	for arch in ['x86', 'arm64', 'rv64'] {
		exe := os.join_path(root, 'hello_${arch}.exe')
		res := cmdexec.run(@VEXE, ['-cc', tcc, '-arch', arch, '-o', exe, src])
		assert res.exit_code == 0, res.output
		assert !res.output.contains('falling back'), res.output
		assert embeds_long_path_manifest(exe)!, arch
		assert cmdexec.run(exe, []).output.contains('Hello, World!'), arch
	}
}

// tcc_runs counts the TinyCC commands that `-showcc` printed.
fn tcc_runs(output string) int {
	return output.split_into_lines().filter(it.trim_space().starts_with('> ')
		&& it.contains('tcc.exe')).len
}

// test_tcc_build_that_links_its_own_resource_object_still_links: a program may link a COFF
// resource object of its own, through `#flag` or `-ldflags`. TinyCC cannot link two resource
// objects, so the link that failed with V's manifest object runs once more without it: the
// build stays with TinyCC (no fallback to GCC), the program's resource is in the executable,
// V's manifest goes beside it, and the program runs. `-dump-c-flags` links in the driver's
// other TinyCC command, which retries the same way. Each build runs TinyCC twice.
fn test_tcc_build_that_links_its_own_resource_object_still_links() ! {
	if !os.is_file(os.join_path(@VEXEROOT, 'thirdparty', 'tcc', 'tcc.exe')) {
		eprintln('skipped: no bundled tcc')
		return
	}
	root := manifest_test_root('v3_long_path_manifest_user_res')!
	defer {
		os.rmdir_all(root) or {}
	}
	// RT_RCDATA (10), id 77, with a payload that names where it came from.
	payload := 'user-rcdata-payload-from-the-program'
	res_obj := os.join_path(root, 'user_res.o')
	os.write_file_array(res_obj, windows_resource_object([
		WindowsResource{
			typ:  10
			id:   77
			data: payload.bytes()
		},
	], 'amd64')!)!
	hello := 'fn main() {\n\tprintln("Hello, World!")\n}\n'
	by_flag := os.join_path(root, 'by_flag.v')
	os.write_file(by_flag, '#flag ${res_obj.replace('\\', '/')}\n${hello}')!
	plain := os.join_path(root, 'plain.v')
	os.write_file(plain, hello)!
	flags_file := os.join_path(root, 'c_flags.txt')
	for name, args in {
		'flag':         [by_flag]
		'ldflags':      ['-ldflags', res_obj, plain]
		'dump_c_flags': ['-dump-c-flags', flags_file, by_flag]
	} {
		exe := os.join_path(root, 'user_res_${name}.exe')
		res := cmdexec.run(@VEXE, ['-showcc', '-cc', 'tcc', '-o', exe, ...args])
		assert res.exit_code == 0, '${name}: ${res.output}'
		assert !res.output.contains('falling back'), '${name}: ${res.output}'
		assert tcc_runs(res.output) == 2, '${name}: ${res.output}'
		assert os.read_bytes(exe)!.bytestr().contains(payload), name
		assert !embeds_long_path_manifest(exe)!, name
		assert os.read_file('${exe}.manifest')! == windows_long_path_manifest, name
		assert cmdexec.run(exe, []).output.contains('Hello, World!'), name
	}
}

// test_tcc_icon_build_with_its_own_resource_object_keeps_the_icon: with `-icon`, V's object
// also holds the icon, so it is never left out of a link; the build still succeeds (with the
// fallback compiler, as before this change) and keeps both the icon and the program's resource.
fn test_tcc_icon_build_with_its_own_resource_object_keeps_the_icon() ! {
	if !os.is_file(os.join_path(@VEXEROOT, 'thirdparty', 'tcc', 'tcc.exe')) {
		eprintln('skipped: no bundled tcc')
		return
	}
	root := manifest_test_root('v3_long_path_manifest_icon_user_res')!
	defer {
		os.rmdir_all(root) or {}
	}
	payload := 'user-rcdata-payload-beside-an-icon'
	res_obj := os.join_path(root, 'user_res.o')
	os.write_file_array(res_obj, windows_resource_object([
		WindowsResource{
			typ:  10
			id:   77
			data: payload.bytes()
		},
	], 'amd64')!)!
	src := os.join_path(@VEXEROOT, 'examples', 'hello_world.v')
	ico := os.join_path(@VEXEROOT, 'cmd', 'tools', 'vdoc', 'theme', 'favicons', 'favicon.ico')
	exe := os.join_path(root, 'icon_user_res.exe')
	res := cmdexec.run(@VEXE, ['-cc', 'tcc', '-icon', ico, '-ldflags', res_obj, '-o', exe, src])
	assert res.exit_code == 0, res.output
	contents := os.read_bytes(exe)!.bytestr()
	assert contents.contains(payload)
	for image in parse_ico_file(ico)! {
		assert contents.contains(image.image_data.bytestr())
	}
	assert cmdexec.run(exe, []).output.contains('Hello, World!')
}

// test_tcc_link_that_fails_for_another_reason_is_retried_once: a TinyCC link that fails with
// and without V's manifest object is not tried a third time without it. Before the GCC
// fallback, the driver runs TinyCC twice as before, plus one run without the object.
fn test_tcc_link_that_fails_for_another_reason_is_retried_once() ! {
	if !os.is_file(os.join_path(@VEXEROOT, 'thirdparty', 'tcc', 'tcc.exe')) {
		eprintln('skipped: no bundled tcc')
		return
	}
	root := manifest_test_root('v3_long_path_manifest_retry_once')!
	defer {
		os.rmdir_all(root) or {}
	}
	src := os.join_path(@VEXEROOT, 'examples', 'hello_world.v')
	exe := os.join_path(root, 'no_lib.exe')
	res := cmdexec.run(@VEXE, ['-showcc', '-cc', 'tcc', '-ldflags', '-lno_such_library_v3_test',
		'-o', exe, src])
	assert res.exit_code != 0, res.output
	assert tcc_runs(res.output) == 3, res.output
}

// test_tcc_build_whose_machine_cannot_be_read_gets_the_sidecar: when V cannot read the machine
// of `tcc.exe` (here its data may not be read, though it still runs), V embeds no manifest and
// writes the sidecar, as for other compilers, whatever `-arch` says.
fn test_tcc_build_whose_machine_cannot_be_read_gets_the_sidecar() ! {
	bundled := os.join_path(@VEXEROOT, 'thirdparty', 'tcc')
	if !os.is_file(os.join_path(bundled, 'tcc.exe')) {
		eprintln('skipped: no bundled tcc at ${bundled}')
		return
	}
	root := manifest_test_root('v3_long_path_manifest_unread_tcc')!
	defer {
		os.rmdir_all(root) or {}
	}
	tcc_dir := os.join_path(root, 'tcc')
	tcc := os.join_path(tcc_dir, 'tcc.exe')
	os.cp_all(bundled, tcc_dir, false)!
	user := os.getenv('USERNAME')
	deny := cmdexec.run('icacls', [tcc, '/deny', '${user}:(RD)'])
	defer {
		cmdexec.run('icacls', [tcc, '/remove:d', user])
	}
	assert deny.exit_code == 0, deny.output
	mut readable := true
	_ := os.read_bytes(tcc) or {
		readable = false
		[]u8{}
	}
	assert !readable, 'icacls did not make ${tcc} unreadable'
	src := os.join_path(@VEXEROOT, 'examples', 'hello_world.v')
	for arch in ['', 'x86', 'rv64'] {
		exe := os.join_path(root, 'hello_unread_${arch}.exe')
		mut args := ['-cc', tcc]
		if arch != '' {
			args << ['-arch', arch]
		}
		res := cmdexec.run(@VEXE, [...args, '-o', exe, src])
		assert res.exit_code == 0, res.output
		assert !res.output.contains('falling back'), res.output
		assert !windows_executable_has_manifest(exe)!, arch
		assert os.read_file('${exe}.manifest')! == windows_long_path_manifest, arch
		assert cmdexec.run(exe, []).output.contains('Hello, World!'), arch
	}
}

fn test_current_drive_rooted_output_gets_the_manifest() ! {
	root := manifest_test_root('v3_drive_rooted_manifest')!
	defer { os.rmdir_all(root) or {} }
	previous := os.getwd()
	os.chdir(root)!
	defer { os.chdir(previous) or {} }
	exe := os.join_path(root, 'rooted.exe').replace('/', '\\')
	assert exe.len > 2 && exe[1] == `:`
	rooted := exe[2..]
	src := os.join_path(@VEXEROOT, 'examples', 'hello_world.v')
	res := cmdexec.run(@VEXE, ['-cc', 'tcc', '-o', rooted, src])
	assert res.exit_code == 0, res.output
	assert embeds_long_path_manifest(rooted)!
	assert !os.exists('${exe}.manifest')
	assert cmdexec.run(exe, []).output.contains('Hello, World!')
}

// test_gcc_build_removes_the_sidecar_of_an_earlier_build: V embeds no manifest in a GCC build.
// A MinGW GCC that links a default manifest of its own makes Windows ignore the sidecar, so a
// sidecar with V's exact text is removed there as well. One that links none (the MinGW-w64 GCC
// of the GitHub Windows runners) keeps V's sidecar, which makes the executable longPathAware.
fn test_gcc_build_removes_the_sidecar_of_an_earlier_build() ! {
	os.find_abs_path_of_executable('gcc') or {
		eprintln('skipped: no gcc')
		return
	}
	root := manifest_test_root('v3_long_path_manifest_gcc')!
	defer {
		os.rmdir_all(root) or {}
	}
	src := os.join_path(@VEXEROOT, 'examples', 'hello_world.v')
	exe := os.join_path(root, 'hello_gcc.exe')
	os.write_file('${exe}.manifest', windows_long_path_manifest)!
	res := cmdexec.run(@VEXE, ['-cc', 'gcc', '-o', exe, src])
	assert res.exit_code == 0, res.output
	assert !embeds_long_path_manifest(exe)!
	if windows_executable_has_manifest(exe)! {
		assert !os.exists('${exe}.manifest')
	} else {
		assert os.read_file('${exe}.manifest')! == windows_long_path_manifest
	}
	assert cmdexec.run(exe, []).output.contains('Hello, World!')
}

// test_side_by_side_manifest_at_final_output_is_kept: a manifest of the user's own beside the
// output stays in control. An embedded manifest would make Windows ignore it, so V embeds none.
fn test_side_by_side_manifest_at_final_output_is_kept() ! {
	root := manifest_test_root('v3_external_manifest_build')!
	defer { os.rmdir_all(root) or {} }
	src := os.join_path(@VEXEROOT, 'examples', 'hello_world.v')
	exe := os.join_path(root, 'hello_external.exe')
	manifest := '<?xml version="1.0" encoding="UTF-8" standalone="yes"?>
' +
		'<assembly xmlns="urn:schemas-microsoft-com:asm.v1" manifestVersion="1.0">' +
		'<dependency><dependentAssembly><assemblyIdentity type="win32" ' +
		'name="Microsoft.Windows.Common-Controls" version="6.0.0.0" ' +
		'processorArchitecture="*" publicKeyToken="6595b64144ccf1df" language="*"/>' +
		'</dependentAssembly></dependency></assembly>'
	os.write_file('${exe}.manifest', manifest)!
	for flags in [[]string{}, ['-nocache']] {
		res := cmdexec.run(@VEXE, ['-cc', 'tcc', ...flags, '-o', exe, src])
		assert res.exit_code == 0, res.output
		assert !windows_executable_has_manifest(exe)!
		assert os.read_file('${exe}.manifest')! == manifest
		assert cmdexec.run(exe, []).output.contains('Hello, World!')
	}
}
