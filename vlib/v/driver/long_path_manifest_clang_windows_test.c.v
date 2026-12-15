module driver

import os
import v.cmdexec

// The clang tests of the long-path manifest that build through the driver, apart from the
// others so that each file runs within `v test`'s time limit. A test file is compiled without
// the other test files, so the helpers below repeat those of `long_path_manifest_windows_test.c.v`
// and `long_path_manifest_clang_link_windows_test.c.v`.

fn manifest_test_root(name string) !string {
	root := os.join_path(os.vtmp_dir(), '${name}_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root)!
	return root
}

// embeds_long_path_manifest reports whether `exe` carries V's manifest as a resource. The
// resource data is stored verbatim, so its exact text appears in the file.
fn embeds_long_path_manifest(exe string) !bool {
	return windows_executable_has_manifest(exe)!
		&& os.read_bytes(exe)!.bytestr().contains(windows_long_path_manifest)
}

// clang_is_mingw reports whether `clang` on PATH is a clang that V builds Windows programs
// with (a MinGW target); a clang that targets MSVC is refused by V and is not tested here.
fn clang_is_mingw() bool {
	os.find_abs_path_of_executable('clang') or { return false }
	res := cmdexec.run('clang', ['-dumpmachine'])
	// llvm-mingw prints `x86_64-w64-windows-gnu`; other MinGW builds of clang say `mingw32`.
	return res.exit_code == 0
		&& (res.output.contains('mingw') || res.output.contains('windows-gnu'))
}

// clang_link_lines returns the link commands that `-showcc` printed for a clang build: those
// that write the executable, not the objects of the parallel units.
fn clang_link_lines(output string) []string {
	return output.split_into_lines().filter(it.trim_space().starts_with('> ')
		&& it.contains('clang') && it.contains(' -o out.exe'))
}

// last_object returns the last argument of a printed command that names an object or a
// compiled resource file.
fn last_object(line string) string {
	mut last := ''
	for arg in line.split(' ') {
		if arg.ends_with('.o') || arg.ends_with('.obj') || arg.ends_with('.res') {
			last = arg
		}
	}
	return last
}

// test_clang_builds_get_the_manifest: llvm-mingw's clang links no manifest of its own, so V
// links its manifest into the executable, as the last object of the link, and writes no sidecar.
fn test_clang_builds_get_the_manifest() ! {
	if !clang_is_mingw() {
		eprintln('skipped: no MinGW clang')
		return
	}
	root := manifest_test_root('v3_long_path_manifest_clang')!
	defer {
		os.rmdir_all(root) or {}
	}
	src := os.join_path(@VEXEROOT, 'examples', 'hello_world.v')
	exe := os.join_path(root, 'hello_clang.exe')
	// `-parallel-cc` links in `compile_v3_parallel_c`, the others in the driver's own command.
	for flags in [[]string{}, []string{}, ['-nocache'], ['-g'], ['-parallel-cc'],
		['-parallel-cc', '-nocache']] {
		os.rm('${exe}.manifest') or {}
		res := cmdexec.run(@VEXE, ['-showcc', '-cc', 'clang', ...flags, '-o', exe, src])
		assert res.exit_code == 0, res.output
		assert embeds_long_path_manifest(exe)!, flags.str()
		assert !os.exists('${exe}.manifest'), flags.str()
		links := clang_link_lines(res.output)
		assert links.len == 1, '${flags}: ${res.output}'
		assert last_object(links[0]).ends_with('windows_manifest.o'), '${flags}: ${links[0]}'
		assert cmdexec.run(exe, []).output.contains('Hello, World!')
	}
}

// test_clang_build_removes_the_sidecar_of_an_earlier_build: a sidecar with V's exact text is
// removed once the executable embeds the manifest; a sidecar of the user's is left alone and V
// embeds nothing (see test_side_by_side_manifest_at_final_output_is_kept for TinyCC).
fn test_clang_build_removes_the_sidecar_of_an_earlier_build() ! {
	if !clang_is_mingw() {
		eprintln('skipped: no MinGW clang')
		return
	}
	root := manifest_test_root('v3_long_path_manifest_clang_sidecar')!
	defer {
		os.rmdir_all(root) or {}
	}
	src := os.join_path(@VEXEROOT, 'examples', 'hello_world.v')
	exe := os.join_path(root, 'hello_clang_old.exe')
	os.write_file('${exe}.manifest', windows_long_path_manifest)!
	res := cmdexec.run(@VEXE, ['-cc', 'clang', '-o', exe, src])
	assert res.exit_code == 0, res.output
	assert embeds_long_path_manifest(exe)!
	assert !os.exists('${exe}.manifest')
	user := os.join_path(root, 'hello_clang_user.exe')
	user_manifest := '<?xml version="1.0"?><assembly xmlns="urn:schemas-microsoft-com:asm.v1" manifestVersion="1.0"><!-- clang user sidecar --></assembly>'
	os.write_file('${user}.manifest', user_manifest)!
	res2 := cmdexec.run(@VEXE, ['-cc', 'clang', '-o', user, src])
	assert res2.exit_code == 0, res2.output
	assert !windows_executable_has_manifest(user)!
	assert os.read_file('${user}.manifest')! == user_manifest
}

// test_clang_icon_build_embeds_the_icon_and_the_manifest: with `-icon`, the icon object keeps
// its place and V's manifest is a second object at the end; the linker keeps both.
fn test_clang_icon_build_embeds_the_icon_and_the_manifest() ! {
	if !clang_is_mingw() {
		eprintln('skipped: no MinGW clang')
		return
	}
	root := manifest_test_root('v3_long_path_manifest_clang_icon')!
	defer {
		os.rmdir_all(root) or {}
	}
	src := os.join_path(@VEXEROOT, 'examples', 'hello_world.v')
	ico := os.join_path(@VEXEROOT, 'cmd', 'tools', 'vdoc', 'theme', 'favicons', 'favicon.ico')
	exe := os.join_path(root, 'hello_clang_icon.exe')
	res := cmdexec.run(@VEXE, ['-showcc', '-cc', 'clang', '-icon', ico, '-o', exe, src])
	assert res.exit_code == 0, res.output
	assert embeds_long_path_manifest(exe)!
	assert !os.exists('${exe}.manifest')
	contents := os.read_bytes(exe)!.bytestr()
	for image in parse_ico_file(ico)! {
		assert contents.contains(image.image_data.bytestr())
	}
	links := clang_link_lines(res.output)
	assert links.len == 1, res.output
	assert links[0].contains('windows_resources.o'), links[0]
	assert last_object(links[0]).ends_with('windows_manifest.o'), links[0]
}

// test_clang_builds_through_gnu_ld_keep_the_sidecar: clang linking with GNU ld, here gcc's, as
// the MinGW toolchains that ship it do. With GNU ld, V's resource object can drop the program's
// own resources or override its manifest (measured with GNU ld 2.47), so V links no object and
// writes the sidecar, as it did before it embedded manifests; an icon is still embedded.
fn test_clang_builds_through_gnu_ld_keep_the_sidecar() ! {
	ld := os.find_abs_path_of_executable('ld') or { '' }
	if !clang_is_mingw() || ld == '' {
		eprintln('skipped: no MinGW clang, or no GNU ld')
		return
	}
	root := manifest_test_root('v3_long_path_manifest_clang_gnu_ld')!
	defer {
		os.rmdir_all(root) or {}
	}
	sysroot := os.dir(os.dir(ld))
	cflags := '--target=x86_64-w64-mingw32 --sysroot=${sysroot} --ld-path=${ld} -rtlib=libgcc'
	src := os.join_path(@VEXEROOT, 'examples', 'hello_world.v')
	ico := os.join_path(@VEXEROOT, 'cmd', 'tools', 'vdoc', 'theme', 'favicons', 'favicon.ico')
	for name, extra in {
		'plain':       []string{}
		'icon':        ['-icon', ico]
		'parallel':    ['-parallel-cc']
		'plain_again': []string{}
	} {
		exe := os.join_path(root, 'hello_gnu_ld_${name}.exe')
		res := cmdexec.run(@VEXE, ['-showcc', '-cc', 'clang', '-cflags', cflags, ...extra, '-o',
			exe, src])
		assert res.exit_code == 0, res.output
		links := clang_link_lines(res.output)
		assert links.len == 1, res.output
		assert !links[0].contains('windows_manifest.o'), links[0]
		assert !windows_executable_has_manifest(exe)!, name
		assert os.read_file('${exe}.manifest')! == windows_long_path_manifest, name
		assert cmdexec.run(exe, []).output.contains('Hello, World!'), name
		if name == 'icon' {
			contents := os.read_bytes(exe)!.bytestr()
			for image in parse_ico_file(ico)! {
				assert contents.contains(image.image_data.bytestr())
			}
		}
	}
}
