module driver

import os
import v.cmdexec

fn test_windows_icon_resource_matches_the_selected_c_compiler() {
	assert windows_icon_resource_arch('arm64', '/tools/x86_64-w64-mingw32-gcc', []) == 'amd64'
	assert windows_icon_resource_arch('amd64', 'i686-w64-mingw32-gcc.exe', []) == 'x86'
	assert windows_icon_resource_arch('amd64', 'aarch64-w64-mingw32-clang', []) == 'arm64'
	assert windows_icon_resource_arch('arm64', 'clang', ['--target=x86_64-w64-mingw32']) == 'amd64'
	assert windows_icon_resource_arch('amd64', 'clang', ['-target', 'aarch64-w64-mingw32']) == 'arm64'
	assert windows_icon_resource_arch('amd64', 'gcc', ['-m32']) == 'x86'
	assert windows_icon_resource_arch('x86', 'gcc', ['-m32', '-m64']) == 'amd64'
	assert windows_icon_resource_arch('amd64', 'tcc', []) == 'amd64'
}

// fake_pe writes a file with only the DOS and PE headers' magic and the given machine field.
fn fake_pe(path string, machine u16) ! {
	mut data := []u8{len: 70}
	data[0] = `M`
	data[1] = `Z`
	data[60] = 64 // e_lfanew
	data[64] = `P`
	data[65] = `E`
	data[68] = u8(machine)
	data[69] = u8(machine >> 8)
	os.write_file_array(path, data)!
}

fn test_tcc_resource_arch_follows_the_tcc_executable() ! {
	root := os.join_path(os.vtmp_dir(), 'v3_windows_tcc_arch_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root)!
	defer {
		os.rmdir_all(root) or {}
	}
	tcc32 := os.join_path(root, 'tcc32', 'tcc.exe')
	tcc64 := os.join_path(root, 'tcc64', 'tcc.exe')
	cross := os.join_path(root, 'i386-win32-tcc.exe')
	not_pe := os.join_path(root, 'not_pe', 'tcc.exe')
	os.mkdir_all(os.dir(tcc32))!
	os.mkdir_all(os.dir(tcc64))!
	os.mkdir_all(os.dir(not_pe))!
	fake_pe(tcc32, 0x14c)!
	fake_pe(tcc64, 0x8664)!
	fake_pe(cross, 0x8664)!
	os.write_file(not_pe, 'MZ but nothing more')!
	// The machine of the executable decides; `-arch` plays no part.
	assert windows_tcc_resource_arch(tcc32, []) == 'x86'
	assert windows_tcc_resource_arch(tcc64, []) == 'amd64'
	// A triple in the name, or a machine flag, wins over the executable.
	assert windows_tcc_resource_arch(cross, []) == 'x86'
	assert windows_tcc_resource_arch(tcc32, ['-m64']) == 'amd64'
	// Without a readable machine, the machine is unknown.
	assert windows_tcc_resource_arch(not_pe, []) == ''
	assert windows_tcc_resource_arch(os.join_path(root, 'missing', 'tcc.exe'), []) == ''
	// A PE executable for another machine (ARMv7, 0x1c4) is not taken for one V can link for.
	armnt := os.join_path(root, 'armnt', 'tcc.exe')
	os.mkdir_all(os.dir(armnt))!
	fake_pe(armnt, 0x1c4)!
	assert windows_tcc_resource_arch(armnt, []) == ''
}

fn test_windows_resource_object_requires_distinct_resources() {
	manifest := WindowsResource{
		typ:  windows_rt_manifest
		id:   1
		data: windows_long_path_manifest.bytes()
	}
	mut empty_rejected := false
	windows_resource_object([]WindowsResource{}, 'amd64') or { empty_rejected = true }
	assert empty_rejected
	mut duplicate_rejected := false
	windows_resource_object([manifest, manifest], 'amd64') or {
		duplicate_rejected = true
		assert err.msg().contains('24/1'), err.msg()
	}
	assert duplicate_rejected
	mut arch_rejected := false
	windows_resource_object([manifest], 'riscv64') or { arch_rejected = true }
	assert arch_rejected
}

fn test_windows_resource_object_is_independent_of_input_order() ! {
	ico := os.join_path(@VEXEROOT, 'cmd', 'tools', 'vdoc', 'theme', 'favicons', 'favicon.ico')
	mut resources := windows_icon_resources(parse_ico_file(ico)!)!
	resources << WindowsResource{
		typ:  windows_rt_manifest
		id:   1
		data: windows_long_path_manifest.bytes()
	}
	reversed := resources.reverse()
	for arch in ['amd64', 'x86', 'arm64'] {
		assert windows_resource_object(resources, arch)! == windows_resource_object(reversed, arch)!
	}
}

fn test_only_a_user_manifest_beside_the_output_prevents_embedding() ! {
	root := os.join_path(os.vtmp_dir(), 'v3_windows_manifest_owner_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root)!
	defer {
		os.rmdir_all(root) or {}
	}
	exe := os.join_path(root, 'app.exe')
	assert !user_windows_manifest_beside(exe)
	os.write_file('${exe}.manifest', windows_long_path_manifest)!
	assert !user_windows_manifest_beside(exe)
	os.write_file('${exe}.manifest', windows_long_path_manifest + ' ')!
	assert user_windows_manifest_beside(exe)
	os.rm('${exe}.manifest')!
	os.mkdir('${exe}.manifest')!
	assert user_windows_manifest_beside(exe)
}

fn test_windows_icon_option_aliases() {
	for prefix in ['-icon=', '--icon=', '-seticon=', '--seticon='] {
		assert (windows_icon_inline_option_value(prefix + 'icon.png') or { '' }) == 'icon.png'
		assert (windows_icon_inline_option_value(prefix) or { 'missing' }) == ''
	}
	assert (windows_icon_inline_option_value('-other=icon.png') or { 'missing' }) == 'missing'
}

fn test_windows_icon_png_conversion() {
	png_path := os.join_path(@VEXEROOT, 'examples', 'assets', 'logo.png')
	png_bytes := os.read_bytes(png_path)!
	ico_bytes := png_to_ico_bytes(png_bytes)!
	images := parse_ico_bytes(ico_bytes)!
	assert images.len == 1
	assert images[0].bytes_in_res == png_bytes.len
	assert images[0].image_data == png_bytes
}

fn test_windows_icon_option_validation() {
	icon := os.join_path(@VEXEROOT, 'examples', 'assets', 'logo.png')
	validate_windows_icon_option(icon, 'windows', 'c', false, false, false, '')!
	for target in ['macos', 'linux'] {
		mut rejected := false
		validate_windows_icon_option(icon, target, 'c', false, false, false, '') or {
			rejected = true
			assert err.msg().contains('Windows executables')
		}
		assert rejected
	}
	mut rejected := false
	validate_windows_icon_option(icon, 'windows', 'c', false, false, true, '') or {
		rejected = true
		assert err.msg().contains('generated C')
	}
	assert rejected
}

fn test_windows_icon_cli_builds_with_all_aliases() {
	mut compiler := ''
	$if !windows {
		compiler = os.find_abs_path_of_executable('x86_64-w64-mingw32-gcc') or { return }
		find_windows_windres(compiler) or { return }
	}
	root := os.join_path(os.vtmp_dir(), 'v3_windows_icon_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root)!
	defer {
		os.rmdir_all(root) or {}
	}
	source := os.join_path(@VEXEROOT, 'examples', 'hello_world.v')
	ico := os.join_path(@VEXEROOT, 'cmd', 'tools', 'vdoc', 'theme', 'favicons', 'favicon.ico')
	png := os.join_path(@VEXEROOT, 'examples', 'assets', 'logo.png')
	for idx, flag in ['-icon', '--icon', '-seticon', '--seticon'] {
		output := os.join_path(root, 'icon_${idx}.exe')
		icon := if idx % 2 == 0 { ico } else { png }
		mut args := ['-nocache', '-os', 'windows']
		args << if idx % 2 == 0 { '-g' } else { '-cg' }
		if compiler != '' {
			// The x86_64 MinGW compiler needs an x86_64 target, also on an arm64 host.
			args << ['-cc', compiler, '-arch', 'amd64']
		}
		if idx % 2 == 0 {
			args << [flag, icon]
		} else {
			args << '${flag}=${icon}'
		}
		args << ['-o', output, source]
		result := cmdexec.run(@VEXE, args)
		assert result.exit_code == 0, result.output
		assert os.is_file(output)
	}
}

fn test_windows_icon_failed_update_does_not_publish_executable() {
	$if windows {
		root := os.join_path(os.vtmp_dir(), 'v3_windows_icon_invalid_${os.getpid()}')
		os.rmdir_all(root) or {}
		os.mkdir_all(root)!
		defer {
			os.rmdir_all(root) or {}
		}
		icon := os.join_path(root, 'invalid.ico')
		os.write_file(icon, 'invalid icon')!
		source := os.join_path(@VEXEROOT, 'examples', 'hello_world.v')
		for existing in [false, true] {
			output := os.join_path(root, 'result.exe')
			if existing {
				os.write_file(output, 'previous output')!
			}
			result := cmdexec.run(@VEXE, ['-nocache', '-os', 'windows', '-icon', icon, '-o', output,
				source])
			assert result.exit_code != 0
			assert result.output.contains('invalid icon file'), result.output
			if existing {
				assert os.read_file(output)! == 'previous output'
			} else {
				assert !os.exists(output)
			}
		}
	}
}

// test_tcc_args_without_object: the args of a retried TinyCC link lose the manifest object,
// every copy of it, and nothing else; there is no retry without an object to drop.
fn test_tcc_args_without_object() {
	args := ['-o', 'out.exe', 'src.c', 'res.o', 'user.o', 'res.o']
	without := tcc_args_without_object(args, 'res.o') or { ['none'] }
	assert without == ['-o', 'out.exe', 'src.c', 'user.o']
	assert args.len == 6
	assert tcc_args_without_object(args, '') == none
	assert tcc_args_without_object(args, 'other.o') == none
	assert tcc_args_without_object([]string{}, 'res.o') == none
}
