// vtest batch: allowed
module driver

import os
import v.cmdexec
import v.markused
import v.parser
import v.pref
import v.transform
import v.types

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
	root := os.join_path(os.vtmp_dir(), 'v_windows_tcc_arch_${os.getpid()}')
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

// coff_section is one section header of a COFF object, as read back by the tests.
struct CoffSection {
	name        string
	data        []u8
	relocations int
	flags       u32
}

fn coff_sections(obj []u8) []CoffSection {
	count := int(obj[2]) | int(obj[3]) << 8
	mut sections := []CoffSection{}
	for i in 0 .. count {
		h := 20 + 40 * i
		size := int(u32(obj[h + 16]) | u32(obj[h + 17]) << 8 | u32(obj[h + 18]) << 16 | u32(obj[h + 19]) << 24)
		at := int(u32(obj[h + 20]) | u32(obj[h + 21]) << 8 | u32(obj[h + 22]) << 16 | u32(obj[h + 23]) << 24)
		sections << CoffSection{
			name:        obj[h..h + 8].bytestr().trim_right('\0')
			data:        obj[at..at + size]
			relocations: int(obj[h + 32]) | int(obj[h + 33]) << 8
			flags:       u32(obj[h + 36]) | u32(obj[h + 37]) << 8 | u32(obj[h + 38]) << 16 | u32(obj[h + 39]) << 24
		}
	}
	return sections
}

// test_split_resource_object_keeps_the_tree_and_the_data_apart: the layout llvm-windres and
// llvm-rc's objects have, which GNU ld merges in link order: the resource tree in `.rsrc$01`,
// with one relocation per resource, and the data in `.rsrc$02`. The one-section object, which
// TinyCC needs, stays as it was.
fn test_split_resource_object_keeps_the_tree_and_the_data_apart() ! {
	manifest := WindowsResource{
		typ:  windows_rt_manifest
		id:   1
		data: 'split-manifest-payload'.bytes()
	}
	rcdata := WindowsResource{
		typ:  10
		id:   77
		data: 'split-rcdata-payload'.bytes()
	}
	for arch in ['amd64', 'x86', 'arm64'] {
		split := coff_sections(windows_split_resource_object([manifest, rcdata], arch)!)
		assert split.len == 2, arch
		assert split[0].name == '.rsrc$01', arch
		assert split[1].name == '.rsrc$02', arch
		assert split[0].relocations == 2, arch
		assert split[1].relocations == 0, arch
		tree := split[0].data.bytestr()
		data := split[1].data.bytestr()
		for payload in ['split-manifest-payload', 'split-rcdata-payload'] {
			assert !tree.contains(payload), arch
			assert data.contains(payload), arch
		}
		single := coff_sections(windows_resource_object([manifest, rcdata], arch)!)
		assert single.len == 1, arch
		assert single[0].name == '.rsrc', arch
		// The tree is the same in both, but for where each data entry points.
		assert single[0].data[..32] == split[0].data[..32], arch
	}
	mut empty_rejected := false
	windows_split_resource_object([]WindowsResource{}, 'amd64') or { empty_rejected = true }
	assert empty_rejected
	mut duplicate_rejected := false
	windows_split_resource_object([manifest, manifest], 'amd64') or { duplicate_rejected = true }
	assert duplicate_rejected
	mut arch_rejected := false
	windows_split_resource_object([manifest], 'riscv64') or { arch_rejected = true }
	assert arch_rejected
}

// test_clang_linker_is_the_last_command_of_the_dry_run: the commands below are as clang 23 and
// 21 printed them with `-###`, cut short; the linker is the program of the last one.
fn test_clang_linker_is_the_last_command_of_the_dry_run() {
	cc1 := ' "S:/Tools/llvm-mingw/bin/clang-23.exe" "-cc1" "-triple" "x86_64-w64-windows-gnu"'
	lld := 'clang version 23.0.0\nTarget: x86_64-w64-windows-gnu\n${cc1}\n "S:/Tools/llvm-mingw/bin/ld.lld" "-m" "i386pep" "-o" "x.exe"\n'
	gnu := '${cc1}\n "S:\\\\Tools\\\\mingw64\\\\16.2\\\\bin\\\\ld.exe" "--sysroot=S:\\\\Tools" "-m" "i386pep"\n'
	prefixed := '${cc1}\n "S:\\\\Tools\\\\llvm-mingw\\\\bin\\\\x86_64-w64-mingw32-ld" "-m" "i386pep"\n'
	assert clang_dry_run_linker(lld) == 'ld.lld'
	assert clang_dry_run_linker(gnu) == 'ld.exe'
	assert clang_dry_run_linker(prefixed) == 'x86_64-w64-mingw32-ld'
	assert clang_dry_run_linker('clang: error: no input files\n') == ''
	assert clang_dry_run_linker('') == ''
	for name in ['ld.lld', 'ld.lld.exe', 'LD.LLD.EXE', 'lld', 'lld.exe', 'lld-link', 'lld-link.exe'] {
		assert is_lld_linker(name), name
	}
	for name in ['ld.exe', 'ld', 'ld.bfd', 'x86_64-w64-mingw32-ld', 'ld.gold', 'link.exe', ''] {
		assert !is_lld_linker(name), name
	}
}

// test_clang_linker_record_changes_with_what_decides_the_linker: the record's name follows
// the compiler's file, a `.cfg` file beside it, the flags, a file a flag names, and PATH.
fn test_clang_linker_record_changes_with_what_decides_the_linker() ! {
	root := os.join_path(os.vtmp_dir(), 'v_clang_linker_record_key_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root)!
	defer {
		os.rmdir_all(root) or {}
	}
	compiler := os.join_path(root, 'clang.exe')
	os.write_file(compiler, 'compiler-one')!
	flag_file := os.join_path(root, 'flags.o')
	os.write_file(flag_file, 'flag-file-one')!
	flags := ['-O2', flag_file]
	first := clang_linker_record(compiler, flags)
	assert clang_linker_record(compiler, flags) == first
	assert clang_linker_record(compiler, ['-O2']) != first
	os.write_file(os.join_path(root, 'x86_64-w64-windows-gnu.cfg'), '-fuse-ld=bfd')!
	with_config := clang_linker_record(compiler, flags)
	assert with_config != first
	os.write_file(os.join_path(root, 'x86_64-w64-windows-gnu.cfg'), '-fuse-ld=lld --sysroot=x')!
	changed_config := clang_linker_record(compiler, flags)
	assert changed_config != with_config
	os.write_file(flag_file, 'flag-file-two, longer')!
	changed_flag_file := clang_linker_record(compiler, flags)
	assert changed_flag_file != changed_config
	os.write_file(compiler, 'compiler-two, longer')!
	changed_compiler := clang_linker_record(compiler, flags)
	assert changed_compiler != changed_flag_file
	path := os.getenv('PATH')
	os.setenv('PATH', '${root};${path}', true)
	changed_path := clang_linker_record(compiler, flags)
	os.setenv('PATH', path, true)
	assert changed_path != changed_compiler
	assert clang_linker_record(compiler, flags) == changed_compiler
}

fn test_only_a_user_manifest_beside_the_output_prevents_embedding() ! {
	root := os.join_path(os.vtmp_dir(), 'v_windows_manifest_owner_${os.getpid()}')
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
	root := os.join_path(os.vtmp_dir(), 'v_windows_icon_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root)!
	defer {
		os.rmdir_all(root) or {}
	}
	source := os.join_path(@VEXEROOT, 'examples', 'hello_world.v')
	ico := os.join_path(@VEXEROOT, 'cmd', 'tools', 'vdoc', 'theme', 'favicons', 'favicon.ico')
	png := os.join_path(@VEXEROOT, 'examples', 'assets', 'logo.png')
	mut builds := []thread os.Result{}
	mut outputs := []string{}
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
		outputs << output
		builds << spawn cmdexec.run(@VEXE, args)
	}
	for idx, result in builds.wait() {
		assert result.exit_code == 0, result.output
		assert os.is_file(outputs[idx])
	}
}

fn test_windows_icon_failed_update_does_not_publish_executable() {
	$if windows {
		root := os.join_path(os.vtmp_dir(), 'v_windows_icon_invalid_${os.getpid()}')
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

// test_args_without_object: the args of a retried TinyCC or clang link lose the manifest
// object, every copy of it, and nothing else; there is no retry without an object to drop.
fn test_args_without_object() {
	args := ['-o', 'out.exe', 'src.c', 'res.o', 'user.o', 'res.o']
	without := args_without_object(args, 'res.o') or { ['none'] }
	assert without == ['-o', 'out.exe', 'src.c', 'user.o']
	assert args.len == 6
	assert args_without_object(args, '') == none
	assert args_without_object(args, 'other.o') == none
	assert args_without_object([]string{}, 'res.o') == none
}

fn msvc_test_dirs(paths ...string) {
	for path in paths {
		os.mkdir_all(path) or { panic(err) }
	}
}

fn msvc_test_touch(path string) {
	os.mkdir_all(os.dir(path)) or { panic(err) }
	os.write_file(path, '') or { panic(err) }
}

// msvc_test_install lays out a toolset like the one of a Visual Studio installation and returns
// its directory.
fn msvc_test_install(root string, version string) string {
	tools := os.join_path(root, 'VC', 'Tools', 'MSVC', version)
	msvc_test_dirs(os.join_path(tools, 'include'), os.join_path(tools, 'lib', 'x64'),
		os.join_path(tools, 'lib', 'x86'))
	msvc_test_touch(os.join_path(tools, 'bin', 'Hostx64', 'x64', 'cl.exe'))
	msvc_test_touch(os.join_path(tools, 'bin', 'Hostx64', 'x86', 'cl.exe'))
	return tools
}

// msvc_test_sdk lays out one version of the Windows SDK with the libraries for arches.
fn msvc_test_sdk(root string, version string, arches []string) {
	for part in ['ucrt', 'um', 'shared'] {
		msvc_test_dirs(os.join_path(root, 'Include', version, part))
	}
	for arch in arches {
		msvc_test_dirs(os.join_path(root, 'Lib', version, 'ucrt', arch), os.join_path(root, 'Lib',
			version, 'um', arch))
	}
}

fn msvc_test_root(name string) string {
	// The real path of the temp folder, since `cl` paths are made absolute (macOS has /var -> /private/var).
	root := os.join_path(os.real_path(os.vtmp_dir()), 'v_msvc_env_${name}_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root) or { panic(err) }
	return root
}

// MsvcTestEnvironment remembers the environment variables a test changes, and puts them back.
struct MsvcTestEnvironment {
mut:
	names  []string
	values []string
	was    []bool
}

fn (mut e MsvcTestEnvironment) set(name string, value string) {
	old := os.getenv_opt(name)
	e.names << name
	e.values << (old or { '' })
	e.was << (old != none)
	if value == '' {
		os.unsetenv(name)
	} else {
		os.setenv(name, value, true)
	}
}

fn (e MsvcTestEnvironment) restore() {
	for i := e.names.len - 1; i >= 0; i-- {
		if e.was[i] {
			os.setenv(e.names[i], e.values[i], true)
		} else {
			os.unsetenv(e.names[i])
		}
	}
}

fn test_msvc_arch_dir() {
	assert msvc_arch_dir('amd64') == 'x64'
	assert msvc_arch_dir('x64') == 'x64'
	assert msvc_arch_dir('x86') == 'x86'
	assert msvc_arch_dir('arm64') == 'arm64'
	assert msvc_arch_dir('arm32') == ''
	assert msvc_arch_dir('riscv64') == ''
}

fn test_msvc_cl_location_reads_the_layout_of_a_visual_studio_installation() {
	x64 := msvc_cl_location(r'C:\VS\VC\Tools\MSVC\14.51.36231\bin\Hostx64\x64\cl.exe') or {
		assert false, 'a cl.exe in a Visual Studio layout was not recognized'
		return
	}
	assert x64 == MsvcClLocation{
		tools_dir: 'C:/VS/VC/Tools/MSVC/14.51.36231'
		host:      'x64'
		target:    'x64'
	}
	cross := msvc_cl_location('C:/VS/VC/Tools/MSVC/14.51.36231/bin/Hostx64/arm64/CL.EXE') or {
		assert false, 'a cross compiler was not recognized'
		return
	}
	assert cross.host == 'x64'
	assert cross.target == 'arm64'
	native := msvc_cl_location('C:/VS/VC/Tools/MSVC/14.51.36231/bin/Hostarm64/arm64/cl.exe') or {
		assert false, 'a native arm64 compiler was not recognized'
		return
	}
	assert native.host == 'arm64'
	assert msvc_cl_location(r'C:\tools\cl.exe') == none
	assert msvc_cl_location('C:/a/b/c/bin/Hostfoo/x64/cl.exe') == none
	assert msvc_cl_location('C:/a/b/c/bin/Hostx64/mips/cl.exe') == none
	assert msvc_cl_location('C:/a/b/c/notbin/Hostx64/x64/cl.exe') == none
	assert msvc_cl_location('C:/a/b/c/bin/Hostx64/x64/clang.exe') == none
	assert msvc_cl_location('') == none
}

fn test_msvc_version_order_is_numeric() {
	assert msvc_version_less('10.0.9600.0', '10.0.19041.0')
	assert !msvc_version_less('10.0.19041.0', '10.0.9600.0')
	assert msvc_version_less('14.9.1', '14.10.0')
	assert msvc_version_less('10.0', '10.0.1')
	assert !msvc_version_less('10.0.1', '10.0.1')
	assert !msvc_version_less('10.0.0.0', '10.0')
}

fn test_msvc_is_version_name() {
	assert msvc_is_version_name('10.0.26100.0')
	assert msvc_is_version_name('14.51.36231')
	assert !msvc_is_version_name('wdf')
	assert !msvc_is_version_name('10')
	assert !msvc_is_version_name('10..1')
	assert !msvc_is_version_name('10.0.x')
	assert !msvc_is_version_name('')
	// A part that does not fit an int is not a version, and counts as 0 when it is compared.
	assert msvc_is_version_name('10.0.999999999.0')
	assert !msvc_is_version_name('10.0.9999999999.0')
	assert msvc_version_part('2147483648') == 0
	assert msvc_version_part('12x') == 0
	assert msvc_version_part('') == 0
	assert msvc_version_part('19041') == 19041
	assert msvc_version_less('10.0.9999999999.0', '10.0.1.0')
}

fn test_msvc_tools_dir_of_install_prefers_the_default_toolset_then_the_newest() {
	root := msvc_test_root('install')
	defer {
		os.rmdir_all(root) or {}
	}
	older := msvc_test_install(root, '14.9.100')
	newer := msvc_test_install(root, '14.10.200')
	// Without a default, the newest toolset is the one: 14.10 is newer than 14.9.
	assert msvc_tools_dir_of_install(root, 'x64') == newer
	os.mkdir_all(os.join_path(root, 'VC', 'Auxiliary', 'Build')) or { panic(err) }
	version_file := os.join_path(root, 'VC', 'Auxiliary', 'Build', 'Microsoft.VCToolsVersion.default.txt')
	os.write_file(version_file, '14.9.100\r\n') or { panic(err) }
	assert msvc_tools_dir_of_install(root, 'x64') == older
	// A default that is not installed is not followed.
	os.write_file(version_file, '99.0.0\n') or { panic(err) }
	assert msvc_tools_dir_of_install(root, 'x64') == newer
	assert msvc_tools_dir_of_install(os.join_path(root, 'nothing'), 'x64') == ''
	// A newer toolset that is not complete (a half removed one) is skipped for the next one, and
	// so is a default one that lacks the libraries for the architecture.
	broken := os.join_path(root, 'VC', 'Tools', 'MSVC', '14.99.1')
	msvc_test_dirs(os.join_path(broken, 'include'))
	assert msvc_tools_dir_of_install(root, 'x64') == newer
	os.write_file(version_file, '14.99.1\n') or { panic(err) }
	assert msvc_tools_dir_of_install(root, 'x64') == newer
	// No toolset has libraries for arm64, so none is usable for it.
	assert msvc_tools_dir_of_install(root, 'arm64') == ''
}

fn test_msvc_find_cl_dir_prefers_the_host_and_needs_the_target() {
	root := msvc_test_root('cl_dir')
	defer {
		os.rmdir_all(root) or {}
	}
	tools := msvc_test_install(root, '14.51.1')
	msvc_test_touch(os.join_path(tools, 'bin', 'Hostx86', 'x86', 'cl.exe'))
	assert msvc_find_cl_dir(tools, 'x86', 'x86') == os.join_path(tools, 'bin', 'Hostx86', 'x86')
	assert msvc_find_cl_dir(tools, 'x64', 'x86') == os.join_path(tools, 'bin', 'Hostx64', 'x86')
	// Another host still builds for the target.
	assert msvc_find_cl_dir(tools, 'arm64', 'x64') == os.join_path(tools, 'bin', 'Hostx64', 'x64')
	assert msvc_find_cl_dir(tools, 'x64', 'arm64') == ''
}

fn test_msvc_find_windows_sdk_picks_the_newest_complete_version() {
	root := msvc_test_root('sdk')
	defer {
		os.rmdir_all(root) or {}
	}
	kits := os.join_path(root, 'kits')
	// "10.0.9600.0" sorts after "10.0.19041.0" as text, but is the older SDK.
	msvc_test_sdk(kits, '10.0.9600.0', ['x64'])
	msvc_test_sdk(kits, '10.0.19041.0', ['x64', 'x86'])
	// The newest SDK has no x64 libraries, so it cannot be used for x64.
	msvc_test_sdk(kits, '10.0.26100.0', ['x86'])
	// Newer ones that lack just the C runtime libraries, or just the Windows ones, for x64.
	msvc_test_sdk(kits, '10.0.22621.0', [])
	msvc_test_dirs(os.join_path(kits, 'Lib', '10.0.22621.0', 'ucrt', 'x64'))
	msvc_test_sdk(kits, '10.0.22000.0', [])
	msvc_test_dirs(os.join_path(kits, 'Lib', '10.0.22000.0', 'um', 'x64'))
	msvc_test_dirs(os.join_path(kits, 'Lib', 'wdf'))
	x64 := msvc_find_windows_sdk([kits], 'x64') or {
		assert false, 'no SDK was found for x64'
		return
	}
	assert x64 == MsvcWindowsSdk{
		root:    kits
		version: '10.0.19041.0'
	}
	x86 := msvc_find_windows_sdk([kits], 'x86') or {
		assert false, 'no SDK was found for x86'
		return
	}
	assert x86.version == '10.0.26100.0'
	assert msvc_find_windows_sdk([kits], 'arm64') == none
	// A root without an SDK is skipped for the next one.
	empty := os.join_path(root, 'empty')
	os.mkdir_all(empty) or { panic(err) }
	next := msvc_find_windows_sdk(['', empty, os.join_path(root, 'missing'), kits], 'x64') or {
		assert false, 'the SDK after the roots without one was not found'
		return
	}
	assert next.root == kits
	assert msvc_find_windows_sdk(['', empty], 'x64') == none
}

fn test_msvc_include_and_lib_cover_the_runtime_the_toolset_and_the_sdk() {
	sdk := MsvcWindowsSdk{
		root:    'K'
		version: '10.0.1.0'
	}
	include := msvc_include_value('T', sdk).split(os.path_delimiter)
	assert include == [os.join_path('K', 'Include', '10.0.1.0', 'ucrt'), os.join_path('T', 'include'),
		os.join_path('K', 'Include', '10.0.1.0', 'um'),
		os.join_path('K', 'Include', '10.0.1.0', 'shared')]
	lib := msvc_lib_value('T', sdk, 'x64').split(os.path_delimiter)
	assert lib == [os.join_path('T', 'lib', 'x64'),
		os.join_path('K', 'Lib', '10.0.1.0', 'ucrt', 'x64'),
		os.join_path('K', 'Lib', '10.0.1.0', 'um', 'x64')]
}

fn test_msvc_parse_registry_value() {
	mut env := MsvcTestEnvironment{}
	defer { env.restore() }
	env.set('V_MSVC_UNDEFINED_REGISTRY_TEST', '')
	output := '\r\nHKEY_LOCAL_MACHINE\\SOFTWARE\\Microsoft\\Windows Kits\\Installed Roots\r\n    KitsRoot10    REG_SZ    C:\\Program Files (x86)\\Windows Kits\\10\\\r\n\r\n'
	assert msvc_parse_registry_value(output, 'KitsRoot10') == r'C:\Program Files (x86)\Windows Kits\10\'
	assert msvc_parse_registry_value('    KitsRoot10\tREG_EXPAND_SZ\t%V_MSVC_UNDEFINED_REGISTRY_TEST%\\kits',
		'KitsRoot10') == r'%V_MSVC_UNDEFINED_REGISTRY_TEST%\kits'
	assert msvc_parse_registry_value('    KitsRoot10    REG_DWORD    0x1', 'KitsRoot10') == ''
	assert msvc_parse_registry_value('ERROR: The system was unable to find the specified registry key or value.',
		'KitsRoot10') == ''
	assert msvc_parse_registry_value('', 'KitsRoot10') == ''
}

fn test_msvc_expandable_registry_paths_find_the_sdk() {
	root := msvc_test_root('registry_expand')
	mut env := MsvcTestEnvironment{}
	defer {
		env.restore()
		os.rmdir_all(root) or {}
	}
	kits := os.join_path(root, 'kits with spaces')
	msvc_test_sdk(kits, '10.0.19041.0', ['x64'])
	env.set('V_MSVC_REGISTRY_TEST_ROOT', kits)
	env.set('V_MSVC_UNDEFINED_REGISTRY_TEST', '')
	value := msvc_parse_registry_value('KitsRoot10 REG_EXPAND_SZ %V_MSVC_REGISTRY_TEST_ROOT%',
		'KitsRoot10')
	assert value == kits
	sdk := msvc_find_windows_sdk([value], 'x64') or {
		assert false, 'the SDK under an expanded registry root was not found'
		return
	}
	assert sdk.root == kits
	assert msvc_parse_registry_value('KitsRoot10 REG_SZ %V_MSVC_REGISTRY_TEST_ROOT%',
		'KitsRoot10') == '%V_MSVC_REGISTRY_TEST_ROOT%'
	assert msvc_expand_registry_environment('%V_MSVC_UNDEFINED_REGISTRY_TEST%/kits') ==
		'%V_MSVC_UNDEFINED_REGISTRY_TEST%/kits'
	assert msvc_expand_registry_environment('kits%unfinished') == 'kits%unfinished'
	assert msvc_expand_registry_environment('kits%%') == 'kits%%'
	env.set('V_MSVC_REGISTRY_TEST_ROOT', '%V_MSVC_UNDEFINED_REGISTRY_TEST%')
	assert msvc_expand_registry_environment('%V_MSVC_REGISTRY_TEST_ROOT%') ==
		'%V_MSVC_UNDEFINED_REGISTRY_TEST%'
}

fn test_msvc_prepare_environment_sets_up_what_a_developer_prompt_would() {
	root := msvc_test_root('prepare')
	mut env := MsvcTestEnvironment{}
	defer {
		env.restore()
		os.rmdir_all(root) or {}
	}
	tools := msvc_test_install(os.join_path(root, 'vs'), '14.51.1')
	kits := os.join_path(root, 'kits')
	msvc_test_sdk(kits, '10.0.19041.0', ['x64'])
	nowhere := os.join_path(root, 'nowhere')
	os.mkdir_all(nowhere) or { panic(err) }
	target := pref.Target{
		os:   'windows'
		arch: 'amd64'
	}
	// No `cl` on PATH, and neither INCLUDE nor LIB: the toolset comes from VCToolsInstallDir.
	env.set('PATH', nowhere)
	env.set('INCLUDE', '')
	env.set('LIB', '')
	env.set('VCToolsInstallDir', tools + os.path_separator.str())
	env.set('WindowsSdkDir', kits)
	prepared := msvc_prepare_environment('cl', target)
	assert prepared.problem == ''
	assert prepared.saved.map(it.name) == ['PATH', 'INCLUDE', 'LIB']
	cl_dir := os.join_path(tools, 'bin', 'Hostx64', 'x64')
	assert os.getenv('PATH') == cl_dir + os.path_delimiter + nowhere
	sdk := MsvcWindowsSdk{
		root:    kits
		version: '10.0.19041.0'
	}
	assert os.getenv('INCLUDE') == msvc_include_value(tools, sdk)
	assert os.getenv('LIB') == msvc_lib_value(tools, sdk, 'x64')
	assert os.getenv('INCLUDE').split(os.path_delimiter).len == 4
	assert os.getenv('LIB').split(os.path_delimiter).len == 3
}

fn test_msvc_restore_environment_puts_back_what_the_build_replaced() {
	root := msvc_test_root('restore')
	mut env := MsvcTestEnvironment{}
	defer {
		env.restore()
		os.rmdir_all(root) or {}
	}
	tools := msvc_test_install(os.join_path(root, 'vs'), '14.51.1')
	kits := os.join_path(root, 'kits')
	msvc_test_sdk(kits, '10.0.19041.0', ['x64'])
	nowhere := os.join_path(root, 'nowhere')
	os.mkdir_all(nowhere) or { panic(err) }
	target := pref.Target{
		os:   'windows'
		arch: 'amd64'
	}
	// PATH has a value, and INCLUDE and LIB are not set at all.
	env.set('PATH', nowhere)
	env.set('INCLUDE', '')
	env.set('LIB', '')
	env.set('VCToolsInstallDir', tools)
	env.set('WindowsSdkDir', kits)
	prepared := msvc_prepare_environment('cl', target)
	assert prepared.problem == ''
	assert os.getenv('INCLUDE') != ''
	assert os.getenv('LIB') != ''
	assert os.getenv('PATH') != nowhere
	msvc_restore_environment(prepared.saved)
	assert os.getenv('PATH') == nowhere
	assert os.getenv_opt('INCLUDE') == none
	assert os.getenv_opt('LIB') == none
	// Nothing recorded, nothing restored.
	msvc_restore_environment([]MsvcSavedVariable{})
	assert os.getenv('PATH') == nowhere
	// `was_set` decides, not the value: a variable that was not set before is not set after,
	// and one that was set gets its value back. (Windows cannot tell an unset variable from one
	// set to an empty string, so a non-empty value is what tells these two apart on every OS.)
	env.set('V_MSVC_TEST_VARIABLE', 'during the build')
	msvc_restore_environment([
		MsvcSavedVariable{
			name:    'V_MSVC_TEST_VARIABLE'
			value:   'a value that must not come back'
			was_set: false
		},
	])
	assert os.getenv_opt('V_MSVC_TEST_VARIABLE') == none
	msvc_restore_environment([
		MsvcSavedVariable{
			name:    'V_MSVC_TEST_VARIABLE'
			value:   'before the build'
			was_set: true
		},
	])
	assert os.getenv('V_MSVC_TEST_VARIABLE') == 'before the build'
	// msvc_set_variable records whether the variable was set, and what it was.
	env.set('V_MSVC_TEST_VARIABLE', '')
	mut saved := []MsvcSavedVariable{}
	msvc_set_variable(mut saved, 'V_MSVC_TEST_VARIABLE', 'first')
	msvc_set_variable(mut saved, 'V_MSVC_TEST_VARIABLE', 'second')
	assert saved == [
		MsvcSavedVariable{
			name:    'V_MSVC_TEST_VARIABLE'
			value:   ''
			was_set: false
		},
		MsvcSavedVariable{
			name:    'V_MSVC_TEST_VARIABLE'
			value:   'first'
			was_set: true
		},
	]
	assert os.getenv('V_MSVC_TEST_VARIABLE') == 'second'
	// Restoring in the opposite order brings back the state from before the first change.
	msvc_restore_environment(saved)
	assert os.getenv_opt('V_MSVC_TEST_VARIABLE') == none
}

fn test_msvc_prepare_environment_leaves_no_empty_path_entry() {
	root := msvc_test_root('empty_path')
	mut env := MsvcTestEnvironment{}
	defer {
		env.restore()
		os.rmdir_all(root) or {}
	}
	tools := msvc_test_install(os.join_path(root, 'vs'), '14.51.1')
	kits := os.join_path(root, 'kits')
	msvc_test_sdk(kits, '10.0.19041.0', ['x64'])
	target := pref.Target{
		os:   'windows'
		arch: 'amd64'
	}
	env.set('PATH', '')
	env.set('INCLUDE', '')
	env.set('LIB', '')
	env.set('VCToolsInstallDir', tools)
	env.set('WindowsSdkDir', kits)
	assert msvc_prepare_environment('cl', target).problem == ''
	assert os.getenv('PATH') == os.join_path(tools, 'bin', 'Hostx64', 'x64')
}

fn test_msvc_prepare_environment_keeps_what_is_set() {
	root := msvc_test_root('keep')
	mut env := MsvcTestEnvironment{}
	defer {
		env.restore()
		os.rmdir_all(root) or {}
	}
	tools := msvc_test_install(os.join_path(root, 'vs'), '14.51.1')
	kits := os.join_path(root, 'kits')
	msvc_test_sdk(kits, '10.0.19041.0', ['x64'])
	nowhere := os.join_path(root, 'nowhere')
	os.mkdir_all(nowhere) or { panic(err) }
	target := pref.Target{
		os:   'windows'
		arch: 'amd64'
	}
	env.set('PATH', nowhere)
	env.set('VCToolsInstallDir', tools)
	env.set('WindowsSdkDir', kits)
	// A prompt's own INCLUDE and LIB stay as they are.
	env.set('INCLUDE', 'prompt-include')
	env.set('LIB', 'prompt-lib')
	first := msvc_prepare_environment('cl', target)
	assert first.problem == ''
	assert 'INCLUDE' !in first.saved.map(it.name)
	assert 'LIB' !in first.saved.map(it.name)
	assert os.getenv('INCLUDE') == 'prompt-include'
	assert os.getenv('LIB') == 'prompt-lib'
	msvc_restore_environment(first.saved)
	// Only the missing one is filled in.
	env.set('LIB', '')
	second := msvc_prepare_environment('cl', target)
	assert second.problem == ''
	assert 'INCLUDE' !in second.saved.map(it.name)
	assert 'LIB' in second.saved.map(it.name)
	assert os.getenv('INCLUDE') == 'prompt-include'
	sdk := MsvcWindowsSdk{
		root:    kits
		version: '10.0.19041.0'
	}
	assert os.getenv('LIB') == msvc_lib_value(tools, sdk, 'x64')
}

// msvc_test_cl lays out a `cl` for target in the toolset of an installation, that can be found
// on PATH on every platform, and returns the directory and the file.
fn msvc_test_cl(tools string, target string) (string, string) {
	cl_name := $if windows { 'cl.exe' } $else { 'cl' }
	cl_dir := os.join_path(tools, 'bin', 'Hostx64', target)
	cl_file := os.join_path(cl_dir, cl_name)
	msvc_test_touch(cl_file)
	os.chmod(cl_file, 0o755) or { panic(err) }
	return cl_dir, cl_file
}

fn test_msvc_prepare_environment_follows_the_toolset_of_the_cl_on_path() {
	root := msvc_test_root('follow_cl')
	mut env := MsvcTestEnvironment{}
	defer {
		env.restore()
		os.rmdir_all(root) or {}
	}
	tools := msvc_test_install(os.join_path(root, 'vs'), '14.51.1')
	other := msvc_test_install(os.join_path(root, 'other'), '14.52.2')
	kits := os.join_path(root, 'kits')
	msvc_test_sdk(kits, '10.0.19041.0', ['x64', 'x86'])
	// The `cl` on PATH builds for x64, and belongs to `tools`, not to the toolset that
	// VCToolsInstallDir names.
	cl_dir, _ := msvc_test_cl(tools, 'x64')
	target := pref.Target{
		os:   'windows'
		arch: 'amd64'
	}
	env.set('PATH', cl_dir)
	env.set('INCLUDE', '')
	env.set('LIB', '')
	env.set('VCToolsInstallDir', other)
	env.set('WindowsSdkDir', kits)
	prepared := msvc_prepare_environment('cl', target)
	assert prepared.problem == ''
	// The `cl` is the right one: PATH stays, INCLUDE and LIB come from its toolset.
	assert prepared.saved.map(it.name) == ['INCLUDE', 'LIB']
	sdk := MsvcWindowsSdk{
		root:    kits
		version: '10.0.19041.0'
	}
	assert os.getenv('PATH') == cl_dir
	assert os.getenv('INCLUDE') == msvc_include_value(tools, sdk)
	assert os.getenv('LIB') == msvc_lib_value(tools, sdk, 'x64')
}

fn test_msvc_prepare_environment_swaps_a_cl_for_another_architecture() {
	root := msvc_test_root('swap_cl')
	mut env := MsvcTestEnvironment{}
	defer {
		env.restore()
		os.rmdir_all(root) or {}
	}
	tools := msvc_test_install(os.join_path(root, 'vs'), '14.51.1')
	kits := os.join_path(root, 'kits')
	msvc_test_sdk(kits, '10.0.19041.0', ['x64', 'x86'])
	// The `cl` on PATH builds for x86, but V generates C for x64: the x64 `cl` of the same
	// toolset goes in front of it, and the libraries are the x64 ones.
	x86_dir, _ := msvc_test_cl(tools, 'x86')
	x64_dir := os.join_path(tools, 'bin', 'Hostx64', 'x64')
	target := pref.Target{
		os:   'windows'
		arch: 'amd64'
	}
	env.set('PATH', x86_dir)
	env.set('INCLUDE', '')
	env.set('LIB', '')
	env.set('VCToolsInstallDir', '')
	env.set('WindowsSdkDir', kits)
	prepared := msvc_prepare_environment('cl', target)
	assert prepared.problem == ''
	assert prepared.saved.map(it.name) == ['PATH', 'INCLUDE', 'LIB']
	sdk := MsvcWindowsSdk{
		root:    kits
		version: '10.0.19041.0'
	}
	assert os.getenv('PATH') == x64_dir + os.path_delimiter + x86_dir
	assert os.getenv('LIB') == msvc_lib_value(tools, sdk, 'x64')
	// A target for x86 keeps the x86 `cl`.
	msvc_restore_environment(prepared.saved)
	x86_target := pref.Target{
		os:   'windows'
		arch: 'x86'
	}
	again := msvc_prepare_environment('cl', x86_target)
	assert again.problem == ''
	assert again.saved.map(it.name) == ['INCLUDE', 'LIB']
	assert os.getenv('PATH') == x86_dir
	assert os.getenv('LIB') == msvc_lib_value(tools, sdk, 'x86')
}

fn test_msvc_prepare_environment_reports_an_unavailable_target_compiler() {
	root := msvc_test_root('unavailable_target')
	mut env := MsvcTestEnvironment{}
	defer {
		env.restore()
		os.rmdir_all(root) or {}
	}
	tools := msvc_test_install(os.join_path(root, 'vs'), '14.51.1')
	os.rmdir_all(os.join_path(tools, 'lib', 'x64')) or { panic(err) }
	os.rmdir_all(os.join_path(tools, 'bin', 'Hostx64', 'x64')) or { panic(err) }
	kits := os.join_path(root, 'kits')
	msvc_test_sdk(kits, '10.0.19041.0', ['x86'])
	x86_dir, x86_cl := msvc_test_cl(tools, 'x86')
	target := pref.Target{
		os:   'windows'
		arch: 'amd64'
	}
	env.set('PATH', x86_dir)
	env.set('VCToolsInstallDir', tools)
	env.set('WindowsSdkDir', kits)
	env.set('ProgramFiles(x86)', '')
	env.set('ProgramFiles', '')
	for existing in ['', 'already provided'] {
		env.set('INCLUDE', existing)
		env.set('LIB', existing)
		prepared := msvc_prepare_environment('cl', target)
		assert prepared.problem.contains('x64'), prepared.problem
		assert prepared.saved.len == 0
		assert os.getenv('PATH') == x86_dir
		assert os.getenv('INCLUDE') == existing
		assert os.getenv('LIB') == existing
	}
	// Naming the available x86 compiler by its path remains an explicit choice.
	env.set('INCLUDE', '')
	env.set('LIB', '')
	explicit := msvc_prepare_environment(x86_cl, target)
	assert explicit.problem == '', explicit.problem
	assert os.getenv('PATH') == x86_dir
	sdk := MsvcWindowsSdk{
		root:    kits
		version: '10.0.19041.0'
	}
	assert os.getenv('LIB') == msvc_lib_value(tools, sdk, 'x86')
}

fn test_msvc_prepare_environment_finds_a_target_toolset_after_a_wrong_arch_cl() {
	root := msvc_test_root('target_toolset')
	mut env := MsvcTestEnvironment{}
	defer {
		env.restore()
		os.rmdir_all(root) or {}
	}
	tools := msvc_test_install(os.join_path(root, 'vs'), '14.51.1')
	os.rmdir_all(os.join_path(tools, 'lib', 'x64')) or { panic(err) }
	os.rmdir_all(os.join_path(tools, 'bin', 'Hostx64', 'x64')) or { panic(err) }
	other := msvc_test_install(os.join_path(root, 'other'), '14.52.1')
	kits := os.join_path(root, 'kits')
	msvc_test_sdk(kits, '10.0.19041.0', ['x64'])
	x86_dir, _ := msvc_test_cl(tools, 'x86')
	target := pref.Target{
		os:   'windows'
		arch: 'amd64'
	}
	env.set('PATH', x86_dir)
	env.set('INCLUDE', '')
	env.set('LIB', '')
	env.set('VCToolsInstallDir', other)
	env.set('WindowsSdkDir', kits)
	prepared := msvc_prepare_environment('cl', target)
	assert prepared.problem == '', prepared.problem
	assert os.getenv('PATH').starts_with(os.join_path(other, 'bin', 'Hostx64', 'x64'))
	sdk := MsvcWindowsSdk{
		root:    kits
		version: '10.0.19041.0'
	}
	assert os.getenv('INCLUDE') == msvc_include_value(other, sdk)
	assert os.getenv('LIB') == msvc_lib_value(other, sdk, 'x64')
}

fn test_msvc_prepare_environment_keeps_a_cl_that_is_named_by_its_path() {
	root := msvc_test_root('named_cl')
	mut env := MsvcTestEnvironment{}
	defer {
		env.restore()
		os.rmdir_all(root) or {}
	}
	tools := msvc_test_install(os.join_path(root, 'vs'), '14.51.1')
	kits := os.join_path(root, 'kits')
	msvc_test_sdk(kits, '10.0.19041.0', ['x64', 'x86'])
	// `-cc <path to the x86 cl>` is a choice, so PATH stays, and the libraries are the x86 ones.
	_, x86_cl := msvc_test_cl(tools, 'x86')
	nowhere := os.join_path(root, 'nowhere')
	os.mkdir_all(nowhere) or { panic(err) }
	target := pref.Target{
		os:   'windows'
		arch: 'amd64'
	}
	env.set('PATH', nowhere)
	env.set('INCLUDE', '')
	env.set('LIB', '')
	env.set('VCToolsInstallDir', '')
	env.set('WindowsSdkDir', kits)
	prepared := msvc_prepare_environment(x86_cl, target)
	assert prepared.problem == ''
	assert prepared.saved.map(it.name) == ['INCLUDE', 'LIB']
	sdk := MsvcWindowsSdk{
		root:    kits
		version: '10.0.19041.0'
	}
	assert os.getenv('PATH') == nowhere
	assert os.getenv('LIB') == msvc_lib_value(tools, sdk, 'x86')
}

fn test_msvc_system_reg_exe_is_never_looked_up_on_path() {
	root := msvc_test_root('reg_exe')
	mut env := MsvcTestEnvironment{}
	defer {
		env.restore()
		os.rmdir_all(root) or {}
	}
	fake_reg := os.join_path(root, 'Windows', 'System32', 'reg.exe')
	msvc_test_touch(fake_reg)
	elsewhere := os.join_path(root, 'elsewhere')
	msvc_test_touch(os.join_path(elsewhere, 'reg.exe'))
	env.set('PATH', elsewhere)
	env.set('SystemRoot', os.join_path(root, 'Windows'))
	assert msvc_system_reg_exe() == fake_reg
	// Without a system folder, or without a `reg.exe` in it, there is none: a `reg.exe` that
	// happens to be on PATH does not replace it.
	env.set('SystemRoot', os.join_path(root, 'nothing'))
	assert msvc_system_reg_exe() == ''
	env.set('SystemRoot', '')
	assert msvc_system_reg_exe() == ''
	assert msvc_registry_windows_kits_root() == ''
}

fn test_msvc_prepare_environment_says_what_is_missing() {
	root := msvc_test_root('missing')
	mut env := MsvcTestEnvironment{}
	defer {
		env.restore()
		os.rmdir_all(root) or {}
	}
	nowhere := os.join_path(root, 'nowhere')
	os.mkdir_all(nowhere) or { panic(err) }
	target := pref.Target{
		os:   'windows'
		arch: 'amd64'
	}
	// Nothing to find: no `cl`, no VCToolsInstallDir, and no Visual Studio installer.
	env.set('PATH', nowhere)
	env.set('INCLUDE', '')
	env.set('LIB', '')
	env.set('VCToolsInstallDir', '')
	env.set('ProgramFiles(x86)', nowhere)
	env.set('ProgramFiles', nowhere)
	prepared := msvc_prepare_environment('cl', target)
	assert prepared.problem.contains('Visual Studio C++ tools'), prepared.problem
	assert prepared.problem.contains('Developer Command Prompt'), prepared.problem
	assert prepared.saved.len == 0
	assert os.getenv('INCLUDE') == ''
	assert os.getenv('LIB') == ''
	// An architecture that MSVC does not build for is left to the compiler: nothing is set up,
	// and nothing is reported.
	riscv := pref.Target{
		os:   'windows'
		arch: 'riscv64'
	}
	left_alone := msvc_prepare_environment('cl', riscv)
	assert left_alone.problem == ''
	assert left_alone.saved.len == 0
	assert msvc_no_sdk_message('x64').contains('Windows 10/11 SDK')
}

// msvc_inline_asm_error_for parses `source` as a program for `ccompiler` and returns what
// msvc_inline_asm_error reports for it.
fn msvc_inline_asm_error_for(name string, ccompiler string, source string) ?string {
	path := os.join_path(os.vtmp_dir(), 'msvc_inline_asm_${name}_${os.getpid()}.v')
	os.write_file(path, source) or { panic(err) }
	defer {
		os.rm(path) or {}
	}
	mut prefs := pref.new_preferences()
	prefs.target = pref.target_from('windows', 'amd64') or { panic(err) }
	prefs.ccompiler = ccompiler
	mut p := parser.Parser.new(prefs)
	mut a := p.parse_file(path)
	defer { a.free_parents() }
	mut tc := types.TypeChecker.new(a)
	tc.collect(a)
	tc.check_semantics()
	assert tc.errors.len == 0, tc.errors.str()
	transform.transform(mut a, &tc)
	tc.annotate_types()
	used := markused.mark_used(a, tc)
	return msvc_inline_asm_error(a, used)
}

const msvc_inline_asm_used_source = 'fn add_asm(a int) int {
	mut r := 0
	asm amd64 {
		mov r, a
		; =r (r)
		; r (a)
	}
	return r
}

fn main() {
	println(add_asm(42))
}
'

// write_msvc_inline_asm_source writes the program with a used asm block to a temporary file.
fn write_msvc_inline_asm_source(name string) string {
	path := os.join_path(os.vtmp_dir(), 'msvc_inline_asm_${name}_${os.getpid()}.v')
	os.write_file(path, msvc_inline_asm_used_source) or { panic(err) }
	return path
}

fn test_c_output_for_msvc_keeps_the_inline_asm_block() {
	// Text output is not compiled by V, and a portable snapshot resolves `$if msvc` only when
	// the C compiler runs, so only builds that V hands to `cl` are rejected.
	path := write_msvc_inline_asm_source('c_output')
	c_path := path.all_before_last('.v') + '.c'
	defer {
		os.rm(path) or {}
		os.rm(c_path) or {}
	}
	// The block is `asm amd64`; without `-arch` an Apple silicon host targets Windows on arm64.
	result := cmdexec.run(os.join_path(@VMODROOT, 'v'), ['-os', 'windows', '-arch', 'amd64', '-cc',
		'msvc', '-o', c_path, path])
	assert result.exit_code == 0, result.output
	assert os.read_file(c_path)!.contains('__asm__')
}

fn test_a_build_for_cl_stops_with_a_located_error() {
	// Needs the real cl.exe: the lanes that build with `-cc msvc` have it, anywhere else this
	// test has nothing to run.
	$if !windows {
		return
	}
	os.find_abs_path_of_executable('cl') or { return }
	path := write_msvc_inline_asm_source('build')
	exe_path := path.all_before_last('.v') + '.exe'
	defer {
		os.rm(path) or {}
		os.rm(exe_path) or {}
	}
	result := cmdexec.run(os.join_path(@VMODROOT, 'v'), ['-cc', 'msvc', '-o', exe_path, path])
	assert result.exit_code != 0, result.output
	assert result.output.contains('.v:3:2: error: inline assembly is not supported when the C compiler is MSVC'), result.output
	assert !result.output.contains('C4013'), result.output
	assert !os.exists(exe_path)
}

fn test_a_used_inline_asm_block_is_reported_at_its_source_position() {
	msg := msvc_inline_asm_error_for('used', 'msvc', msvc_inline_asm_used_source) or {
		assert false, 'a used asm block was not reported'
		return
	}
	assert msg.contains('.v:3:2: error: inline assembly is not supported when the C compiler is MSVC'), msg
	assert msg.contains('`\$if !msvc`'), msg
}

fn test_inline_asm_in_an_unused_function_is_not_reported() {
	source := msvc_inline_asm_used_source.replace('println(add_asm(42))', 'println(42)')
	if msg := msvc_inline_asm_error_for('unused', 'msvc', source) {
		assert false, 'unused asm was reported: ${msg}'
	}
}

fn test_inline_asm_in_a_branch_guarded_with_not_msvc_is_not_reported() {
	source := 'fn add_asm(a int) int {
	mut r := 0
	\$if !msvc {
		asm amd64 {
			mov r, a
			; =r (r)
			; r (a)
		}
	} \$else {
		r = a
	}
	return r
}

fn main() {
	println(add_asm(42))
}
'
	if msg := msvc_inline_asm_error_for('guarded', 'msvc', source) {
		assert false, 'a block guarded by `\$if !msvc` was reported: ${msg}'
	}
	// The guard is what keeps the block out: under gcc the same program keeps it.
	msg := msvc_inline_asm_error_for('guarded_gcc', 'gcc', source) or {
		assert false, 'the unguarded branch was not scanned under gcc'
		return
	}
	assert msg.contains(': error: inline assembly is not supported'), msg
}

fn test_top_level_inline_asm_in_a_branch_guarded_with_not_msvc_is_not_reported() {
	source := '\$if !msvc {
	asm amd64 {
		.global msvc_asm_guarded_value
		msvc_asm_guarded_value:
		.quad 48321074923
	}
}

fn main() {
	println(42)
}
'
	if msg := msvc_inline_asm_error_for('top_level_guarded', 'msvc', source) {
		assert false, 'a top-level block guarded by `\$if !msvc` was reported: ${msg}'
	}
	msg := msvc_inline_asm_error_for('top_level_guarded_gcc', 'gcc', source) or {
		assert false, 'the unguarded top-level branch was not scanned under gcc'
		return
	}
	assert msg.contains(': error: inline assembly is not supported'), msg
}

fn test_inline_asm_in_a_closure_stored_in_a_const_is_reported() {
	source := 'const adder = fn (a int) int {
	mut r := 0
	asm amd64 {
		mov r, a
		; =r (r)
		; r (a)
	}
	return r
}

fn main() {
	println(adder(42))
}
'
	msg := msvc_inline_asm_error_for('const_closure', 'msvc', source) or {
		assert false, 'asm in a const closure was not reported'
		return
	}
	assert msg.contains('.v:3:2: error: inline assembly is not supported'), msg
}

fn test_top_level_inline_asm_is_reported() {
	source := 'asm amd64 {
	.global msvc_asm_value
	msvc_asm_value:
	.quad 48321074923
}

fn main() {
	println(42)
}
'
	msg := msvc_inline_asm_error_for('top_level', 'msvc', source) or {
		assert false, 'top-level asm was not reported'
		return
	}
	assert msg.contains('.v:1:1: error: inline assembly is not supported'), msg
}

fn test_a_build_for_clang_cl_reaches_the_c_compiler_with_inline_asm() ! {
	$if windows {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'clang_cl_inline_asm_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	compiler := os.join_path(root, 'clang-cl')
	os.write_file(compiler, '#!/bin/sh\nprintf "CLANG_CL_REACHED\\n" >&2\nexit 99\n')!
	os.chmod(compiler, 0o755)!
	source := os.join_path(root, 'main.v')
	os.write_file(source, msvc_inline_asm_used_source)!
	// Keep the deliberate C failure in this driver instead of retrying with a legacy compiler.
	result := cmdexec.run_in_merged_with_env(os.join_path(@VMODROOT, 'v'), ['-nocache', '-os',
		'windows', '-arch', 'amd64', '-cc', compiler, '-o', os.join_path(root, 'main.exe'), source],
		'', {
		})
	assert result.exit_code != 0, result.output
	assert result.output.contains('CLANG_CL_REACHED'), result.output
	assert !result.output.contains('inline assembly is not supported when the C compiler is MSVC'), result.output
}
