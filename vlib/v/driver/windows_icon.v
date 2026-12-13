module driver

import crypto.sha256
import encoding.binary
import os
import v.cmdexec

const windows_icon_group_resource_id = 1
const max_windows_icon_dimension = 256
const windows_rt_icon = u16(3)
const windows_rt_group_icon = u16(14)
const windows_rt_manifest = u16(24)
// An executable's application manifest uses resource id 1 (CREATEPROCESS_MANIFEST_RESOURCE_ID).
const windows_manifest_resource_id = u16(1)

// windows_long_path_manifest declares the executable longPathAware, so Windows lets it
// use paths past MAX_PATH (the setting applies only to executables that declare it).
const windows_long_path_manifest = '<?xml version="1.0" encoding="UTF-8" standalone="yes"?>
<assembly xmlns="urn:schemas-microsoft-com:asm.v1" manifestVersion="1.0">
  <application xmlns="urn:schemas-microsoft-com:asm.v3">
    <windowsSettings>
      <longPathAware xmlns="http://schemas.microsoft.com/SMI/2016/WindowsSettings">true</longPathAware>
    </windowsSettings>
  </application>
</assembly>
'

// WindowsResource is one resource to link into a Windows executable, in the neutral language.
struct WindowsResource {
	typ  u16
	id   u16
	data []u8
}

struct WindowsIconImage {
	width        u8
	height       u8
	color_count  u8
	planes       u16
	bit_count    u16
	bytes_in_res u32
	image_data   []u8
}

struct WindowsIconSize {
	width  int
	height int
}

fn windows_icon_inline_option_value(arg string) ?string {
	for prefix in ['-icon=', '--icon=', '-seticon=', '--seticon='] {
		if arg.starts_with(prefix) {
			return arg[prefix.len..]
		}
	}
	return none
}

fn validate_windows_icon_option(icon_path string, target_os string, backend string, is_shared bool, is_o bool, c_only bool, generate_c_project string) ! {
	if icon_path == '' {
		return
	}
	if target_os != 'windows' || backend != 'c' || is_o || is_shared {
		return error('`-icon` is supported only when building Windows executables with the C backend')
	}
	if generate_c_project != '' || c_only {
		return error('`-icon` cannot be used when emitting generated C instead of a Windows executable')
	}
	if !os.is_file(icon_path) {
		return error('icon file `${icon_path}` does not exist')
	}
	if os.file_ext(icon_path).to_lower_ascii() !in ['.ico', '.png'] {
		return error('`-icon` accepts only `.ico` or `.png` files')
	}
}

fn prepare_cross_windows_icon_resource(icon_path string, build_dir string, c_compiler string, verbose bool) !string {
	ico_path := prepare_windows_icon_ico_path(icon_path, build_dir)!
	rc_path := os.join_path_single(build_dir, 'icon.rc')
	obj_path := os.join_path_single(build_dir, 'icon.o')
	os.write_file(rc_path, '1 ICON ${rc_quoted_string(ico_path)}\n')!
	windres := find_windows_windres(c_compiler)!
	args := ['-i', rc_path, '-o', obj_path, '-O', 'coff']
	if verbose {
		println('  > ${cmdexec.display(windres, args)}')
	}
	res := cmdexec.run(windres, args)
	if res.exit_code != 0 {
		return error('failed to compile Windows icon resource with `${windres}`: ${res.output.trim_space()}')
	}
	return obj_path
}

// prepare_windows_resources writes the resource input for a Windows executable into
// `build_dir` and returns its path: the icon at `icon_path` (when not empty) and, with
// `long_path_manifest`, V's longPathAware manifest. MSVC-style linkers get a `.res` file and
// take icons only; the others get a COFF object, in two sections with `split_sections` (see
// `windows_split_resource_object`), else in one, which TinyCC needs.
fn prepare_windows_resources(icon_path string, long_path_manifest bool, build_dir string, arch string, is_msvc bool, split_sections bool) !string {
	mut images := []WindowsIconImage{}
	if icon_path != '' {
		images = parse_ico_file(prepare_windows_icon_ico_path(icon_path, build_dir)!)!
	}
	if is_msvc {
		if long_path_manifest {
			return error('the long-path manifest is not linked into MSVC executables')
		}
		if images.len == 0 {
			return error('no Windows resources to link')
		}
		// MSVC-style linkers merge .res inputs with other resources, including their
		// generated manifest. A precompiled resource object prevents that merge.
		res_path := os.join_path_single(build_dir, 'icon.res')
		os.write_file_array(res_path, windows_icon_resource_file(images))!
		return res_path
	}
	mut resources := []WindowsResource{}
	if images.len > 0 {
		resources << windows_icon_resources(images)!
	}
	if long_path_manifest {
		resources << WindowsResource{
			typ:  windows_rt_manifest
			id:   windows_manifest_resource_id
			data: windows_long_path_manifest.bytes()
		}
	}
	// The manifest alone has its own name: clang links it as a second object beside the icon's.
	obj_path := os.join_path_single(build_dir, if images.len == 0 {
		'windows_manifest.o'
	} else {
		'windows_resources.o'
	})
	object := if split_sections {
		windows_split_resource_object(resources, arch)!
	} else {
		windows_resource_object(resources, arch)!
	}
	os.write_file_array(obj_path, object)!
	return obj_path
}

// windows_icon_resources lists an icon's images (RT_ICON, ids 1 to n) and its group
// (RT_GROUP_ICON, id 1) as resources.
fn windows_icon_resources(images []WindowsIconImage) ![]WindowsResource {
	if images.len == 0 || images.len >= 0xffff {
		return error('Windows icon resources require between 1 and 65534 images')
	}
	mut resources := []WindowsResource{cap: images.len + 1}
	for i, image in images {
		resources << WindowsResource{
			typ:  windows_rt_icon
			id:   u16(i + 1)
			data: image.image_data
		}
	}
	resources << WindowsResource{
		typ:  windows_rt_group_icon
		id:   windows_icon_group_resource_id
		data: build_group_icon_resource(images)
	}
	return resources
}

// user_windows_manifest_beside reports whether something other than V's own sidecar is at
// `<exe_path>.manifest`. Windows ignores that file once the executable embeds a manifest, so
// V embeds none then and leaves the user's file in control.
fn user_windows_manifest_beside(exe_path string) bool {
	sidecar := '${exe_path}.manifest'
	if !os.exists(sidecar) {
		return false
	}
	if !os.is_file(sidecar) {
		return true
	}
	contents := os.read_file(sidecar) or { return true }
	return contents != windows_long_path_manifest
}

fn windows_icon_resource_file(images []WindowsIconImage) []u8 {
	mut data := []u8{}
	// A .res file starts with an empty resource header.
	append_windows_resource_record(mut data, 0, 0, []u8{})
	for i, image in images {
		append_windows_resource_record(mut data, 3, u16(i + 1), image.image_data)
	}
	append_windows_resource_record(mut data, 14, windows_icon_group_resource_id,
		build_group_icon_resource(images))
	return data
}

fn append_windows_resource_record(mut data []u8, typ u16, id u16, payload []u8) {
	append_le_u32(mut data, u32(payload.len))
	append_le_u32(mut data, 32) // Header size, including ordinal type and name.
	append_le_u16(mut data, 0xffff)
	append_le_u16(mut data, typ)
	append_le_u16(mut data, 0xffff)
	append_le_u16(mut data, id)
	append_le_u32(mut data, 0) // Data version.
	append_le_u16(mut data, if typ == 0 { u16(0) } else { u16(0x1010) })
	append_le_u16(mut data, 0) // Neutral language.
	append_le_u32(mut data, 0) // Version.
	append_le_u32(mut data, 0) // Characteristics.
	data << payload
	for data.len % 4 != 0 {
		data << u8(0)
	}
}

fn windows_icon_resource_arch(target_arch string, c_compiler string, flags []string) string {
	// An explicit cross compiler can select its own architecture without `-arch`.
	// Match its object format, just as windres did for cross-compiled icons.
	mut triple := os.file_name(c_compiler).to_lower_ascii()
	mut machine_flag := ''
	for i, flag in flags {
		if flag.starts_with('--target=') {
			triple = flag.all_after('=')
		} else if flag in ['-target', '--target'] && i + 1 < flags.len {
			triple = flags[i + 1]
		} else if flag in ['-m32', '-m64'] {
			machine_flag = flag
		}
	}
	if machine_flag != '' {
		return if machine_flag == '-m32' { 'x86' } else { 'amd64' }
	}
	for prefix in ['x86_64-', 'i686-', 'i386-', 'aarch64-'] {
		if triple.starts_with(prefix) {
			return match prefix {
				'x86_64-' { 'amd64' }
				'aarch64-' { 'arm64' }
				else { 'x86' }
			}
		}
	}
	return target_arch
}

// windows_tcc_resource_arch is the architecture of the resource object that TinyCC links.
// TinyCC ignores `-arch` and builds for its own target, so a target triple in its name (as
// in `i386-win32-tcc`) or a `-m32`/`-m64` flag decides, then the machine of the `tcc`
// executable itself (a native TinyCC targets that machine). It is '' when none of them says,
// for example when the executable cannot be read.
fn windows_tcc_resource_arch(tcc string, flags []string) string {
	named := windows_icon_resource_arch('', tcc, flags)
	if named != '' {
		return named
	}
	path := if os.is_file(tcc) { tcc } else { os.find_abs_path_of_executable(tcc) or { '' } }
	return windows_executable_arch(path) or { '' }
}

// windows_executable_arch reads the machine field of the PE executable at `path`.
fn windows_executable_arch(path string) !string {
	mut f := os.open(path)!
	defer {
		f.close()
	}
	mut dos := []u8{len: 64}
	if f.read_bytes_into(0, mut dos)! != dos.len || dos[0] != `M` || dos[1] != `Z` {
		return error('`${path}` is not a PE executable')
	}
	mut header := []u8{len: 6}
	pe := u64(binary.little_endian_u32(dos[60..64]))
	if f.read_bytes_into(pe, mut header)! != header.len || header[0] != `P` || header[1] != `E`
		|| header[2] != 0 || header[3] != 0 {
		return error('`${path}` is not a PE executable')
	}
	return match binary.little_endian_u16(header[4..6]) {
		0x8664 { 'amd64' }
		0x14c { 'x86' }
		0xaa64 { 'arm64' }
		else { error('`${path}` is for an unknown machine') }
	}
}

// args_without_object returns `args` without `object`, every copy of it, or none when
// `object` is '' or not among them. A link that failed with the object holding V's manifest is
// run again with what this returns: TinyCC links one resource object only (two fail with
// `'__start_rsrc' defined twice`), and a clang link may fail over it for a reason V cannot
// foresee, such as a machine other than the one clang builds for.
fn args_without_object(args []string, object string) ?[]string {
	if object == '' || object !in args {
		return none
	}
	return args.filter(it != object)
}

// WindowsResourceTree is the resource directory of a COFF object and the data it points to.
// Each data entry's RVA field holds the offset of its data within `data`; `entries` holds the
// offset of each data entry within `tree`, where the linker relocates it.
struct WindowsResourceTree {
	tree    []u8
	data    []u8
	entries []int
}

// windows_resource_machine returns the COFF machine and the type of a 32-bit image-relative
// relocation for `arch`.
fn windows_resource_machine(arch string) !(u16, u16) {
	return match arch {
		'amd64' { u16(0x8664), u16(3) }
		'x86' { u16(0x14c), u16(7) }
		'arm64' { u16(0xaa64), u16(2) }
		else { error('Windows resources are not supported for architecture `${arch}`') }
	}
}

// windows_resource_object emits a single-section COFF object holding `resources`, accepted
// by TinyCC, MinGW and LLD. Let the linker add the resources: UpdateResourceW drops COFF
// symbols and sections whose long names refer to the COFF string table, including DWARF.
// The order of `resources` does not matter; each type and id may occur once.
fn windows_resource_object(resources []WindowsResource, arch string) ![]u8 {
	machine, relocation_type := windows_resource_machine(arch)!
	built := windows_resource_tree(resources)!
	mut section := built.tree.clone()
	for entry in built.entries {
		rva := binary.little_endian_u32(section[entry..entry + 4])
		binary.little_endian_put_u32(mut section[entry..entry + 4], rva + u32(built.tree.len))
	}
	section << built.data
	n := built.entries.len
	// COFF header (20 bytes), section header (40), data, relocations, one section
	// symbol (18), an x86 feature symbol, and the empty string table (4).
	// Each data RVA refers to symbol 0.
	relocations := 60 + section.len
	symbols := relocations + 10 * n
	mut obj := []u8{len: 60}
	binary.little_endian_put_u16(mut obj[0..2], machine)
	binary.little_endian_put_u16(mut obj[2..4], 1)
	binary.little_endian_put_u32(mut obj[8..12], u32(symbols))
	binary.little_endian_put_u32(mut obj[12..16], if arch == 'x86' { u32(2) } else { u32(1) })
	for i, b in '.rsrc'.bytes() {
		obj[20 + i] = b
	}
	binary.little_endian_put_u32(mut obj[36..40], u32(section.len))
	binary.little_endian_put_u32(mut obj[40..44], 60)
	binary.little_endian_put_u32(mut obj[44..48], u32(relocations))
	binary.little_endian_put_u16(mut obj[52..54], u16(n))
	binary.little_endian_put_u32(mut obj[56..60], 0x40300040)
	obj << section
	for entry in built.entries {
		append_le_u32(mut obj, u32(entry))
		append_le_u32(mut obj, 0)
		append_le_u16(mut obj, relocation_type)
	}
	append_windows_section_symbol(mut obj, '.rsrc', 1)
	append_windows_feature_symbol(mut obj, arch)
	append_le_u32(mut obj, 4)
	return obj
}

// windows_split_resource_object emits `resources` as llvm-windres and llvm-rc lay them out: the
// resource tree in `.rsrc$01`, with one relocation per resource against the section symbol of
// `.rsrc$02`, which holds the data. GNU ld drops the resources of such an object when another
// resource object is linked before it, so with this object last a program's own manifest wins
// over V's, as it does with lld, and an executable left without V's manifest gets the sidecar;
// a one-section object's manifest won with GNU ld whatever the order. TinyCC does not link this
// layout. The order of `resources` does not matter; each type and id may occur once.
fn windows_split_resource_object(resources []WindowsResource, arch string) ![]u8 {
	machine, relocation_type := windows_resource_machine(arch)!
	built := windows_resource_tree(resources)!
	n := built.entries.len
	// COFF header (20 bytes), two section headers (80), the tree, its relocations, the data,
	// two section symbols (36), an x86 feature symbol, and the empty string table (4).
	tree_at := 100
	relocations := tree_at + built.tree.len
	data_at := relocations + 10 * n
	symbols := data_at + built.data.len
	mut obj := []u8{len: 100}
	binary.little_endian_put_u16(mut obj[0..2], machine)
	binary.little_endian_put_u16(mut obj[2..4], 2)
	binary.little_endian_put_u32(mut obj[8..12], u32(symbols))
	binary.little_endian_put_u32(mut obj[12..16], if arch == 'x86' { u32(3) } else { u32(2) })
	for s, name in ['.rsrc$01', '.rsrc$02'] {
		h := 20 + 40 * s
		for i, b in name.bytes() {
			obj[h + i] = b
		}
		size, at := if s == 0 { built.tree.len, tree_at } else { built.data.len, data_at }
		binary.little_endian_put_u32(mut obj[h + 16..h + 20], u32(size))
		binary.little_endian_put_u32(mut obj[h + 20..h + 24], u32(at))
		if s == 0 {
			binary.little_endian_put_u32(mut obj[h + 24..h + 28], u32(relocations))
			binary.little_endian_put_u16(mut obj[h + 32..h + 34], u16(n))
		}
		// Initialized, readable data, with no alignment of its own, as llvm-windres writes it.
		binary.little_endian_put_u32(mut obj[h + 36..h + 40], 0x40000040)
	}
	obj << built.tree
	for entry in built.entries {
		append_le_u32(mut obj, u32(entry))
		append_le_u32(mut obj, 1) // The section symbol of `.rsrc$02`.
		append_le_u16(mut obj, relocation_type)
	}
	obj << built.data
	append_windows_section_symbol(mut obj, '.rsrc$01', 1)
	append_windows_section_symbol(mut obj, '.rsrc$02', 2)
	append_windows_feature_symbol(mut obj, arch)
	append_le_u32(mut obj, 4)
	return obj
}

// append_windows_section_symbol appends the static symbol of section `number`, named `name`
// (at most 8 bytes), with no auxiliary symbols.
fn append_windows_section_symbol(mut obj []u8, name string, number u16) {
	obj << name.bytes()
	for _ in name.len .. 8 {
		obj << u8(0)
	}
	append_le_u32(mut obj, 0)
	append_le_u16(mut obj, number)
	append_le_u16(mut obj, 0)
	obj << [u8(3), 0] // IMAGE_SYM_CLASS_STATIC, no auxiliary symbols.
}

// append_windows_feature_symbol marks an x86 object SafeSEH compatible: resource data has no
// exception handlers, and LLVM's resource writer marks it so that default x86 LLD links accept
// it. Other machines get no symbol.
fn append_windows_feature_symbol(mut obj []u8, arch string) {
	if arch == 'x86' {
		obj << '@feat.00'.bytes()
		append_le_u32(mut obj, 0x11)
		append_le_u16(mut obj, 0xffff) // IMAGE_SYM_ABSOLUTE.
		append_le_u16(mut obj, 0)
		obj << [u8(3), 0]
	}
}

// windows_resource_tree lays out `resources` as a resource directory of three levels (type,
// id, neutral language) followed by one data entry per resource, and their data, each padded
// to 4 bytes. The order of `resources` does not matter; each type and id may occur once.
fn windows_resource_tree(resources []WindowsResource) !WindowsResourceTree {
	n := resources.len
	if n == 0 || n >= 0xffff {
		return error('a Windows resource object holds between 1 and 65534 resources')
	}
	// A resource directory lists its id entries in ascending order.
	mut sorted := resources.clone()
	sorted.sort_with_compare(fn (a &WindowsResource, b &WindowsResource) int {
		if a.typ != b.typ {
			return if a.typ < b.typ { -1 } else { 1 }
		}
		return if a.id < b.id {
			-1
		} else if a.id > b.id {
			1
		} else {
			0
		}
	})
	mut types := []u16{}
	for i, resource in sorted {
		if i > 0 && resource.typ == sorted[i - 1].typ && resource.id == sorted[i - 1].id {
			return error('Windows resource ${resource.typ}/${resource.id} is given twice')
		}
		if types.len == 0 || types.last() != resource.typ {
			types << resource.typ
		}
	}
	// Three directory levels: resource type, resource id, then neutral language. Each type's
	// id directory is followed by the language directories of its resources.
	mut offset := 16 + 8 * types.len
	mut id_directories := []int{cap: types.len}
	mut language_directories := []int{cap: n}
	mut first := 0
	for typ in types {
		mut count := 0
		for first + count < n && sorted[first + count].typ == typ {
			count++
		}
		id_directories << offset
		offset += 16 + 8 * count
		for _ in 0 .. count {
			language_directories << offset
			offset += 24
		}
		first += count
	}
	data_entries := offset
	mut section := []u8{len: data_entries + 16 * n}
	mut data := []u8{}
	mut entries := []int{cap: n}
	binary.little_endian_put_u16(mut section[14..16], u16(types.len))
	first = 0
	for t, typ in types {
		put_windows_resource_entry(mut section, 16 + 8 * t, typ, u32(id_directories[t]) | 0x80000000)
		ids := id_directories[t]
		mut count := 0
		for first + count < n && sorted[first + count].typ == typ {
			i := first + count
			put_windows_resource_entry(mut section, ids + 16 + 8 * count, sorted[i].id,
				u32(language_directories[i]) | 0x80000000)
			count++
		}
		binary.little_endian_put_u16(mut section[ids + 14..ids + 16], u16(count))
		first += count
	}
	for i, resource in sorted {
		language := language_directories[i]
		entry := data_entries + 16 * i
		binary.little_endian_put_u16(mut section[language + 14..language + 16], 1)
		put_windows_resource_entry(mut section, language + 16, 0, u32(entry))
		put_windows_resource_entry(mut section, entry, u32(data.len), u32(resource.data.len))
		entries << entry
		data << resource.data
		for data.len % 4 != 0 {
			data << u8(0)
		}
	}
	return WindowsResourceTree{
		tree:    section
		data:    data
		entries: entries
	}
}

fn put_windows_resource_entry(mut data []u8, offset int, name u32, value u32) {
	binary.little_endian_put_u32(mut data[offset..offset + 4], name)
	binary.little_endian_put_u32(mut data[offset + 4..offset + 8], value)
}

fn prepare_windows_icon_ico_path(icon_path string, build_dir string) !string {
	match os.file_ext(icon_path).to_lower_ascii() {
		'.ico' {
			return icon_path
		}
		'.png' {
			png_bytes := os.read_bytes(icon_path)!
			ico_bytes := png_to_ico_bytes(png_bytes)!
			ico_path := os.join_path_single(build_dir, 'icon.ico')
			os.write_file_array(ico_path, ico_bytes)!
			return ico_path
		}
		else {
			return error('`-icon` accepts only `.ico` or `.png` files')
		}
	}
}

fn find_windows_windres(c_compiler string) !string {
	compiler_dir := if c_compiler.contains('/') || c_compiler.contains('\\') {
		os.dir(c_compiler)
	} else {
		''
	}
	compiler_name := executable_stem(os.file_name(c_compiler))
	mut candidates := []string{}
	for suffix in ['-gcc', '-clang', '-cc', '-g++', '-clang++'] {
		if compiler_name.ends_with(suffix) {
			candidates << '${compiler_name[..compiler_name.len - suffix.len]}-windres'
		}
	}
	candidates << 'windres'
	candidates << 'llvm-windres'
	for candidate in candidates {
		for name in [candidate, '${candidate}.exe'] {
			if compiler_dir != '' {
				full_path := os.join_path(compiler_dir, name)
				if os.is_file(full_path) {
					return full_path
				}
			}
			if resolved := os.find_abs_path_of_executable(name) {
				return resolved
			}
		}
	}
	return error('could not find `windres`, which is needed for `-icon` while cross-compiling to Windows')
}

fn executable_stem(name string) string {
	lower_name := name.to_lower_ascii()
	if lower_name.ends_with('.exe') {
		return name[..name.len - 4]
	}
	return name
}

fn rc_quoted_string(path string) string {
	return '"' + path.replace('\\', '\\\\').replace('"', '\\"') + '"'
}

fn parse_ico_file(path string) ![]WindowsIconImage {
	return parse_ico_bytes(os.read_bytes(path)!)
}

fn parse_ico_bytes(data []u8) ![]WindowsIconImage {
	if data.len < 6 {
		return error('invalid icon file: missing ICO header')
	}
	if binary.little_endian_u16(data[0..2]) != 0 || binary.little_endian_u16(data[2..4]) != 1 {
		return error('invalid icon file: expected an ICO header')
	}
	image_count := int(binary.little_endian_u16(data[4..6]))
	if image_count <= 0 {
		return error('invalid icon file: no icon images were found')
	}
	if data.len < 6 + (image_count * 16) {
		return error('invalid icon file: truncated icon directory')
	}
	mut images := []WindowsIconImage{cap: image_count}
	for i := 0; i < image_count; i++ {
		entry_offset := 6 + (i * 16)
		image_size := int(binary.little_endian_u32(data[entry_offset + 8..entry_offset + 12]))
		image_offset := int(binary.little_endian_u32(data[entry_offset + 12..entry_offset + 16]))
		image_end := image_offset + image_size
		if image_offset < 0 || image_size <= 0 || image_offset > data.len || image_end > data.len {
			return error('invalid icon file: icon image ${i + 1} points outside the file')
		}
		images << WindowsIconImage{
			width:        data[entry_offset]
			height:       data[entry_offset + 1]
			color_count:  data[entry_offset + 2]
			planes:       binary.little_endian_u16(data[entry_offset + 4..entry_offset + 6])
			bit_count:    binary.little_endian_u16(data[entry_offset + 6..entry_offset + 8])
			bytes_in_res: u32(image_size)
			image_data:   data[image_offset..image_end].clone()
		}
	}
	return images
}

fn png_to_ico_bytes(png []u8) ![]u8 {
	size := png_dimensions(png)!
	mut ico := []u8{cap: 22 + png.len}
	append_le_u16(mut ico, 0)
	append_le_u16(mut ico, 1)
	append_le_u16(mut ico, 1)
	ico << u8(if size.width == max_windows_icon_dimension { 0 } else { size.width })
	ico << u8(if size.height == max_windows_icon_dimension { 0 } else { size.height })
	ico << u8(0)
	ico << u8(0)
	append_le_u16(mut ico, 1)
	append_le_u16(mut ico, 32)
	append_le_u32(mut ico, u32(png.len))
	append_le_u32(mut ico, u32(22))
	ico << png
	return ico
}

fn png_dimensions(png []u8) !WindowsIconSize {
	if png.len < 24 {
		return error('invalid PNG icon file: missing PNG header')
	}
	if png[0] != 0x89 || png[1] != `P` || png[2] != `N` || png[3] != `G` || png[4] != 0x0d
		|| png[5] != 0x0a || png[6] != 0x1a || png[7] != 0x0a {
		return error('invalid PNG icon file: bad PNG signature')
	}
	if png[12] != `I` || png[13] != `H` || png[14] != `D` || png[15] != `R` {
		return error('invalid PNG icon file: missing IHDR chunk')
	}
	width := int(binary.big_endian_u32(png[16..20]))
	height := int(binary.big_endian_u32(png[20..24]))
	if width <= 0 || height <= 0 || width > max_windows_icon_dimension
		|| height > max_windows_icon_dimension {
		return error('PNG icons must be between 1x1 and 256x256 pixels')
	}
	return WindowsIconSize{
		width:  width
		height: height
	}
}

fn build_group_icon_resource(images []WindowsIconImage) []u8 {
	mut data := []u8{cap: 6 + (images.len * 14)}
	append_le_u16(mut data, 0)
	append_le_u16(mut data, 1)
	append_le_u16(mut data, u16(images.len))
	for i, image in images {
		data << image.width
		data << image.height
		data << image.color_count
		data << u8(0)
		append_le_u16(mut data, image.planes)
		append_le_u16(mut data, image.bit_count)
		append_le_u32(mut data, image.bytes_in_res)
		append_le_u16(mut data, u16(i + 1))
	}
	return data
}

fn append_le_u16(mut data []u8, value u16) {
	mut buf := []u8{len: 2}
	binary.little_endian_put_u16(mut buf, value)
	data << buf
}

fn append_le_u32(mut data []u8, value u32) {
	mut buf := []u8{len: 4}
	binary.little_endian_put_u32(mut buf, value)
	data << buf
}

// clang_links_with_lld reports whether `compiler`, a clang, links a program built with the
// flags of `plan` through lld. It asks clang itself: `-###` prints the commands clang would run,
// the linker last, without running them. The answer is recorded under V's temporary folder,
// keyed by the compiler's path and file identity, the `.cfg` files beside it (clang reads its
// default configuration there), the environment that sends a linker to other files, PATH, and
// the flags with the identity of each file among them. Without a record, the dry run needs an
// input, written into `build_dir`. A dry run that fails or names no linker answers false and is
// not recorded. A record can go stale when something outside its key changes what clang runs.
fn clang_links_with_lld(compiler string, plan &V3CCompilerFlagPlan, build_dir string) bool {
	path := os.find_abs_path_of_executable(compiler) or { compiler }
	record := clang_linker_record(path, plan.all_flags([]))
	if recorded := os.read_file(record) {
		if recorded in ['lld\n', 'other\n'] {
			return recorded == 'lld\n'
		}
	}
	input := os.join_path_single(build_dir, 'v_linker_probe.c')
	os.write_file(input, '') or { return false }
	mut args := plan.compiler_args(os.join_path_single(build_dir, 'v_linker_probe.exe'), [
		input,
	], [])
	args << '-###'
	dry_run := cmdexec.run(path, args)
	if dry_run.exit_code != 0 {
		return false
	}
	linker := clang_dry_run_linker(dry_run.output)
	if linker == '' {
		return false
	}
	lld := is_lld_linker(linker)
	os.mkdir_all(os.dir(record)) or { return lld }
	// Readers take the record whole or not at all.
	staged := '${record}.${os.getpid()}.tmp'
	os.write_file(staged, if lld { 'lld\n' } else { 'other\n' }) or { return lld }
	os.mv(staged, record) or { os.rm(staged) or {} }
	return lld
}

// clang_linker_record returns the path of the record of which linker the clang at `path` runs
// with `flags`; see `clang_links_with_lld` for what its name covers.
fn clang_linker_record(path string, flags []string) string {
	mut key := ['v3-clang-linker-1', path, v3_cache_file_identity(path),
		v3_link_environment_signature(), os.getenv('PATH')]
	mut configs := os.glob(os.join_path(os.dir(path), '*.cfg')) or { []string{} }
	configs.sort()
	for config in configs {
		key << config
		key << v3_cache_file_identity(config)
	}
	for flag in flags {
		key << flag
		if flag.len > 0 && flag[0] != `-` && os.is_file(flag) {
			key << v3_cache_file_identity(flag)
		}
	}
	return os.join_path(os.vtmp_dir(), 'v3_clang_linker', sha256.hexhash(key.join('\x00')))
}

// clang_dry_run_linker returns the file name of the program in the last command that clang
// printed for `-###`, or '' when it printed none. Each command is a line that starts with
// ` "`, the program's path in quotes, with `\` doubled.
fn clang_dry_run_linker(output string) string {
	mut program := ''
	for line in output.split_into_lines() {
		if !line.starts_with(' "') {
			continue
		}
		end := line.index_after('"', 2) or { continue }
		program = line[2..end].replace('\\\\', '\\')
	}
	return program.all_after_last('/').all_after_last('\\')
}

// is_lld_linker reports whether `name`, the file name of a linker, is one of LLVM's: `ld.lld`,
// `lld` or `lld-link`, with or without `.exe`, in any case.
fn is_lld_linker(name string) bool {
	return name.to_lower().trim_string_right('.exe') in ['ld.lld', 'lld', 'lld-link']
}
