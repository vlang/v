module driver

import os

#include <windows.h>

@[unsafe]
fn C.LoadLibraryExW(file_name &u16, file voidptr, flags u32) voidptr

fn C.FindResourceW(module_handle voidptr, name voidptr, type_ voidptr) voidptr
fn C.FreeLibrary(module_handle voidptr) bool
fn C.GetLastError() u32
fn C.GetFullPathNameW(file_name &u16, buffer_length u32, buffer &u16, file_part &&u16) u32

// LOAD_LIBRARY_AS_DATAFILE | LOAD_LIBRARY_AS_IMAGE_RESOURCE: map the resources only.
const windows_load_as_resources = u32(0x22)

// windows_executable_has_manifest reports whether the executable at `exe_path` already
// carries an application manifest, with one of the ids 1 to 3 that Windows looks for.
fn windows_executable_has_manifest(exe_path string) !bool {
	// The finalized output may be past MAX_PATH even when its build directory
	// was shortened. LoadLibraryExW needs a fully qualified extended path there.
	// os.abs_path preserves current-drive-rooted paths such as `\out\app.exe`.
	// Resolve the drive before adding the extended prefix.
	path := exe_path.replace('/', '\\').to_wide()
	// to_wide allocates a buffer that nothing else holds, so it is freed here.
	defer { unsafe { free(path) } }
	mut buffer := []u16{len: 256}
	mut absolute_path := ''
	for {
		length := C.GetFullPathNameW(path, u32(buffer.len), buffer.data, unsafe { nil })
		if length == 0 {
			return error('failed to resolve `${exe_path}` (Windows error ${C.GetLastError()})')
		}
		if length < u32(buffer.len) {
			// Windows returned `length` UTF-16 code units, excluding the terminator.
			absolute_path = unsafe { string_from_wide2(buffer.data, int(length)) }
			break
		}
		buffer = []u16{len: int(length)}
	}
	windows_exe_path := if absolute_path.starts_with('\\\\?\\') || absolute_path.starts_with('\\\\.\\') {
		absolute_path
	} else if absolute_path.starts_with('\\\\') {
		'\\\\?\\UNC\\' + absolute_path[2..]
	} else {
		'\\\\?\\' + absolute_path
	}
	wide_exe_path := windows_exe_path.to_wide()
	// to_wide allocates a buffer that nothing else holds, so it is freed here.
	defer { unsafe { free(wide_exe_path) } }
	module_handle := C.LoadLibraryExW(wide_exe_path, unsafe { nil }, windows_load_as_resources)
	if isnil(module_handle) {
		return error('failed to read the resources of `${windows_exe_path}` (Windows error ${C.GetLastError()})')
	}
	defer {
		C.FreeLibrary(module_handle)
	}
	for id in 1 .. 4 {
		if !isnil(C.FindResourceW(module_handle, windows_resource_id(id),
			windows_resource_id(int(windows_rt_manifest)))) {
			return true
		}
	}
	return false
}

// write_windows_long_path_manifest writes the sidecar of an executable that embeds no
// manifest, unless a `.manifest` file is beside it already, and reports whether it wrote.
fn write_windows_long_path_manifest(exe_path string) !bool {
	if os.is_file('${exe_path}.manifest') {
		return false
	}
	os.write_file('${exe_path}.manifest', windows_long_path_manifest)!
	return true
}

// ensure_windows_long_path_manifest gives an executable without a manifest of its own the
// manifest sidecar. A sidecar that an earlier V build wrote is removed when the executable
// embeds a manifest (Windows then ignores the sidecar) and for MSVC. With `trace` the step
// that was done is printed. It returns the warning to print when the executable could be left
// without its manifest, or ''. Updating PE resources after linking would strip the COFF symbol
// table and DWARF sections with long names, so a sidecar is written instead.
fn ensure_windows_long_path_manifest(exe_path string, is_msvc bool, trace bool) string {
	if is_msvc {
		// An earlier build of the same output may have generated a sidecar. Keep
		// user manifests, but do not opt MSVC's dbghelp startup into long paths.
		if remove_generated_windows_long_path_manifest(exe_path) {
			print_post_link_step(trace, windows_manifest_step(exe_path, .remove_for_msvc))
		}
		return ''
	}
	embedded := windows_executable_has_manifest(exe_path) or {
		// A `.manifest` file beside it (the user's, or V's from an earlier build) may make it
		// longPathAware, so nothing is reported, as before V embedded manifests.
		if os.is_file('${exe_path}.manifest') {
			return ''
		}
		return 'warning: ${exe_path} is not longPathAware: ${err.msg()}'
	}
	if embedded {
		if remove_generated_windows_long_path_manifest(exe_path) {
			print_post_link_step(trace, windows_manifest_step(exe_path, .remove_for_embedded))
		}
		return ''
	}
	wrote := write_windows_long_path_manifest(exe_path) or {
		return 'warning: ${exe_path} is not longPathAware: ${err.msg()}'
	}
	if wrote {
		print_post_link_step(trace, windows_manifest_step(exe_path, .write))
	}
	return ''
}

// remove_generated_windows_long_path_manifest removes the sidecar that a build of V wrote,
// and reports whether it did.
fn remove_generated_windows_long_path_manifest(exe_path string) bool {
	if contents := os.read_file('${exe_path}.manifest') {
		if contents == windows_long_path_manifest {
			os.rm('${exe_path}.manifest') or { return false }
			return true
		}
	}
	return false
}

fn windows_resource_id(id int) voidptr {
	return voidptr(uint(id))
}
