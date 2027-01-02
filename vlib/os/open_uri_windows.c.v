module os

import dl

type ShellExecuteWin = fn (voidptr, &u16, &u16, &u16, &u16, int)

// win_system_dll_path resolves a system DLL to an absolute path under
// GetSystemDirectoryW so that loading it cannot pick up a DLL planted in the
// application or current working directory.
fn win_system_dll_path(name string) !string {
	mut buf := [max_path_buffer_size]u16{}
	sys_len := C.GetSystemDirectoryW(&buf[0], max_path_buffer_size)
	if sys_len == 0 || sys_len >= u32(max_path_buffer_size) {
		return error('os.open_uri: cannot determine the Windows system directory')
	}
	sys_dir := unsafe { string_from_wide2(&buf[0], int(sys_len)) }
	return join_path(sys_dir, name)
}

// open_uri opens a given uri.
pub fn open_uri(uri string) ! {
	mut vopen_uri_cmd := getenv('VOPEN_URI_CMD')
	if vopen_uri_cmd != '' {
		result := exec([...(split_args(vopen_uri_cmd)!), uri])
		if result.exit_code != 0 {
			return error('unable to open url: ${result.output}')
		}
		return
	}
	// Load shell32 by absolute system path to avoid DLL preloading from the
	// executable or working directory.
	handle := dl.open_opt(win_system_dll_path('shell32.dll')!, dl.rtld_now)!
	// https://docs.microsoft.com/en-us/windows/win32/api/shellapi/nf-shellapi-shellexecutew
	func := ShellExecuteWin(dl.sym_opt(handle, 'ShellExecuteW')!)
	// ShellExecuteW starts the handler program through CreateProcessW.
	windows_avoid_long_temp_env()
	// 1 is SW_SHOWNORMAL, but it avoids including winuser.h, and in turn windows.h, which conflicts with raylib
	w_verb := 'open'.to_wide()
	// to_wide allocates a buffer that nothing else holds, so it is freed here.
	defer { unsafe { free(w_verb) } }
	w_uri := uri.to_wide()
	// to_wide allocates a buffer that nothing else holds, so it is freed here.
	defer { unsafe { free(w_uri) } }
	func(unsafe { nil }, w_verb, w_uri, unsafe { nil }, unsafe { nil }, 1)
	dl.close(handle)
}
