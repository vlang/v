module os

import dl

type ShellExecuteWin = fn (voidptr, &u16, &u16, &u16, &u16, int)

// open_uri opens a given uri.
@[unsafe]
pub fn open_uri(uri string) ! {
	mut vopen_uri_cmd := getenv('VOPEN_URI_CMD')
	if vopen_uri_cmd != '' {
		result := exec([...(split_args(vopen_uri_cmd)!), uri])
		if result.exit_code != 0 {
			return error('unable to open url: ${result.output}')
		}
		return
	}
	handle := dl.open_opt('shell32', dl.rtld_now)!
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
