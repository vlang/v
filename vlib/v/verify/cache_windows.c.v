module verify

#include <windows.h>

fn C.MoveFileExW(existing_file_name &u16, new_file_name &u16, flags u32) i32

// MOVEFILE_REPLACE_EXISTING makes `MoveFileExW` replace a file that already has the new name.
const windows_movefile_replace_existing = u32(1)

// windows_replace_proof_file renames `source` to `destination` in one step, replacing a file
// that is already there, as `rename` does on POSIX. `os.rename` is `_wrename` on Windows, which
// fails when `destination` exists. It mirrors `windows_replace_file` in `v.driver`.
fn windows_replace_proof_file(source string, destination string) ! {
	windows_source := source.replace('/', '\\')
	windows_destination := destination.replace('/', '\\')
	wide_source := windows_source.to_wide()
	wide_destination := windows_destination.to_wide()
	defer {
		// MoveFileExW borrows the unmanaged buffers allocated by to_wide.
		unsafe {
			free(voidptr(wide_source))
			free(voidptr(wide_destination))
		}
	}
	if C.MoveFileExW(wide_source, wide_destination, windows_movefile_replace_existing) == 0 {
		// Read the code before another API call overwrites it.
		code := C.GetLastError()
		return error_with_code('failed to replace `${windows_destination}` with `${windows_source}` (Windows error ${code})',
			int(code))
	}
}
