module builtin

// Windows bare kernel32 layer: the Win32 declarations and constants of the
// bare runtime, spelled without <windows.h>. The shared C type aliases
// (C.DWORD, C.HANDLE, ...) live in builtin_windows.c.v. A declaration that a
// hosted file also makes is emitted once; the SDK prototype wins when
// <windows.h> is included.

#flag windows -lkernel32

// Memory protection and allocation types (winnt.h).
const v_bare_mem_commit = u32(0x1000)
const v_bare_mem_reserve = u32(0x2000)
const v_bare_mem_release = u32(0x8000)
const v_bare_page_readwrite = u32(0x04)

// File access and creation (winbase.h).
const v_bare_generic_read = u32(0x80000000)
const v_bare_generic_write = u32(0x40000000)
const v_bare_file_append_data = u32(0x0004)
const v_bare_file_share_read = u32(0x01)
const v_bare_file_share_write = u32(0x02)
const v_bare_file_share_delete = u32(0x04)
const v_bare_open_existing = u32(3)
const v_bare_create_always = u32(2)
const v_bare_open_always = u32(4)
const v_bare_truncate_existing = u32(5)
const v_bare_create_new = u32(1)
const v_bare_file_attribute_normal = u32(0x80)
const v_bare_file_begin = u32(0)
const v_bare_file_current = u32(1)
const v_bare_file_end = u32(2)
const v_bare_movefile_replace_existing = u32(1)
const v_bare_invalid_handle_value = voidptr(-1)

// Process snapshot flags (tlhelp32.h).
const v_bare_th32cs_snap_process = u32(0x2)

// Memory.
fn C.VirtualFree(addr voidptr, size uint, free_type u32) int

// Clocks.
fn C.GetSystemTime(system_time &VWinSystemTime)
fn C.SystemTimeToFileTime(system_time &VWinSystemTime, file_time &VWinFileTime) int
fn C.QueryPerformanceCounter(count &u64) C.BOOL
fn C.QueryPerformanceFrequency(frequency &u64) C.BOOL

// Command line and environment.
fn C.GetCommandLineW() &u16
fn C.GetEnvironmentVariableW(name &u16, buffer &u16, size u32) u32

// Files and directories.
fn C.CreateFileW(lpFileName &u16, dwDesiredAccess u32, dwShareMode u32, lpSecurityAttributes voidptr, dwCreationDisposition u32, dwFlagsAndAttributes u32, hTemplateFile voidptr) voidptr
fn C.GetCurrentDirectoryW(len u32, buf &u16) u32
fn C.SetCurrentDirectoryW(path &u16) int

// LARGE_INTEGER is passed by value to SetFilePointerEx. The V shape gives the
// checker a field to set; the generated C names the SDK union.
@[typedef]
pub struct C.LARGE_INTEGER {
pub mut:
	QuadPart i64
}

fn C.SetFilePointerEx(handle voidptr, distance C.LARGE_INTEGER, new_pos &C.LARGE_INTEGER, method u32) int
fn C.GetFileSizeEx(handle voidptr, size &i64) int
fn C.SetEndOfFile(handle voidptr) int
fn C.CreateDirectoryW(path &u16, attributes voidptr) int
fn C.DeleteFileW(path &u16) bool
fn C.RemoveDirectoryW(path &u16) bool
fn C.MoveFileExW(existing &u16, new_name &u16, flags u32) int
fn C.FindNextFileW(find voidptr, data voidptr) int
fn C.CreatePipe(read_pipe &voidptr, write_pipe &voidptr, attributes voidptr, size u32) bool
fn C.ResumeThread(handle voidptr) u32
fn C.GetFileInformationByHandle(handle voidptr, information voidptr) i32
fn C.DeviceIoControl(handle voidptr, code u32, in_buffer voidptr, in_size u32, out_buffer voidptr, out_size u32, returned &u32, overlapped voidptr) int
fn C.SetFileAttributesW(file_name &u16, attributes u32) int
fn C.PeekNamedPipe(pipe voidptr, buffer voidptr, buffer_size u32, read &u32, available &u32, left &u32) bool

// VWinProcessEntry32 matches PROCESSENTRY32W. The ULONG_PTR field is a
// pointer so its width follows the target (4 bytes on x86, 8 on x64).
struct VWinProcessEntry32 {
	entry_size          u32
	usage               u32
	process_id          u32
	default_heap_id     voidptr
	module_id           u32
	thread_count        u32
	parent_process_id   u32
	priority_class_base i32
	flags               u32
	exe_file            [260]u16
}

// Process snapshot (tlhelp32.h). <windows.h> does not declare these, so
// @[c_extern] asks the C backend for the prototypes instead of assuming an
// included header owns them.
@[c_extern]
fn C.CreateToolhelp32Snapshot(flags u32, process_id u32) voidptr

@[c_extern]
fn C.Process32FirstW(snapshot voidptr, entry &VWinProcessEntry32) int

@[c_extern]
fn C.Process32NextW(snapshot voidptr, entry &VWinProcessEntry32) int
