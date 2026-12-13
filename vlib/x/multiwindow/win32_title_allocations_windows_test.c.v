// vtest vflags: -gc none -d track_heap -nocache
// On Windows `Win32Backend.create_window` and `Win32Backend.set_window_title` convert the window
// title to a UTF-16 buffer for `CreateWindowExW` and `SetWindowTextW`. Without a collector a
// buffer that is not freed stays allocated, so the test counts the live blocks of the size that
// buffer has, `(len + 1) * 2` bytes, around many calls.
module multiwindow

#include "@VEXEROOT/vlib/os/testdata/rename_heap_tracking.h"

fn C.rename_heap_watch(size u64)
fn C.rename_heap_live_count() int

const heap_calls = 100

// heap_wide_size is the size of the UTF-16 buffer that `to_wide` allocates for the ASCII text `s`.
fn heap_wide_size(s string) u64 {
	return u64((s.len + 1) * 2)
}

fn heap_window_id(slot int) WindowId {
	return WindowId{
		app_instance: 1
		slot:         slot
		generation:   1
	}
}

fn test_win32_backend_frees_the_buffers_of_window_titles() ! {
	created_title := 'a title given to create_window'
	set_title := 'a title given to set_window_title'
	assert heap_wide_size(created_title) != heap_wide_size(set_title)
	// The count sees a buffer: one `to_wide` of a title that long is one live block until freed.
	C.rename_heap_watch(heap_wide_size(created_title))
	probe := created_title.to_wide()
	assert C.rename_heap_live_count() == 1
	unsafe { free(probe) }
	assert C.rename_heap_live_count() == 0
	mut backend := new_backend(.win32, false)!
	backend.bind_app_native_operations(1, 2, 3)!
	backend.start(false)!
	defer {
		backend.stop() or {}
	}
	// Each window is made and destroyed again, so that the windows do not pile up.
	C.rename_heap_watch(heap_wide_size(created_title))
	for i in 0 .. heap_calls {
		id := heap_window_id(i)
		backend.create_window(id, WindowConfig{
			title:   created_title
			visible: false
		})!
		backend.destroy_window(id)!
	}
	created := C.rename_heap_live_count()
	// One window, retitled many times: the success exit of set_window_title.
	id := heap_window_id(heap_calls)
	backend.create_window(id, WindowConfig{
		title:   'a window to retitle'
		visible: false
	})!
	C.rename_heap_watch(heap_wide_size(set_title))
	for _ in 0 .. heap_calls {
		backend.set_window_title(id, set_title)!
	}
	retitled := C.rename_heap_live_count()
	// An owner whose handle names no window: the native helper returns no window, the error exit of
	// create_window after the conversion. Destroying the owner's native window would drop its
	// record too, so the handle of a window destroyed earlier is put in the record, and the real
	// one put back after.
	gone_id := heap_window_id(heap_calls + 1)
	backend.create_window(gone_id, WindowConfig{
		title:   'a window to destroy'
		visible: false
	})!
	gone_index := backend.win32.window_record_index(gone_id) or {
		return error('the window to destroy is gone')
	}
	stale := backend.win32.windows[gone_index].hwnd
	backend.destroy_window(gone_id)!
	owner_index := backend.win32.window_record_index(id) or {
		return error('the owner window is gone')
	}
	mut owner := backend.win32.windows[owner_index]
	native := owner.hwnd
	owner.hwnd = stale
	failed_title := 'a title for a window whose owner is gone'
	C.rename_heap_watch(heap_wide_size(failed_title))
	for i in 0 .. heap_calls {
		backend.create_window(heap_window_id(heap_calls + 2 + i), WindowConfig{
			title:   failed_title
			visible: false
			owner:   id
		}) or {
			assert err.msg() == err_win32_create_window_failed
			continue
		}
		assert false, 'create_window succeeded with an owner that is not a window'
	}
	failed := C.rename_heap_live_count()
	owner.hwnd = native
	// The error exit of set_window_title is not reached: SetWindowTextW given the handle of a
	// destroyed window returned 1 (last error 1400) on Windows 11, and the defer frees the buffer
	// on both exits alike.
	assert [created, failed, retitled] == [0, 0, 0], 'live buffers after: create_window, create_window with an owner that is not a window, set_window_title'
}
