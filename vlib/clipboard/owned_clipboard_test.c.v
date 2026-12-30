// vtest build: linux && clipboard_x11_test?
// vtest ownership
// vtest vflags: -ownership -gc none -d track_heap -nocache
module main

import clipboard

#include "@VEXEROOT/vlib/os/testdata/rename_heap_tracking.h"

fn C.rename_heap_watch(size u64)
fn C.rename_heap_live_count() int

fn test_owned_clipboard_scope() {
	C.rename_heap_watch(sizeof(clipboard.Clipboard))
	{
		owner := clipboard.new_owned()
		cb := owner.get()
		assert voidptr(cb) == voidptr(owner.get())
		assert C.rename_heap_live_count() > 0
	}
	assert C.rename_heap_live_count() == 0
}

fn test_owned_clipboard_early_release() {
	mut owner := clipboard.new_owned()
	owner.drop()
	owner.drop()
}
