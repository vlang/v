#flag -I @VEXEROOT/vlib/v/tests/pointers
#include "c_pointer_output_cast.h"
#include <stdlib.h>

fn C.pointer_output_cast_probe(&voidptr)
fn C.pointer_output_pair_cast_probe(&voidptr, &voidptr) bool
fn C.pointer_output_pair_cast_valid(voidptr, voidptr) bool

struct PointerOutputCastHandles {
mut:
	child_stdout_read  &u32 = unsafe { nil }
	child_stdout_write &u32 = unsafe { nil }
}

fn test_c_pointer_output_cast_updates_caller_storage() {
	mut output := voidptr(unsafe { nil })
	C.pointer_output_cast_probe(voidptr(&output))
	assert !isnil(output)
	if !isnil(output) {
		assert unsafe { *&i64(output) } == 37
	}
}

fn test_c_pointer_output_pair_cast_updates_local_handles() {
	mut read_handle := voidptr(unsafe { nil })
	mut write_handle := voidptr(unsafe { nil })
	assert C.pointer_output_pair_cast_probe(voidptr(&read_handle), voidptr(&write_handle))
	assert C.pointer_output_pair_cast_valid(read_handle, write_handle)
}

fn test_c_pointer_output_pair_cast_updates_value_struct_fields() {
	mut handles := PointerOutputCastHandles{}
	assert C.pointer_output_pair_cast_probe(voidptr(&handles.child_stdout_read), voidptr(&handles.child_stdout_write))
	assert C.pointer_output_pair_cast_valid(handles.child_stdout_read, handles.child_stdout_write)
}

fn test_c_pointer_output_pair_cast_updates_heap_struct_fields() {
	mut handles := &PointerOutputCastHandles{}
	assert C.pointer_output_pair_cast_probe(voidptr(&handles.child_stdout_read), voidptr(&handles.child_stdout_write))
	assert C.pointer_output_pair_cast_valid(handles.child_stdout_read, handles.child_stdout_write)
}

fn C.malloc(size uint) voidptr
fn C.free(value voidptr)

@[aligned: 8]
struct AllocatorAlignedCell {
	value int
}

type AllocatorAlignedCells = [2]AllocatorAlignedCell

fn release_c_aligned_cells(value &AllocatorAlignedCells) {
	unsafe { C.free(value) }
}

fn release_v_aligned_cells(value &AllocatorAlignedCells) {
	unsafe { free(value) }
}

@[unsafe]
fn test_aligned_array_cast_keeps_the_c_allocation_family() {
	// The requested alignment is within malloc's guarantee on the supported targets.
	mut cells := unsafe { &AllocatorAlignedCells(C.malloc(sizeof(AllocatorAlignedCells))) }
	assert cells != unsafe { nil }
	unsafe {
		cells[0] = AllocatorAlignedCell{ value: 17 }
		cells[1] = AllocatorAlignedCell{ value: 23 }
	}
	assert unsafe { cells[0].value + cells[1].value } == 40
	release_c_aligned_cells(cells)
}

@[unsafe]
fn test_aligned_array_cast_and_literal_share_the_v_allocation_family() {
	mut cells := unsafe { &AllocatorAlignedCells(malloc(int(sizeof(AllocatorAlignedCells)))) }
	assert cells != unsafe { nil }
	unsafe {
		cells[0] = AllocatorAlignedCell{ value: 31 }
		cells[1] = AllocatorAlignedCell{ value: 37 }
	}
	assert unsafe { cells[0].value + cells[1].value } == 68
	release_v_aligned_cells(cells)
	release_v_aligned_cells(&AllocatorAlignedCells{})
}

@[aligned: 64]
struct AllocatorCacheLine {
	value int
}

type AllocatorCacheLines = [2]AllocatorCacheLine

fn test_aligned_literal_keeps_alignment_with_the_selected_allocator() {
	mut cells := &AllocatorCacheLines{}
	assert uint(voidptr(cells)) % 64 == 0
	unsafe {
		cells[0] = AllocatorCacheLine{ value: 43 }
		cells[1] = AllocatorCacheLine{ value: 47 }
	}
	assert unsafe { cells[0].value + cells[1].value } == 90
	unsafe { free(cells) }
}
