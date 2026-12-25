// vtest vflags: -gc none -d track_heap -nocache
// On Windows `os.execute` and `os.exec` convert the command line, and `os.exec` an absolute
// program path, to UTF-16 buffers for `CreateProcessW`. Without a collector a buffer that is not
// freed stays allocated, so the test counts the live blocks of the size each buffer has,
// `(len + 1) * 2` bytes, around several calls.
// A block counts only when it starts with the text that buffer holds, so a block of the same
// size that holds something else, such as an error message, is not counted.
module os

import strings

#include "@VEXEROOT/vlib/os/testdata/rename_heap_tracking.h"

fn C.rename_heap_watch(size u64)
fn C.rename_heap_watch_text(ascii &char, size u64)
fn C.rename_heap_live_count() int

// Each call would leave a block, so a few calls show it. Every one of them asks Windows to start
// a program, which takes about a second on a busy CI runner.
const calls = 5

// wide_size is the size of the UTF-16 buffer that `to_wide` allocates for the ASCII text `p`.
fn wide_size(p string) u64 {
	return u64((p.len + 1) * 2)
}

fn test_execute_frees_the_buffer_of_its_command_line() {
	cmd := 'exit 0'
	// `execute` runs `cmd` through cmd.exe and expands environment variables in the command line,
	// which replaces the pointer to the converted command line with one to a stack buffer.
	command_line := 'cmd /s /c "${cmd}"'
	// The count sees a buffer: one `to_wide` of a text that long is one live block until freed.
	C.rename_heap_watch_text(&char(command_line.str), wide_size(command_line))
	probe := command_line.to_wide()
	assert C.rename_heap_live_count() == 1
	unsafe { free(probe) }
	assert C.rename_heap_live_count() == 0
	C.rename_heap_watch_text(&char(command_line.str), wide_size(command_line))
	for _ in 0 .. calls {
		assert execute(cmd).exit_code == 0
	}
	executed := C.rename_heap_live_count()
	assert executed == 0, 'live buffers after: execute'
}

fn test_exec_frees_the_buffers_of_its_command_line_and_program() {
	program := getenv('ComSpec')
	assert is_abs_path(program) && is_file(program)
	args := [program, '/c', 'exit 0']
	command_line := requote_arg(args[0]) + ' ' + requote_args(args[1..])
	assert wide_size(command_line) != wide_size(program)
	C.rename_heap_watch_text(&char(command_line.str), wide_size(command_line))
	for _ in 0 .. calls {
		assert exec(args).exit_code == 0
	}
	line_live := C.rename_heap_live_count()
	C.rename_heap_watch_text(&char(program.str), wide_size(program))
	for _ in 0 .. calls {
		assert exec(args).exit_code == 0
	}
	program_live := C.rename_heap_live_count()
	// A program that does not exist reaches the exit where `CreateProcessW` fails.
	missing := join_path(vtmp_dir(), 'exec_allocations_${getpid()}_missing.exe')
	assert !exists(missing)
	// The count sees a buffer of that path: this fails, rather than counting nothing, for a path
	// the count cannot match, such as one in a temporary folder whose name is not ASCII.
	C.rename_heap_watch_text(&char(missing.str), wide_size(missing))
	probe := missing.to_wide()
	assert C.rename_heap_live_count() == 1
	unsafe { free(probe) }
	assert C.rename_heap_live_count() == 0
	C.rename_heap_watch_text(&char(missing.str), wide_size(missing))
	mut codes := []int{}
	for _ in 0 .. calls {
		codes << exec([missing]).exit_code
	}
	failed := C.rename_heap_live_count()
	// The result still carries the code `CreateProcessW` set (ERROR_FILE_NOT_FOUND).
	assert codes == []int{len: calls, init: 2}
	assert [line_live, program_live, failed] == [0, 0, 0], 'live buffers after: command line, program, a missing program'
}

fn test_exec_frees_the_buffer_it_reads_the_output_into() {
	// The output is collected in `strings.new_builder(1024)`. Its block also holds the array
	// header, so its size is found by allocating one such builder. The block starts with that
	// header, not with text, so it is watched by size alone: another block of the same size could
	// only make this fail on correct code, never hide a builder that is not freed.
	mut block := u64(0)
	for size in u64(1024) .. 1024 + 64 {
		C.rename_heap_watch(size)
		mut probe := strings.new_builder(1024)
		found := C.rename_heap_live_count() == 1
		unsafe { probe.free() }
		if found {
			block = size
			break
		}
	}
	assert block != 0, 'no block of 1024 to 1087 bytes holds a builder of 1024 bytes'
	C.rename_heap_watch(block)
	for _ in 0 .. calls {
		assert exec(['cmd', '/d', '/c', 'exit', '/b', '0']).exit_code == 0
	}
	assert C.rename_heap_live_count() == 0, 'live output buffers after: exec'
}
