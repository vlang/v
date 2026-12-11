// vtest vflags: -gc none -d track_heap -nocache
// On Windows `os.fifo_server` and `os.fifo_client` convert the pipe name to a UTF-16 buffer for
// `CreateNamedPipeW` and `CreateFileW`. Without a collector a buffer that is not freed stays
// allocated, so the test counts the live blocks of the size that buffer has, `(len + 1) * 2`
// bytes, around many calls.
// A block counts only when it starts with the text that buffer holds, so a block of the same
// size that holds something else, such as an error message, is not counted.
import os

#include "@VEXEROOT/vlib/os/testdata/rename_heap_tracking.h"

fn C.rename_heap_watch(size u64)
fn C.rename_heap_watch_text(ascii &char, size u64)
fn C.rename_heap_live_count() int

const calls = 100

// wide_size is the size of the UTF-16 buffer that `to_wide` allocates for the ASCII text `p`.
fn wide_size(p string) u64 {
	return u64((p.len + 1) * 2)
}

// pipe_name is the name Windows gets for the fifo path `name` (see `fifo_pipe_name`).
fn pipe_name(name string) string {
	return '\\\\.\\pipe\\' + name
}

fn serve(name string) ! {
	mut server := os.fifo_server(name, 0o600)!
	server.close()
}

fn test_fifo_client_frees_the_buffer_of_a_missing_pipe_name() {
	name := 'v_fifo_allocations_missing_${os.getpid()}'
	// The count sees a buffer: one `to_wide` of a name that long is one live block until freed.
	C.rename_heap_watch_text(&char(pipe_name(name).str), wide_size(pipe_name(name)))
	probe := pipe_name(name).to_wide()
	assert C.rename_heap_live_count() == 1
	unsafe { free(probe) }
	assert C.rename_heap_live_count() == 0
	C.rename_heap_watch_text(&char(pipe_name(name).str), wide_size(pipe_name(name)))
	mut failures := 0
	for _ in 0 .. calls {
		os.fifo_client(name) or {
			failures++
			continue
		}
		assert false, 'fifo_client connected to a pipe nobody created'
	}
	failed := C.rename_heap_live_count()
	assert failures == calls
	assert failed == 0, 'live buffers after: a client of a missing pipe'
}

fn test_fifo_server_and_client_free_the_buffers_of_the_pipe_name() {
	name := 'v_fifo_allocations_pair_${os.getpid()}'
	C.rename_heap_watch_text(&char(pipe_name(name).str), wide_size(pipe_name(name)))
	for _ in 0 .. calls {
		// The server blocks in ConnectNamedPipe until the client below connects.
		server := spawn serve(name)
		mut client := &os.Fifo(unsafe { nil })
		for {
			client = os.fifo_client(name) or { continue }
			break
		}
		server.wait() or { panic(err) }
		client.close()
	}
	connected := C.rename_heap_live_count()
	assert connected == 0, 'live buffers after: a server and a client of one pipe'
}
