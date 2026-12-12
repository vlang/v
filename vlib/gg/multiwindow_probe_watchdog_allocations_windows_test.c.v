// vtest vflags: -gc none -d track_heap -nocache
// On Windows the multi-window probe watchdog converts four strings to UTF-16 buffers for
// `CreateProcessW`: the executable path, the command line, the work folder, and each
// `NAME=value` entry of the environment block. Without a collector a buffer that is not freed
// stays allocated, so the test counts the live blocks of the size each buffer has,
// `(len + 1) * 2` bytes, around several runs of the watchdog.
import os
import time
import gg.testdata.multiwindow_probe_watchdog as watchdog
import gg.testdata.multiwindow_probe_gate as gate

#include "@VEXEROOT/vlib/os/testdata/rename_heap_tracking.h"

fn C.rename_heap_watch(size u64)
fn C.rename_heap_live_count() int

const runs = 5
const probe_name = 'V_WATCHDOG_ALLOCATIONS_PROBE'

// wide_size is the size of the UTF-16 buffer that `to_wide` allocates for the ASCII string `s`.
fn wide_size(s string) u64 {
	return u64((s.len + 1) * 2)
}

// take records the sizes of the string `s` and of its UTF-16 buffer as used.
fn take(mut taken map[u64]bool, s string) {
	taken[u64(s.len + 1)] = true
	taken[wide_size(s)] = true
}

// environment_leaves tells whether building the environment the way the watchdog does leaves a
// block of `size` bytes. `os.environ()` leaves, on every call, a UTF-8 copy of every raw entry of
// the block (hidden `=C:=...` entries included) and the blocks its map is stored in; the watchdog
// adds its two entries to that map and takes its keys. The count measures all of these, so none
// of them has to be listed here.
fn environment_leaves(size u64, start_file string) bool {
	C.rename_heap_watch(size)
	mut environment := os.environ()
	environment[probe_name] = 'x'
	environment[gate.environment_name] = start_file
	names := environment.keys()
	left := C.rename_heap_live_count()
	assert names.len == environment.len
	return left != 0
}

// padded returns `prefix`, at least 60 `x` characters, then `suffix`: the shortest such string
// whose size and buffer size are not taken yet, and whose buffer size the environment the
// watchdog builds leaves no block of; it records both sizes as used. The 60 keeps every watched
// size well above the small blocks a run also makes.
fn padded(mut taken map[u64]bool, start_file string, prefix string, suffix string) string {
	for n in 60 .. 1000 {
		s := prefix + 'x'.repeat(n) + suffix
		if u64(s.len + 1) !in taken && wide_size(s) !in taken
			&& !environment_leaves(wide_size(s), start_file) {
			take(mut taken, s)
			return s
		}
	}
	panic('no free length after `${prefix}`')
}

struct Fixture {
	executable  string
	work_folder string
	start_file  string
	args        []string
	environment map[string]string
}

// live_after_runs counts the live blocks of `size` bytes left after several watchdog runs.
fn live_after_runs(f Fixture, size u64, with_work_folder bool) int {
	C.rename_heap_watch(size)
	for _ in 0 .. runs {
		result := watchdog.run(
			executable:  f.executable
			args:        f.args
			work_folder: if with_work_folder { f.work_folder } else { '' }
			environment: f.environment
			timeout:     10 * time.second
			start_file:  f.start_file
		) or { panic('the watchdog failed: ${err}') }
		assert result.exit_code == 0
		assert !result.timed_out
		os.rm(f.start_file) or { panic(err) }
	}
	return C.rename_heap_live_count()
}

fn test_watchdog_frees_the_buffers_it_passes_to_create_process() {
	root := os.join_path(os.real_path(os.vtmp_dir()), 'watchdog_allocations_${os.getpid()}')
	start_file := os.join_path(root, 'start_gate')
	// Each run builds its environment from `os.environ()` (see `environment_leaves`), and makes a
	// string, and a UTF-16 buffer, for every entry it passes on. Every watched buffer gets a length
	// whose size no other of these blocks has, so the count sees only it.
	mut taken := map[u64]bool{}
	for name, value in os.environ() {
		take(mut taken, name)
		take(mut taken, value)
		take(mut taken, '${name}=${value}')
	}
	take(mut taken, '${gate.environment_name}=${start_file}')
	take(mut taken, start_file)
	// A copy of cmd.exe under a padded name, `rem` padded text on its command line (`rem` exits with
	// 0 and ignores its text), a padded work folder, and a padded environment value.
	executable := padded(mut taken, start_file, os.join_path(root, 'cmd_copy_'), '.exe')
	work_folder := padded(mut taken, start_file, os.join_path(root, 'work_'), '')
	command_prefix := '${executable} /c rem '
	command_line := padded(mut taken, start_file, command_prefix, '')
	probe_entry := padded(mut taken, start_file, '${probe_name}=', '')
	// The watchdog quotes an argument with a space; then its command line would be longer.
	assert !executable.contains(' ')
	os.mkdir_all(work_folder) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	os.cp(os.join_path(os.getenv('SystemRoot'), 'System32', 'cmd.exe'), executable) or { panic(err) }
	f := Fixture{
		executable:  executable
		work_folder: work_folder
		start_file:  start_file
		args:        ['/c', 'rem', command_line[command_prefix.len..]]
		environment: {
			probe_name: probe_entry[probe_name.len + 1..]
		}
	}
	watched := [wide_size(executable), wide_size(command_line), wide_size(work_folder),
		wide_size(probe_entry)]
	// The count sees a buffer: one `to_wide` of a string that long is one live block until freed.
	C.rename_heap_watch(wide_size(command_line))
	probe := command_line.to_wide()
	assert C.rename_heap_live_count() == 1
	unsafe { free(probe) }
	assert C.rename_heap_live_count() == 0
	// The runs with a work folder make all four buffers; one without makes none for the folder.
	application := live_after_runs(f, watched[0], true)
	cmd_line := live_after_runs(f, watched[1], true)
	folder := live_after_runs(f, watched[2], true)
	entry := live_after_runs(f, watched[3], true)
	no_folder := live_after_runs(f, watched[0], false)
	assert [application, cmd_line, folder, entry, no_folder] == [0, 0, 0, 0, 0], 'live buffers after: executable path, command line, work folder, environment entry, executable path without a work folder'
}
