// vtest build: !musl?
import os

const vroot = os.dir(@VEXE)

// check_module returns the `must be called from an unsafe block` warnings
// that `v -check` reports for `vlib/<mod>` with the given flags.
fn check_module(flags string, mod string) []string {
	mut args := [@VEXE]
	args << flags.fields()
	args << ['-check', '-shared', os.join_path(vroot, 'vlib', mod)]
	res := os.exec(args)
	return res.output.split_into_lines().filter(it.contains('must be called from an `unsafe` block'))
}

// Helpers such as prealloc_scope_begin, malloc and strings.Builder.free stay
// @[unsafe]; the thread entry and scheduler paths that call them must keep
// their unsafe blocks on every target, including the Windows-only files.
fn test_unsafe_only_calls_keep_their_unsafe_blocks() {
	for flags, mod in {
		'-os linux -d prealloc':   'sync'
		'-os windows -d prealloc': 'sync'
		'-os macos':               'goroutines'
		'-os linux -autofree':     'strconv'
	} {
		warnings := check_module(flags, mod)
		assert warnings == [], '${flags} ${mod}: ${warnings}'
	}
}
