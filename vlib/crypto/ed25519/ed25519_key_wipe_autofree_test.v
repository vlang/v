// vtest build: !sanitized_job?
import os

// `-autofree` decides when a slice is copied, so the search for left-over keys in
// ed25519_key_wipe_test.c.v has to pass with it too.
fn test_no_key_is_left_with_autofree() {
	// Ignore the caller's VFLAGS (for example -prealloc), which could change the memory mode.
	os.unsetenv('VFLAGS')
	test := os.join_path(@DIR, 'ed25519_key_wipe_test.c.v')
	res := os.exec([@VEXE, '-autofree', '-gc', 'none', '-d', 'track_heap', test])
	assert res.exit_code == 0, res.output
}
