// vtest build: !sanitized_job?
import os

// The memory mode decides when an array is copied, so the search for left-over keys in
// hmac_key_wipe_test.c.v has to pass with each of them.
fn check_mode(mode string) {
	// Ignore the caller's VFLAGS (for example -prealloc), which could change the memory mode.
	os.unsetenv('VFLAGS')
	test := os.join_path(@DIR, 'hmac_key_wipe_test.c.v')
	res := os.exec([@VEXE, mode, '-gc', 'none', '-d', 'track_heap', test])
	assert res.exit_code == 0, '${mode}: ${res.output}'
}

fn test_no_key_is_left_with_autofree() {
	check_mode('-autofree')
}

fn test_no_key_is_left_with_ownership() {
	check_mode('-ownership')
}
