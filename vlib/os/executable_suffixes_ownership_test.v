// vtest ownership
// vtest vflags: -ownership
import os

// Each lookup frees the suffix list it gets under -ownership. The list must
// be a copy of the module's constant, or the next lookup reads freed memory.
fn test_repeated_executable_lookups_under_ownership() {
	$if windows {
		return
	}
	mut found := []string{}
	for _ in 0 .. 4 {
		found << os.find_abs_path_of_executable('sh') or { '' }
	}
	assert found[0].len > 0
	for path in found {
		assert path == found[0]
	}
}
