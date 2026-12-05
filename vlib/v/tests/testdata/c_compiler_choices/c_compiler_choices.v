module c_compiler_choices

import os

// matches_default checks whether the reported system compiler is also available
// under the explicit name. Builds with caller-supplied flags keep the full matrix.
pub fn matches_default(reported string, explicit string) bool {
	if reported != explicit || explicit !in ['gcc', 'clang'] || os.getenv('VFLAGS') != '' {
		return false
	}
	default_path := os.find_abs_path_of_executable('cc') or { return false }
	explicit_path := os.find_abs_path_of_executable(explicit) or { return false }
	return os.real_path(default_path) == os.real_path(explicit_path)
}
