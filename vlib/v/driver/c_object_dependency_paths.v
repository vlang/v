module driver

// c_object_dependency_path_args prevents GCC from shortening a system header's lookup
// path to its real path. The lookup path is part of the dependency: a symlink can
// select another unchanged header between builds. Keep the flag in the compile
// arguments too, so preprocessed text and the object use the same __FILE__ spelling
// and manifests made before this flag was added cannot match the request key.
fn c_object_dependency_path_args(args []string, version string) []string {
	mut result := args.clone()
	if !c_object_version_is_gcc(version) {
		return result
	}
	// share_preprocessed_c_object expects the language pair at the end.
	at := if result.len >= 2 && result[result.len - 2] == '-x' {
		result.len - 2
	} else {
		result.len
	}
	result.insert(at, '-fno-canonical-system-headers')
	return result
}

fn c_object_version_is_gcc(version string) bool {
	mut gcc_banner := false
	mut gcc_copyright := false
	for line in version.split_into_lines() {
		banner := line.trim_space()
		// Compatibility driver names do not turn Clang or TinyCC into GCC.
		if banner.starts_with('clang version ') || banner.contains(' clang version ')
			|| banner.starts_with('tcc version ') {
			return false
		}
		if banner.contains(' (') {
			mut name := banner.all_before(' (')
			if name.ends_with('.exe') {
				name = name[..name.len - 4]
			}
			name = name.trim_right('0123456789').trim_right('-')
			if name in ['cc', 'c++', 'gcc', 'g++'] || name.ends_with('-gcc')
				|| name.ends_with('-g++') {
				gcc_banner = true
			}
		}
		if banner.starts_with('Copyright (C) ')
			&& banner.ends_with(' Free Software Foundation, Inc.') {
			gcc_copyright = true
		}
	}
	return gcc_banner && gcc_copyright
}
