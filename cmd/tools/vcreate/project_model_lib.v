module main

import os
import v.pref

// Avoid filenames that V would treat as tests or conditional sources.
// An empty target catches all specific platforms except the _nix group.
fn library_filename(module_name string) string {
	file := module_name + '.v'
	if module_name.ends_with('_test') || module_name.ends_with('_default') || module_name.ends_with('_nix')
		|| module_name.contains('_d_') || module_name.contains('_notd_')
		|| pref.file_has_incompatible_target_suffix(file, pref.Target{}) {
		return module_name.replace('_', '-') + '.v'
	}
	return file
}

fn (mut c Create) set_lib_project_files() {
	base := if c.new_dir { c.name } else { '' }
	// A package name may contain hyphens, but the V module identifier cannot.
	module_name := c.name.replace('-', '_')
	// Imports resolve directories; preserve the manifest when its name differs.
	module_dir := if c.new_dir || module_name == os.file_name(os.getwd()) {
		base
	} else {
		os.join_path(base, module_name)
	}
	c.files << ProjectFiles{
		path:    os.join_path(module_dir, library_filename(module_name))
		content: 'module ${module_name}

// square calculates the second power of `x`
pub fn square(x int) int {
	return x * x
}
'
	}
	c.files << ProjectFiles{
		path:    os.join_path(base, 'tests', 'square_test.v')
		content: 'import ${module_name}

fn test_square() {
	assert ${module_name}.square(2) == 4
}
'
	}
}
