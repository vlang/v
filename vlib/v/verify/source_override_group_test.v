module verify

// The groups of files the compiler lets declare one function, one per file.
fn test_source_override_groups_the_compiler_accepts() {
	for files in [
		['dir/bits.v', 'dir/bits.c.v'],
		['dir/bits.c.v', 'dir/bits.amd64.v', 'dir/bits.arm64.v'],
		// One OS-qualified C file is the C member of the family.
		['dir/bits.v', 'dir/bits_windows.c.v'],
		['dir/bits_nix.c.v', 'dir/bits.amd64.v'],
		['dir/bits_default.c.v', 'dir/bits.v'],
		// Files that share their OS qualifier are a family by their names alone.
		['dir/bits_windows.v', 'dir/bits_windows.c.v'],
		['dir/bits_linux.c.v', 'dir/bits_linux.amd64.v'],
	] {
		assert is_source_override_group(files), files.str()
	}
}

fn test_source_override_groups_the_compiler_refuses() {
	for files in [
		// No specialised file: two plain files are a redefinition.
		['dir/bits.v', 'dir/other.v'],
		['dir/bits.v', 'dir/bits.v'],
		// Unrelated names.
		['dir/zz.c.v', 'dir/bits.amd64.v'],
		// Two C files are both compiled by a C build.
		['dir/bits.c.v', 'dir/bits_windows.c.v'],
		['dir/bits_nix.c.v', 'dir/bits_linux.c.v'],
		['dir/bits_nix.c.v', 'dir/bits_linux.c.v', 'dir/bits.v'],
		// An OS-qualified file that is no C file keeps its whole name.
		['dir/bits_windows.v', 'dir/bits.amd64.v'],
		// Everything after `_d_` names a define.
		['dir/bits_d_linux.c.v', 'dir/bits.v'],
	] {
		assert !is_source_override_group(files), files.str()
	}
}
