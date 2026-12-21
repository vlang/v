import os

// host_os_qualifier is an OS qualifier that the host's file selection accepts.
fn host_os_qualifier() string {
	$if windows {
		return '_windows'
	}
	return '_nix'
}

// write_family_project writes a program that prints `fam.which()` and the
// module `fam`, whose files are `files`: name -> the text `which()` returns.
fn write_family_project(name string, files map[string]string) !string {
	root := os.join_path(os.vtmp_dir(), 'override_family_${name}_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(os.join_path(root, 'fam'))!
	os.write_file(os.join_path(root, 'main.v'), 'module main\n\nimport fam\n\nfn main() {\n\tprintln(fam.which())\n}\n')!
	for file, text in files {
		os.write_file(os.join_path(root, 'fam', file), 'module fam\n\npub fn which() string {\n\treturn "${text}"\n}\n')!
	}
	return root
}

// An OS-qualified C file and the WASM file of the same name are one family:
// `rand_windows.c.v` beside `rand.wasm.v`, as in `vlib/crypto/rand/internal`.
// A C build keeps the C member, as it does for `which.c.v` beside `which.wasm.v`.
fn test_os_qualified_c_file_and_wasm_file_are_one_family() {
	for c_file in ['which.c.v', 'which${host_os_qualifier()}.c.v', 'which_default.c.v'] {
		root := write_family_project('ok', {
			c_file:         'c'
			'which.wasm.v': 'wasm'
		})!
		defer { os.rmdir_all(root) or {} }
		result := os.exec([@VEXE, '-gc', 'none', 'run', root])
		assert result.exit_code == 0, '${c_file}:\n${result.output}'
		assert result.output.trim_space().all_after_last('\n') == 'c', '${c_file}:\n${result.output}'
	}
}

// Files that share their OS qualifier are one family by their names alone, as
// they were before the checker read the qualifier of a C file.
fn test_files_that_share_an_os_qualifier_stay_one_family() {
	os_c := 'which${host_os_qualifier()}.c.v'
	for other in ['which${host_os_qualifier()}.v', 'which${host_os_qualifier()}.wasm.v'] {
		root := write_family_project('shared', {
			os_c:  'c'
			other: 'other'
		})!
		defer { os.rmdir_all(root) or {} }
		result := os.exec([@VEXE, '-gc', 'none', 'run', root])
		assert result.exit_code == 0, '${other}:\n${result.output}'
		assert result.output.trim_space().all_after_last('\n') == 'c', '${other}:\n${result.output}'
	}
}

// An OS-qualified C file overrides the plain file of its family, as `which.c.v`
// overrides `which.v`.
fn test_os_qualified_c_file_overrides_the_plain_file() {
	root := write_family_project('plain', {
		'which${host_os_qualifier()}.c.v': 'c'
		'which.v':                         'plain'
	})!
	defer { os.rmdir_all(root) or {} }
	result := os.exec([@VEXE, '-gc', 'none', 'run', root])
	assert result.exit_code == 0, result.output
	assert result.output.trim_space().all_after_last('\n') == 'c', result.output
}

// The OS member wins over the `_default` one before the checker sees either.
fn test_os_member_and_default_member_beside_wasm_file() {
	root := write_family_project('both', {
		'which${host_os_qualifier()}.c.v': 'os'
		'which_default.c.v':               'default'
		'which.wasm.v':                    'wasm'
	})!
	defer { os.rmdir_all(root) or {} }
	result := os.exec([@VEXE, '-gc', 'none', 'run', root])
	assert result.exit_code == 0, result.output
	assert result.output.trim_space().all_after_last('\n') == 'os', result.output
}

// Two C files that a C build both compiles stay a redefinition, whatever their
// names share; so does an OS-qualified file that is no C file, since nothing
// makes a C build prefer it to the WASM one; so do unrelated names.
fn test_real_redefinitions_stay_refused() {
	os_c := 'which${host_os_qualifier()}.c.v'
	for name, files in {
		'two_c':     {
			os_c:        'a'
			'which.c.v': 'b'
		}
		'two_os_c':  {
			os_c:                              'a'
			'other${host_os_qualifier()}.c.v': 'b'
		}
		'plain_os':  {
			'which${host_os_qualifier()}.v': 'plain'
			'which.wasm.v':                  'wasm'
		}
		'unrelated': {
			'zz.c.v':       'c'
			'which.wasm.v': 'wasm'
		}
	} {
		root := write_family_project(name, files)!
		defer { os.rmdir_all(root) or {} }
		result := os.exec([@VEXE, '-check', root])
		assert result.exit_code != 0, '${name} was accepted:\n${result.output}'
		assert result.output.contains('redefinition of function `which`'), '${name}:\n${result.output}'
	}
}
