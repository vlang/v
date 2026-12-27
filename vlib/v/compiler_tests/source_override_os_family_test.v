import os

// host_os_qualifier is an OS qualifier that the host's file selection accepts.
fn host_os_qualifier() string {
	$if windows {
		return '_windows'
	}
	return '_nix'
}

// Give each layout its own module so its files can use the same names and
// which() declaration while sharing one build with the other layouts.
fn write_family_project(name string, families []map[string]string) !string {
	root := os.join_path(os.vtmp_dir(), 'override_family_${name}_${os.getpid()}')
	os.rmdir_all(root) or {}
	mut imports := []string{}
	mut calls := []string{}
	for i, files in families {
		mod_name := 'fam${i}'
		dir := os.join_path(root, mod_name)
		os.mkdir_all(dir)!
		imports << 'import ${mod_name}'
		calls << '\tprintln(${mod_name}.which())'
		for file, text in files {
			source := 'module ${mod_name}\n\npub fn which() string {\n\treturn "${mod_name}:${text}"\n}\n'
			os.write_file(os.join_path(dir, file), source)!
		}
	}
	os.write_file(os.join_path(root, 'main.v'), 'module main\n\n${imports.join('\n')}\n\nfn main() {\n${calls.join('\n')}\n}\n')!
	return root
}

fn check_family_selection(name string, expected string, families ...map[string]string) ! {
	root := write_family_project(name, families)!
	defer { os.rmdir_all(root) or {} }
	result := os.exec([@VEXE, '-gc', 'none', 'run', root])
	assert result.exit_code == 0, result.output
	lines := result.output.trim_space().split_into_lines()
	assert lines.len >= families.len, result.output
	selected := lines[lines.len - families.len..]
	for i, files in families {
		assert selected[i] == 'fam${i}:${expected}', '${files.keys()}:\n${result.output}'
	}
}

// An OS-qualified C file and the WASM file of the same name are one family:
// `rand_windows.c.v` beside `rand.wasm.v`, as in `vlib/crypto/rand/internal`.
// A C build keeps the C member, as it does for `which.c.v` beside `which.wasm.v`.
fn test_os_qualified_c_file_and_wasm_file_are_one_family() {
	mut families := []map[string]string{}
	for c_file in ['which.c.v', 'which${host_os_qualifier()}.c.v', 'which_default.c.v'] {
		families << {
			c_file:         'c'
			'which.wasm.v': 'wasm'
		}
	}
	check_family_selection('ok', 'c', ...families)!
}

// Files that share their OS qualifier are one family by their names alone, as
// they were before the checker read the qualifier of a C file.
fn test_files_that_share_an_os_qualifier_stay_one_family() {
	os_c := 'which${host_os_qualifier()}.c.v'
	mut families := []map[string]string{}
	for other in ['which${host_os_qualifier()}.v', 'which${host_os_qualifier()}.wasm.v'] {
		families << {
			os_c:  'c'
			other: 'other'
		}
	}
	check_family_selection('shared', 'c', ...families)!
}

// An OS-qualified C file overrides the plain file of its family, as `which.c.v`
// overrides `which.v`.
fn test_os_qualified_c_file_overrides_the_plain_file() {
	check_family_selection('plain', 'c', {
		'which${host_os_qualifier()}.c.v': 'c'
		'which.v':                         'plain'
	})!
}

// The OS member wins over the `_default` one before the checker sees either.
fn test_os_member_and_default_member_beside_wasm_file() {
	check_family_selection('both', 'os', {
		'which${host_os_qualifier()}.c.v': 'os'
		'which_default.c.v':               'default'
		'which.wasm.v':                    'wasm'
	})!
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
		root := write_family_project(name, [files])!
		defer { os.rmdir_all(root) or {} }
		result := os.exec([@VEXE, '-check', root])
		assert result.exit_code != 0, '${name} was accepted:\n${result.output}'
		assert result.output.contains('redefinition of function `which`'), '${name}:\n${result.output}'
	}
}
