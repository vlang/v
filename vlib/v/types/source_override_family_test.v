module types

import v.pref

// `rand_windows.c.v` implements for the C backend on Windows what `rand.wasm.v`
// implements for the WASM backend: one family, `rand`.
fn test_source_override_base_without_os_cuts_the_os_qualifier() {
	for name in ['rand', 'rand_windows', 'rand_linux', 'rand_nix', 'rand_default',
		'rand_android_outside_termux', 'rand_termux', 'rand_wasm32_emscripten', 'rand_bsd',
		'rand_freebsd'] {
		assert source_override_base_without_os('dir/' + name) == 'dir/rand', name
		assert source_override_base_without_os('C:\\dir\\' + name) == 'C:\\dir\\rand', name
		assert source_override_base_without_os(name) == 'rand', name
	}
}

fn test_source_override_base_without_os_keeps_names_that_only_look_qualified() {
	// Everything after `_d_`/`_notd_` names a define, also an OS-named one.
	for name in ['rand_d_linux', 'rand_notd_windows'] {
		assert source_override_base_without_os('dir/' + name) == 'dir/' + name, name
	}
	// A file named for an OS alone has no family name to fall back to.
	assert source_override_base_without_os('dir/_windows') == 'dir/_windows'
	assert source_override_base_without_os('_windows') == '_windows'
	// Only the end of the name is a qualifier.
	assert source_override_base_without_os('dir/rand_windows_impl') == 'dir/rand_windows_impl'
	// The directory is not part of the name.
	assert source_override_base_without_os('pkg_windows/rand') == 'pkg_windows/rand'
}

// The stem itself keeps the OS qualifier: `rand_windows.v` beside
// `rand_windows.c.v` is a family by its stem alone, as it always was.
fn test_source_override_stem_keeps_the_os_qualifier() {
	for file in ['rand_windows.c.v', 'rand_windows.wasm.v', 'rand_windows.amd64.v'] {
		stem, specialized := source_override_stem('dir/' + file)
		assert stem == 'dir/rand_windows', file
		assert specialized, file
	}
	plain, plain_specialized := source_override_stem('dir/rand_windows.v')
	assert plain == 'dir/rand_windows'
	assert !plain_specialized
}

// Every qualifier the checker cuts is one that source selection reads as an OS:
// a file that carries it is left out on some OS, except the `_default` fallback.
fn test_source_override_os_qualifiers_are_os_qualifiers_to_pref() {
	targets := ['windows', 'linux', 'macos']
	for qualifier in source_override_os_qualifiers {
		if qualifier == '_default' {
			continue
		}
		file := 'rand${qualifier}.c.v'
		assert targets.any(pref.file_has_incompatible_os_suffix(file, it)), qualifier
	}
	// The longer of two qualifiers that share an ending comes first.
	for index, qualifier in source_override_os_qualifiers {
		for later in source_override_os_qualifiers[index + 1..] {
			assert !later.ends_with(qualifier), '${later} is listed after its own ending ${qualifier}'
		}
	}
}
