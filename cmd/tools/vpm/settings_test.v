module main

import os
import rand

fn test_get_server_urls_from_args_supports_all_flags() {
	args := ['install', '-server-url', 'https://one.example/', '--server-url', ' https://two.example ',
		'--server-urls', 'https://one.example']
	server_urls := get_server_urls_from_args(args)
	assert server_urls == ['https://one.example', 'https://two.example']
}

fn test_get_mirror_urls_from_args_supports_short_and_long_flags() {
	args := ['install', '-m', 'https://mirror1.example/', '--mirror', 'https://mirror2.example',
		'-m', 'https://mirror1.example']
	mirror_urls := get_mirror_urls_from_args(args)
	assert mirror_urls == ['https://mirror1.example', 'https://mirror2.example']
}

fn test_registry_command_skips_client_home_setup() {
	assert is_registry_command(['registry', 'serve'])
	assert is_registry_command(['--local', 'registry', 'serve'])
	assert !is_registry_command(['install', 'registry'])
	assert !is_registry_command(['install', '-m', 'https://mirror.example', 'registry'])
}

fn test_build_install_server_urls_prioritizes_default_servers() {
	server_urls := build_install_server_urls(['https://official1.example', 'https://official2.example'], [
		'https://mirror1.example',
		'https://official2.example',
	])
	assert server_urls == ['https://official1.example', 'https://official2.example',
		'https://mirror1.example']
}

fn test_metadata_server_urls_prefers_selected_server_with_fallbacks() {
	mut selector := VpmInstallServerSelector{
		candidate_urls: ['https://official.example', 'https://mirror.example']
	}
	assert selector.metadata_server_urls() == ['https://official.example', 'https://mirror.example']
	selector.selected_url = 'https://mirror.example'
	assert selector.metadata_server_urls() == ['https://mirror.example', 'https://official.example']
}

// `v install --local` has to put a package where the compiler looks for it. The
// module lookup root is the nearest v.mod folder, and a module's import path is
// its path under that root, so the package belongs there directly — the virtual
// `modules/` directory it used to be hidden in is no longer searched.
fn test_local_install_root_is_the_module_lookup_root() {
	root := os.join_path(os.vtmp_dir(), 'vpm_local_root_${rand.ulid()}')
	nested := os.join_path(root, 'sub', 'deep')
	os.mkdir_all(nested) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	os.write_file(os.join_path(root, 'v.mod'), "Module { name: 'vpm_local_root' }\n") or {
		panic(err)
	}
	assert os.real_path(local_vmodules_path(nested)) == os.real_path(root)
}

// Without a v.mod there is no lookup root above the working directory, so the
// working directory itself is the one place an install can still be imported from.
fn test_local_install_root_without_a_manifest_is_the_working_directory() {
	root := os.join_path(os.vtmp_dir(), 'vpm_local_no_manifest_${rand.ulid()}')
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	assert os.real_path(local_vmodules_path(root)) == os.real_path(root)
}

fn test_parse_vpm_command_skips_option_values() {
	args := ['-m', 'https://mirror.example', 'install', '--once', 'nedpals.args']
	assert parse_vpm_command(args) == 'install'
}

fn test_parse_query_args_skips_option_values() {
	args := ['install', '-m', 'https://mirror.example', 'nedpals.args']
	assert parse_query_args(args, 'install') == ['nedpals.args']
}

fn test_parse_query_args_empty_with_only_mirror() {
	args := ['install', '-m', 'https://mirror.example']
	assert parse_query_args(args, 'install') == []string{}
}

fn test_merge_server_urls_appends_custom_urls_after_defaults() {
	default_urls := ['https://official-a.example', 'https://official-b.example']
	custom_urls := ['https://official-b.example', 'https://mirror.example']
	assert merge_server_urls(default_urls, custom_urls) == [
		'https://official-a.example',
		'https://official-b.example',
		'https://mirror.example',
	]
}

fn test_precise_update_option_values_are_not_module_queries() {
	args := ['update', '-p', 'publisher.pkg', '--precise', 'v1.2.3']
	assert parse_vpm_command(args) == 'update'
	assert parse_query_args(args, 'update') == []string{}
	assert parse_query_args(['update', 'pkg', '--precise', 'v1.2.3'], 'update') == ['pkg']
}

fn test_update_and_release_policy_option_values_are_not_package_queries() {
	args := ['update', '-p', 'pkg', '--precise', 'v1.2.3', '--dry-run']
	assert parse_query_args(args, 'update') == []string{}
	assert parse_query_args(['update', 'pkg', '--precise', 'v1.2.3'], 'update') == ['pkg']
	assert parse_query_args(['update', '--pin', 'pkg', '--precise', 'v1.2.3'], 'update') == []string{}
	assert parse_query_args(['install', '--exclude-newer', '2026-01-01', '--minimum-release-age',
		'2d', 'pkg@^1'], 'install') == ['pkg@^1']
}

// `registry` parses its own subcommand and options, so they have to survive the
// shared query: dropping them left `--port 9090` unheard and `9090` read as a
// module name that cannot exist.
fn test_registry_arguments_survive_the_shared_query() {
	assert parse_query_args(['registry', 'serve', '--port', '9090'], 'registry') == [
		'serve',
		'--port',
		'9090',
	]
	assert parse_query_args(['registry', 'serve', '-p', '9090'], 'registry') == [
		'serve',
		'-p',
		'9090',
	]
	assert parse_query_args(['registry', 'serve'], 'registry') == ['serve']
	assert parse_query_args(['registry'], 'registry') == []string{}
	// A shared value option still has to be skipped, or its value would be read
	// as an argument of the registry subcommand.
	assert parse_query_args(['-m', 'https://mirror.example', 'registry', 'serve'], 'registry') == [
		'serve',
	]
}

// These mirror what version_range_test.v asserts about version_tmp_name, run
// here so the clang-dependent parts of that suite cannot hide a regression.

fn test_exact_refs_pass_through_unchanged() {
	for v in ['v1.0.0', '1.0.0', 'v0.1.50', 'v1.2.3-beta.1', 'main', 'HEAD'] {
		assert version_tmp_name(v) == v, 'exact ref `${v}` was rewritten to `${version_tmp_name(v)}`'
	}
}

fn test_range_components_hold_no_range_operators() {
	for c in ['^1.0', '~1.2', '>=1.0 <2.0', '*', 'x', 'X', '1.x', '1.X', '1.2.x', '1.2.X'] {
		tmp := version_tmp_name(c)
		assert !tmp.contains_any('<>^~|*/\\ \t'), 'constraint `${c}` produced `${tmp}`'
		assert tmp.len > 'range-'.len, 'constraint `${c}` produced an empty digest'
	}
}

fn test_range_components_are_bounded_in_length() {
	// The reason for the change: a long component pushes the temp path over MAX_PATH.
	for c in ['^1.0', '>=1.0 <2.0', '1.2.X'] {
		tmp := version_tmp_name(c)
		assert tmp.len <= 6 + tmp_name_length, 'constraint `${c}` produced a ${tmp.len}-character component `${tmp}`'
	}
}

fn test_distinct_ranges_still_get_distinct_components() {
	assert version_tmp_name('^1') != version_tmp_name('^2')
	assert version_tmp_name('^1.0') != version_tmp_name('~1.0')
	assert version_tmp_name('>=1.0 <2.0') != version_tmp_name('>=1.0 <3.0')
}

fn test_a_long_hex_ref_is_bounded() {
	long := '0769d565c503c3885f4b48b7a7e87648b660bf66aae632430b74e13efd5b60c4'
	tmp := version_tmp_name(long)
	assert tmp.len == tmp_name_length, 'a 64-character SHA produced a ${tmp.len}-character component'
	assert tmp == version_tmp_name(long)
}

fn test_long_hex_refs_with_the_same_prefix_have_distinct_components() {
	assert version_tmp_name('deadbeef0000aaaa') != version_tmp_name('deadbeef0000bbbb')
}

fn test_the_digest_is_stable() {
	assert version_tmp_name('^1.0') == version_tmp_name('^1.0')
}

fn test_resolver_namespaces_keep_randomness_after_a_shared_timestamp() {
	a := '01ARZ3NDEK0000000000000000'
	b := '01ARZ3NDEK0000000000000001'
	assert a[..tmp_name_length] == b[..tmp_name_length]
	first := resolver_tmp_namespace(a)
	second := resolver_tmp_namespace(b)
	assert first != second
	assert os.file_name(first).len == tmp_name_length
	assert os.file_name(second).len == tmp_name_length
	assert os.dir(first) == 'resolver'
}

// The stored origin of a module installed on Windows is a `file:///S:/...` URL.
// It must normalise to the same value as the plain path, or pins are never matched.
fn test_normalized_clone_source_matches_windows_drive_file_urls() {
	$if windows {
		path := @DIR
		url := 'file:///' + path.replace('\\', '/')
		normalized := normalized_clone_source(url)
		assert normalized == normalized_clone_source(path)
		assert normalized.all_after('file://').count(':') == 1, normalized
	}
}

// On POSIX, `/a:/...` is an ordinary path, not a drive path. Stripping its slash
// would make it relative, so the same URL would normalise differently from each
// working directory.
fn test_normalized_clone_source_keeps_posix_paths_with_a_colon_after_one_character() {
	$if !windows {
		assert normalized_clone_source('file:///a:/repo') == 'file:///a:/repo'
	}
}

fn test_official_cli_module() {
	mut selector := VpmInstallServerSelector{ candidate_urls: default_vpm_server_urls.clone() }
	info := get_mod_vpm_info_with_selector('cli', mut selector)!
	assert info.name == 'cli'
	assert info.url == 'https://github.com/vlang/cli'
	assert info.vcs == 'git'
}
