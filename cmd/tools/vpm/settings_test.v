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
