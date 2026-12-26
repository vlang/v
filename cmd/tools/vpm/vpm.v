// Copyright (c) 2019-2023 Alexander Medvednikov. All rights reserved.
// Use of this source code is governed by an MIT license
// that can be found in the LICENSE file.
module main

import os
import os.cmdline
import rand
import v.help
import v.vmod

const value_option_names = ['-m', '--mirror', '-server-url', '--server-url', '--server-urls',
	'--precise', '-p', '--package', '--pin', '--exclude-newer', '--minimum-release-age', '--advisories',
	'-o', '-key', '--registry', '--method', '--version', '--repository', '--categories', '--category']
const settings = init_settings()
const default_vpm_server_urls = ['https://vpm.vlang.io', 'https://vpm.url4e.com']
const vpm_server_urls = rand.shuffle_clone(default_vpm_server_urls) or { [] } // ensure that all queries are distributed fairly
const valid_vpm_commands = ['help', 'search', 'install', 'link', 'update', 'upgrade', 'outdated',
	'audit', 'attest', 'list', 'remove', 'show', 'unlink', 'why', 'vendor', 'registry', 'login',
	'logout', 'whoami', 'publish', 'yank', 'unyank']
const excluded_dirs = ['.cache', 'vlib']

fn main() {
	unbuffer_stdout()
	os.setenv(selected_server_url_env, '', true)
	$if windows {
		enable_git_longpaths()
	}
	// This tool is intended to be launched by the v frontend,
	// which provides the path to V inside os.getenv('VEXE')
	// args are: vpm [options] SUBCOMMAND module names
	vpm_log_header('vpm start')
	defer {
		vpm_log_header('vpm exit')
	}
	args := os.args[1..]
	params := cmdline.only_non_options(args)
	vpm_log(@FILE_LINE, @FN, 'params: ${params}')
	if params.len < 1 {
		help.print_and_exit('vpm', exit_code: 5)
	}
	vpm_command := parse_vpm_command(args)
	if vpm_command == '' {
		help.print_and_exit('vpm', exit_code: 5)
	}
	mut query := parse_query_args(args, vpm_command)
	vpm_log(@FILE_LINE, @FN, 'query: ${query}')
	if is_registry_command(args) {
		vpm_registry(query)
		return
	}
	// Help output must not depend on a writable module store.
	if !settings.is_help {
		ensure_vmodules_dir_exist()
	}
	match vpm_command {
		'help' {
			help.print_and_exit('vpm')
		}
		'search' {
			vpm_search(query)
		}
		'install' {
			vpm_install(query)
		}
		'link' {
			vpm_link(query)
		}
		'update' {
			vpm_update(query)
		}
		'upgrade' {
			vpm_upgrade()
		}
		'outdated' {
			vpm_outdated()
		}
		'audit' {
			vpm_audit(query)
		}
		'attest' {
			vpm_attest(query)
		}
		'list' {
			vpm_list()
		}
		'remove' {
			vpm_remove(query)
		}
		'show' {
			vpm_show(query)
		}
		'unlink' {
			vpm_unlink(query)
		}
		'why' {
			vpm_why(query)
		}
		'vendor' {
			if query.len != 0 {
				vpm_error('`v vendor` takes no package arguments.')
				exit(1)
			}
			vpm_vendor()
		}
		'registry' {
			vpm_registry(query)
		}
		'login' {
			if settings.is_help {
				help.print_and_exit('login')
			}
			vpm_login(query)
		}
		'logout' {
			if settings.is_help {
				help.print_and_exit('logout')
			}
			vpm_logout()
		}
		'whoami' {
			if settings.is_help {
				help.print_and_exit('whoami')
			}
			vpm_whoami()
		}
		'publish' {
			if settings.is_help {
				help.print_and_exit('publish')
			}
			vpm_publish(query)
		}
		'yank' {
			if settings.is_help {
				help.print_and_exit('yank')
			}
			vpm_yank_or_unyank(query, true)
		}
		'unyank' {
			if settings.is_help {
				help.print_and_exit('unyank')
			}
			vpm_yank_or_unyank(query, false)
		}
		else {
			// Unreachable in regular usage. V will catch unknown commands beforehand.
			vpm_error('unknown command "${vpm_command}"')
			help.print_and_exit('vpm', exit_code: 3)
		}
	}
}

fn parse_vpm_command(args []string) string {
	mut skip_next := false
	for arg in args {
		if skip_next {
			skip_next = false
			continue
		}
		if arg in value_option_names {
			skip_next = true
			continue
		}
		if arg in valid_vpm_commands {
			return arg
		}
	}
	return ''
}

// is_registry_command reports whether the requested command is the registry
// server. It is checked before client-only home and cache setup, so serving a
// registry does not require a writable VModules directory.
fn is_registry_command(args []string) bool {
	return parse_vpm_command(args) == 'registry'
}

fn parse_query_args(args []string, vpm_command string) []string {
	mut query := []string{}
	mut skip_next := false
	mut has_found_command := false
	for arg in args {
		if skip_next {
			skip_next = false
			continue
		}
		// `registry` takes its own options, and the shared value-option list knows
		// nothing about them: `-p 9090` is its port, not a package name, so neither
		// the option nor its value may be dropped once the command is found. Every
		// other subcommand asks for module names, where an option would be a module
		// that cannot exist.
		if has_found_command && vpm_command == 'registry' {
			query << arg
			continue
		}
		if arg in value_option_names {
			skip_next = true
			continue
		}
		if !has_found_command {
			if arg == vpm_command {
				has_found_command = true
			}
			continue
		}
		if arg.starts_with('-') {
			continue
		}
		query << arg
	}
	return query
}

fn vpm_upgrade() {
	outdated := get_outdated()
	if outdated.len > 0 {
		vpm_update(outdated)
	} else {
		println('Modules are up to date.')
	}
}

fn vpm_list() {
	installed := get_installed_modules()
	if installed.len == 0 {
		println('You have no modules installed.')
		exit(0)
	}
	for m in installed {
		println(m)
	}
}

fn vpm_remove(query []string) {
	if settings.is_help {
		help.print_and_exit('remove')
	}
	if query.len == 0 {
		vpm_error('specify at least one module name for removal.')
		exit(2)
	}
	mut errors := 0
	for m in query {
		final_module_path := get_path_of_existing_module(m) or { continue }
		if !install_path_is_in_vmodules(final_module_path, settings.vmodules_path) {
			vpm_error('refusing to remove `${m}`: `${fmt_mod_path(final_module_path)}` is outside the modules directory.',
				details: 'Run `v unlink` first to replace it.'
			)
			errors++
			continue
		}
		if !vpm_owns_module_dir(final_module_path) {
			vpm_error('refusing to remove `${m}`: `${fmt_mod_path(final_module_path)}` was not installed by VPM.',
				details: not_installed_by_vpm_details()
			)
			errors++
			continue
		}
		println('Removing module "${m}" from ${fmt_mod_path(final_module_path)} ...')
		vpm_log(@FILE_LINE, @FN, 'removing: ${final_module_path}')
		// The clone source is read before the directory is gone; it is what the
		// lockfile of the project in scope may still name the module by.
		origin_url := checkout_origin_url(final_module_path)
		// Whatever is left behind by a failed removal stays VPM's, so the command
		// can be retried. Losing the record here would make the leftovers look like
		// the project's own, and nothing could finish the removal.
		remove_installed_dir(final_module_path) or {
			vpm_error('failed to remove `${m}` from `${fmt_mod_path(final_module_path)}`.',
				details: err.msg()
			)
			errors++
			continue
		}
		cleanup_empty_module_parent_dirs(final_module_path)
		remove_lock_entries(m, origin_url)
	}
	if errors > 0 {
		exit(1)
	}
}

fn vpm_show(query []string) {
	installed_modules := get_installed_modules()
	for m in query {
		if m !in installed_modules {
			info := get_mod_vpm_info(m) or { continue }
			print('Name: ${info.name}
Homepage: ${info.url}
Downloads: ${info.nr_downloads}
Installed: False
--------
')
			continue
		}
		path := os.join_path(settings.vmodules_path, m.replace('.', os.path_separator))
		mod := vmod.from_file(os.join_path(path, 'v.mod')) or { continue }
		print('Name: ${mod.name}
Version: ${mod.version}
Description: ${mod.description}
Homepage: ${mod.repo_url}
Author: ${mod.author}
License: ${mod.license}
Location: ${path}
Requires: ${mod.dependencies.join(', ')}
--------
')
	}
}
