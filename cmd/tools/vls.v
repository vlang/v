// Copyright (c) 2022 Ned Palacios. All rights reserved.
// Use of this source code is governed by an MIT license
// that can be found in the LICENSE file.
//
// The V language server launcher and updater utility is
// a program responsible for installing, updating, and
// executing the V language server program with the primary
// goal of simplifying the installation process across
// all different platforms, text editors, and IDEs.
module main

import os
import flag
import v.util.vprocessguard
import x.json2
import net.http
import v.pref
import io.util
import crypto.sha256
import time

enum UpdateSource {
	github_releases
	git_repo
	local_file
}

enum SetupKind {
	none
	install
	update
}

enum OutputMode {
	silent
	text
	json
}

struct VlsUpdater {
mut:
	output        OutputMode   = .text
	setup_kind    SetupKind    = .none
	update_source UpdateSource = .github_releases
	ls_path       string // --path
	pass_to_ls    bool   // --ls
	is_check      bool   // --check
	is_force      bool   // --force
	is_help       bool   // --help
	args          []string
	guard         vprocessguard.Options
}

const vexe = os.real_path(os.getenv_opt('VEXE') or { @VEXE })

const vls_github_repo = 'vlang/vls'
const vls_repo_url = 'https://github.com/${vls_github_repo}'

const vls_folder = os.join_path(os.home_dir(), '.vls')

const vls_bin_folder = os.join_path(vls_folder, 'bin')

const vls_cache_folder = os.join_path(vls_folder, '.cache')

const vls_manifest_path = os.join_path(vls_folder, 'vls.config.json')

const vls_src_folder = os.join_path(vls_folder, 'src')

const server_not_found_err = error_with_code('Language server is not installed nor found.', 101)

fn (upd VlsUpdater) check_or_create_vls_folder() ! {
	if !os.exists(vls_folder) {
		upd.log('Creating .vls folder...')
		os.mkdir(vls_folder)!
	}
}

fn (upd VlsUpdater) manifest_config() !map[string]json2.Any {
	manifest_buf := os.read_file(vls_manifest_path) or { '{}' }
	manifest_contents := json2.decode[json2.Any](manifest_buf)!.as_map()
	return manifest_contents
}

fn (upd VlsUpdater) exec_asset_file_name() string {
	os_name := os.user_os()
	host := pref.host_arch()
	arch := if host == 'amd64' { 'x64' } else { host }
	ext := if os_name == 'windows' { '.exe' } else { '' }
	return 'vls_${os_name}_${arch + ext}'
}

fn (upd VlsUpdater) update_manifest(new_path string, from_source bool, timestamp time.Time) ! {
	upd.log('Updating permissions...')
	os.chmod(new_path, 0o755)!

	upd.log('Updating vls.config.json...')
	mut manifest := upd.manifest_config() or {
		map[string]json2.Any{}
	}

	$if macos {
		if os.exists(vls_manifest_path) {
			os.rm(vls_manifest_path) or {}
		}
	}

	manifest['server_path'] = json2.Any(new_path)
	manifest['last_updated'] = json2.Any(timestamp.format_ss())
	manifest['from_source'] = json2.Any(from_source)

	os.write_file(vls_manifest_path, json2.encode(manifest))!
}

fn (upd VlsUpdater) guard_output(path string) {
	if os.user_os() == 'windows' {
		vprocessguard.stop_managed(vprocessguard.discover_outputs([path], upd.guard), upd.guard, os.is_atty(0) == 1,
			vprocessguard.ask_default, vprocessguard.kill_default)
	}
}

fn (upd VlsUpdater) get_last_updated_at() !time.Time {
	if manifest := upd.manifest_config() {
		if 'last_updated' in manifest {
			return time.parse(manifest['last_updated'] or { '' }.str()) or { return error('none') }
		}
	}
	return error('none')
}

fn (upd VlsUpdater) copy_local_file(exec_asset_file_path string, timestamp time.Time) ! {
	exp_asset_name := upd.exec_asset_file_name()

	new_exec_path := os.join_path(vls_bin_folder, exp_asset_name)
	os.mkdir_all(vls_bin_folder)!
	mut file, staged := util.temp_file(path: vls_bin_folder)!
	file.close()
	defer {
		os.rm(staged) or {}
	}
	os.cp(exec_asset_file_path, staged)!
	os.chmod(staged, 0o755)!
	upd.guard_output(new_exec_path)
	os.rename(staged, new_exec_path)!
	upd.update_manifest(new_exec_path, false, timestamp) or {
		upd.log('Unable to update config but the executable was updated successfully.')
	}
	upd.print_new_vls_version(new_exec_path)
}

fn (upd VlsUpdater) download_prebuilt() ! {
	mut has_last_updated_at := true
	last_updated_at := upd.get_last_updated_at() or {
		has_last_updated_at = false
		time.now()
	}
	defer {
		os.rmdir_all(vls_cache_folder) or {}
	}

	upd.log('Finding prebuilt executables from GitHub release..')
	resp := http.get('https://api.github.com/repos/${vls_github_repo}/releases')!
	if resp.status_code != 200 {
		details := json2.decode[json2.Any](resp.body) or { json2.Any('') }
		message := details.as_map()['message'] or { json2.Any(resp.status_msg) }
		return error('Unable to fetch VLS releases (HTTP ${resp.status_code}): ${message.str()}')
	}
	releases_json := json2.decode[json2.Any](resp.body)!.as_array()
	if releases_json.len == 0 {
		return error('Unable to fetch latest VLS release data: No releases found.')
	}

	latest_release := releases_json[0].as_map()
	assets := latest_release['assets']!.as_array()

	mut checksum_asset_idx := -1
	mut exec_asset_idx := -1

	exp_asset_name := upd.exec_asset_file_name()
	exec_asset_file_path := os.join_path(vls_cache_folder, exp_asset_name)

	for asset_idx, raw_asset in assets {
		asset := raw_asset.as_map()
		t_asset := asset['name'] or { return }
		match t_asset.str() {
			exp_asset_name {
				exec_asset_idx = asset_idx

				// check timestamp here
			}
			'checksums.txt' {
				checksum_asset_idx = asset_idx
			}
			else {}
		}
	}

	if exec_asset_idx == -1 {
		return error_with_code('No executable found for this system.', 100)
	} else if checksum_asset_idx == -1 {
		return error('Unable to download executable: missing checksum')
	}

	exec_asset := assets[exec_asset_idx].as_map()

	mut asset_last_updated_at := time.now()
	if created_at := exec_asset['created_at'] {
		asset_last_updated_at = time.parse_rfc3339(created_at.str()) or { asset_last_updated_at }
	}

	if has_last_updated_at && !upd.is_force && asset_last_updated_at <= last_updated_at {
		upd.log('VLS was already updated to its latest version.')
		return
	}

	upd.log('Executable found for this system. Downloading...')
	os.mkdir_all(vls_cache_folder)!
	http.download_file(exec_asset['browser_download_url']!.str(), exec_asset_file_path)!

	checksum_file_path := os.join_path(vls_cache_folder, 'checksums.txt')
	checksum_file_asset := assets[checksum_asset_idx].as_map()
	http.download_file(checksum_file_asset['browser_download_url']!.str(), checksum_file_path)!
	checksums := os.read_file(checksum_file_path)!.split_into_lines()

	upd.log('Verifying checksum...')
	for checksum_result in checksums {
		if checksum_result.ends_with(exp_asset_name) {
			checksum := checksum_result.split(' ')[0]
			actual := calculate_checksum(exec_asset_file_path) or { '' }
			if checksum != actual {
				return error('Downloaded executable is corrupted. Exiting...')
			}
			break
		}
	}

	upd.copy_local_file(exec_asset_file_path, asset_last_updated_at)!
}

fn (upd VlsUpdater) print_new_vls_version(new_vls_exec_path string) {
	exec_version := os.exec([new_vls_exec_path, '--version'])
	if exec_version.exit_code == 0 {
		upd.log('VLS was updated to version: ${exec_version.output.all_after('vls version ').trim_space()}')
	}
}

fn calculate_checksum(file_path string) !string {
	data := os.read_file(file_path)!
	return sha256.hexhash(data)
}

fn source_exec_file_name() string {
	$if windows {
		return 'vls.exe'
	}
	return 'vls'
}

fn (upd VlsUpdater) compile_from_source() ! {
	git := os.find_abs_path_of_executable('git') or { return error('Git not found.') }
	exec_path := os.join_path(vls_src_folder, 'bin', source_exec_file_name())

	if !os.exists(vls_src_folder) {
		upd.log('Cloning VLS repo...')
		clone_result := os.exec([vexe, 'retry', '--', git, 'clone', '--filter=blob:none', vls_repo_url,
			vls_src_folder])
		if clone_result.exit_code != 0 {
			return error('Failed to build VLS from source. Reason: ${clone_result.output}')
		}
	} else {
		upd.log('Updating VLS repo...')
		pull_result :=
			os.exec([vexe, 'retry', '--', '${git}', '-C', '${vls_src_folder}', 'pull'])
		if pull_result.exit_code != 0 {
			return error('Failed to update VLS source: ${pull_result.output}')
		}
		if !upd.is_force && pull_result.output.trim_space() == 'Already up to date.'
			&& os.is_executable(exec_path) {
			upd.log('VLS was already updated to its latest version.')
			return
		}
	}

	upd.log('Compiling VLS from source...')
	os.mkdir_all(os.dir(exec_path))!
	upd.guard_output(exec_path)
	// A language server runs for the whole editing session, so a production
	// binary is worth the slower one-time build. When `-prod` fails for the
	// selected toolchain, fall back to a plain build instead of failing the
	// install: a working server beats no server.
	compile_result := os.exec([vexe, '-prod', ...vls_compiler_args(), '-o', exec_path,
		'${vls_src_folder}'])
	if compile_result.exit_code != 0 {
		upd.log('Production build failed, retrying without -prod...')
		plain_result := os.exec([vexe, ...vls_compiler_args(), '-o', exec_path, '${vls_src_folder}'])
		if plain_result.exit_code != 0 {
			return error('Cannot compile VLS from source: ${plain_result.output}')
		}
	}

	upd.update_manifest(exec_path, true, time.now()) or {
		upd.log('Unable to update config but the executable was updated successfully.')
	}
	upd.print_new_vls_version(exec_path)
}

// vls_compiler_args returns the `-cc` flag for building VLS. A system C compiler
// is preferred when one is on PATH. Otherwise V picks its own default, which on
// Windows is the tcc bundled with V, so a fresh install can still build VLS.
fn vls_compiler_args() []string {
	for cname in ['cc', 'gcc', 'clang'] {
		os.find_abs_path_of_executable(cname) or { continue }
		return ['-cc', cname]
	}
	// MSVC is detected through `cl`; there is no `msvc` executable.
	$if windows {
		if _ := os.find_abs_path_of_executable('cl') {
			return ['-cc', 'msvc']
		}
	}
	return []
}

fn (upd VlsUpdater) find_ls_path() !string {
	manifest := upd.manifest_config()!
	if 'server_path' in manifest {
		server_path := manifest['server_path'] or { return error('none') }
		if server_path is string {
			if server_path == '' {
				return error('none')
			}

			return server_path
		}
	}
	return error('none')
}

fn (mut upd VlsUpdater) parse(mut fp flag.FlagParser) ! {
	is_json := fp.bool('json', ` `, false, 'Print the output as JSON.')
	if is_json {
		upd.output = .json
	}

	is_silent := fp.bool('silent', ` `, false, 'Disables output printing.')
	if is_silent && is_json {
		return error('Cannot use --json and --silent at the same time.')
	} else if is_silent {
		upd.output = .silent
	}

	is_install := fp.bool('install', ` `, false, 'Installs the language server. You may also use this flag to re-download or force update your existing installation.')
	is_update := fp.bool('update', ` `, false, 'Updates the installed language server.')
	upd.is_check = fp.bool('check', ` `, false, 'Checks if the language server is installed.')
	upd.is_force = fp.bool('force', ` `, false, 'Force install or update the language server.')
	is_source := fp.bool('source', ` `, false, 'Clone and build the language server from source.')

	if is_install && is_update {
		return error('Cannot use --install and --update at the same time.')
	} else if is_install {
		upd.setup_kind = .install
	} else if is_update {
		upd.setup_kind = .update
	}

	if is_source {
		upd.update_source = .git_repo
	}

	upd.pass_to_ls = fp.bool('ls', ` `, false, 'Pass the arguments to the language server.')
	if ls_path := fp.string_opt('path', `p`, 'Path to the language server executable.') {
		if !os.is_executable(ls_path) {
			return server_not_found_err
		}

		upd.ls_path = ls_path

		if upd.setup_kind != .none {
			upd.update_source = .local_file // use local path if both -p and --source are used
		}
	}

	upd.is_help = fp.bool('help', `h`, false, "Show this updater's help text. To show the help text for the language server, pass the `--ls` flag before it.")

	if !upd.is_help && !upd.pass_to_ls && !upd.is_check {
		// automatically set the cli launcher to language server mode
		upd.pass_to_ls = true
	}

	if upd.is_check && upd.ls_path == '' {
		if ls_path := upd.find_ls_path() {
			if os.is_executable(ls_path) {
				upd.ls_path = ls_path
			}
		}
	}

	if upd.pass_to_ls {
		if upd.ls_path == '' {
			if ls_path := upd.find_ls_path() {
				if !upd.is_force && upd.setup_kind == .install {
					return error_with_code('VLS was already installed.', 102)
				}

				upd.ls_path = ls_path
			} else if upd.setup_kind == .none {
				return server_not_found_err
			}
		}

		if upd.is_help {
			upd.args << '--help'
		}

		fp.allow_unknown_args()
		upd.args << fp.finalize() or { fp.remaining_parameters() }
	} else {
		fp.finalize()!
	}
}

fn (upd VlsUpdater) log(msg string) {
	match upd.output {
		.text {
			println('> ${msg}')
		}
		.json {
			print('{"message":${json2.encode(msg)}}')
			flush_stdout()
		}
		.silent {}
	}
}

fn (upd VlsUpdater) error_details(err IError) string {
	match err.code() {
		101 {
			mut vls_dir_shortened := '\$HOME/.vls'
			$if windows {
				vls_dir_shortened = '%USERPROFILE%\\.vls'
			}

			return '
- If you are using this for the first time, please run
  `v ls --install` first to download and install VLS.
- If you are using a custom version of VLS, check if
  the specified path exists and is a valid executable.
- If you have an existing installation of VLS, be sure
  to remove "vls.config.json" and "bin" located inside
  "${vls_dir_shortened}" and re-install.

  If none of the options listed have solved your issue,
  please report it at https://github.com/vlang/v/issues
'
		}
		else {
			return ''
		}
	}
}

@[noreturn]
fn (upd VlsUpdater) cli_error(err IError) {
	match upd.output {
		.text {
			eprintln('v ls error: ${err.msg()} (${err.code()})')
			if err !is none {
				eprintln(upd.error_details(err))
			}

			print_backtrace()
		}
		.json {
			print('{"error":{"message":${json2.encode(err.msg())},"code":"${err.code()}","details":${json2.encode(upd.error_details(err).trim_space())}}}')
			flush_stdout()
		}
		.silent {}
	}

	exit(1)
}

fn (upd VlsUpdater) check_installation() {
	if upd.ls_path == '' {
		upd.log('Language server is not installed')
	} else {
		upd.log('Language server is installed at: ${upd.ls_path}')
	}
}

fn (upd VlsUpdater) run(fp flag.FlagParser) ! {
	if upd.is_check {
		upd.check_installation()
	} else if upd.setup_kind != .none {
		upd.check_or_create_vls_folder()!

		match upd.update_source {
			.github_releases {
				upd.download_prebuilt() or {
					if err.code() != 100 {
						return err
					}
					upd.compile_from_source()!
				}
			}
			.git_repo {
				upd.compile_from_source()!
			}
			.local_file {
				upd.log('Using local vls file to install or update..')
				upd.copy_local_file(upd.ls_path, time.now())!
			}
		}
	} else if upd.pass_to_ls {
		exit(os.system_args([upd.ls_path, ...upd.args]))
	} else if upd.is_help {
		println(fp.usage())
		exit(0)
	}
}

fn main() {
	parsed_guard := vprocessguard.parse_options(os.args[1..]) or {
		eprintln(err.msg())
		exit(1)
	}
	mut fp := flag.new_flag_parser([os.executable(), ...parsed_guard.rest])
	mut upd := VlsUpdater{
		guard: parsed_guard.opts
	}

	fp.application('v ls')
	fp.description('Installs, updates, and runs the V language server (VLS).\n\n${vls_repo_url}')
	fp.version('0.1.1')

	// just to make sure whenever user wants to
	// interact directly with the executable
	// instead of the usual `v ls` command
	if fp.args.len >= 2 && fp.args[0..2] == [os.executable(), 'ls'] {
		// skip the executable here, the next skip_executable
		// outside the if statement will skip the `ls` part
		fp.skip_executable()
	}

	// skip the executable or the `ls` part
	fp.skip_executable()

	upd.parse(mut fp) or {
		if err.code() == 102 {
			upd.log(err.msg())
			exit(0)
		} else {
			upd.cli_error(err)
		}
	}

	upd.run(fp) or { upd.cli_error(err) }
}
