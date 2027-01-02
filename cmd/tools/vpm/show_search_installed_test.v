module main

import net.http
import os
import rand
import test_utils { cmd_ok_args }

const installed_test_root = os.join_path(os.vtmp_dir(), 'vpm_show_search_${rand.ulid()}')
const installed_test_exe = os.executable()

fn testsuite_begin() {
	// Child mode: run `v search` against the mock server without main() clearing
	// the selected server url.
	if os.args.len > 2 && os.args[1] == 'search-child' {
		selected_server_url(true, os.args[2])
		vpm_search(os.args[3..])
		exit(0)
	}
	// Run the CLI in the child before changing its fixture environment.
	if os.args.len > 1 && parse_vpm_command(os.args[1..]) != '' {
		main()
		exit(0)
	}
	test_utils.set_test_env(os.join_path(installed_test_root, 'vmodules'))
}

fn testsuite_end() {
	os.rmdir_all(installed_test_root) or {}
}

struct SearchHandler {
	body string
}

fn (mut h SearchHandler) handle(_ http.Request) http.Response {
	return http.new_response(http.ResponseConfig{
		status: .ok
		body:   h.body
	})
}

// VPM installs registered modules under `normalize_mod_path` paths, so a name
// with a dash or an uppercase letter must still be found in `v show` and
// reported as installed by `v search`.
fn test_show_and_search_find_normalized_installed_module() {
	vmodules_path := os.join_path(installed_test_root, 'vmodules')
	installed_path := os.join_path(vmodules_path, 'acme', 'some_mod')
	os.mkdir_all(os.join_path(installed_path, '.git')) or { panic(err) }
	os.write_file(os.join_path(installed_path, 'v.mod'),
		"Module{\n\tname: 'Acme.some-mod'\n\tversion: '0.0.1'\n}\n") or { panic(err) }

	shown := cmd_ok_args(@LOCATION, [installed_test_exe, 'show', 'Acme.some-mod'])
	assert !shown.output.contains('Installed: False'), shown.output
	assert shown.output.contains('Name: Acme.some-mod'), shown.output
	assert shown.output.contains('Location: ${installed_path}'), shown.output

	body := '<a class="package-card__title" href="/packages/Acme.some-mod">some-mod</a>'
	mut server := test_utils.start_mock_http_server(SearchHandler{ body: body })!
	defer {
		server.close()
	}
	searched := cmd_ok_args(@LOCATION, [installed_test_exe, 'search-child', server.base_url, 'some-mod'])
	assert searched.output.contains('(installed)'), searched.output
}
