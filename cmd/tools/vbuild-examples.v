module main

import os
import testing

const vroot = os.dir(os.real_path(os.getenv_opt('VEXE') or { @VEXE }))

// build as a project folder
const efolders = [
	'examples/viewer',
	'examples/mini_software_emulator',
	'examples/fasthttp',
	'examples/veb_orm_jwt',
	'examples/veb_fullstack',
]

const macos_efolders = ['examples/macos_tray']

pub fn normalised_vroot_path(path string) string {
	return os.real_path(os.join_path_single(vroot, path)).replace('\\', '/')
}

fn main() {
	args_string := os.args[1..].join(' ')
	params := args_string.all_before('build-examples')
	mut project_folders := efolders.clone()
	$if macos {
		project_folders << macos_efolders
	}
	mut skip_prefixes := efolders.map(normalised_vroot_path(it))
	// Support files remain excluded even when their project cannot run on this host.
	skip_prefixes << macos_efolders.map(normalised_vroot_path(it))
	res := testing.v_build_failing_skipped(params, 'examples', skip_prefixes, fn [project_folders] (mut session testing.TestSession) {
		// Keep examples requiring the full JavaScript backend visible as skips.
		// The browser examples call functions of the JavaScript and WASI targets only.
		browser_examples := normalised_vroot_path('examples/browser') + '/'
		session.skip_files << session.files.filter(it.ends_with('.js.v')
			|| it.replace('\\', '/').starts_with(browser_examples))
		for x in project_folders {
			pathsegments := x.split_any('/')
			fpath := os.real_path(os.join_path(vroot, ...pathsegments))
			session.skip_files = session.skip_files.filter(it != fpath)
			session.add(fpath)
		}
	})
	if res {
		exit(1)
	}
	if testing.v_build_failing_skipped(params + '-live', os.join_path_single('examples', 'hot_reload'), skip_prefixes, fn (mut session testing.TestSession) {}) {
		exit(1)
	}
}
