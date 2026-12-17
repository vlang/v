module main

import os
import testing
import v.util
import arrays

const vet_known_failing = [
	'do_not_delete_this',
	'vlib/v/checker/tests/modules/indirect_import_unknown_module/main.v',
]

const vet_known_failing_windows = [
	'do_not_delete_this',
	'vlib/v/gen/js/tests/testdata/byte_is_space.v',
	'vlib/v/gen/js/tests/testdata/compare_ints.v',
	'vlib/v/gen/js/tests/testdata/hw.v',
	'vlib/v/gen/js/tests/testdata/string_methods.v',
	'vlib/v/slow_tests/inout/vscript_using_generics_in_os.vsh',
	'vlib/v/tests/project_with_modules_having_submodules/bin/main.vsh',
	'vlib/v/slow_tests/valgrind/simple_interpolation_script_mode.v',
	'vlib/v/slow_tests/valgrind/simple_interpolation_script_mode_more_scopes.v',
]

const vet_folders = [
	'vlib/v',
	'vlib/json2',
	'vlib/x/ttf',
	'cmd/v',
	'cmd/tools',
	'examples/2048',
	'examples/tetris',
	'examples/term.ui',
]

const verify_known_failing_exceptions = [
	'vlib/veb/tests/graceful_shutdown_test.v',
	// This file uses V3-only lifetime syntax, which the V1 formatter cannot parse.
	'vlib/sync/arc/arc_d_ownership.v',
]

const vfmt_verify_list = [
	'cmd/',
	'examples/',
	'tutorials/',
	'vlib/',
]

const vfmt_known_failing_exceptions = arrays.merge(verify_known_failing_exceptions, [
	'vlib/v/tests/structs/anon_struct_local_init_test.v',
	// This benchmark deliberately compares the legacy `json` module against `json2`, so it
	// must keep its `import json` and `json.*` calls; exclude it from the json->json2 vfmt
	// migration that `v fmt -verify` would otherwise apply.
	'vlib/v/tests/bench/bench_json_vs_json2.v',
])

const vexe = os.getenv('VEXE')

const vroot = os.dir(vexe)

const is_fix = '-fix' in os.args

fn main() {
	args_string := os.args[1..].join(' ')
	pass_args := args_string.all_before('test-cleancode')
	v_test_vetting(pass_args)!
}

fn tsession(vargs string, tool_cmd string, tool_args string, flist []string, slist []string) testing.TestSession {
	os.chdir(vroot) or {}
	title_message := 'running ${tool_cmd} over most .v files'
	testing.eheader(title_message)
	mut test_session := testing.new_test_session('${vargs} ${tool_args}', false)
	test_session.files << flist
	test_session.skip_files << slist
	test_session.test()
	eprintln(test_session.benchmark.total_message(title_message))
	// Do not start the next session (fmt after vet) when fail-fast is requested.
	if testing.fail_fast && test_session.has_failures() {
		exit(1)
	}
	return test_session
}

// filter_cleancode_exceptions compares absolute paths for files with matching basenames.
fn filter_cleancode_exceptions(files []string, exceptions []string) []string {
	excluded_names := exceptions.map(os.file_name)
	return files.filter(os.file_name(it) !in excluded_names || os.abs_path(it) !in exceptions)
}

fn v_test_vetting(vargs string) ! {
	// CI can run the two large sessions in separate processes to bound GC lifetime.
	stage := os.getenv('VTEST_CLEANCODE_STAGE')
	if stage != '' && stage != 'vet' && stage != 'fmt' {
		return error('VTEST_CLEANCODE_STAGE must be either vet or fmt')
	}
	mut vet_failures := 0
	if stage != 'fmt' {
		mut vet_known_exceptions := vet_known_failing.clone()
		if os.user_os() == 'windows' {
			vet_known_exceptions << vet_known_failing_windows
		}
		vet_known_exceptions = vet_known_exceptions.map(os.abs_path(os.join_path(vroot, it)))
		expanded_vet_list := filter_cleancode_exceptions(util.find_all_v_files(vet_folders)!,
			vet_known_exceptions)
		vet_session := tsession(vargs, '${os.quoted_path(vexe)} vet', 'vet', expanded_vet_list, vet_known_exceptions)

		vet_failures = vet_session.benchmark.nfail
	}
	mut fmt_failures := 0
	if stage != 'vet' {
		fmt_cmd, fmt_args := if is_fix {
			'${os.quoted_path(vexe)} fmt -w', 'fmt -w'
		} else {
			'${os.quoted_path(vexe)} fmt -inprocess -verify', 'fmt -inprocess -verify'
		}
		vfmt_list := util.find_all_v_files(vfmt_verify_list) or { return }
		exceptions :=
			(util.find_all_v_files(vfmt_known_failing_exceptions) or { return }).map(os.abs_path)
		filtered_vfmt_list := filter_cleancode_exceptions(vfmt_list, exceptions)
		verify_session := tsession(vargs, fmt_cmd, fmt_args, filtered_vfmt_list, exceptions)

		fmt_failures = verify_session.benchmark.nfail
	}
	if vet_failures > 0 || fmt_failures > 0 {
		eprintln('\n')
		if vet_failures > 0 {
			eprintln('WARNING: `v vet` failed ${vet_failures} times.')
		}
		if fmt_failures > 0 {
			eprintln('WARNING: `v fmt -verify` failed ${fmt_failures} times.')
		}
		exit(1)
	}
}
