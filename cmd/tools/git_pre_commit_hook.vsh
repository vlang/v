#!/usr/bin/env -S v -raw-vsh-tmp-prefix tmp

import os
import term

// This script can be used to ensure that all committed V files are vfmt-ed automatically.
// By default, once setup, it will run `v fmt -w` on them, before committing them.

// To use the script in your V project, you need to be in the main folder
// of your project, then do the equivalent of:
// ```sh
// cp /PATH/TO_YOUR/V/cmd/tools/git_pre_commit_hook.vsh .git/hooks/pre-commit
// chmod 755 .git/hooks/pre-commit
// ```
//
// You could also use `vgit-fmt-hook` tool to install/update/remove and get
// status for this hook.
// This tool copies the git hook VSH script in .git/hooks/pre-commit
//
// Note: you can use this command:
// `git config --bool --add hooks.stopCommitOfNonVfmtedVFiles true`
// ... to make it just *prevent* the committing of unformatted .v files,
// i.e. stop the committing, if they are not, but *without modifying them*
// automatically (you will then need to run `v fmt -w` on them manually).
//
// Note 2: Git supports skipping the hooks, by passing the `--no-verify` option.
// That can be used to commit some .v files that are not formatted, without removing
// the hook.
//
// Note 3: Git runs the hook with the `v` found on PATH (see the first line), which
// can be an older V release than the one that installed the hook. Keep the script
// to syntax and APIs that the latest V release supports.

fn main() {
	// This hook cares only about the changed V files, that will be committed, as reported by git itself:
	changed :=
		os.exec(['git', 'diff', '--cached', '-z', '--name-only', '--diff-filter=ACMR', '--', '*.v',
			'*.vsh', '*.vv'])

	all_changed_vfiles := changed.output.split('\0').filter(it != '')
	// _input.vv files are NOT formatted on purpose.
	// There is no point in verifying them, or ruining them over with `v fmt -w`.
	// Just filter them out, but still report to the user, that they will not be formatted:
	vfiles := all_changed_vfiles.filter(!it.ends_with('_input.vv'))
	input_vfiles := all_changed_vfiles.filter(it.ends_with('_input.vv'))
	if input_vfiles.len > 0 {
		eprintln('>>> ${input_vfiles.len} `_input.vv` files found, that *will NOT be* formatted.')
		for ifile in input_vfiles {
			eprintln('     ${ifile}')
		}
	}
	if changed.output == '' || vfiles.len == 0 {
		eprintln('>>> 0 changed V files, that may need formatting found.')
		exit(0)
	}
	configured_stop_committing := os.exec(['git', 'config', '--bool',
		'hooks.stopCommitOfNonVfmtedVFiles'])
	if configured_stop_committing.output.trim_space().bool() {
		verify_result := exec_with_files([@VEXE, 'fmt', '-verify'], vfiles)
		if verify_result.exit_code != 0 {
			eprintln(verify_result.output)
		}
		exit(verify_result.exit_code)
	} else {
		unstaged :=
			os.exec(['git', 'diff', '-z', '--name-only', '--diff-filter=ACMR', '--', '*.v', '*.vsh',
				'*.vv'])
		unstaged_files := unstaged.output.split('\0').filter(it != '')
		partial_files := vfiles.filter(it in unstaged_files)
		if partial_files.len > 0 {
			eprintln('>>> Skipping ${partial_files.len} partially staged V file(s) to avoid staging unstaged changes:')
			for pfile in partial_files {
				eprintln('    ${pfile}')
			}
		}
		format_files := vfiles.filter(it !in unstaged_files)
		if format_files.len == 0 {
			exit(0)
		}
		eprintln('The V pre commit hook will format ${format_files.len} V file(s):')
		// vfmt off
		for vfile in format_files {
			eprintln('    ${term.bold('${vfile}')}')
		}
		// vfmt on
		print(exec_with_files([@VEXE, 'fmt', '-w'], format_files).output)
		print(exec_with_files(['git', 'add'], format_files).output)
	}
}

// exec_with_files runs `args` followed by `files`, without a shell.
// It builds the arguments with `<<` and runs them with `os.exec`, instead of
// array spreading and `os.system_args`, which V releases may not have yet.
fn exec_with_files(args []string, files []string) os.Result {
	mut all_args := args.clone()
	all_args << files
	return os.exec(all_args)
}
