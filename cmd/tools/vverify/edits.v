module main

import v.verify

// Validate exactly the bytes offered to the user. The original report and
// exit status always describe the input, including any failing assertions.
fn (mut report VerificationReport) validate_edits(project VerificationProject, config verify.SolverConfig, jobs int, output string) ! {
	if report.skipped != 0 || report.abstract_callers.len > 0 {
		return error('source edits require complete coverage without unseen calls')
	}
	roots := project.sources.filter(!it.is_dependency && !it.signatures_only)
	if roots.len != 1 { return error('source edits require one root file') }
	root := roots[0]
	source := verify.apply_edits(root, report.edits)!
	mut sources := project.sources.clone()
	for i, input in sources {
		if input.file == root.file { sources[i] = verify.SourceFile{ ...input, source: source } }
	}
	candidate := VerificationProject{ ...project, sources: sources }
	compile_project_snapshot(candidate, '', '', original_root: root)!
	program := verify.generate_selected(sources, int(sizeof(int)) * 8,
		only:         report.only
		requirements: report.requirements
	)!
	if program.checked_names != report.checked_names || program.skipped.len != 0
		|| program.abstract_callers.len != 0 || program.obligations.len == 0
		|| program.obligations.any(it.open_hole) {
		return error('edited snapshot has incomplete proof coverage')
	}
	verify.check_all(program.obligations, verify.SolverConfig{ ...config, suggest: false }, jobs,
		fn [mut report] (answer verify.CheckResult) {
			if answer.status != .proved && report.edit_error == '' {
				report.edit_error = '${answer.obligation.description}: ${answer.detail}'
			}
		})!
	if report.edit_error != '' {
		if !report.agent { eprintln('candidate edits not proved: ${report.edit_error}') }
		return
	}
	report.edits_verified = true
	if output != '' {
		write_proof_file(output, source)!
		report.repair_written = output
		if !report.agent { println('wrote verified repairs to `${output}`') }
	} else if !report.agent {
		println('verified contract proposal for `${report.only}` (review any input restrictions):')
		for edit in report.edits { println(edit.replacement.trim_space()) }
	}
}
