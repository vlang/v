module main

import json2
import os
import rand
import v.cmdexec

fn test_function_hits_keep_metadata_identity_and_merge_in_json() ! {
	root := os.join_path(os.vtmp_dir(), 'vcover-report-${rand.ulid()}')
	os.mkdir_all(root)!
	defer {
		os.rmdir_all(root) or {}
	}
	file := os.join_path(root, 'source.v')
	for meta, functions in {
		'first':  [FunctionMeta{ name: 'alpha', start: 1 }, FunctionMeta{ name: 'beta', start: 2 }]
		'second': [FunctionMeta{ name: 'beta', start: 2 }, FunctionMeta{ name: 'alpha', start: 1 }]
	} {
		os.write_file(os.join_path(root, '${meta}.json'), json2.encode(MetaData{
			file:      file
			points:    [1, 2]
			functions: functions
		}))!
	}
	mut ctx := Context{}
	ctx.load_meta(root)
	ctx.load_meta(root)
	assert ctx.functions.len == 4
	counters := os.join_path(root, 'functions.fcount')
	os.write_file(counters, 'meta,position,hits\nfirst,0,2\nsecond,0,3\nsecond,1,5\n')!
	ctx.process_target(counters)!
	reported := ctx.reported_functions([])
	assert reported.len == 2
	assert reported[0].name == 'alpha'
	assert reported[0].hits == 7
	assert reported[1].name == 'beta'
	assert reported[1].hits == 3
	report := ctx.build_report([])
	assert report.files.len == 1
	assert report.files[0].functions[0].hits == 7
	assert report.files[0].functions[1].hits == 3
	assert report.files[0].function_covered == 2
	assert report.totals.function_points == 2
	assert report.totals.function_covered == 2
	decoded := json2.decode[CoverageReport](json2.encode(report))!
	assert decoded.files[0].functions[1].covered
}

fn test_malformed_function_counter_row_reports_an_error() ! {
	root := os.join_path(os.vtmp_dir(), 'vcover-invalid-${rand.ulid()}')
	os.mkdir_all(root)!
	defer {
		os.rmdir_all(root) or {}
	}
	counters := os.join_path(root, 'functions.fcount')
	os.write_file(counters, 'meta,position,hits\nfirst,0\n')!
	mut ctx := Context{}
	ctx.process_target(counters) or {
		assert err.msg().contains('invalid function counter row')
		return
	}
	assert false, 'a truncated function counter row was accepted'
}

fn test_json_report_counts_function_hits_found_only_in_a_later_meta() {
	mut ctx := Context{
		all_lines_per_file: {
			'source.v': [1]
		}
		functions:          [
			FunctionCoverage{ file: 'source.v', name: 'later', line: 1 }
			FunctionCoverage{ file: 'source.v', name: 'later', line: 1, hits: 7 }
		]
	}
	report := ctx.build_report([])
	assert report.files[0].function_points == 1
	assert report.files[0].function_covered == 1
	assert report.files[0].functions[0].hits == 7
}

fn test_generated_calls_compile_for_void_multiline_and_complex_signatures() ! {
	root := os.join_path(os.vtmp_dir(), 'vcover-writer-${rand.ulid()}')
	os.mkdir_all(root)!
	defer {
		os.rmdir_all(root) or {}
	}
	declarations := [
		'fn plain() {}',
		'fn answer(a int) int { return a }',
		'fn multiline(\n a int,\n) bool{ return a == 0 }',
		'fn result() !int { return error("not implemented") }',
		'fn optional() ?int { return none }',
		'fn pair(a int) (int, string) { return a, "" }',
		'fn generic[T]() T { return T{} }',
		'fn takes_map(a map[string]int) int { return a.len }',
		'fn unknown(a []Unknown) {}',
	]
	source := 'module main\n' + declarations.join('\n') + '\nstruct Unknown {}\n'
	file := os.join_path(root, 'source.v')
	os.write_file(file, source)!
	test_path := test_file_for(file)
	existing := 'module main\n\n// existing whitespace survives  \n\n'
	os.write_file(test_path, existing)!
	mut functions := []FunctionCoverage{}
	mut line := 2
	for declaration in declarations {
		functions << FunctionCoverage{
			file: file
			name: declaration[3..].all_before('(').all_before('[')
			line: line
		}
		line += declaration.split_into_lines().len
	}
	functions << functions[0]
	ctx := Context{ working_folder: root }
	assert ctx.write_tests_for_file(file, functions)! == 9
	generated := os.read_file(test_path)!
	assert generated.starts_with(existing)
	assert generated.count('fn test_plain()') == 1
	assert generated.contains('\n\tplain()\n')
	assert !generated.contains('_ = plain()')
	assert generated.contains('_ = multiline(0)')
	assert !generated.contains('_ = result()')
	assert !generated.contains('_ = optional()')
	assert !generated.contains('_ = pair(')
	assert !generated.contains('_ = generic(')
	assert !generated.contains('unknown([]Unknown{})')
	assert ctx.write_tests_for_file(file, functions)! == 0
	assert os.read_file(test_path)! == generated
	// Run the single generated file directly, independent of the outer test filter.
	compiled := cmdexec.run_in_merged_with_env(@VEXE, ['-nocache', '-silent', test_path], '', {
		'VTEST_ONLY_FN': ''
	})
	assert compiled.exit_code == 0, compiled.output
}

fn test_writer_uses_import_aliases_and_preserves_backend_suffixes() {
	assert test_file_for('source.c.v') == 'source_test.c.v'
	assert test_file_for('source.js.v') == 'source_test.js.v'
	assert call_name_for('module nested\n', 'answer', 'import parent.nested as alias\n') == 'alias.answer'
	assert source_module_name('fn answer() int { return 42 }') == 'main'
}

fn test_writer_preserves_existing_file_when_reading_fails() ! {
	$if windows {
		return
	} $else {
		if os.getuid() == 0 {
			return
		}
		root := os.join_path(os.vtmp_dir(), 'vcover-read-failure-${rand.ulid()}')
		os.mkdir_all(root)!
		file := os.join_path(root, 'source.v')
		test_path := test_file_for(file)
		defer {
			os.chmod(test_path, 0o600) or {}
			os.rmdir_all(root) or {}
		}
		os.write_file(file, 'module main\nfn answer() int { return 42 }\n')!
		original := 'module main\n\nfn test_previous() { assert true }\n'
		os.write_file(test_path, original)!
		os.chmod(test_path, 0o200)!
		ctx := Context{ working_folder: root }
		mut refused := false
		ctx.write_tests_for_file(file, [FunctionCoverage{ name: 'answer', file: file, line: 2 }]) or {
			refused = true
		}
		os.chmod(test_path, 0o600)!
		assert refused, 'an unreadable test file must not be overwritten'
		assert os.read_file(test_path)! == original
	}
}

fn test_writer_rejects_sibling_prefixes_and_symlink_destinations() ! {
	root := os.join_path(os.vtmp_dir(), 'vcover-boundary-${rand.ulid()}')
	os.mkdir_all(root)!
	defer {
		os.rmdir_all(root) or {}
	}
	folder := os.join_path(root, 'project')
	outside := os.join_path(root, 'project-other')
	os.mkdir_all(folder)!
	os.mkdir_all(outside)!
	ctx := Context{ working_folder: folder }
	assert ctx.within_working_folder(os.join_path(folder, 'source.v'))
	assert !ctx.within_working_folder(os.join_path(outside, 'source.v'))
	assert !ctx.within_working_folder(os.join_path(folder, '..', 'project-other', 'source.v'))
	$if !windows {
		file := os.join_path(folder, 'source.v')
		os.write_file(file, 'module main\nfn answer() int { return 42 }\n')!
		outside_test := os.join_path(outside, 'existing.v')
		os.write_file(outside_test, 'original contents')!
		os.symlink(outside_test, test_file_for(file))!
		mut refused := false
		ctx.write_tests_for_file(file, [FunctionCoverage{ name: 'answer', file: file, line: 2 }]) or {
			refused = true
		}
		assert refused, 'the writer followed a test-file symlink outside its working directory'
		assert os.read_file(outside_test)! == 'original contents'
		os.rm(test_file_for(file))!
		missing_target := os.join_path(outside, 'missing.v')
		os.symlink(missing_target, test_file_for(file))!
		refused = false
		ctx.write_tests_for_file(file, [FunctionCoverage{ name: 'answer', file: file, line: 2 }]) or {
			refused = true
		}
		assert refused, 'the writer followed a dangling test-file symlink'
		assert !os.exists(missing_target)
	}
}

fn test_malformed_line_counter_rows_do_not_discard_valid_counters() ! {
	root := os.join_path(os.vtmp_dir(), 'vcover-invalid-lines-${rand.ulid()}')
	os.mkdir_all(root)!
	defer {
		os.rmdir_all(root) or {}
	}
	// The compiler can record Windows paths. Coverage keys always use forward slashes.
	file := 'C:/project/source.v'
	os.write_file(os.join_path(root, 'sample.json'), json2.encode(MetaData{
		file:   r'C:\project\source.v'
		points: [10, 20]
	}))!
	mut ctx := Context{}
	ctx.load_meta(root)
	counters := os.join_path(root, 'vcounters_sample.csv')
	os.write_file(counters, 'meta,point,hits\nsample,0,2\nsample\nsample,0\nsample,0,100,extra\nsample,1,3\nsample,0,5\n')!
	ctx.process_target(counters)!
	assert ctx.processed_points == 3
	assert ctx.counters['${file}:10:'] == 7
	assert ctx.counters['${file}:20:'] == 3
	assert ctx.lines_per_file[file].len == 2
}

fn test_non_numeric_and_zero_hit_counter_rows_do_not_mark_lines_covered() ! {
	root := os.join_path(os.vtmp_dir(), 'vcover-nonnumeric-${rand.ulid()}')
	os.mkdir_all(root)!
	defer {
		os.rmdir_all(root) or {}
	}
	file := os.join_path(root, 'source.v').replace('\\', '/')
	os.write_file(os.join_path(root, 'sample.json'), json2.encode(MetaData{
		file:   file
		points: [10, 20]
	}))!
	mut ctx := Context{}
	ctx.load_meta(root)
	assert ctx.meta_errors == 0
	counters := os.join_path(root, 'vcounters_sample.csv')
	os.write_file(counters, 'meta,point,hits\nsample,notanint,notau64\nsample,-1,5\nsample,0,0\nsample,1,notau64\n')!
	ctx.process_target(counters)!
	assert ctx.processed_points == 1
	assert ctx.lines_per_file[file].len == 0
	assert ctx.counters['${file}:10:'] == 0
	assert ctx.counters['${file}:20:'] == 0

	fcount := os.join_path(root, 'vfunctions_sample.fcount')
	os.write_file(fcount, 'meta,position,hits\nsample,notanint,1\n')!
	ctx.process_target(fcount) or {
		assert err.msg().contains('invalid function counter row')
		return
	}
	assert false, 'non-numeric function counter row was accepted'
}

fn test_corrupt_metadata_is_recorded_and_fail_under_checks_thresholds() ! {
	root := os.join_path(os.vtmp_dir(), 'vcover-meta-err-${rand.ulid()}')
	os.mkdir_all(root)!
	defer {
		os.rmdir_all(root) or {}
	}
	os.write_file(os.join_path(root, 'bad.json'), '{not valid json')!
	mut ctx := Context{}
	ctx.load_meta(root)
	assert ctx.meta_errors == 1

	assert parse_fail_under('0')! == 0.0
	assert parse_fail_under('44.5')! == 44.5
	assert parse_fail_under('100')! == 100.0
	for bad in ['', 'abc', '-1', '100.1', 'nan', 'inf'] {
		if _ := parse_fail_under(bad) {
			assert false, 'invalid --fail-under value "${bad}" was accepted'
		}
	}

	// Zero instrumented points fails closed even for threshold 0.
	ctx.check_fail_under([], 0.0) or {
		assert err.msg().contains('0 instrumented points')
		mut populated := Context{
			all_lines_per_file: {
				'a.v': [1, 2, 3, 4]
			}
			lines_per_file:     {
				'a.v': {
					1: 1
					2: 1
				}
			}
		}
		populated.check_fail_under([], 50.0)!
		populated.check_fail_under([], 50.1) or {
			assert err.msg().contains('below --fail-under')
			return
		}
		assert false, 'coverage below threshold was accepted'
	}
	assert false, '0 instrumented points passed --fail-under'
}
