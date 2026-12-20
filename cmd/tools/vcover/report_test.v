module main

import json2
import os
import rand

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
	compiled := os.exec([@VEXE, '-nocache', '-silent', 'test', test_path])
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

fn test_non_numeric_counter_fields_do_not_mark_lines_covered() ! {
	root := os.join_path(os.vtmp_dir(), 'vcover-invalid-fields-${rand.ulid()}')
	os.mkdir_all(root)!
	defer {
		os.rmdir_all(root) or {}
	}
	file := 'C:/project/source.v'
	os.write_file(os.join_path(root, 'm1.json'), json2.encode(MetaData{
		file:   r'C:\project\source.v'
		points: [10, 20]
	}))!
	mut ctx := Context{}
	ctx.load_meta(root)
	assert ctx.meta_errors == 0
	counters := os.join_path(root, 'vcounters_1.csv')
	os.write_file(counters, 'meta,point,hits\nm1,notanint,notau64\nm1,0,notau64\nm1,0,0\nm1,1,3\n')!
	ctx.process_target(counters)!
	// Only the two rows with numeric fields are processed; the 0 hits row
	// records a counter but does not mark its line as covered.
	assert ctx.processed_points == 2
	assert ctx.lines_per_file[file].len == 1
	assert ctx.lines_per_file[file][20] == 1
	assert ctx.counters['${file}:20:'] == 3
}

fn test_unreadable_metadata_file_is_counted_as_an_error() ! {
	root := os.join_path(os.vtmp_dir(), 'vcover-bad-meta-${rand.ulid()}')
	os.mkdir_all(root)!
	defer {
		os.rmdir_all(root) or {}
	}
	os.write_file(os.join_path(root, 'good.json'), json2.encode(MetaData{
		file:   'good.v'
		points: [1]
	}))!
	os.write_file(os.join_path(root, 'bad.json'), '{not valid json')!
	mut ctx := Context{}
	ctx.load_meta(root)
	assert ctx.meta.len == 1
	assert ctx.meta_errors == 1
}

fn test_malformed_function_fields_report_an_error() ! {
	root := os.join_path(os.vtmp_dir(), 'vcover-invalid-fn-fields-${rand.ulid()}')
	os.mkdir_all(root)!
	defer {
		os.rmdir_all(root) or {}
	}
	counters := os.join_path(root, 'functions.fcount')
	os.write_file(counters, 'meta,position,hits\nfirst,notanint,2\n')!
	mut ctx := Context{}
	if _ := ctx.process_target(counters) {
		assert false, 'a non numeric function position was accepted'
	} else {
		assert err.msg().contains('invalid function position')
	}
	os.write_file(counters, 'meta,position,hits\nfirst,0,notau64\n')!
	if _ := ctx.process_target(counters) {
		assert false, 'a non numeric function hit count was accepted'
	} else {
		assert err.msg().contains('invalid function hits')
	}
}

fn test_fail_under_validation() {
	for bad in ['', 'abc', 'nan', 'inf', '-inf', '-1', '100.1', '101'] {
		if _ := parse_fail_under(bad) {
			assert false, '${bad} was accepted'
		}
	}
	for good, expected in {
		'0':    0.0
		'55.5': 55.5
		'80':   80.0
		'100':  100.0
	} {
		assert parse_fail_under(good)! == expected
	}
}

fn test_fail_under_gate() ! {
	check_fail_under(FileReport{
		points:  10
		covered: 4
		percent: 40.0
	}, 40.0)!

	mut gate_err := ''
	check_fail_under(FileReport{
		points:  10
		covered: 4
		percent: 40.0
	}, 40.5) or { gate_err = err.msg() }
	assert gate_err.contains('below'), gate_err

	gate_err = ''
	check_fail_under(FileReport{}, 0.0) or { gate_err = err.msg() }
	assert gate_err.contains('no instrumented points'), gate_err
}
