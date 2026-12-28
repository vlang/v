module main

import json2
import os
import v.cmdexec

struct CoverageMetaFn {
	name string
}

struct CoverageMeta {
	file      string
	fhash     string
	npoints   int
	functions []CoverageMetaFn
}

// Inline functions are instrumented in their bodies, and counter increments
// survive C-toolchain inlining at their call sites.
fn test_inline_function_reports_coverage_hits() {
	root := os.join_path(os.vtmp_dir(), 'v_inline_coverage_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	source := os.join_path(root, 'main.v')
	os.write_file(source, '@[inline]\nfn twice(x int) int {\n\treturn x * 2\n}\n\nfn main() {\n\tprintln(twice(21))\n}\n') or {
		panic(err)
	}
	cov := os.join_path(root, 'cov')
	os.mkdir_all(cov) or { panic(err) }
	env := {
		'VFLAGS': ''
		'VJOBS':  '1'
	}
	run := cmdexec.run_in_merged_with_env(@VEXE, ['-no-skip-unused', '-coverage', cov, 'run', source], '', env)
	assert run.exit_code == 0, run.output
	assert run.output.trim_space() == '42', run.output

	meta_dir := os.join_path(cov, 'meta')
	metas := os.walk_ext(meta_dir, '.json')
	assert metas.len > 0
	mut target_fhash := ''
	mut line_count := 0
	for meta_path in metas {
		meta := json2.decode[CoverageMeta](os.read_file(meta_path) or { panic(err) }) or { panic(err) }
		if os.real_path(meta.file) == os.real_path(source) {
			target_fhash = meta.fhash
			line_count = meta.npoints
			assert meta.functions.any(it.name == 'twice'), meta_path
		}
	}
	assert target_fhash.len > 0
	assert line_count == 2
	mut rows := 0
	for csv_path in os.walk_ext(cov, '.csv') {
		for line in (os.read_file(csv_path) or { panic(err) }).split_into_lines() {
			if line.starts_with('${target_fhash},') {
				fields := line.split(',')
				assert fields.len == 3, line
				assert fields[2].int() > 0, line
				rows++
			}
		}
	}
	assert rows == line_count, 'expected ${line_count} covered lines, got ${rows}'
}
