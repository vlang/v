import os
import strings
import v.cmdexec
import v.tempname

// write_conversion_source writes the program of vlang/v#35418: `types` structs that implement two
// interfaces, and `fns` generic functions with `convs` conversions from one interface to the
// other each. A conversion between interfaces is lowered once per implementing type, so a
// specialization appends many times more nodes than its source predicts.
fn write_conversion_source(path string, fns int, convs int, types int) {
	mut src := strings.new_builder(200_000)
	src.writeln('module main')
	src.writeln('')
	src.writeln('interface Base {\n\tid() int\n}\n\ninterface Face {\n\tid() int\n\tm() int\n}')
	for i in 0 .. types {
		src.writeln('struct Impl${i} {\n\tv int\n}\n\nfn (x Impl${i}) id() int {\n\treturn x.v\n}')
		src.writeln('fn (x Impl${i}) m() int {\n\treturn ${i}\n}')
	}
	src.writeln('fn take(w Base) int {\n\treturn w.id()\n}')
	for k in 0 .. fns {
		src.writeln('fn use_${k}[T](w Face, _ T) int {\n\tmut t := 0')
		src.writeln('\tt += take(w)\n'.repeat(convs) + '\treturn t\n}')
	}
	src.writeln('fn main() {')
	for k in 0 .. fns {
		src.writeln('\tprintln(use_${k}(Impl1{ v: ${k} }, 1))')
	}
	src.writeln('}')
	os.write_file(path, src.str()) or { panic(err) }
}

// generate_conversion_c compiles `source` to C with `jobs` jobs and the environment `env`, and
// returns the C and the compiler's `-v` output. VFLAGS is cleared, so that flags of the caller's
// (such as `-no-parallel`) do not change the build.
fn generate_conversion_c(source string, jobs string, env map[string]string) (string, string) {
	out := os.join_path(os.dir(source), '${os.file_name(source)}_${jobs}_${env.len}.c')
	mut build_env := env.clone()
	build_env['VFLAGS'] = ''
	build_env['VJOBS'] = jobs
	result := cmdexec.run_in_merged_with_env(@VEXE, ['-silent', '-v', source, '-o', out], '',
		build_env)
	assert result.exit_code == 0, '${source}, ${jobs} jobs, ${env}: ${result.output}'
	return os.read_file(out) or { panic(err) }, result.output
}

// test_specializations_that_outgrow_their_reserve_build verifies that monomorphization lets the
// tree grow when a specialization appends more than the reserve sized from its source: the
// program of vlang/v#35418 stopped the compiler with "array with the flag `.nogrow` cannot grow".
// A one-job build and a four-job build must give the same C.
fn test_specializations_that_outgrow_their_reserve_build() {
	root := os.join_path(os.vtmp_dir(), 'v_monomorph_growth_${tempname.unique_token()}')
	os.mkdir(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'conversions.v')
	write_conversion_source(source, 50, 40, 100)
	one_job, _ := generate_conversion_c(source, '1', map[string]string{})
	four_jobs, _ := generate_conversion_c(source, '4', map[string]string{})
	assert one_job == four_jobs
	assert one_job.contains('use_49')
}

// test_parallel_specializations_that_outgrow_their_region_build verifies the same for the opt-in
// parallel monomorphization, where one specialization appends more than the shared region a
// worker checks before it starts. The parallel build must give the same C as a one-job build.
// A compiler built with TinyCC uses that path only on Linux on amd64; elsewhere it may build
// serially, and the comparison still holds.
fn test_parallel_specializations_that_outgrow_their_region_build() {
	root := os.join_path(os.vtmp_dir(), 'v_monomorph_parallel_growth_${tempname.unique_token()}')
	os.mkdir(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'heavy_conversions.v')
	// Four specializations each append about 294,000 nodes, enough to
	// overflow the old shared regions without the original stress run's
	// peak memory use. Keep that larger case available on high-memory hosts.
	if os.getenv('VTEST_FULL_MONOMORPH_GROWTH') == '1' {
		write_conversion_source(source, 8, 300, 300)
	} else {
		write_conversion_source(source, 4, 130, 250)
	}
	one_job, _ := generate_conversion_c(source, '1', map[string]string{})
	parallel, output := generate_conversion_c(source, '4', {
		'V3_PARALLEL_MONOMORPHIZE': '1'
		'V3_MONOMORPH_JOBS':        '4'
	})
	$if linux && amd64 {
		// Only the parallel monomorphization prints this line.
		assert output.contains('mono workers:'), 'the build was not parallel: ${output}'
	}
	assert parallel == one_job
}
