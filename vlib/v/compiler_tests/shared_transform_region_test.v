import os
import strings
import v.cmdexec
import v.tempname

// compiler_build makes V compile a program the way it compiles itself.
const compiler_build = ['-building-v']

// write_region_source writes a program with enough functions for the shared parallel transform,
// each lowered into more nodes than it has: an option unwrap and a string interpolation. Every tenth
// one also has a match.
fn write_region_source(path string) {
	mut src := strings.new_builder(400_000)
	src.writeln('module main')
	src.writeln('')
	src.writeln('fn maybe(i int) ?int {')
	src.writeln('\treturn if i % 3 == 0 { none } else { i }')
	src.writeln('}')
	for i in 0 .. 1200 {
		src.writeln('fn helper_${i}(x int) string {')
		src.writeln('\tv := maybe(x + ${i}) or { -1 }')
		if i % 10 == 0 {
			src.writeln('\tkind := match v % 4 {')
			src.writeln('\t\t0 { "zero" }')
			src.writeln('\t\t1 { "one" }')
			src.writeln('\t\telse { "other" }')
			src.writeln('\t}')
			src.writeln('\treturn "${i}:\${v}:\${kind}"')
		} else {
			src.writeln('\treturn "${i}:\${v}"')
		}
		src.writeln('}')
	}
	write_region_main(mut src, 1200)
	os.write_file(path, src.str()) or { panic(err) }
}

// write_mixed_source writes a program whose every seventh function is large and the rest small,
// so that in a shrunk region a function that does not fit is followed by smaller ones that would.
// A worker must stop at the first one that does not fit: one that skipped it would lower the
// smaller ones after it and lose it.
fn write_mixed_source(path string) {
	mut src := strings.new_builder(400_000)
	src.writeln('module main')
	src.writeln('')
	src.writeln('fn maybe(i int) ?int {')
	src.writeln('\treturn if i % 3 == 0 { none } else { i }')
	src.writeln('}')
	for i in 0 .. 1200 {
		src.writeln('fn helper_${i}(x int) string {')
		if i % 7 == 0 {
			for j in 0 .. 40 {
				src.writeln('\tv${j} := maybe(x + ${i + j}) or { -1 }')
			}
			src.write_string('\treturn "${i}')
			for j in 0 .. 40 {
				src.write_string(':\${v${j}}')
			}
			src.writeln('"')
		} else {
			src.writeln('\treturn "${i}:\${x}"')
		}
		src.writeln('}')
	}
	write_region_main(mut src, 1200)
	os.write_file(path, src.str()) or { panic(err) }
}

// write_region_main writes a main that calls every helper_<i>, so none of them is left unused.
fn write_region_main(mut src strings.Builder, count int) {
	src.writeln('fn main() {')
	src.writeln('\tmut total := 0')
	for i in 0 .. count {
		src.writeln('\ttotal += helper_${i}(${i}).len')
	}
	src.writeln('\tprintln(total)')
	src.writeln('}')
}

struct RegionBuild {
	jobs    string = '4'
	percent string
}

struct RegionOutput {
	code        string
	handed_back int
}

const serial_and_parallel = [RegionBuild{ jobs: '1' }, RegionBuild{}]

// Run independent comparisons in pairs. Memory-limit tests use one compiler at a time.
fn generate_region_c(source string, flags []string, builds []RegionBuild) []RegionOutput {
	mut workers := []thread os.Result{}
	mut paths := []string{}
	for build in builds {
		out := os.join_path(os.dir(source), '${os.file_name(source)}_${build.jobs}_${build.percent}.c')
		paths << out
		// Clear caller flags such as -no-parallel only in the child.
		workers << spawn cmdexec.run_in_merged_with_env(@VEXE, [...flags, '-silent', '-v', source,
			'-o', out], '', {
			'VFLAGS':                        ''
			'VJOBS':                         build.jobs
			'V3_TEST_SHARED_REGION_PERCENT': build.percent
		})
	}
	// Join every child before asserting so cleanup cannot race a running compiler.
	mut outputs := []RegionOutput{}
	for i, result in workers.wait() {
		jobs := builds[i].jobs
		percent := builds[i].percent
		assert result.exit_code == 0, 'regions at ${percent}%: ${result.output}'
		line := result.output.split_into_lines().filter(it.contains('] handed back'))
		assert line.len == 1, 'regions at ${percent}%: no handed back line in ${result.output}'
		// Only a transform with several workers prints this line.
		assert result.output.contains('prep param types') == (jobs != '1'), '${source}: ${jobs} jobs: was not parallel, or was with one job'
		outputs << RegionOutput{
			code:        os.read_file(paths[i]) or { panic(err) }
			handed_back: line[0].all_after('(items: ').all_before(')').int()
		}
	}
	return outputs
}

// test_functions_that_do_not_fit_their_region_are_lowered_after_the_join verifies that a shared
// transform whose append regions are too small for its functions hands them back, more of them than
// with regions of the normal size, and that the generated C is the same as from a one-job build, which
// lowers every function in source order on one thread.
fn test_functions_that_do_not_fit_their_region_are_lowered_after_the_join() {
	root := os.join_path(os.vtmp_dir(), 'v_shared_region_${tempname.unique_token()}')
	os.mkdir(root)!
	defer { os.rmdir_all(root) or {} }
	uniform := os.join_path(root, 'uniform.v')
	write_region_source(uniform)
	check_shrunk_regions(uniform, ['0', '1'])
	mixed := os.join_path(root, 'mixed.v')
	write_mixed_source(mixed)
	check_shrunk_regions(mixed, ['1', '2'])
}

// check_shrunk_regions builds `source` with one job, and with four at the normal region size and at
// each of `percents`, and requires the same C from all of them, and more functions handed back at each
// shrunk size than at the normal one. It builds with `-building-v`, because only a build of the compiler
// uses the shared append regions.
fn check_shrunk_regions(source string, percents []string) {
	reference := generate_region_c(source, compiler_build, serial_and_parallel)
	serial := reference[0].code
	baseline := reference[1].handed_back
	assert reference[1].code == serial, '${source}: the normal-size shared transform changed the generated C'
	shrunk := generate_region_c(source, compiler_build, percents.map(RegionBuild{ percent: it }))
	for i, percent in percents {
		handed_back := shrunk[i].handed_back
		assert shrunk[i].code == serial, '${source}: regions at ${percent}% changed the generated C'
		assert handed_back > baseline, '${source}: regions at ${percent}%: ${handed_back} handed back, ${baseline} at the normal size'
	}
	// A knob value that is not one or two digits leaves the regions at their normal size.
	invalid := ['150', '5x']
	unchanged := generate_region_c(source, compiler_build, invalid.map(RegionBuild{ percent: it }))
	for i, value in invalid {
		handed_back := unchanged[i].handed_back
		assert unchanged[i].code == serial, '${source}: knob value ${value} changed the generated C'
		assert handed_back == baseline, '${source}: knob value ${value}: ${handed_back} handed back, ${baseline} at the normal size'
	}
}

// write_expansion_source writes a program where `types` structs implement the interface `Base` and
// `faces` interfaces `Face0`, `Face1`, ..., and are the variants of the sum type `Sum`. Its main calls
// `count` copies of a function that takes a `Face0` value `w` and a `Sum` value `s` and has body `body`.
fn write_expansion_source(path string, types int, faces int, count int, body string) {
	mut src := strings.new_builder(400_000)
	src.writeln('module main')
	src.writeln('interface Base {\n\tid() int\n}')
	for f in 0 .. faces {
		src.writeln('interface Face${f} {\n\tid() int\n\tm${f}() int\n}')
	}
	for i in 0 .. types {
		src.writeln('struct Impl${i} {\n\tv int\n}')
		src.writeln('fn (x Impl${i}) id() int {\n\treturn x.v\n}')
		for f in 0 .. faces {
			src.writeln('fn (x Impl${i}) m${f}() int {\n\treturn ${f}\n}')
		}
	}
	src.writeln('type Sum = ' + []string{len: types, init: 'Impl${index}'}.join(' | '))
	src.writeln('fn take(w Base) int {\n\treturn w.id()\n}')
	for k in 0 .. count {
		src.writeln('fn use_${k}(w Face0, s Sum) int {\n${body}\n}')
	}
	src.writeln('fn main() {\n\tmut total := 0')
	for k in 0 .. count {
		src.writeln('\ttotal += use_${k}(Impl0{}, Impl1{})')
	}
	src.writeln('\tprintln(total)\n}')
	os.write_file(path, src.str()) or { panic(err) }
}

// test_code_repeated_for_each_type_builds verifies that four jobs build a program, into the same C as
// one job, when its functions are lowered into code for each of many types: a print and a conversion
// of an interface value, and a `match` branch that lists many interfaces or many sum type variants.
fn test_code_repeated_for_each_type_builds() {
	root := os.join_path(os.vtmp_dir(), 'v_shared_region_expansion_${tempname.unique_token()}')
	os.mkdir(root)!
	defer { os.rmdir_all(root) or {} }
	prints := os.join_path(root, 'prints.v')
	write_expansion_source(prints, 3, 1, 40, '\tprintln(w)\n'.repeat(40) + '\treturn 1')
	converts := os.join_path(root, 'converts.v')
	write_expansion_source(converts, 300, 1, 40, '\tmut t := 0\n' + '\tt += take(w)\n'.repeat(8) +
		'\treturn t')
	interfaces := os.join_path(root, 'interfaces.v')
	faces := []string{len: 16, init: 'Face${index + 1}'}.join(', ')
	write_expansion_source(interfaces, 60, 17, 40, '\treturn match w {\n\t\t${faces} { take(w) }\n\t\telse { 0 }\n\t}')
	variants := os.join_path(root, 'variants.v')
	write_variants_source(variants, 60, 40, 8)
	for source in [prints, converts, interfaces, variants] {
		outputs := generate_region_c(source, [], serial_and_parallel)
		assert outputs[1].code == outputs[0].code, '${source}: four jobs changed the generated C'
	}
	// `-autofree` builds use another compiler binary.
	outputs := generate_region_c(interfaces, ['-autofree'], serial_and_parallel)
	assert outputs[1].code == outputs[0].code, '${interfaces}: four jobs changed the generated C with -autofree'
}

// write_variants_source writes a program with `count` functions of `matches` matches each, where one
// branch lists all but one of the `types` variants of a sum type.
fn write_variants_source(path string, types int, count int, matches int) {
	impls := []string{len: types - 1, init: 'Impl${index + 1}'}.join(', ')
	write_expansion_source(path, types, 1, count, '\tmut t := 0\n' +
		'\tt += match s {\n\t\t${impls} { s.v }\n\t\telse { 0 }\n\t}\n'.repeat(matches) + '\treturn t')
}

// test_workers_release_memory_before_they_finish verifies that a worker does not keep the scratch
// memory of all its functions until the last one: that takes 4.9 GB for this program. With the
// memory released after each batch it takes 0.7 GB, and with only 4 batches per worker 1.7 GB.
fn test_workers_release_memory_before_they_finish() {
	root := os.join_path(os.vtmp_dir(), 'v_shared_region_worker_memory_${tempname.unique_token()}')
	os.mkdir(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'variants.v')
	write_variants_source(source, 30, 400, 4)
	generate_region_c(source, ['-memory-limit', '1200'], [RegionBuild{}])
}

// test_functions_with_a_struct_literal_are_lowered_by_the_workers verifies that a function that can
// expand a lot is not kept for one thread after the workers, which would hold the scratch memory of all
// of them: that takes 5.0 GB for this program. On the workers it takes less than 1 GB.
fn test_functions_with_a_struct_literal_are_lowered_by_the_workers() {
	root := os.join_path(os.vtmp_dir(), 'v_shared_region_struct_literal_${tempname.unique_token()}')
	os.mkdir(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'literals.v')
	impls := []string{len: 29, init: 'Impl${index + 1}'}.join(', ')
	write_expansion_source(source, 30, 1, 400, '\tlit := Impl0{ v: 1 }\n\tmut t := lit.v\n' +
		'\tt += match s {\n\t\t${impls} { s.v }\n\t\telse { 0 }\n\t}\n'.repeat(4) + '\treturn t')
	generate_region_c(source, ['-memory-limit', '1200'], [RegionBuild{}])
}

// test_the_tree_grows_to_its_predicted_size verifies that a worker does not grow its copy of the
// tree step by step, which would keep every smaller copy of it in the arena. This program takes
// about 850 MB, and 1250 MB when the workers grow their trees by doubling.
fn test_the_tree_grows_to_its_predicted_size() {
	root := os.join_path(os.vtmp_dir(), 'v_shared_region_tree_growth_${tempname.unique_token()}')
	os.mkdir(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'growth.v')
	impls := []string{len: 15, init: 'Impl${index + 1}'}.join(', ')
	write_expansion_source(source, 30, 1, 400, '\tmut t := 0\n\tt += match s {\n\t\t${impls} {\n\t\t\tmut q := s.v\n' +
		'\t\t\tq += s.v * 3 + q\n'.repeat(26) + '\t\t\tq\n\t\t}\n\t\telse { 0 }\n\t}\n\treturn t')
	generate_region_c(source, ['-memory-limit', '1050'], [RegionBuild{}])
}

// test_a_program_does_not_use_the_shared_regions verifies that the size of the shared append regions
// does not matter to a program other than the compiler: no function is handed back, even at 0%.
fn test_a_program_does_not_use_the_shared_regions() {
	root := os.join_path(os.vtmp_dir(), 'v_shared_region_program_${tempname.unique_token()}')
	os.mkdir(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'uniform.v')
	write_region_source(source)
	outputs := generate_region_c(source, [], [RegionBuild{}, RegionBuild{ percent: '0' }])
	assert outputs[0].handed_back == 0
	assert outputs[1].handed_back == 0
}
