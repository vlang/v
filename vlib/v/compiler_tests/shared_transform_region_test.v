import os
import strings
import v.cmdexec
import v.tempname

// write_region_source writes a program with enough functions for the shared parallel transform,
// each lowered into more nodes than it has: an option unwrap and a string interpolation. Every tenth
// one also has a match. A user build of it already defers some functions before the shared
// transform, so the functions handed back join a list that already holds others.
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

// generate_region_c compiles `source` with `jobs` jobs and every shared append region at `percent`%
// of its size ('' for the normal size), and returns the generated C and how many functions the
// deferred pass lowered, from the `-v` timing line `deferred expansion ... (items: N)`. VFLAGS is
// cleared, so that flags of the caller's (such as `-no-parallel`) do not change the build.
fn generate_region_c(source string, jobs string, percent string) (string, int) {
	out := os.join_path(os.dir(source), '${os.file_name(source)}_${jobs}_${percent}.c')
	result := cmdexec.run_in_merged_with_env(@VEXE, ['-silent', '-v', source, '-o', out], '', {
		'VFLAGS':                        ''
		'VJOBS':                         jobs
		'V3_TEST_SHARED_REGION_PERCENT': percent
	})
	assert result.exit_code == 0, 'regions at ${percent}%: ${result.output}'
	line := result.output.split_into_lines().filter(it.contains('deferred expansion'))
	assert line.len == 1, 'regions at ${percent}%: no deferred expansion line in ${result.output}'
	deferred := line[0].all_after('(items: ').all_before(')').int()
	return os.read_file(out) or { panic(err) }, deferred
}

// test_functions_that_do_not_fit_their_region_are_lowered_after_the_join verifies that a shared
// transform whose append regions are too small for its functions hands them to the deferred pass,
// which then lowers more functions than with regions of the normal size, and that the generated C
// is the same as from a one-job build, which lowers every function in source order on one thread.
fn test_functions_that_do_not_fit_their_region_are_lowered_after_the_join() {
	root := os.join_path(os.vtmp_dir(), 'v3_shared_region_${tempname.unique_token()}')
	os.mkdir(root)!
	defer { os.rmdir_all(root) or {} }
	uniform := os.join_path(root, 'uniform.v')
	write_region_source(uniform)
	check_shrunk_regions(uniform, ['0', '20'])
	mixed := os.join_path(root, 'mixed.v')
	write_mixed_source(mixed)
	check_shrunk_regions(mixed, ['20', '60'])
}

// check_shrunk_regions builds `source` with one job, and with four at the normal region size and at
// each of `percents`, and requires the same C from all of them, and more functions lowered by the
// deferred pass at each shrunk size than at the normal one.
fn check_shrunk_regions(source string, percents []string) {
	serial, _ := generate_region_c(source, '1', '')
	normal, baseline_deferred := generate_region_c(source, '4', '')
	assert normal == serial, '${source}: the normal-size shared transform changed the generated C'
	for percent in percents {
		got, deferred := generate_region_c(source, '4', percent)
		assert got == serial, '${source}: regions at ${percent}% changed the generated C'
		assert deferred > baseline_deferred, '${source}: regions at ${percent}%: ${deferred} deferred, ${baseline_deferred} at the normal size'
	}
	// A knob value that is not one or two digits leaves the regions at their normal size.
	for value in ['150', '5x'] {
		got, deferred := generate_region_c(source, '4', value)
		assert got == serial, '${source}: knob value ${value} changed the generated C'
		assert deferred == baseline_deferred, '${source}: knob value ${value}: ${deferred} deferred, ${baseline_deferred} at the normal size'
	}
}
