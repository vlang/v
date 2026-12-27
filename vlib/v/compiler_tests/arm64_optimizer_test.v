module main

import os
import v.cmdexec

const arm64_optimizer_root = os.join_path(os.vtmp_dir(), 'arm64_optimizer_${os.getpid()}')

const arm64_optimizer_source = "fn add(a int, b int) int {
	return a + b
}

fn clamp(x int, low int, high int) int {
	if x < low {
		return low
	}
	if x > high {
		return high
	}
	return x
}

fn twice(x int) int {
	return add(x, x)
}

fn sum_to(n int) int {
	mut total := 0
	for i in 0 .. n {
		total += i
	}
	return total
}

fn exercise_inline() {
	mut acc := 0
	for i in 0 .. 5 {
		acc += clamp(twice(i), 1, 6)
	}
	println('\${acc} \${sum_to(10)} \${add(sum_to(3), clamp(9, 0, 4))}')
}

fn stop(code int) int {
	if code > 100 {
		exit(code)
	}
	panic('never')
}

fn pick(flag bool) int {
	if flag {
		return 3
	}
	return stop(200)
}

fn exercise_noreturn() {
	println(pick(true))
}

fn truth(a int) bool {
	return a > 0
}

fn wrapper(a int) bool {
	\$if macos {
		return truth(a)
	}
	\$if !macos {
		return truth(a)
	}
	return false
}

fn exercise_dead_return() {
	println(wrapper(3))
}

fn f(a int, b int, flag bool) int {
	x := a * b + 7
	y := if flag { a * b + 7 } else { b - a }
	z := (a * b + 7) ^ (b * a + 7)
	return x + y + z
}

fn exercise_cse() {
	println('\${f(3, 4, true)} \${f(3, 4, false)}')
}

fn exercise_strength() {
	a := u32(1000)
	b := -1000
	println('\${a * 8} \${a / 8} \${a % 8} \${b * 8} \${b / 8} \${b % 8}')
}

struct Pair {
mut:
	x int
	y int
}

fn bump(mut p Pair) {
	p.x += 10
}

fn write_through(ptr &int, value int) {
	unsafe {
		*ptr = value
	}
}

fn exercise_memory() {
	mut p := Pair{1, 2}
	bump(mut p)
	first := p.x
	p.y = first + 1
	p.y = first + 2
	mut value := 5
	ptr := &value
	write_through(ptr, 9)
	mut other := Pair{7, 8}
	mut q := &other
	q.x = 70
	println('\${first} \${p.y} \${value} \${other.x}')
}

fn scale(a f64, b f64) f64 {
	return a * b + a * b
}

fn exercise_floats() {
	mut total := 0.0
	for i in 1 .. 4 {
		total += scale(f64(i), 0.5)
	}
	println(total)
}

fn main() {
	match arguments()[1] {
		'inline' { exercise_inline() }
		'noreturn' { exercise_noreturn() }
		'dead_return' { exercise_dead_return() }
		'cse' { exercise_cse() }
		'strength' { exercise_strength() }
		'memory' { exercise_memory() }
		'floats' { exercise_floats() }
		else { panic('unknown optimizer case') }
	}
}
"

fn testsuite_begin() {
	$if macos && arm64 {
		os.mkdir(arm64_optimizer_root) or { panic(err) }
		os.write_file(os.join_path(arm64_optimizer_root, 'main.v'), arm64_optimizer_source) or {
			panic(err)
		}
	}
}

fn testsuite_end() {
	$if macos && arm64 {
		os.rmdir_all(arm64_optimizer_root) or {}
	}
}

// Share one build per optimization mode, but run each case in its own process.
fn check_optimizer_case(name string, expected string) {
	$if macos && arm64 {
		path := os.join_path(arm64_optimizer_root, 'main.v')
		for i, args in [['-b', 'arm64'], ['-prod', '-b', 'arm64']] {
			output := os.join_path(arm64_optimizer_root, 'main_${i}')
			if !os.is_file(output) {
				compiled := cmdexec.run(@VEXE, [...args, '-w', '-o', output, path])
				assert compiled.exit_code == 0, compiled.output
			}
			run := cmdexec.run(output, [name])
			assert run.exit_code == 0, '${name} ${args}: ${run.output}'
			assert run.output.trim_space() == expected, '${name} ${args}: ${run.output}'
		}
	}
}

fn test_inlining_keeps_control_flow_and_results() {
	check_optimizer_case('inline', '19 45 7')
}

fn test_inlining_a_function_that_does_not_return() {
	check_optimizer_case('noreturn', '3')
}

// A `return` inside `$if` leaves the following `return` in the same block.
fn test_inlining_stops_at_the_first_return() {
	check_optimizer_case('dead_return', 'true')
}

fn test_common_subexpressions_across_branches() {
	check_optimizer_case('cse', '38 20')
}

fn test_strength_reduction_only_where_it_holds() {
	check_optimizer_case('strength', '8000 125 0 -8000 -125 0')
}

fn test_memory_keeps_aliased_writes() {
	check_optimizer_case('memory', '11 13 9 70')
}

fn test_floats_after_optimization() {
	check_optimizer_case('floats', '6.0')
}

// A value-position `match` stops on a value no branch names.
fn test_value_match_without_a_matching_branch() {
	$if macos && arm64 {
		root := os.join_path(os.vtmp_dir(), 'arm64_value_match_${os.getpid()}')
		os.rmdir_all(root) or {}
		os.mkdir_all(root) or { panic(err) }
		defer {
			os.rmdir_all(root) or {}
		}
		source := os.join_path(root, 'main.v')
		os.write_file(source, 'enum Color {
	red
	green
}

fn main() {
	bad := unsafe { Color(99) }
	x := match bad {
		.red { 1 }
		.green { 2 }
	}
	println(x)
}
') or { panic(err) }
		output := os.join_path(root, 'main')
		compiled := cmdexec.run(@VEXE, ['-w', '-b', 'arm64', '-o', output, source])
		assert compiled.exit_code == 0, compiled.output
		run := cmdexec.run_with_timeout(output, []string{}, 20000)
		assert run.exit_code == 1, run.output
		assert run.output.contains('match: no branch for the value'), run.output
	}
}
