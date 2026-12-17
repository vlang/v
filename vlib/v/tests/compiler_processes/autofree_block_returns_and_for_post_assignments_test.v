import os
import v.cmdexec

// A `return` at the end of a nested `if`/`match` block must drop the block's locals
// once. The checker's drop list for that return already names them, so the block's
// own scope drops must not be added again.
fn test_autofree_nested_block_tail_return_drops_locals_once() {
	root := os.join_path(os.vtmp_dir(), 'autofree_nested_block_return_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, 'struct Tracked { id int }
fn (item &Tracked) free() { println("drop \${item.id}") }
fn nested_if(n int) !int {
 if n > 0 {
  t := Tracked{n}
  if n > 100 { return t.id }
  return error("small")
 }
 return error("none")
}
fn nested_match(k int) !int {
 match k {
  1 {
   t := Tracked{10}
   if k > 100 { return t.id }
   return error("small")
  }
  else { return error("other") }
 }
}
fn tail_return(n int) !int {
 if n > 0 {
  t := Tracked{20}
  println("use \${t.id}")
  return error("e")
 }
 return 0
}
fn main() {
 nested_if(1) or {}
 nested_if(200) or {}
 nested_match(1) or {}
 tail_return(1) or {}
}
')!
	for serial in [false, true] {
		executable := os.join_path(root, 'program_${serial}')
		mut args := ['-autofree', '-nocache', '-gc', 'none', '-cc', @CCOMPILER, '-o', executable]
		if serial {
			args << '-no-parallel'
		}
		args << source
		build := cmdexec.run(@VEXE, args)
		assert build.exit_code == 0, 'serial=${serial}: ${build.output}'
		run := cmdexec.run(executable, [])
		assert run.exit_code == 0, 'serial=${serial}: ${run.output}'
		assert run.output.trim_space() == 'drop 1\ndrop 200\ndrop 10\nuse 20\ndrop 20', 'serial=${serial}: ${run.output}'
	}
}

fn test_for_post_assignments_and_exits_preserve_control_flow_and_cleanup() ! {
	root := os.join_path(os.vtmp_dir(), 'for_post_cases_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	exits := write_post_exit_modules(root)!
	assignments := write_post_assignment_modules(root)!
	imports := [...exits, ...assignments].map('import ${it}')
	mut calls := exits.map('\t${it}.exercise()')
	for name in assignments {
		calls << '\t${name}.exercise()'
		calls << '\tprintln("${name} ok")'
	}
	value_jumps, value_output := value_jump_cases()
	source := os.join_path(root, 'main.v')
	binary := os.join_path(root, 'post_assignments')
	c_file := '${binary}.c'
	assignment_output := assignments.map('${it} ok').join('\n') + '\n'
	job := os.getenv('GITHUB_JOB')
	for autofree in [false, true] {
		declarations := if autofree { value_jump_declarations } else { '' }
		loops := if autofree { value_jumps } else { '' }
		os.write_file(source, 'module main\n${imports.join('\n')}\n${declarations}\nfn main() {\n${calls.join('\n')}\n${loops}}\n')!
		exit_output := if autofree {
			'body_0\ndrop 10\nbody_1\ndrop 11\nafter break\ndrop 90\n' +
				'body_0\ndrop 20\nbody_1\ndrop 21\ndrop 91\n' +
				'body_0\ndrop 30\nbody_1\ndrop 31\ndrop 92\npropagated\n'
		} else {
			'body_0\nbody_1\nafter break\nbody_0\nbody_1\nbody_0\nbody_1\npropagated\n'
		}
		jump_output := if autofree { value_output } else { '' }
		expected := exit_output.repeat(exits.len) + assignment_output + jump_output
		mut checked_c := ''
		for serial in [false, true] {
			mut args := ['-gc', 'none', '-cc', @CCOMPILER]
			if autofree {
				// The platform backtrace implementation is outside this cleanup probe.
				args << ['-autofree', '-nocache', '-b', 'c', '-d', 'no_backtrace']
				// C-only and native builds must use the same libc settings.
				$if linux && glibc ? {
					args << '-glibc'
				} $else $if linux && musl ? {
					args << '-musl'
				}
			} else {
				$if linux {
					asan_glibc := $if glibc ? { job == 'sanitize-address-clang-without-gc' } $else { false }
					if job == 'sanitize-memory-clang' || asan_glibc {
						// Keep the host module cache key for both native builds.
						args << '-glibc'
					}
				}
			}
			$if linux {
				if job in ['sanitize-address-clang-without-gc', 'sanitize-memory-clang'] {
					// These probes exercise control flow and cleanup.
					args << ['-d', 'no_segfault_handler']
				}
			}
			if serial { args << '-no-parallel' }
			mode := 'autofree=${autofree}, serial=${serial}'
			if autofree && serial {
				generated := cmdexec.run(@VEXE, [...args, '-o', c_file, source])
				assert generated.exit_code == 0, '${mode}: ${generated.output}'
				if os.read_file(c_file)! == checked_c {
					continue
				}
			}
			if autofree { args << ['-o', binary] }
			result := cmdexec.run(@VEXE, [...args, 'run', source])
			assert result.exit_code == 0, '${mode}: ${result.output}'
			assert result.output == expected, '${mode}: ${result.output}'
			if autofree && !serial {
				checked_c = os.read_file(c_file)!
			}
		}
	}
}

const value_jump_declarations = '
struct Tracked { id int }
fn (item &Tracked) free() { println("drop \${item.id}") }
fn get_value(fails bool) !int {
 if fails { return error("skip") }
 return 42
}
'

fn value_jump_cases() (string, string) {
	cases := {
		'or_continue':    'get_value(i == 0) or { continue }'
		'or_break':       'get_value(i == 0) or { break }'
		'if_continue':    'if i == 0 { continue } else { 42 }'
		'if_break':       'if i == 0 { break } else { 42 }'
		'match_continue': 'match i { 0 { continue } else { 42 } }'
		'match_break':    'match i { 0 { break } else { 42 } }'
	}
	mut loops := []string{cap: cases.len}
	mut expected := []string{cap: cases.len}
	// These loops run in main so both autofree modes check its local cleanup.
	for name, expression in cases {
		loops << '
 println("${name}")
 for i in 0 .. 3 {
  before := Tracked{10 + i}
  _ := ${expression}
  middle := Tracked{20 + i}
  if i == 1 { continue }
  after := Tracked{30 + i}
  assert before.id + middle.id + after.id > 0
 }
'
		drops := if name.ends_with('break') {
			'drop 10'
		} else {
			'drop 10\ndrop 21\ndrop 11\ndrop 32\ndrop 22\ndrop 12'
		}
		expected << '${name}\n${drops}'
	}
	return loops.join(''), expected.join('\n') + '\n'
}

// Keep translation scoped to each generated module.
fn write_post_module(root string, name string, translated bool, program string) ! {
	attribute := if translated { '@[translated]\n' } else { '' }
	dir := os.join_path(root, name)
	os.mkdir_all(dir)!
	os.write_file(os.join_path(dir, '${name}.v'), '${attribute}module ${name}\n${program}')!
}

fn write_post_exit_modules(root string) ![]string {
	program := '
struct Tracked { id int }

fn (item &Tracked) free() {
	println("drop \${item.id}")
}

fn next_index(i int) !int {
	if i == 1 { return error("done") }
	return i + 1
}

fn check_break() {
	outer := Tracked{90}
	for i := 0; i < 3; i = next_index(i) or { break } {
		body := Tracked{10 + i}
		text := "body_" + i.str()
		defer { println(text) }
		assert body.id == 10 + i
		// BODY_CONTINUE
	}
	assert outer.id == 90
	println("after break")
}

fn check_return() {
	outer := Tracked{91}
	for i := 0; i < 3; i = next_index(i) or { return } {
		body := Tracked{20 + i}
		text := "body_" + i.str()
		defer { println(text) }
		assert body.id == 20 + i && outer.id == 91
		// BODY_CONTINUE
	}
	assert false
}

fn check_propagation() ! {
	outer := Tracked{92}
	for i := 0; i < 3; i = next_index(i)! {
		body := Tracked{30 + i}
		text := "body_" + i.str()
		defer { println(text) }
		assert body.id == 30 + i && outer.id == 92
		// BODY_CONTINUE
	}
	assert false
}

pub fn exercise() {
	check_break()
	check_return()
	check_propagation() or { println("propagated") }
}
'
	mut modules := []string{}
	for translated in [false, true] {
		for take_continue in [false, true] {
			name := 'post_${translated}_${take_continue}'
			code := program.replace('// BODY_CONTINUE', if take_continue { 'continue' } else { '' })
			write_post_module(root, name, translated, code)!
			modules << name
		}
	}
	return modules
}

fn write_post_assignment_modules(root string) ![]string {
	program := "
struct Cursor {
mut:
	index int
	calls int
	text string
}

fn advance(mut state Cursor) int {
	state.calls++
	return state.index + 1
}

fn slot(mut state Cursor) int {
	state.calls++
	return 0
}

fn recorded_post(mut state Cursor, mut seen []int) int {
	seen << 20 + state.index
	return state.index + 1
}

fn check_field_continue_and_break() {
	mut state := Cursor{index: 1}
	mut visits := 0
	for ; ; state.index = (state.index + 1) & 3 {
		visits++
		assert visits <= 4
		if state.index != 0 {
			continue
		}
		break
	}
	assert visits == 4
	assert state.index == 0
}

fn check_normal_fallthrough() {
	mut state := Cursor{}
	mut visits := 0
	for ; state.index < 4; state.index = advance(mut state) {
		visits++
		assert visits <= 4
	}
	assert visits == 4
	assert state.index == 4
	assert state.calls == 4
}

fn check_indexed_posts() {
	mut state := Cursor{}
	mut indices := [0]
	mut visits := 0
	for ; indices[0] < 4; indices[slot(mut state)] += 1 {
		visits++
		assert visits <= 4
		if indices[0] % 2 == 0 {
			continue
		}
	}
	assert indices == [4]
	assert visits == 4
	assert state.calls == 4
	mut fixed := [0]!
	visits = 0
	for ; fixed[0] < 2; fixed[0] = fixed[0] + 1 {
		visits++
		assert visits <= 2
		continue
	}
	assert fixed[0] == 2
}

fn check_string_compound_post() {
	mut state := Cursor{}
	mut visits := 0
	for ; state.text.len < 3; state.text += 'x' {
		visits++
		assert visits <= 3
		continue
	}
	assert visits == 3
	assert state.text == 'xxx'
}

fn check_nested_and_labelled_control() {
	mut outer := Cursor{}
	mut outer_visits := 0
	mut seen := []int{}
	outer_loop: for ; outer.index < 3; outer.index += 1 {
		outer_visits++
		assert outer_visits <= 3
		mut inner := Cursor{}
		mut inner_visits := 0
		for ; inner.index < 3; inner.index += 1 {
			inner_visits++
			assert inner_visits <= 3
			if inner.index == 0 {
				continue
			}
			seen << outer.index * 10 + inner.index
			if outer.index == 1 {
				continue outer_loop
			}
			break
		}
		assert inner.index == 1
		if outer.index == 0 {
			continue
		}
	}
	assert outer.index == 3
	assert outer_visits == 3
	assert seen == [1, 11, 21]
}

fn check_defer_before_post() {
	mut state := Cursor{}
	mut seen := []int{}
	mut visits := 0
	for ; state.index < 2; state.index = recorded_post(mut state, mut seen) {
		visits++
		assert visits <= 2
		label := 'body_' + state.index.str()
		defer {
			assert label.len == 6
			seen << 10 + state.index
		}
		seen << state.index
		if state.index == 0 {
			continue
		}
	}
	assert seen == [0, 10, 20, 1, 11, 21]
}

pub fn exercise() {
	check_field_continue_and_break()
	check_normal_fallthrough()
	check_indexed_posts()
	check_string_compound_post()
	check_nested_and_labelled_control()
	check_defer_before_post()
}
"
	mut modules := []string{}
	for variant in ['plain', 'translated'] {
		name := 'post_assignments_${variant}'
		write_post_module(root, name, variant == 'translated', program)!
		modules << name
	}
	return modules
}
