import os
import v.cmdexec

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
	source := os.join_path(root, 'main.v')
	os.write_file(source, 'module main\n${imports.join('\n')}\n\nfn main() {\n${calls.join('\n')}\n}\n')!
	assignment_output := assignments.map('${it} ok').join('\n') + '\n'
	for autofree in [false, true] {
		for serial in [false, true] {
			mut args := ['-gc', 'none', '-cc', @CCOMPILER]
			if autofree { args << '-autofree' }
			if serial { args << '-no-parallel' }
			args << ['run', source]
			result := cmdexec.run(@VEXE, args)
			mode := 'autofree=${autofree}, serial=${serial}'
			assert result.exit_code == 0, '${mode}: ${result.output}'
			exit_output := if autofree {
				'body_0\ndrop 10\nbody_1\ndrop 11\nafter break\ndrop 90\n' +
					'body_0\ndrop 20\nbody_1\ndrop 21\ndrop 91\n' +
					'body_0\ndrop 30\nbody_1\ndrop 31\ndrop 92\npropagated\n'
			} else {
				'body_0\nbody_1\nafter break\nbody_0\nbody_1\nbody_0\nbody_1\npropagated\n'
			}
			assert result.output == exit_output.repeat(exits.len) + assignment_output, '${mode}: ${result.output}'
		}
	}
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
