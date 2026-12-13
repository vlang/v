module fastc

import os
import v.cmdexec
import v.flat
import v.pref
import v.scanner
import v.token

fn fastc_unsafe_operand_selfhost_parser(source string) Parser {
	prefs := pref.new_preferences()
	mut scan := scanner.new_scanner(prefs, .normal)
	scan.init(token.File.unindexed('unsafe_block_operand.v', source.len), source)
	first := scan.scan()
	return Parser{
		prefs:                prefs
		selfhost:             true
		s:                    scan
		tok:                  first
		lit:                  scan.lit
		last_expression_type: flat.source_type_void
		locals:               {
			'value': FastcLocal{
				typ: flat.source_type_int
			}
		}
	}
}

// A transparent block that ends the expression is not grouped: the expression keeps the block's
// own tokens. Callers read that token shape (`a, b := unsafe { f() }` is a multi-return call), and
// grouping every closed block changes the C that fastc emits for vlib/builtin/prealloc.c.v.
fn test_fastc_unsafe_block_ending_the_expression_keeps_its_own_tokens() {
	stops := [token.Token.semicolon, .comma, .rpar, .rsbr, .rcbr, .colon, .lcbr]
	for source in ['unsafe { value };', 'unsafe { value })', 'unsafe { value },'] {
		mut g := fastc_unsafe_operand_selfhost_parser(source)
		rendered := g.read_expression_with_prefix_mode_impl('', stops, false, false, true) or {
			panic(err)
		}
		assert rendered == 'value', source
		assert g.last_expression.map(it.lit) == ['value'], source
	}
	// The same block before an operator is grouped, so the test above is not passing because no
	// block is ever grouped.
	mut g := fastc_unsafe_operand_selfhost_parser('unsafe { value } + 1;')
	rendered := g.read_expression_with_prefix_mode_impl('', stops, false, false, true) or {
		panic(err)
	}
	assert rendered == '(value)+1'
}

// A transparent unsafe block keeps its grouping on both sides of an operator.
// The compiler is run as a child process so the fastc backend is the one used by the CLI.
fn test_fastc_unsafe_block_operand_keeps_grouping_in_every_position() {
	$if macos || linux {
		root := os.join_path(os.vtmp_dir(), 'fastc_unsafe_operand_${os.getpid()}')
		os.mkdir_all(root) or { panic(err) }
		defer { os.rmdir_all(root) or {} }
		main_path := os.join_path(root, 'main.v')
		os.write_file(main_path, 'fn main() {\n\ta := 3\n\tb := 4\n\tc := 2\n\tprintln(unsafe { a + b } * c)\n\tprintln(2 * unsafe { a + b })\n\tprintln(c * unsafe { unsafe { a } + b })\n\tprintln(unsafe { unsafe { a } + b } * c)\n\tprintln(unsafe { a - b } * c)\n\tprintln(2 * unsafe { a - b })\n\tprintln(c - unsafe { a + b })\n\tprintln(~unsafe { a + b })\n\tprintln(c & unsafe { a | b })\n}\n') or {
			panic(err)
		}
		program := os.join_path(root, 'program')
		build := cmdexec.run(@VEXE, ['-b', 'fastc', '-o', program, main_path])
		assert build.exit_code == 0, build.output
		run := cmdexec.run(program, [])
		assert run.exit_code == 0, run.output
		assert run.output == '14\n14\n14\n14\n-2\n-2\n-5\n-8\n2\n', run.output
	}
}

// A semicolon closing a transparent unsafe block must not close the block early: the
// operand keeps its grouping, so `2 * unsafe { a + b; }` is 2 * (a + b).
fn test_fastc_unsafe_block_semicolon_operand_keeps_grouping() {
	$if macos || linux {
		root := os.join_path(os.vtmp_dir(), 'fastc_unsafe_semicolon_operand_${os.getpid()}')
		os.mkdir_all(root) or { panic(err) }
		defer { os.rmdir_all(root) or {} }
		main_path := os.join_path(root, 'main.v')
		os.write_file(main_path, 'fn main() {\n\ta := 3\n\tb := 4\n\tprintln(2 * unsafe { a + b; })\n}\n') or {
			panic(err)
		}
		program := os.join_path(root, 'program')
		build := cmdexec.run(@VEXE, ['-b', 'fastc', '-o', program, main_path])
		assert build.exit_code == 0, build.output
		run := cmdexec.run(program, [])
		assert run.exit_code == 0, run.output
		assert run.output == '14\n', run.output
	}
}

// A transparent block that is the right operand of `-` and is followed by `+` keeps its value
// grouped: 10 - (3 - 4) + 2 is 13, while ungrouped 10 - 3 - 4 + 2 would be 5.
fn test_fastc_unsafe_block_before_plus_keeps_grouping() {
	$if macos || linux {
		root := os.join_path(os.vtmp_dir(), 'fastc_unsafe_plus_${os.getpid()}')
		os.mkdir_all(root) or { panic(err) }
		defer { os.rmdir_all(root) or {} }
		main_path := os.join_path(root, 'main.v')
		os.write_file(main_path, 'fn main() {\n\ta := 3\n\tb := 4\n\tc := 2\n\tprintln(10 - unsafe { a - b } + c)\n}\n') or {
			panic(err)
		}
		program := os.join_path(root, 'program')
		build := cmdexec.run(@VEXE, ['-b', 'fastc', '-o', program, main_path])
		assert build.exit_code == 0, build.output
		run := cmdexec.run(program, [])
		assert run.exit_code == 0, run.output
		assert run.output == '13\n', run.output
	}
}

// A transparent block before an infix `&&` that is not also a prefix operator keeps its value
// grouped: (true || false) && false is false, while ungrouped true || (false && false) is true.
fn test_fastc_unsafe_block_before_and_keeps_grouping() {
	$if macos || linux {
		root := os.join_path(os.vtmp_dir(), 'fastc_unsafe_and_${os.getpid()}')
		os.mkdir_all(root) or { panic(err) }
		defer { os.rmdir_all(root) or {} }
		main_path := os.join_path(root, 'main.v')
		os.write_file(main_path, 'fn main() {\n\ta := true\n\tb := false\n\tc := false\n\tprintln(unsafe { a || b } && c)\n}\n') or {
			panic(err)
		}
		program := os.join_path(root, 'program')
		build := cmdexec.run(@VEXE, ['-b', 'fastc', '-o', program, main_path])
		assert build.exit_code == 0, build.output
		run := cmdexec.run(program, [])
		assert run.exit_code == 0, run.output
		assert run.output == 'false\n', run.output
	}
}

// A transparent block before an infix `==`, which is not a prefix operator, keeps its value
// grouped: (true || true) == false is false, while ungrouped true || (true == false) is true.
fn test_fastc_unsafe_block_before_equality_keeps_grouping() {
	$if macos || linux {
		root := os.join_path(os.vtmp_dir(), 'fastc_unsafe_equality_${os.getpid()}')
		os.mkdir_all(root) or { panic(err) }
		defer { os.rmdir_all(root) or {} }
		main_path := os.join_path(root, 'main.v')
		os.write_file(main_path, 'fn main() {\n\ta := true\n\tb := true\n\tc := false\n\tprintln(unsafe { a || b } == c)\n}\n') or {
			panic(err)
		}
		program := os.join_path(root, 'program')
		build := cmdexec.run(@VEXE, ['-b', 'fastc', '-o', program, main_path])
		assert build.exit_code == 0, build.output
		run := cmdexec.run(program, [])
		assert run.exit_code == 0, run.output
		assert run.output == 'false\n', run.output
	}
}
