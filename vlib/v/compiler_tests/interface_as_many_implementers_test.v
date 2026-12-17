module main

import os
import strings
import v.cmdexec

// `type_name()`, `type_idx()` and the message of a failed `as` cast between interfaces select
// the dynamic type of the value among the implementers of its interface. With one nested
// conditional expression per implementer, an empty interface of a program with hundreds of
// types exceeded Clang's nesting limit, 256 by default on Linux (seen on batched test
// programs there); the test sets that limit for every Clang.
fn test_interface_dispatch_on_one_of_many_implementers() {
	clang := os.find_abs_path_of_executable('clang') or { return }
	root := os.join_path(os.vtmp_dir(), 'interface_as_many_implementers_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	mut sb := strings.new_builder(16 * 1024)
	sb.writeln('interface Anything {}\n')
	sb.writeln('interface Named {\n\tname() string\n}\n')
	sb.writeln('struct Labeled {}\n')
	sb.writeln("fn (l Labeled) name() string {\n\treturn 'labeled'\n}\n")
	for i in 0 .. 300 {
		sb.writeln('struct Plain${i} {\n\tvalue int\n}\n')
	}
	sb.writeln('fn named(value Anything) Named {\n\treturn value as Named\n}\n')
	sb.writeln('fn main() {')
	for i in 0 .. 300 {
		sb.writeln('\t_ = Anything(Plain${i}{})')
	}
	sb.writeln('\tvalue := Anything(Plain150{})')
	sb.writeln('\tprintln(value.type_name())')
	sb.writeln('\tprintln(value.type_idx() == typeof[Plain150]().idx)')
	sb.writeln('\tprintln(named(Anything(Labeled{})).name())')
	sb.writeln('\tprintln(named(Anything(Plain7{})).name())')
	sb.writeln('}')
	source := os.join_path(root, 'main.v')
	os.write_file(source, sb.str())!
	output := os.join_path(root, 'main')
	compiled := cmdexec.run_in_merged_with_env(@VEXE, ['-cc', clang, '-cflags', '-fbracket-depth=256',
		'-o', output, source],
		root, {
			'VFLAGS': ''
		})
	assert compiled.exit_code == 0, compiled.output
	result := os.execute(os.quoted_path(output))
	assert result.exit_code != 0, result.output
	assert result.output.starts_with('Plain150\ntrue\nlabeled\n'), result.output
	assert result.output.contains('as cast: cannot cast `main.Plain7` to `main.Named`'), result.output
}
