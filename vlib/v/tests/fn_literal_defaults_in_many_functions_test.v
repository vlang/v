import os

const vexe = @VEXE

// The functions of a program are lowered by several threads. Each function here creates a struct
// whose default is a function literal, which that thread turns into a function with a new name.
fn test_the_function_literals_of_struct_defaults_do_not_share_a_name() {
	count := 80
	mut source := 'fn number(i int) int {\n\treturn i\n}\n\n'
	for i in 0 .. count {
		source += 'struct S${i} {\n\tcall fn () int = fn () int { return number(${i}) }\n}\n\n'
	}
	for i in 0 .. count {
		source += 'fn sum${i}() int {\n\tmut sum := 0\n\tfor _ in 0 .. 3 {\n\t\tsum += S${i}{}.call()\n\t}\n\treturn sum\n}\n\n'
	}
	source += 'fn main() {\n'
	for i in 0 .. count {
		source += '\tassert sum${i}() == ${3 * i}\n'
	}
	source += "\tprintln('ok')\n}\n"
	path := os.join_path(os.vtmp_dir(), 'fn_literal_defaults_${os.getpid()}.v')
	os.write_file(path, source)!
	defer {
		os.rm(path) or {}
	}
	result := os.execute('${os.quoted_path(vexe)} run ${os.quoted_path(path)}')
	assert result.exit_code == 0, result.output
	assert result.output.trim_space().ends_with('ok'), result.output
}
