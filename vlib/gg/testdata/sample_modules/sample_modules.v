// Module sample_modules lets tests compile many sample programs in one build.
module sample_modules

import os

const declaration_prefixes = ['import ', 'const ', 'fn ', 'pub ', 'struct ', 'enum ', 'interface ',
	'type ', 'union ', '@[', '//']

// module_source turns the sample program `source` into the module `name`, whose `pub fn run() !`
// holds what the program did: its `main`, or the statements of a script. Both can propagate errors.
pub fn module_source(name string, source string) string {
	lines := source.split_into_lines().filter(it != 'module main')
	if 'fn main() {' in lines {
		return 'module ${name}\n\n' +
			lines.map(if it == 'fn main() {' { 'pub fn run() ! {' } else { it }).join('\n') + '\n'
	}
	mut declarations := []string{}
	mut statements := []string{}
	mut in_declaration := true
	mut depth := 0
	for line in lines {
		if depth == 0 && line != '' {
			in_declaration = declaration_prefixes.any(line.starts_with(it))
		}
		if in_declaration {
			declarations << line
		} else {
			statements << line
		}
		depth += nesting(line)
	}
	declarations << 'pub fn run() ! {'
	declarations << statements
	declarations << '}'
	return 'module ${name}\n\n' + declarations.join('\n') + '\n'
}

// nesting returns how many more brackets `line` opens than it closes, outside of its strings,
// runes and comment.
fn nesting(line string) int {
	mut depth := 0
	mut quote := u8(0)
	for i := 0; i < line.len; i++ {
		c := line[i]
		if quote != 0 {
			if c == `\\` {
				i++
			} else if c == quote {
				quote = 0
			}
			continue
		}
		match c {
			`'`, `"`, `\`` { quote = c }
			`(`, `[`, `{` { depth++ }
			`)`, `]`, `}` { depth-- }
			`/` {
				if i + 1 < line.len && line[i + 1] == `/` {
					break
				}
			}
			else {}
		}
	}
	return depth
}

// needs_own_program reports whether the sample program `source` can not be a module of a program:
// its C flags and globals would change the build of the others, a function `init` has another
// meaning in a module, and the paths of embedded files are relative to its own.
pub fn needs_own_program(source string) bool {
	if source.contains('\$embed_file(') || source.contains('\$tmpl(') || source.contains('@VMODROOT') {
		return true
	}
	return source.split_into_lines().any(it.starts_with('#') || it.starts_with('__global')
		|| it.starts_with('fn init(') || (it.starts_with('module ') && it != 'module main'))
}

// combine writes the sample programs `samples` as modules of one program to the folder `root`, and
// returns the path of that program, whose `main` uses all of them so that none of their code is
// pruned, and those of the samples that need a program of their own.
pub fn combine(root string, samples []string) !(string, []string) {
	mut separate := []string{}
	mut imports := []string{}
	mut calls := []string{}
	for i, sample in samples {
		source := os.read_file(sample)!
		name := 'sample_${i}_' + os.file_name(sample).all_before_last('.').to_lower()
		if needs_own_program(source) {
			separate << sample
			continue
		}
		os.mkdir_all(os.join_path(root, name))!
		os.write_file(os.join_path(root, name, '${name}.v'), module_source(name, source))!
		imports << 'import ${name}'
		calls << '\t\t${name}.run()!'
	}
	program := os.join_path(root, 'samples.v')
	os.write_file(program, imports.join('\n') + '\nimport os\n\nfn main() {\n' +
		'\t// only compiled, never run\n\tif os.args.len > 1 {\n' + calls.join('\n') + '\n\t}\n}\n')!
	return program, separate
}
