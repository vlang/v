module parser

import os
import v.flat
import v.pref

const for_in_newline_separators = ['\n', '\n\n', ' // loop body follows\n']

fn for_in_newline_source(name string, header string, separator string) string {
	return 'fn ${name}(mut values []int) {\n\tfor ${header}${separator}\t{\n\t\t_ = value\n\t}\n\tprintln("after")\n}\n'
}

fn assert_for_in_newline_body(a &flat.FlatAst, loop &flat.Node) {
	header_count := loop.value.int()
	assert loop.children_count == header_count + 1
	assert a.node(a.child(loop, header_count)).kind == .assign
}

fn assert_for_in_newline_headers(filename string, headers []string) {
	mut source := ''
	for i, header in headers {
		for j, separator in for_in_newline_separators {
			source += for_in_newline_source('loops_${i}_${j}', header, separator)
		}
	}
	for is_fmt in [false, true] {
		mut prefs := pref.new_preferences()
		prefs.is_fmt = is_fmt
		mut p := Parser.new(prefs)
		a := p.parse_text(filename, source)
		assert p.diagnostics.len == 0, p.diagnostics.str()
		loops := a.nodes.filter(it.kind == .for_in_stmt)
		assert loops.len == headers.len * for_in_newline_separators.len
		for loop in loops {
			assert_for_in_newline_body(a, &loop)
		}
	}
}

fn test_for_in_array_literals_accept_newline_before_body() {
	headers := ['value in [1, 2, 3]', 'value in [1]', 'value in [1, 2, 3]!']
	assert_for_in_newline_headers('for_in_newline_array_literals.v', headers)
}

fn test_for_in_array_bindings_accept_newline_before_body() {
	headers := ['index, value in values', 'mut value in values', 'index, mut value in values']
	assert_for_in_newline_headers('for_in_newline_array_bindings.v', headers)
}

fn test_for_in_accepts_newline_before_body_in_compiler_and_formatter() {
	path := os.join_path(os.vtmp_dir(), 'for_in_newline_${os.getpid()}.v')
	defer { os.rm(path) or {} }
	for header in ['value in values', 'value in 0 .. 3', "key, value in {'a': 1}"] {
		for separator in for_in_newline_separators {
			os.write_file(path, for_in_newline_source('loops', header, separator))!
			for is_fmt in [false, true] {
				mut prefs := pref.new_preferences()
				prefs.is_fmt = is_fmt
				mut p := Parser.new(prefs)
				a := p.parse_file(path)
				assert p.diagnostics.len == 0, '${header}: ${p.diagnostics}'
				loops := a.nodes.filter(it.kind == .for_in_stmt)
				assert loops.len == 1
				assert_for_in_newline_body(a, &loops[0])
			}
		}
	}
}

fn test_for_in_newline_body_compiles_and_runs() {
	path := os.join_path(os.vtmp_dir(), 'for_in_newline_run_${os.getpid()}.v')
	defer { os.rm(path) or {} }
	os.write_file(path, 'fn main() {\n\tmut total := 0\n\tfor value in [1, 2, 3]\n\t{\n\t\ttotal += value\n\t}\n\tassert total == 6\n}\n')!
	mut child := os.new_process(@VEXE)
	cc := $if windows { 'gcc' } $else { 'clang' }
	child.set_args(['-no-retry-compilation', '-cc', cc, '-gc', 'none', 'run', path])
	mut environment := os.environ()
	environment.delete('VFLAGS')
	environment.delete('VOSARGS')
	child.set_environment(environment)
	child.set_redirect_stdio_merged()
	child.run()
	defer { child.close() }
	output := child.stdout_slurp()
	child.wait()
	assert child.code == 0, output
}

fn test_for_in_explicit_semicolon_before_body_remains_invalid() {
	for is_fmt in [false, true] {
		mut prefs := pref.new_preferences()
		prefs.is_fmt = is_fmt
		mut p := Parser.new(prefs)
		p.parse_text('for_in_explicit_semicolon.v',
			'fn main() { for value in [1, 2, 3]; { _ = value } }')
		assert p.diagnostics.len > 0
	}
}
