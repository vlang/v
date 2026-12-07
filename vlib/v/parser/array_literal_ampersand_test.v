module parser

import os
import v.flat
import v.pref

const array_literal_statements = ['_ = EXPR', '_ = (EXPR)', 'assert EXPR', 'return EXPR', 'if EXPR {}',
	'for EXPR {}', 'println(takes(EXPR))']

// array_expression_shape parses `statement` inside a function, and returns the array
// literals, the array initializers and the infix operators of the tree, in source order.
fn array_expression_shape(path string, statement string, is_fmt bool) string {
	os.write_file(path, 'struct Foo {}\nfn takes(value bool) bool { return value }\nfn f(a []int, b []int, c bool, n int) bool {\n\t${statement}\n\treturn c\n}\n') or {
		panic(err)
	}
	mut prefs := pref.new_preferences()
	prefs.is_fmt = is_fmt
	mut p := Parser.new(prefs)
	a := p.parse_file(path)
	assert p.diagnostics.len == 0, '${statement}: ${p.diagnostics}'
	mut shape := []string{}
	for node in a.nodes {
		label := array_expression_node_shape(&node)
		if label != '' {
			shape << label
		}
	}
	return shape.join(', ')
}

fn array_expression_node_shape(node &flat.Node) string {
	return match node.kind {
		.array_literal { 'literal' }
		.array_init { 'init ${node.typ_text()}' }
		.infix { node.op.str() }
		else { '' }
	}
}

fn array_expression_shapes(a &flat.FlatAst, offsets []int) [][]string {
	mut shapes := [][]string{len: offsets.len - 1}
	mut case_index := 0
	for node in a.nodes {
		label := array_expression_node_shape(&node)
		if label == '' {
			continue
		}
		assert node.pos.offset < offsets.last()
		for node.pos.offset >= offsets[case_index + 1] {
			case_index++
		}
		assert node.pos.offset >= offsets[case_index]
		shapes[case_index] << label
	}
	return shapes
}

fn assert_array_binary_operator_shapes(filename string, expressions map[string]string) {
	mut parts := ['fn takes(value bool) bool { return value }\n']
	mut offsets := [parts[0].len]
	mut expected_shapes := []string{}
	for expression, expected in expressions {
		for statement in array_literal_statements {
			body := statement.replace('EXPR', expression)
			case_source := 'fn check_${expected_shapes.len}(a []int, b []int, c bool, n int) bool {\n\t${body}\n\treturn c\n}\n'
			parts << case_source
			offsets << offsets.last() + case_source.len
			expected_shapes << expected
		}
	}
	source := parts.join('')
	for is_fmt in [false, true] {
		mut prefs := pref.new_preferences()
		prefs.is_fmt = is_fmt
		mut p := Parser.new(prefs)
		a := p.parse_text(filename, source)
		assert p.diagnostics.len == 0, p.diagnostics.str()
		shapes := array_expression_shapes(a, offsets)
		for i, expected in expected_shapes {
			assert shapes[i].join(', ') == expected, parts[i + 1]
		}
	}
}

// `a == [] && b == []` was parsed as `a == []&&b == []`: an array of `&&b`. The compiler
// rejected the expression, and `v fmt` rewrote it to `a == []&&b{} == []`.
fn test_logical_and_after_empty_array_literals_is_a_binary_operator() {
	expressions := {
		'a == [] && b == []':        'literal, eq, literal, eq, logical_and'
		'a != [] && b != []':        'literal, ne, literal, ne, logical_and'
		'a == [] && c':              'literal, eq, logical_and'
		'c && a == [] && b == []':   'literal, eq, logical_and, literal, eq, logical_and'
		'[] && c':                   'literal, logical_and'
		'a == []&& c':               'literal, eq, logical_and'
		'a == [] &&c':               'literal, eq, logical_and'
		'a == []&&/* separator */c': 'literal, eq, logical_and'
		'a == []&&// separator\n c': 'literal, eq, logical_and'
		'a == []/* separator */&&c': 'literal, eq, logical_and'
	}
	assert_array_binary_operator_shapes('empty_array_logical_and.v', expressions)
}

fn test_binary_operators_after_nonempty_array_comparisons() {
	expressions := {
		'a == [1]&&/* separator */c':  'literal, eq, logical_and'
		'a == [1]!/* separator */&&c': 'literal, eq, logical_and'
		'a == [n] && c':               'literal, eq, logical_and'
		'a == [1]&& c':                'literal, eq, logical_and'
		'a == [1] & n':                'literal, amp, eq'
		'a == [n] & n':                'literal, amp, eq'
		'a == [1]! && c':              'literal, eq, logical_and'
		'a == [1]! & n':               'literal, amp, eq'
		'a == [1, 2] && c':            'literal, eq, logical_and'
		'a == [1, 2]! && c':           'literal, eq, logical_and'
	}
	assert_array_binary_operator_shapes('nonempty_array_comparisons.v', expressions)
}

fn test_ampersands_after_array_literals_are_binary_operators() {
	path := os.join_path(os.vtmp_dir(), 'array_literal_ampersand_${os.getpid()}.v')
	defer { os.rm(path) or {} }
	expressions := {
		'a == [] || c':         'literal, eq, logical_or'
		'[] || c':              'literal, logical_or'
		'[] & n':               'literal, amp'
		'a == [] & n':          'literal, amp, eq'
		'[] &/* separator */n': 'literal, amp'
		'n !in [] && c':        'literal, logical_and'
		'a == [1] && b == [2]': 'literal, eq, literal, eq, logical_and'
	}
	for is_fmt in [false, true] {
		for expression, expected in expressions {
			for statement in array_literal_statements {
				source := statement.replace('EXPR', expression)
				assert array_expression_shape(path, source, is_fmt) == expected, source
			}
		}
	}
}

fn test_array_initializers_keep_their_expression_shapes() {
	expressions := {
		'[]&Foo{}':                'init []&Foo'
		'[]&&Foo{}':               'init []&&Foo'
		'[]&&&Foo{}':              'init []&&&Foo'
		'[] &Foo{}':               'init []&Foo'
		'[]&/* separator */Foo{}': 'init []&Foo'
		'[]&Foo{len: n}':          'init []&Foo'
		'[][]&Foo{}':              'init [][]&Foo'
		'[]&[]int{}':              'init []&[]int'
		'[]?&Foo{}':               'init []?&Foo'
		'[]int{}':                 'init []int'
		'[3]&Foo{}':               'init [3]&Foo'
		'[3]&&Foo{}':              'init [3]&&Foo'
		'[3] &Foo{}':              'init [3]&Foo'
		'[]&Foo{} == [] && c':     'init []&Foo, literal, eq, logical_and'
		'[3]&Foo{} == [3]&Foo{}':  'init [3]&Foo, init [3]&Foo, eq'
	}
	cases := expressions.keys()
	mut source := 'struct Foo {}\nfn f(c bool, n int) {\n'
	mut offsets := [source.len]
	for expression in cases {
		source += '\t_ = ${expression}\n'
		offsets << source.len
	}
	source += '}\n'
	for is_fmt in [false, true] {
		mut prefs := pref.new_preferences()
		prefs.is_fmt = is_fmt
		mut p := Parser.new(prefs)
		a := p.parse_text('array_initializer_shapes.v', source)
		assert p.diagnostics.len == 0, p.diagnostics.str()
		shapes := array_expression_shapes(a, offsets)
		for i, expression in cases {
			assert shapes[i].join(', ') == expressions[expression], expression
		}
	}
}
