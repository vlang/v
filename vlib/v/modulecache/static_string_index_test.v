module modulecache

import strings

// indexed_literal is a generated literal definition on one line.
fn indexed_literal(symbol string, value string) string {
	return 'static const string ${symbol} = {(u8*)"${value}", ${value.len}, 1};\n'
}

// text_without_lines is how a caller takes lines out of a text before it
// prunes the literals: the text as it is when no line goes, each kept line
// with a newline otherwise.
fn text_without_lines(source string, dropped []int) string {
	if dropped.len == 0 {
		return source
	}
	mut out := strings.new_builder(source.len)
	for i, line in source.split_into_lines() {
		if i !in dropped {
			out.writeln(line)
		}
	}
	return out.str()
}

struct IndexedPruneCase {
	name    string
	prefix  string
	source  string
	dropped []int
	body    string
	// What the pruned text has and has not. An empty list checks nothing.
	has   []string
	lacks []string
}

const lit_a = '_v3_lit_1_aaaaaaaaaaaaaaaa'
const lit_b = '_v3_lit_1_bbbbbbbbbbbbbbbb'
const lit_c = '_v3_lit_1_cccccccccccccccc'
const lit_d = '_v3_lit_1_dddddddddddddddd'

// The wrappers of these declarations are lines 2 and 4.
const indexed_declarations = 'int first;\n' + indexed_literal(lit_a, 'a') +
	'static void wrap_a(void) { use(${lit_a}); }\n' + indexed_literal(lit_b, 'b') +
	'static void wrap_b(void) { use(${lit_b}); use(${lit_b}); }\n' + 'int last;\n'

fn answered_prune_cases() []IndexedPruneCase {
	split_c := 'static const string ${lit_c} = {"cc"\n"dd"\n\t"ee", 6, 1};\n'
	unfinished := 'static const string ${lit_a} = {"aa"\nint plain;\nint other;\n"bb", 4, 1};\nuse(${lit_a});\n'
	return [
		IndexedPruneCase{
			name:   'a definition that only the body names stays, one that nothing names goes'
			source: indexed_literal(lit_a, 'a') + indexed_literal(lit_b, 'b') + 'int x;\n'
			body:   'void f(void) { use(${lit_b}); }\n'
			has:    [indexed_literal(lit_b, 'b'), 'int x;\nvoid f']
			lacks:  [lit_a]
		},
		IndexedPruneCase{
			name:   'a definition named only by another definition stays, and that one goes'
			source: indexed_literal(lit_a, 'a') + 'static const string ${lit_c} = ${lit_a};\nint x;\n'
			body:   'void f(void) {}\n'
			has:    [indexed_literal(lit_a, 'a') + 'int x;\n']
			lacks:  [lit_c]
		},
		IndexedPruneCase{
			name:   'a definition over several lines goes whole'
			source: 'int x;\n' + split_c + indexed_literal(lit_a, 'a') + 'int y;\n'
			body:   'void f(void) { use(${lit_a}); }\n'
			has:    ['int x;\n' + indexed_literal(lit_a, 'a') + 'int y;\n']
			lacks:  [lit_c, '"dd"', '"ee"']
		},
		IndexedPruneCase{
			name:   'a definition over several lines stays whole'
			source: 'int x;\n' + split_c + indexed_literal(lit_a, 'a') + 'int y;\n'
			body:   'void f(void) { use(${lit_c}); }\n'
			has:    ['int x;\n' + split_c + 'int y;\n']
			lacks:  [lit_a]
		},
		IndexedPruneCase{
			name:   'no line dropped: the wrappers keep their literals'
			source: indexed_declarations
			body:   'void f(void) {}\n'
			has:    [indexed_declarations]
		},
		IndexedPruneCase{
			name:    'the only line that names a literal is dropped: its definition goes'
			source:  indexed_declarations
			dropped: [2]
			body:    'void f(void) {}\n'
			has:     ['int first;\n' + indexed_literal(lit_b, 'b') + 'static void wrap_b']
			lacks:   [lit_a]
		},
		IndexedPruneCase{
			name:    'the dropped line names a literal that the body names too'
			source:  indexed_declarations
			dropped: [2]
			body:    'void f(void) { use(${lit_a}); }\n'
			has:     ['int first;\n' + indexed_literal(lit_a, 'a') + indexed_literal(lit_b, 'b')]
			lacks:   ['wrap_a']
		},
		IndexedPruneCase{
			name:    'the first and the last line are dropped'
			source:  indexed_declarations
			dropped: [0, 5]
			body:    'void f(void) {}\n'
			has:     ['wrap_b(void) { use(${lit_b}); use(${lit_b}); }\nvoid f']
			lacks:   ['int first;', 'int last;']
		},
		IndexedPruneCase{
			name:    'adjacent lines are dropped, with both wrappers'
			source:  indexed_declarations
			dropped: [2, 4, 5]
			body:    'void f(void) {}\n'
			has:     ['int first;\nvoid f']
			lacks:   [lit_a, lit_b, 'int last;']
		},
		IndexedPruneCase{
			name:    'every line that can go is dropped'
			source:  'int a;\nint b;\n'
			dropped: [0, 1]
			body:    'void f(void) {}\n'
			lacks:   ['int a;', 'int b;']
		},
		IndexedPruneCase{
			name:    'a literal that a kept line names as well stays'
			source:  indexed_declarations + 'static void wrap_c(void) { use(${lit_a}); }\n'
			dropped: [2]
			body:    'void f(void) {}\n'
			has:     [indexed_literal(lit_a, 'a'), 'wrap_c']
		},
		IndexedPruneCase{
			name:   'a definition of the body that only the indexed text names stays'
			source: 'static void wrap_d(void) { use(${lit_d}); }\nint x;\n'
			body:   indexed_literal(lit_d, 'd') + indexed_literal(lit_c, 'c') + 'void f(void) {}\n'
			has:    [indexed_literal(lit_d, 'd') + 'void f']
			lacks:  [lit_c]
		},
		IndexedPruneCase{
			name:    'a definition of the body goes when the line that names it is dropped'
			source:  'static void wrap_d(void) { use(${lit_d}); }\nint x;\n'
			dropped: [0]
			body:    indexed_literal(lit_d, 'd') + 'void f(void) {}\n'
			has:     ['int x;\nvoid f']
			lacks:   [lit_d]
		},
		IndexedPruneCase{
			name:   'a definition of the prefix that only the indexed text names stays'
			prefix: indexed_literal(lit_d, 'd') + indexed_literal(lit_c, 'c') + '#define P 1\n'
			source: 'static void wrap_d(void) { use(${lit_d}); }\n'
			body:   'void f(void) {}\n'
			has:    [indexed_literal(lit_d, 'd') + '#define P 1\nstatic void wrap_d']
			lacks:  [lit_c]
		},
		IndexedPruneCase{
			name:   'the body has other line ends and no last one'
			prefix: '#define P 1\n'
			source: indexed_literal(lit_a, 'a') + indexed_literal(lit_b, 'b')
			body:   'void f(void) {\r\n\tuse(${lit_a});\r}\nint tail;'
			has:    ['void f(void) {\n\tuse(${lit_a});\n}\nint tail;\n']
			lacks:  [lit_b, '\r']
		},
		IndexedPruneCase{
			name:   'a definition written twice is named twice'
			source: indexed_literal(lit_a, 'a') + indexed_literal(lit_a, 'a')
			has:    [indexed_literal(lit_a, 'a') + indexed_literal(lit_a, 'a')]
		},
		IndexedPruneCase{
			name:   'definitions that are indented or not const'
			source: '\tstatic string ${lit_a} = {"a", 1, 1};\n  static const string ${lit_b} = {"b", 1, 1};\nint x;\n'
			body:   'void f(void) { use(${lit_a}); }\n'
			has:    ['\tstatic string ${lit_a} = {"a", 1, 1};\nint x;\n']
			lacks:  [lit_b]
		},
		IndexedPruneCase{
			name: 'nothing at all'
		},
		IndexedPruneCase{
			name:   'no indexed text'
			prefix: '#define P 1\n'
			body:   indexed_literal(lit_a, 'a') + 'int x;\n'
			has:    ['#define P 1\nint x;\n']
			lacks:  [lit_a]
		},
		IndexedPruneCase{
			name:    'an unfinished definition keeps the line that ends it apart'
			source:  unfinished
			dropped: [2]
			body:    'void f(void) {}\n'
			has:     ['{"aa"\nint plain;\n"bb", 4, 1};\n']
			lacks:   ['int other;']
		},
	]
}

fn test_indexed_prune_returns_what_pruning_the_joined_text_returns() {
	for c in answered_prune_cases() {
		index := new_static_string_index(c.source)
		expected := prune_unreferenced_static_string_definitions(c.prefix +
			text_without_lines(c.source, c.dropped) + c.body)
		pruned := index.prune_unreferenced(c.prefix, c.dropped, c.body) or {
			assert false, 'not answered: ${c.name}'
			continue
		}
		assert pruned == expected, c.name
		for text in c.has {
			assert expected.contains(text), '${c.name}: ${text}'
		}
		for text in c.lacks {
			assert !expected.contains(text), '${c.name}: ${text}'
		}
	}
}

// The index answers only when the lines of its text, less the dropped ones, are
// lines of the joined text with the same definitions. Elsewhere the caller
// prunes the joined text itself; an answer would be a different text.
fn test_indexed_prune_does_not_answer_for_what_it_can_not_tell() {
	body := 'void f(void) { use(${lit_a}); }\n'
	split_a := 'static const string ${lit_a} = {"aa"\n"bb", 4, 1};\n'
	unfinished := 'static const string ${lit_a} = {"aa"\nint plain;\nint other;\n"bb", 4, 1};\nuse(${lit_a});\n'
	cases := [
		IndexedPruneCase{
			name:   'a lone carriage return ends a line'
			source: 'int a;\rint b;\n'
			body:   body
		},
		IndexedPruneCase{
			name:   'lines end with a carriage return and a newline'
			source: 'int a;\r\nint b;\r\n'
			body:   body
		},
		IndexedPruneCase{
			name:   'the last line has no newline'
			source: 'int a;\nint b;'
			body:   body
		},
		IndexedPruneCase{
			name:   'the text ends in a definition that the body could continue'
			source: 'int a;\nstatic const string ${lit_a} = {"aa"\n'
			body:   '"bb", 4, 1};\n' + body
		},
		IndexedPruneCase{
			name:    'a dropped line is a definition'
			source:  'int a;\n' + indexed_literal(lit_a, 'a') + 'int b;\n'
			dropped: [1]
			body:    body
		},
		IndexedPruneCase{
			name:    'a dropped line is the second line of a definition'
			source:  'int a;\n' + split_a + 'int b;\n'
			dropped: [2]
			body:    body
		},
		IndexedPruneCase{
			name:    'a dropped line separates an unfinished definition from a line that could continue it'
			source:  unfinished
			dropped: [1, 2]
			body:    body
		},
		IndexedPruneCase{
			name:    'dropped lines are not ascending'
			source:  indexed_declarations
			dropped: [4, 2]
			body:    body
		},
		IndexedPruneCase{
			name:    'a dropped line is given twice'
			source:  indexed_declarations
			dropped: [2, 2]
			body:    body
		},
		IndexedPruneCase{
			name:    'a dropped line is past the text: 6'
			source:  indexed_declarations
			dropped: [6]
			body:    body
		},
		IndexedPruneCase{
			name:    'a dropped line is past the text: 7'
			source:  indexed_declarations
			dropped: [7]
			body:    body
		},
		IndexedPruneCase{
			name:    'a dropped line is past the text: 64'
			source:  indexed_declarations
			dropped: [64]
			body:    body
		},
		IndexedPruneCase{
			name:    'a dropped line is past the text: 4096'
			source:  indexed_declarations
			dropped: [4096]
			body:    body
		},
		IndexedPruneCase{
			name:    'a dropped line is past the text: 1 << 20'
			source:  indexed_declarations
			dropped: [1 << 20]
			body:    body
		},
		IndexedPruneCase{
			name:    'a dropped line is before the text'
			source:  indexed_declarations
			dropped: [-1]
			body:    body
		},
		IndexedPruneCase{
			name:   'the prefix has no last newline'
			prefix: '#define P 1'
			source: indexed_declarations
			body:   body
		},
		IndexedPruneCase{
			name:   'the prefix ends in a definition that the text could continue'
			prefix: 'static const string ${lit_b} = {"aa"\n'
			source: '"bb", 4, 1};\n'
			body:   'void f(void) { use(${lit_b}); }\n'
		},
	]
	for c in cases {
		index := new_static_string_index(c.source)
		if answer := index.prune_unreferenced(c.prefix, c.dropped, c.body) {
			assert false, '${c.name}: answered ${answer}'
		}
	}
	// What an answer would get wrong, for three of them.
	assert prune_unreferenced_static_string_definitions('int a;\rint b;\n' + body) == 'int a;\nint b;\n' +
		body
	assert prune_unreferenced_static_string_definitions('int a;\nint b;' + body) == 'int a;\nint b;' +
		body
	joined := text_without_lines(unfinished, [1, 2])
	assert prune_unreferenced_static_string_definitions(joined) == joined
	assert static_string_definition_texts(joined) == [split_a.trim_right('\n')]
}
